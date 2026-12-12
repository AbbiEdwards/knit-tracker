library(dplyr)

# ---- shared helpers ------------------------------------------------------

# The session log as progress: each frog subtracts the knitting it undid and
# the time spent frogging (logged as its own session), so neither counts
# towards a stage's progress. The progress and scheduling calculations take
# this; anything measuring time spent knitting takes the raw sessions.
progress_log <- function(sessions, frogs) {
  undone <- frogs %>%
    transmute(
      date, project_id, stage_id, hours = -(hours_lost + frogging_hours)
    )
  bind_rows(sessions, undone)
}

# Total hours logged against each stage.
stage_hours <- function(sessions) {
  sessions %>%
    group_by(stage_id) %>%
    summarise(actual_hours = sum(hours), .groups = "drop")
}

# The first day with a logged session (today if there are none): where the
# history calculations start.
history_start <- function(sessions) {
  if (nrow(sessions) == 0) Sys.Date() else min(sessions$date)
}

# Projects whose deadline hasn't passed yet (or hadn't by `since`). Undated
# projects (e.g. on hold) are kept only when include_undated is TRUE: they
# still belong on Overview, but can't be scheduled against a date.
upcoming_projects <- function(projects, include_undated = FALSE,
                              since = Sys.Date()) {
  projects %>% filter(coalesce(deadline >= since, include_undated))
}

# ---- progress ---------------------------------------------------------

# Fraction complete for a single stage: done = 1, not_started = 0.
# in_progress uses real row progress where tracked; otherwise hours logged
# against est_hours, capped just under 1 so a stage can't visually read as
# finished before you've actually marked it done. Falls back to a flat 0.5
# only when there's neither row tracking nor an est_hours to compare against.
stage_progress_fraction <- function(stages, sessions) {
  stages %>%
    left_join(stage_hours(sessions), by = "stage_id") %>%
    mutate(
      frac = case_when(
        status == "done" ~ 1,
        status == "in_progress" & !is.na(total_rows) & total_rows > 0 ~
          coalesce(rows_done, 0) / total_rows,
        status == "in_progress" & !is.na(est_hours) & est_hours > 0 ~
          pmin(coalesce(actual_hours, 0) / est_hours, 0.95),
        status == "in_progress" ~ 0.5,
        TRUE ~ 0
      )
    ) %>%
    select(-actual_hours)
}

# A stage's size within its project: its est_hours, or 1 when it has none, so
# a stage with a blank estimate still counts for something.
stage_weight <- function(est_hours) {
  ifelse(is.na(est_hours) | est_hours <= 0, 1, est_hours)
}

# Project completion %, weighted by stage_weight(), using
# stage_progress_fraction() for each stage's own completion.
project_progress <- function(projects, stages, sessions) {
  stage_progress_fraction(stages, sessions) %>%
    mutate(weight = stage_weight(est_hours)) %>%
    group_by(project_id) %>%
    summarise(
      pct_complete = sum(weight * frac) / sum(weight),
      .groups = "drop"
    ) %>%
    right_join(projects, by = "project_id") %>%
    mutate(pct_complete = coalesce(pct_complete, 0)) %>%
    arrange(deadline)
}

# ---- time estimates from history ---------------------------------------

# Total and average hours logged per session, grouped by stage category and
# yarn weight.
hours_per_stage_by_weight <- function(sessions, stages, projects) {
  sessions %>%
    left_join(select(stages, stage_id, stage_category), by = "stage_id") %>%
    left_join(select(projects, project_id, yarn_weight), by = "project_id") %>%
    group_by(yarn_weight, stage_category) %>%
    summarise(total_hours = sum(hours), n_sessions = n(), .groups = "drop") %>%
    mutate(avg_hours_per_session = round(total_hours / n_sessions, 2)) %>%
    arrange(yarn_weight, stage_category)
}

# Total hours logged per project.
total_hours_per_project <- function(sessions, projects) {
  sessions %>%
    group_by(project_id) %>%
    summarise(total_hours = sum(hours), .groups = "drop") %>%
    right_join(
      select(projects, project_id, name, colour),
      by = "project_id"
    ) %>%
    mutate(total_hours = coalesce(total_hours, 0)) %>%
    arrange(desc(total_hours))
}

# Total hours logged per calendar day, from the first logged session to
# today, with 0 filled in for days nothing was logged.
hours_per_day <- function(sessions) {
  if (nrow(sessions) == 0) {
    return(tibble(date = as.Date(character()), total_hours = numeric()))
  }
  all_days <- tibble(date = seq(min(sessions$date), Sys.Date(), by = "day"))
  sessions %>%
    group_by(date) %>%
    summarise(total_hours = sum(hours), .groups = "drop") %>%
    right_join(all_days, by = "date") %>%
    mutate(total_hours = coalesce(total_hours, 0)) %>%
    arrange(date)
}

# Completed stages with a recorded original estimate: how actual hours
# logged compared to that estimate. Stages finished before
# original_est_hours existed have no comparison available.
estimate_accuracy <- function(stages, sessions, projects) {
  stages %>%
    filter(status == "done", !is.na(original_est_hours)) %>%
    left_join(stage_hours(sessions), by = "stage_id") %>%
    left_join(select(projects, project_id, name), by = "project_id") %>%
    mutate(
      actual_hours = coalesce(actual_hours, 0),
      diff_hours = round(actual_hours - original_est_hours, 2),
      diff_pct = round(
        (actual_hours - original_est_hours) / original_est_hours * 100, 0
      )
    ) %>%
    select(
      name, stage_name, stage_category, original_est_hours, actual_hours,
      diff_hours, diff_pct
    ) %>%
    arrange(desc(abs(diff_pct)))
}

# Remaining hours per stage: its est_hours times the share of it still left
# (from stage_progress_fraction()). Missing est_hours falls back to the
# average hours per completed stage of that yarn weight, or 4 hours if no
# history.
stage_remaining_hours <- function(projects, stages, sessions) {
  yarn_weights <- select(projects, project_id, yarn_weight)
  hist_avg <- stage_hours(sessions) %>%
    left_join(select(stages, stage_id, project_id, status), by = "stage_id") %>%
    filter(status == "done") %>%
    left_join(yarn_weights, by = "project_id") %>%
    group_by(yarn_weight) %>%
    summarise(
      avg_hours_per_stage = mean(actual_hours, na.rm = TRUE),
      .groups = "drop"
    )

  stage_progress_fraction(stages, sessions) %>%
    left_join(yarn_weights, by = "project_id") %>%
    left_join(hist_avg, by = "yarn_weight") %>%
    mutate(
      stage_remaining = (1 - frac) * coalesce(est_hours, avg_hours_per_stage, 4)
    ) %>%
    select(-yarn_weight, -avg_hours_per_stage)
}

# Remaining hours per project: the sum of its stages' remaining hours.
project_remaining_hours <- function(projects, stages, sessions) {
  stage_remaining_hours(projects, stages, sessions) %>%
    group_by(project_id) %>%
    summarise(remaining_hours = sum(stage_remaining), .groups = "drop")
}

# ---- current stage per project (first not "done", in order) -----------

current_stage <- function(stages) {
  stages %>%
    filter(status != "done") %>%
    group_by(project_id) %>%
    slice_min(stage_order, n = 1) %>%
    ungroup() %>%
    rename(stage_status = status)
}

# ---- deadline pace -------------------------------------------------------

# Upcoming-deadline projects with their current remaining hours: the pool
# that the deadline-pace calculations schedule against. counts_from is the
# day a project joined your workload (its pattern-received date, or today if
# that's set in the future); NA means it has always counted. The history
# calculations pass an earlier `since`, to keep projects whose deadline has
# passed since then. Remaining hours are worked out across every project, so
# a stage with no estimate gets the same fallback as on Project details.
upcoming_pool <- function(projects, stages, sessions, since = Sys.Date()) {
  upcoming_projects(projects, since = since) %>%
    left_join(
      project_remaining_hours(projects, stages, sessions),
      by = "project_id"
    ) %>%
    mutate(
      remaining_hours = coalesce(remaining_hours, 0),
      counts_from = pmin(pattern_received, Sys.Date())
    ) %>%
    select(project_id, name, deadline, remaining_hours, counts_from)
}

# The pool as it stood on a past day: only projects that had joined your
# workload by then and weren't yet past their deadline, each with today's
# remaining hours plus whatever was logged against it after that day.
# Stages added, estimates revised or deadlines changed since then aren't
# reflected.
pool_on <- function(pool, sessions, d) {
  logged_since <- function(id) {
    sum(sessions$hours[sessions$project_id == id & sessions$date > d])
  }
  pool %>%
    filter(is.na(counts_from) | counts_from <= d, deadline >= d) %>%
    mutate(
      remaining_hours = remaining_hours +
        vapply(project_id, logged_since, numeric(1))
    )
}

# For a pool of projects, as of a given date: the hours needed across
# everything due by each deadline, and the daily pace that requires,
# assuming hours always go to whichever project is due soonest. Projects
# sharing a deadline share the same total. A deadline on the day itself
# leaves no days to spread its hours over, so it has no pace (NA); its hours
# still count towards every later deadline.
deadline_pace <- function(pool, as_of = Sys.Date()) {
  pool %>%
    arrange(deadline) %>%
    mutate(
      days_to_here = as.numeric(deadline - as_of),
      cum_hours_needed = vapply(
        deadline, function(d) sum(remaining_hours[deadline <= d]), numeric(1)
      ),
      required_pace = ifelse(
        days_to_here > 0, cum_hours_needed / days_to_here, NA_real_
      )
    )
}

# The single tightest deadline: the one needing the highest sustained daily
# pace (from today) to hit every deadline up to and including it. One due
# today has no pace, so it's never picked.
critical_bottleneck <- function(projects, stages, sessions) {
  cp <- deadline_pace(upcoming_pool(projects, stages, sessions))
  cp[which.max(cp$required_pace), ]
}

# The pace that would have been needed, on each day since the first logged
# session, to hit every deadline still ahead on that day (using pool_on()
# for each day, so a project's deadline passing doesn't rewrite the days
# before it).
historical_required_pace <- function(projects, stages, sessions) {
  start_date <- history_start(sessions)
  pool <- upcoming_pool(projects, stages, sessions, since = start_date)
  if (nrow(pool) == 0 || nrow(sessions) == 0) {
    return(tibble(date = as.Date(character()), required_pace = numeric()))
  }

  # A deadline falling on the day itself has no pace (see deadline_pace()),
  # so it's left out of that day's figure. NA (a gap in the line) on days
  # before any project had joined.
  pace_on <- function(d) {
    pace <- deadline_pace(pool_on(pool, sessions, d), as_of = d)$required_pace
    pace <- pace[!is.na(pace)]
    if (length(pace) == 0) NA_real_ else max(pace)
  }

  dates <- seq(start_date, Sys.Date(), by = "day")
  tibble(date = dates, required_pace = vapply(dates, pace_on, numeric(1)))
}

# ---- recommender ---------------------------------------------------------

# Ranks every active project's current stage by critical-path slack: the
# schedule buffer left once every commitment due at or before its deadline
# is accounted for (cum_hours_needed), at the assumed daily pace. The top
# pick can change when any project's remaining hours or deadline shifts,
# because all projects compete for the same hours.
recommend_projects <- function(projects, stages, sessions, daily_pace = 2) {
  cp <- deadline_pace(upcoming_pool(projects, stages, sessions)) %>%
    select(project_id, cum_hours_needed, required_pace)
  own_remaining <- project_remaining_hours(projects, stages, sessions)

  # An active project whose deadline has passed isn't in cp, so it falls
  # back to its own remaining hours and still surfaces as urgent, rather
  # than sorting last with an NA slack.
  projects %>%
    filter(status == "active") %>%
    inner_join(current_stage(stages), by = "project_id") %>%
    left_join(cp, by = "project_id") %>%
    left_join(own_remaining, by = "project_id") %>%
    mutate(
      days_left = as.numeric(deadline - Sys.Date()),
      cum_hours_needed = coalesce(cum_hours_needed, remaining_hours),
      critical_slack_days = round(days_left - cum_hours_needed / daily_pace, 1),
      row_progress = ifelse(
        !is.na(total_rows),
        paste0("row ", coalesce(rows_done, 0), " of ", total_rows),
        NA
      )
    ) %>%
    arrange(critical_slack_days, days_left) %>%
    select(
      project_id, name, stage_name, row_progress, portability, focus,
      deadline, days_left, critical_slack_days, required_pace
    )
}

# ---- burndown ---------------------------------------------------------

# Total remaining hours across your workload on each day since the first
# logged session, using pool_on() for each day (today's is the same pool as
# the Capacity figure), so taking on a new project shows as a step up on the
# day it arrived, and a project drops out only after its deadline, not from
# the days before it. The ideal line is the plan: what you'd have left
# if you'd always knitted at exactly the required pace (deadline_pace(),
# soonest deadline first), recalculated each day from where the plan would
# have you. Projects join it on the day they arrived too, so taking on work
# steps both lines up equally, and a later deadline only adds that
# project's hours rather than easing the others. Being N hours above it
# means N hours behind the plan in total; it doesn't check those hours went
# on the soonest deadlines. An unfinished project drops out after its
# deadline too, which the Capacity tab flags.
burndown_data <- function(projects, stages, sessions) {
  start_date <- history_start(sessions)
  pool <- upcoming_pool(projects, stages, sessions, since = start_date)
  if (nrow(pool) == 0) {
    return(
      tibble(date = as.Date(character()), hours = numeric(), line = character())
    )
  }

  hours_on <- function(d) sum(pool_on(pool, sessions, d)$remaining_hours)
  actual <- tibble(date = seq(start_date, Sys.Date(), by = "day")) %>%
    mutate(hours = vapply(date, hours_on, numeric(1)), line = "Actual")

  joined <- pmax(coalesce(pool$counts_from, start_date), start_date)
  # sum() gives 0 for a project that joined after its own deadline, which
  # pool_on() leaves out (and which never joins the plan below anyway).
  hours_at_join <- vapply(seq_len(nrow(pool)), function(i) {
    on_join <- pool_on(pool, sessions, joined[i])
    sum(on_join$remaining_hours[on_join$project_id == pool$project_id[i]])
  }, numeric(1))
  # Each day, the plan knits the pace needed as of the day before, spent on
  # the soonest deadlines first. New arrivals then join at the end of the
  # day, as on the actual line (one due that same day can't be planned for,
  # so it never joins).
  dates <- seq(start_date, max(pool$deadline), by = "day")
  by_deadline <- order(pool$deadline)
  left <- numeric(nrow(pool))
  ideal_hours <- numeric(length(dates))
  for (k in seq_along(dates)) {
    d <- dates[k]
    in_plan <- joined < d & pool$deadline >= d
    planned <- mutate(pool, remaining_hours = left)[in_plan, ]
    pace <- max(0, deadline_pace(planned, as_of = d - 1)$required_pace)
    for (i in by_deadline[in_plan[by_deadline]]) {
      spend <- min(pace, left[i])
      left[i] <- left[i] - spend
      pace <- pace - spend
    }
    arriving <- joined == d & pool$deadline > d
    left[arriving] <- hours_at_join[arriving]
    ideal_hours[k] <- sum(left)
  }
  ideal <- tibble(date = dates, hours = ideal_hours, line = "Ideal")

  bind_rows(actual, ideal)
}
