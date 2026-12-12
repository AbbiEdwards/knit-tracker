library(readr)
library(dplyr)
library(lubridate)

app_data_dir <- "data"

# ---- column specs --------------------------------------------------------

# Date columns are read as text and parsed with parse_flex_date(), not
# col_date(), so both ISO and locale-reformatted (e.g. Excel) dates work.
projects_spec <- cols(
  project_id       = col_character(),
  name             = col_character(),
  designer         = col_character(),
  yarn_weight      = col_character(),
  needle_size      = col_character(),
  gauge            = col_character(),
  size             = col_character(),
  pattern_received = col_character(),
  start_date       = col_character(),
  deadline         = col_character(),
  status           = col_character(),
  ravelry_project  = col_logical(),
  colour           = col_character(),
  notes            = col_character()
)

stages_spec <- cols(
  stage_id           = col_character(),
  project_id         = col_character(),
  stage_name         = col_character(),
  stage_category     = col_character(),
  stage_order        = col_integer(),
  portability        = col_integer(),
  focus              = col_integer(),
  est_hours          = col_double(),
  original_est_hours = col_double(),
  status             = col_character(),
  stage_deadline     = col_character(),
  total_rows         = col_integer(),
  rows_done          = col_integer()
)

sessions_spec <- cols(
  session_id = col_character(),
  date       = col_character(),
  project_id = col_character(),
  stage_id   = col_character(),
  hours      = col_double(),
  location   = col_character(),
  energy     = col_character(),
  notes      = col_character()
)

frogs_spec <- cols(
  frog_id        = col_character(),
  date           = col_character(),
  project_id     = col_character(),
  stage_id       = col_character(),
  hours_lost     = col_double(),
  frogging_hours = col_double(),
  notes          = col_character()
)

# Parses ISO, UK (dmy) or US (mdy) date text into a Date, or NA.
parse_flex_date <- function(x) {
  as.Date(parse_date_time(x, orders = c("ymd", "dmy", "mdy"), quiet = TRUE))
}

# ---- read / write ---------------------------------------------------------

# The CSV file holding one table, e.g. "data/projects.csv".
data_path <- function(table) {
  file.path(app_data_dir, paste0(table, ".csv"))
}

read_projects <- function() {
  read_csv(data_path("projects"), col_types = projects_spec) %>%
    mutate(across(c(pattern_received, start_date, deadline), parse_flex_date))
}

read_stages <- function() {
  read_csv(data_path("stages"), col_types = stages_spec) %>%
    mutate(stage_deadline = parse_flex_date(stage_deadline))
}

read_sessions <- function() {
  read_csv(data_path("sessions"), col_types = sessions_spec) %>%
    mutate(date = parse_flex_date(date))
}

read_frogs <- function() {
  read_csv(data_path("frogs"), col_types = frogs_spec) %>%
    mutate(date = parse_flex_date(date))
}

# na = "" writes missing values as blank cells, not literal "NA" text.
write_table <- function(df, table) {
  write_csv(df, data_path(table), na = "")
}

# ---- id generation ---------------------------------------------------------

# Next sequential id for a prefix, e.g. next_id(c("P1", "P2"), "P") -> "P3".
next_id <- function(existing_ids, prefix) {
  nums <- suppressWarnings(
    as.integer(gsub(paste0("^", prefix), "", existing_ids))
  )
  nums <- nums[!is.na(nums)]
  next_n <- if (length(nums) == 0) 1 else max(nums) + 1
  paste0(prefix, next_n)
}

# A NULL or zero-length value (e.g. a cleared date input) is replaced with
# NA instead of being assigned as-is, which would error on a single row.
or_na <- function(x) {
  if (is.null(x) || length(x) == 0) NA else x
}

# ---- mutations ---------------------------------------------------------

append_session <- function(date, project_id, stage_id, hours, location,
                           energy, notes) {
  sessions <- read_sessions()
  new_id <- next_id(sessions$session_id, "L")
  new_row <- tibble(
    session_id = new_id,
    date = as.Date(date),
    project_id = project_id,
    stage_id = stage_id,
    hours = hours,
    location = location,
    energy = energy,
    notes = notes
  )
  write_table(bind_rows(sessions, new_row), "sessions")
  invisible(new_id)
}

add_project <- function(name, designer, yarn_weight, needle_size, gauge, size,
                        pattern_received, start_date, deadline, notes,
                        colour = "#C9C2CE") {
  projects <- read_projects()
  new_id <- next_id(projects$project_id, "P")
  new_row <- tibble(
    project_id = new_id,
    name = name,
    designer = designer,
    yarn_weight = yarn_weight,
    needle_size = needle_size,
    gauge = gauge,
    size = size,
    pattern_received = as.Date(pattern_received),
    start_date = as.Date(start_date),
    deadline = as.Date(deadline),
    status = "active",
    ravelry_project = FALSE,
    colour = colour,
    notes = notes
  )
  write_table(bind_rows(projects, new_row), "projects")
  invisible(new_id)
}

# Overwrites every editable field of an existing project in place.
edit_project <- function(project_id, name, designer, yarn_weight, needle_size,
                         gauge, size, pattern_received, start_date, deadline,
                         status, ravelry_project, colour, notes) {
  projects <- read_projects()
  i <- which(projects$project_id == project_id)

  projects$name[i] <- or_na(name)
  projects$designer[i] <- or_na(designer)
  projects$yarn_weight[i] <- or_na(yarn_weight)
  projects$needle_size[i] <- or_na(needle_size)
  projects$gauge[i] <- or_na(gauge)
  projects$size[i] <- or_na(size)
  projects$pattern_received[i] <- as.Date(or_na(pattern_received))
  projects$start_date[i] <- as.Date(or_na(start_date))
  projects$deadline[i] <- as.Date(or_na(deadline))
  projects$status[i] <- or_na(status)
  projects$ravelry_project[i] <- isTRUE(ravelry_project)
  projects$colour[i] <- or_na(colour)
  projects$notes[i] <- or_na(notes)

  write_table(projects, "projects")
}

# stage_id is a sequential id per project, independent of stage_order, so
# two stages sharing an order never collide into the same id.
add_stage <- function(project_id, stage_name, stage_category, stage_order,
                      portability, focus, est_hours, total_rows = NA,
                      stage_deadline = NA) {
  stages <- read_stages()
  existing_ids <- stages$stage_id[stages$project_id == project_id]
  new_id <- next_id(existing_ids, paste0(project_id, "-S"))
  new_row <- tibble(
    stage_id = new_id,
    project_id = project_id,
    stage_name = stage_name,
    stage_category = stage_category,
    stage_order = as.integer(stage_order),
    portability = as.integer(portability),
    focus = as.integer(focus),
    est_hours = as.numeric(est_hours),
    original_est_hours = as.numeric(est_hours),
    status = "not_started",
    stage_deadline = as.Date(or_na(stage_deadline)),
    total_rows = as.integer(total_rows),
    rows_done = if (is.na(total_rows)) NA_integer_ else 0L
  )
  write_table(bind_rows(stages, new_row), "stages")
  invisible(new_id)
}

# Replaces a stage's est_hours with the hours of knitting that's still there,
# once it's marked "done": logged hours less anything frogged (see
# progress_log()), so frogged attempts and frogging time don't inflate it.
# Left untouched if nothing's been logged for it yet.
sync_est_hours_from_sessions <- function(stages, stage_id) {
  progress <- progress_log(read_sessions(), read_frogs())
  actual_hours <- sum(
    progress$hours[progress$stage_id == stage_id],
    na.rm = TRUE
  )
  if (actual_hours > 0) {
    stages$est_hours[stages$stage_id == stage_id] <- actual_hours
  }
  stages
}

update_stage_status <- function(stage_id, new_status) {
  stages <- read_stages()
  stages$status[stages$stage_id == stage_id] <- new_status
  if (new_status == "done") {
    stages <- sync_est_hours_from_sessions(stages, stage_id)
  }
  write_table(stages, "stages")
}

update_stage_rows <- function(stage_id, rows_done) {
  stages <- read_stages()
  stages$rows_done[stages$stage_id == stage_id] <- as.integer(rows_done)
  write_table(stages, "stages")
}

# Overwrites every editable field of an existing stage in place. Keeps
# rows_done consistent if total_rows is added or removed.
edit_stage <- function(stage_id, stage_name, stage_category, portability,
                       focus, est_hours, total_rows, status,
                       stage_deadline = NA) {
  stages <- read_stages()
  i <- which(stages$stage_id == stage_id)

  stages$stage_name[i] <- stage_name
  stages$stage_category[i] <- stage_category
  stages$portability[i] <- as.integer(portability)
  stages$focus[i] <- as.integer(focus)
  stages$est_hours[i] <- as.numeric(est_hours)
  stages$total_rows[i] <- as.integer(total_rows)
  stages$status[i] <- status
  stages$stage_deadline[i] <- as.Date(or_na(stage_deadline))

  if (is.na(stages$total_rows[i])) {
    stages$rows_done[i] <- NA_integer_
  } else if (is.na(stages$rows_done[i])) {
    stages$rows_done[i] <- 0L
  }

  if (status == "done") {
    stages <- sync_est_hours_from_sessions(stages, stage_id)
  }

  write_table(stages, "stages")
}

# Records frogging part or all of a stage. hours_lost stops counting as
# progress (see progress_log()); the time spent frogging is logged as an
# ordinary session so it still counts as time knitting. The stage goes back
# to in_progress, and row-tracked stages move back to rows_done.
add_frog <- function(date, stage_id, hours_lost, frogging_hours, rows_done,
                     notes) {
  stages <- read_stages()
  i <- which(stages$stage_id == stage_id)
  project_id <- stages$project_id[i]

  frogs <- read_frogs()
  new_id <- next_id(frogs$frog_id, "F")
  new_row <- tibble(
    frog_id = new_id,
    date = as.Date(date),
    project_id = project_id,
    stage_id = stage_id,
    hours_lost = hours_lost,
    frogging_hours = frogging_hours,
    notes = notes
  )
  write_table(bind_rows(frogs, new_row), "frogs")

  if (frogging_hours > 0) {
    append_session(
      date, project_id, stage_id, frogging_hours,
      location = NA_character_, energy = NA_character_,
      notes = trimws(paste("Frogging.", notes))
    )
  }

  stages$status[i] <- "in_progress"
  if (!is.na(stages$total_rows[i]) && !is.na(rows_done)) {
    stages$rows_done[i] <- as.integer(rows_done)
  }
  write_table(stages, "stages")
  invisible(new_id)
}
