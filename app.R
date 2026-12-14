library(shiny)
library(bslib)
library(DT)
library(plotly)
library(dplyr)

source("R/data_io.R")
source("R/calculations.R")

yarn_weights <- c(
  "lace", "fingering", "sport", "dk", "worsted", "aran", "bulky"
)
locations <- c(
  "1 - Home (space to spread out)",
  "2 - Work/Cafe/Gathering (space but limited)",
  "3 - On the Move (confined space)"
)
energies <- c("1 - Low / tired", "2 - Medium", "3 - High / fresh")

# Suggested stage categories for Analytics grouping. Free text is also
# accepted (selectizeInput create = TRUE).
stage_categories <- c(
  "Swatch", "Back", "Front", "Right Front", "Left Front", "Body", "Sleeves",
  "Cuffs", "Shoulders", "Yoke", "Colourwork Yoke", "Colourwork Body",
  "Neckband", "Back Neck", "Collar", "Hem", "Button band", "Embroidery",
  "Finishing", "Other"
)

portability_label <- "Portability (1 = needs full kit, 3 = grab-and-go)"
focus_label <- "Focus required (1 = mindless, 3 = full concentration)"

# Theme accent, also the default colour for a project with none set.
accent <- "#C9789A"

# Text, muted caption text, and the pale pink of empty bars and borders (the
# same colours as in www/styles.css).
text_colour <- "#4A3540"
muted_colour <- "#8A6E78"
pale_pink <- "#F1DDE2"

# Overdue, then darkest to lightest as days_left increases, then safe.
urgency_colours <- c(
  overdue = "#7A1F1F", red = "#C25C5C", amber = "#E8B54A", safe = "#8FAE8B"
)

# Maps days_left to the urgency colour scale. safe_colour is returned once
# nothing is urgent (8+ days, or NA).
urgency_colour <- function(days_left, safe_colour = urgency_colours[["safe"]]) {
  if (is.na(days_left)) {
    return(safe_colour)
  }
  if (days_left < 0) {
    urgency_colours[["overdue"]]
  } else if (days_left <= 3) {
    urgency_colours[["red"]]
  } else if (days_left <= 7) {
    urgency_colours[["amber"]]
  } else {
    safe_colour
  }
}

# A project's yarn colour, or the theme accent when it has none.
yarn_colour <- function(colour) {
  if (isTruthy(colour)) colour else accent
}

# Converts a hex colour to a translucent rgba() string.
hex_to_rgba <- function(hex, alpha = 0.35) {
  hex <- gsub("#", "", hex)
  r <- strtoi(substr(hex, 1, 2), 16)
  g <- strtoi(substr(hex, 3, 4), 16)
  b <- strtoi(substr(hex, 5, 6), 16)
  sprintf("rgba(%d,%d,%d,%.2f)", r, g, b, alpha)
}

# Colours a days-left style column on the overdue/red/amber/safe scale.
format_urgency <- function(dt, column) {
  formatStyle(
    dt, column,
    backgroundColor = styleInterval(c(-1, 3, 7), unname(urgency_colours)),
    color = "white"
  )
}

# "3. Yoke [in_progress]" style label for each stage row.
stage_label <- function(st) {
  paste0(st$stage_order, ". ", st$stage_name, " [", st$status, "]")
}

# Adds a stage/project's currently-saved value to a fixed choice list, so a
# previously typed custom value (via selectize create = TRUE) still shows
# up as selected instead of appearing blank.
choices_with_current <- function(base_choices, current_value) {
  if (is.na(current_value)) base_choices else union(base_choices, current_value)
}

# Notification suffix reporting a stage's est_hours once it's marked done;
# empty for any other status.
done_hours_note <- function(stage_id, status) {
  if (status != "done") {
    return("")
  }
  hours <- read_stages() %>% filter(stage_id == !!stage_id) %>% pull(est_hours)
  paste0(" — marked done, est. hours updated to ", hours, "h")
}

app_theme <- bs_theme(
  bg = "#FFF8F3",
  fg = text_colour,
  primary = accent,
  secondary = "#EBC9CE",
  success = urgency_colours[["safe"]],
  warning = urgency_colours[["amber"]],
  danger = urgency_colours[["red"]],
  base_font = "'Segoe UI', 'Helvetica Neue', Arial, sans-serif",
  "card-border-radius" = "0.9rem",
  "border-radius" = "0.6rem"
)

# ---- UI ---------------------------------------------------------------

ui <- page_navbar(
  title = "Knit Tracker",
  theme = app_theme,
  header = tags$link(rel = "stylesheet", href = "styles.css"),
  fillable = FALSE,

  nav_panel(
    "Overview",
    card(
      card_header("Progress & deadlines"),
      uiOutput("progress_bars")
    ),
    card(
      card_header("Upcoming stage mini-deadlines"),
      p(
        class = "caption",
        "Any not-yet-done stage due within the next 30 days (or overdue),",
        "across all active projects, soonest first. Project name coloured by",
        "its yarn colour; days left coloured by urgency."
      ),
      DTOutput("upcoming_stage_deadlines")
    )
  ),

  nav_panel(
    "Project details",
    card(
      class = "dropdown-card",
      card_header("Choose a project to view or edit"),
      selectizeInput(
        "detail_project", "Project",
        choices = NULL, options = list(dropdownParent = "body")
      )
    ),
    card(
      card_header("Details"),
      p(
        "Editing here updates this project in place - it will not create a",
        "duplicate."
      ),
      uiOutput("detail_colour_swatch"),
      strong("Progress by stage"),
      p(
        class = "caption", style = "margin-bottom:4px;",
        "One numbered segment per stage, sized by its estimated hours (a stage",
        "with no estimate counts as 1h) and coloured in by how complete it is",
        "- see the key below the bar for what each number is."
      ),
      uiOutput("detail_stage_bar"),
      layout_columns(
        col_widths = c(6, 6),
        textInput("detail_name", "Name"),
        textInput("detail_designer", "Designer")
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        selectizeInput(
          "detail_weight", "Yarn weight",
          choices = yarn_weights, options = list(create = TRUE)
        ),
        textInput("detail_needle", "Needle size"),
        textInput("detail_gauge", "Gauge (e.g. '22 sts x 30 rows = 4in')")
      ),
      layout_columns(
        col_widths = c(6, 6),
        textInput("detail_size", "Size"),
        textInput("detail_colour", "Yarn colour (hex)")
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        dateInput("detail_pattern_received", "Pattern received date"),
        dateInput("detail_start_date", "Start date"),
        dateInput("detail_deadline", "Deadline")
      ),
      layout_columns(
        col_widths = c(6, 6),
        selectInput(
          "detail_status", "Status",
          choices = c("active", "pending", "on_hold", "finished")
        ),
        checkboxInput("detail_ravelry", "Ravelry project page made?")
      ),
      textAreaInput("detail_notes", "Notes"),
      actionButton("detail_submit", "Save changes", class = "btn-primary")
    ),
    card(
      card_header("Hours by stage"),
      p(
        class = "caption", style = "margin-bottom:4px;",
        "Counted is the time logged against each stage, minus any frogged",
        "work. Left is the stage's estimate times the share still to do (by",
        "rows where they're tracked) - the same figures the Capacity tab uses."
      ),
      uiOutput("detail_hours_total"),
      DTOutput("detail_stage_hours")
    ),
    card(
      card_header("Add a new project"),
      textInput("np_name", "Name"),
      textInput("np_designer", "Designer"),
      selectizeInput(
        "np_weight", "Yarn weight",
        choices = yarn_weights,
        options = list(
          create = TRUE,
          placeholder = "pick or type e.g. 'sport (held: fingering + lace)'"
        )
      ),
      textInput("np_needle", "Needle size (actual, not just recommended)"),
      textInput("np_gauge", "Gauge (e.g. '22 sts x 30 rows = 4in')"),
      textInput("np_size", "Size you're making"),
      textInput(
        "np_colour",
        "Yarn colour, as a hex code (used for its progress bar)",
        value = accent, placeholder = "e.g. #2F4F3A for bottle green"
      ),
      dateInput("np_pattern_received", "Pattern received date", value = NULL),
      dateInput(
        "np_start_date", "Start date (leave as today if not cast on yet)",
        value = NULL
      ),
      dateInput("np_deadline", "Deadline"),
      textAreaInput("np_notes", "Notes"),
      actionButton("np_submit", "Add project", class = "btn-primary")
    )
  ),

  nav_panel(
    "Capacity",
    card(
      card_header("Can I hit every deadline?"),
      p(
        "The minimum daily pace you'd need to sustain, starting today, to hit",
        "every deadline in turn - assuming you always work on whichever is",
        "most urgent. Whichever project sets this number is your real",
        "bottleneck, not necessarily whichever deadline is soonest. Next to",
        "it: the same pace converted to real knitting time, using how long",
        "your finished stages actually took against their estimates, and how",
        "far ahead of or behind the burndown's ideal line you are today."
      ),
      uiOutput("critical_pace_summary")
    ),
    card(
      card_header("Burndown: total hours remaining, across all projects"),
      p(
        "Actual (solid) is your real total remaining hours over time,",
        "reconstructed from logged sessions. Ideal (dashed) is the plan: what",
        "you'd have left if you'd always knitted at exactly the pace needed to",
        "hit every deadline, most urgent first. Both lines step up when a new",
        "project arrives. Above the ideal line means you're behind overall; it",
        "compares totals, so check the pace figures above for any one",
        "deadline that's tight."
      ),
      plotlyOutput("burndown_plot", height = "350px")
    )
  ),

  nav_panel(
    "What to knit now",
    card(
      fillable = FALSE,
      card_header("Suggested projects (most time-pressured first)"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput(
          "rec_hours_per_day",
          "Assumed knitting pace (hours/day, for ranking urgency)",
          value = 2, min = 0.25, step = 0.25
        ),
        div(
          class = "align-with-input",
          actionButton(
            "rec_use_mean", "Use my current mean", class = "btn-primary"
          )
        )
      ),
      p(
        class = "caption",
        "Ranked by the same critical-path logic as the Capacity tab: slack",
        "once every other deadline due before this one is accounted for, not",
        "just this project's own remaining hours. The top pick can change",
        "whenever any project's progress or deadline shifts."
      ),
      DTOutput("recommend_table", fill = FALSE)
    )
  ),

  nav_panel(
    "Log a session",
    card(
      card_header("Log time"),
      layout_columns(
        col_widths = c(4, 4, 4),
        dateInput("log_date", "Date", value = NULL),
        selectInput("log_project", "Project", choices = NULL),
        selectInput("log_stage", "Stage", choices = NULL)
      ),
      uiOutput("log_row_progress_ui"),
      layout_columns(
        col_widths = c(4, 4, 4),
        numericInput(
          "log_rows_done", "Chart/row-tracked stage: now at row # (optional)",
          value = NA, min = 0, step = 1
        ),
        numericInput("log_hours", "Hours", value = 1, min = 0, step = 0.25),
        selectInput("log_location", "Where", choices = locations)
      ),
      textAreaInput(
        "log_notes", "Notes (optional)",
        placeholder = "e.g. frogged the raglan increases twice, gauge issue"
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        selectInput("log_energy", "Energy", choices = energies),
        selectInput(
          "log_stage_status", "Update this stage's status to:",
          choices = c("(leave unchanged)", "in_progress", "done")
        ),
        div(
          class = "align-with-input",
          actionButton("log_submit", "Log session", class = "btn-primary")
        )
      )
    ),
    card(
      card_header("Recent sessions"),
      DTOutput("recent_sessions")
    )
  ),

  nav_panel(
    "Manage stages",
    card(
      card_header("Add a stage to a project"),
      layout_columns(
        col_widths = c(6, 6),
        selectInput("ns_project", "Project", choices = NULL),
        textInput("ns_name", "Stage name")
      ),
      selectizeInput(
        "ns_category", "Stage category (for Analytics grouping)",
        choices = stage_categories,
        options = list(
          create = TRUE, placeholder = "pick or type a new category"
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        sliderInput(
          "ns_portability", portability_label, min = 1, max = 3, value = 2
        ),
        sliderInput("ns_focus", focus_label, min = 1, max = 3, value = 2)
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        numericInput("ns_order", "Order", value = 1, min = 1, step = 1),
        numericInput(
          "ns_est_hours", "Estimated hours (optional)",
          value = NA, min = 0, step = 0.5
        ),
        numericInput(
          "ns_total_rows", "Total rows in chart (optional)",
          value = NA, min = 1, step = 1
        ),
        dateInput("ns_stage_deadline", "Mini-deadline (optional)", value = NA)
      ),
      div(
        class = "align-with-input",
        actionButton("ns_submit", "Add stage", class = "btn-primary")
      )
    ),
    card(
      height = "480px",
      card_header("All stages"),
      DTOutput("stages_table")
    ),
    card(
      height = "560px",
      card_header("Edit a stage"),
      p("Pick a stage to load its current values, adjust anything, then save."),
      selectInput("edit_stage", "Stage", choices = NULL),
      layout_columns(
        col_widths = c(6, 6),
        textInput("edit_name", "Stage name"),
        selectInput(
          "edit_status", "Status",
          choices = c("not_started", "in_progress", "done")
        )
      ),
      selectizeInput(
        "edit_category", "Stage category (for Analytics grouping)",
        choices = stage_categories, options = list(create = TRUE)
      ),
      layout_columns(
        col_widths = c(6, 6),
        sliderInput(
          "edit_portability", portability_label, min = 1, max = 3, value = 2
        ),
        sliderInput("edit_focus", focus_label, min = 1, max = 3, value = 2)
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        numericInput(
          "edit_est_hours", "Estimated hours",
          value = NA, min = 0, step = 0.5
        ),
        numericInput(
          "edit_total_rows", "Total rows in chart",
          value = NA, min = 1, step = 1
        ),
        dateInput("edit_stage_deadline", "Mini-deadline (optional)", value = NA)
      ),
      div(
        class = "align-with-input",
        actionButton("edit_submit", "Save changes", class = "btn-primary")
      )
    ),
    card(
      card_header("Frog a stage"),
      p(
        class = "caption",
        "Record ripping back part or all of a stage. The knitting you lose",
        "stops counting as progress, and the time spent frogging is logged as",
        "a session, so it still counts towards your knitting time and how",
        "long the stage really took."
      ),
      selectInput("frog_stage", "Stage", choices = NULL),
      uiOutput("frog_stage_info"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        numericInput(
          "frog_hours_lost", "Hours of knitting lost",
          value = 0, min = 0, step = 0.25
        ),
        numericInput(
          "frog_rows", "Now back at row # (row-tracked stages)",
          value = NA, min = 0, step = 1
        ),
        numericInput(
          "frog_time", "Time spent frogging (hours)",
          value = 0, min = 0, step = 0.25
        ),
        dateInput("frog_date", "Date", value = NULL)
      ),
      textInput(
        "frog_notes", "Notes (optional)",
        placeholder = "e.g. sleeves too tight, going down a size"
      ),
      actionButton("frog_submit", "Record frog", class = "btn-primary"),
      p(
        style = "margin-top:16px; margin-bottom:4px;",
        strong("Frogs recorded")
      ),
      DTOutput("frogs_table")
    )
  ),

  nav_panel(
    "Analytics",
    layout_columns(
      col_widths = 12,
      card(
        card_header("Hours per day"),
        p(
          class = "caption",
          "Every calendar day since your first logged session (0 where",
          "nothing was logged). The dashed line is your running average up to",
          "each day; the dotted red line is the daily pace you'd have needed,",
          "from that day on, to hit every deadline."
        ),
        plotlyOutput("hours_per_day_plot", height = "300px")
      ),
      card(
        card_header("Total hours logged per project"),
        plotlyOutput("hours_per_project_plot", height = "350px")
      ),
      card(
        card_header(
          "Hours per logged session, by stage category and yarn weight",
          "(from your history)"
        ),
        DTOutput("hours_per_stage_table")
      ),
      card(
        card_header("Estimate accuracy"),
        p(
          class = "caption",
          "Completed stages: actual hours logged vs. the estimate you made",
          "before starting. Only available for stages finished since",
          "original_est_hours was added - earlier ones have no comparison",
          "recorded."
        ),
        DTOutput("estimate_accuracy_table")
      )
    )
  )
)

# ---- server -------------------------------------------------------------

server <- function(input, output, session) {

  # ---- shared setup ----

  refresh <- reactiveVal(0)

  # Confirms a save to the user and reloads all data from disk.
  saved <- function(message, duration = 4) {
    showNotification(message, type = "message", duration = duration)
    refresh(refresh() + 1)
  }

  # A table, re-read from disk whenever saved() bumps refresh.
  table_r <- function(read) {
    reactive({
      refresh()
      read()
    })
  }
  projects_r <- table_r(read_projects)
  stages_r <- table_r(read_stages)
  sessions_r <- table_r(read_sessions)
  frogs_r <- table_r(read_frogs)
  # Sessions measure time spent knitting; the progress log (sessions minus
  # frogged work) measures progress, and drives every remaining-hours figure.
  progress_r <- reactive(progress_log(sessions_r(), frogs_r()))

  # Updates a dropdown's choices, keeping the current selection (a refresh
  # would otherwise reset it to its first option).
  update_choices <- function(id, choices) {
    updateSelectInput(
      session, id,
      choices = choices, selected = isolate(input[[id]])
    )
  }

  observe({
    p <- projects_r()
    upcoming <- upcoming_projects(p, include_undated = TRUE)
    update_choices("log_project", setNames(p$project_id, p$name))
    update_choices("ns_project", setNames(upcoming$project_id, upcoming$name))
    update_choices("detail_project", setNames(p$project_id, p$name))
  })

  # ---- Overview ----

  output$progress_bars <- renderUI({
    upcoming <- upcoming_projects(projects_r(), include_undated = TRUE)
    prog <- project_progress(upcoming, stages_r(), progress_r()) %>%
      mutate(days_left = as.numeric(deadline - Sys.Date()))

    bars <- lapply(seq_len(nrow(prog)), function(i) {
      row <- prog[i, ]
      pct <- round(row$pct_complete * 100)
      days_left_text <- paste0(
        row$days_left, " days left (", format(row$deadline, "%d %b %Y"), ")"
      )
      tagList(
        div(
          class = "progress-label",
          strong(row$name),
          span(
            class = "deadline-badge",
            style = paste0("background:", urgency_colour(row$days_left), ";"),
            days_left_text
          )
        ),
        div(
          class = "progress-track",
          div(
            class = "progress-fill",
            style = paste0(
              "background:", yarn_colour(row$colour), "; width:", pct, "%;"
            ),
            paste0(pct, "%")
          )
        )
      )
    })
    tagList(bars)
  })

  # Includes pending projects; excludes only those past their deadline.
  output$upcoming_stage_deadlines <- renderDT({
    projs <- upcoming_projects(projects_r(), include_undated = TRUE) %>%
      select(project_id, name, colour)
    upcoming <- stages_r() %>%
      filter(status != "done", !is.na(stage_deadline)) %>%
      inner_join(projs, by = "project_id") %>%
      mutate(days_left = as.numeric(stage_deadline - Sys.Date())) %>%
      filter(days_left <= 30) %>%
      arrange(stage_deadline) %>%
      select(name, stage_name, status, stage_deadline, days_left, colour)

    dt <- datatable(
      select(upcoming, -colour),
      options = list(dom = "t", paging = FALSE), rownames = FALSE
    )
    if (nrow(upcoming) == 0) {
      return(dt)
    }

    project_colours <- distinct(upcoming, name, colour)
    dt %>%
      formatStyle(
        "name",
        backgroundColor = styleEqual(
          project_colours$name, sapply(project_colours$colour, hex_to_rgba)
        )
      ) %>%
      format_urgency("days_left")
  })

  # ---- Project details ----

  # Loads the selected project's current values into the edit form.
  observeEvent(input$detail_project, {
    req(input$detail_project)
    proj <- projects_r() %>% filter(project_id == input$detail_project)
    if (nrow(proj) == 0) {
      return(NULL)
    }
    proj <- proj[1, ]

    updateTextInput(session, "detail_name", value = proj$name)
    updateTextInput(session, "detail_designer", value = proj$designer)
    updateSelectizeInput(
      session, "detail_weight",
      choices = choices_with_current(yarn_weights, proj$yarn_weight),
      selected = proj$yarn_weight
    )
    updateTextInput(session, "detail_needle", value = proj$needle_size)
    updateTextInput(session, "detail_gauge", value = proj$gauge)
    updateTextInput(session, "detail_size", value = proj$size)
    updateTextInput(session, "detail_colour", value = proj$colour)
    # A blank (NA) date clears the field, so one record's date can't linger
    # into the next one you pick.
    updateDateInput(
      session, "detail_pattern_received", value = proj$pattern_received
    )
    updateDateInput(session, "detail_start_date", value = proj$start_date)
    updateDateInput(session, "detail_deadline", value = proj$deadline)
    updateSelectInput(session, "detail_status", selected = proj$status)
    updateCheckboxInput(
      session, "detail_ravelry", value = isTRUE(proj$ravelry_project)
    )
    updateTextAreaInput(session, "detail_notes", value = proj$notes)
  })

  output$detail_colour_swatch <- renderUI({
    req(input$detail_colour)
    div(
      class = "colour-swatch",
      style = paste0("background:", input$detail_colour, ";")
    )
  })

  # A numbered segment per stage, sized by stage_weight() (the same weights as
  # the project's % complete) and coloured by completion. A minimum width keeps
  # short stages visible. Stage names are listed in the legend below rather
  # than as hover tooltips.
  output$detail_stage_bar <- renderUI({
    req(input$detail_project)
    st <- stages_r() %>%
      filter(project_id == input$detail_project) %>%
      arrange(stage_order)
    if (nrow(st) == 0) {
      return(p(em("No stages added yet for this project.")))
    }
    st <- stage_progress_fraction(st, progress_r())

    segments <- lapply(seq_len(nrow(st)), function(i) {
      row <- st[i, ]
      pct <- round(row$frac * 100)
      # A mini-deadline's urgency only shows while the stage isn't done.
      border_colour <- pale_pink
      if (row$status != "done" && !is.na(row$stage_deadline)) {
        days_left <- as.numeric(row$stage_deadline - Sys.Date())
        border_colour <- urgency_colour(days_left, safe_colour = pale_pink)
      }
      div(
        class = "stage-segment",
        style = paste0(
          "flex:", stage_weight(row$est_hours), " 1 0px;",
          "border-color:", border_colour, ";"
        ),
        div(
          class = "stage-fill",
          style = paste0(
            "background:", yarn_colour(input$detail_colour),
            "; width:", pct, "%;"
          )
        ),
        div(class = "stage-number", row$stage_order)
      )
    })

    deadline_suffix <- ifelse(
      is.na(st$stage_deadline), "",
      paste0(" (due ", format(st$stage_deadline, "%d %b"), ")")
    )
    legend <- paste0(stage_label(st), deadline_suffix, collapse = "  •  ")

    tagList(
      div(class = "stage-bar", segments),
      p(class = "caption", legend)
    )
  })

  # The selected project's stages with hours counted and left.
  detail_stage_hours_r <- reactive({
    req(input$detail_project)
    stage_remaining_hours(projects_r(), stages_r(), progress_r()) %>%
      filter(project_id == input$detail_project) %>%
      left_join(stage_hours(progress_r()), by = "stage_id") %>%
      mutate(actual_hours = coalesce(actual_hours, 0)) %>%
      arrange(stage_order)
  })

  output$detail_hours_total <- renderUI({
    st <- detail_stage_hours_r()
    req(nrow(st) > 0)
    p(
      strong(paste0(round(sum(st$stage_remaining), 1), "h left")),
      paste0(
        " on this project, with ", round(sum(st$actual_hours), 2),
        "h counted so far."
      )
    )
  })

  output$detail_stage_hours <- renderDT({
    st <- detail_stage_hours_r()
    req(nrow(st) > 0)
    st <- st %>%
      transmute(
        stage_order, stage_name, status, est_hours,
        actual_hours = round(actual_hours, 2),
        stage_remaining = round(stage_remaining, 2),
        rows = ifelse(
          is.na(total_rows), "",
          paste0(coalesce(rows_done, 0), " of ", total_rows)
        ),
        stage_deadline
      )
    datatable(
      st,
      colnames = c(
        "#", "Stage", "Status", "Est (h)", "Counted (h)", "Left (h)", "Rows",
        "Due"
      ),
      options = list(dom = "t", paging = FALSE, ordering = FALSE),
      rownames = FALSE
    )
  })

  observeEvent(input$detail_submit, {
    req(input$detail_project)
    edit_project(
      input$detail_project, input$detail_name, input$detail_designer,
      input$detail_weight, input$detail_needle, input$detail_gauge,
      input$detail_size, input$detail_pattern_received,
      input$detail_start_date, input$detail_deadline, input$detail_status,
      input$detail_ravelry, input$detail_colour, input$detail_notes
    )
    saved(paste0("Saved changes to ", input$detail_name))
  })

  observeEvent(input$np_submit, {
    req(input$np_name)
    add_project(
      input$np_name, input$np_designer, input$np_weight, input$np_needle,
      input$np_gauge, input$np_size, input$np_pattern_received,
      input$np_start_date, input$np_deadline, input$np_notes, input$np_colour
    )
    updateTextInput(session, "np_name", value = "")
    updateTextInput(session, "np_designer", value = "")
    updateTextInput(session, "np_size", value = "")
    updateTextAreaInput(session, "np_notes", value = "")
    saved(paste0("Added new project: ", input$np_name))
  })

  # ---- Capacity ----

  burndown_r <- reactive(burndown_data(projects_r(), stages_r(), progress_r()))

  output$critical_pace_summary <- renderUI({
    bn <- critical_bottleneck(projects_r(), stages_r(), progress_r())

    # Red notes for projects the figures leave out or can't give a pace.
    red_note <- function(...) {
      p(
        class = "note",
        style = paste0("color:", urgency_colours[["red"]], ";"),
        paste0(...)
      )
    }
    hours_left <- function(projs) {
      paste0(
        projs$name, " (", round(projs$remaining_hours, 1), "h left)",
        collapse = ", "
      )
    }
    due_today <- upcoming_pool(projects_r(), stages_r(), progress_r()) %>%
      filter(deadline == Sys.Date(), remaining_hours > 0)
    overdue <- projects_r() %>%
      filter(status != "finished", deadline < Sys.Date()) %>%
      inner_join(
        project_remaining_hours(projects_r(), stages_r(), progress_r()),
        by = "project_id"
      ) %>%
      filter(remaining_hours > 0)
    unstaged <- upcoming_projects(projects_r()) %>%
      filter(!project_id %in% stages_r()$project_id)
    notes <- tagList(
      if (nrow(due_today) > 0) {
        red_note(
          "Due today, so not given a pace of its own: ", hours_left(due_today),
          ". ", if (nrow(due_today) == 1) "Its" else "Their",
          " hours still count towards any later deadlines."
        )
      },
      if (nrow(overdue) > 0) {
        red_note(
          "Past the deadline but not finished, so no longer counted: ",
          hours_left(overdue),
          ". Update the deadline, or mark the project finished."
        )
      },
      if (nrow(unstaged) > 0) {
        red_note(
          "Not counted yet, because they have no stages: ",
          paste(unstaged$name, collapse = ", "),
          ". Add their stages to include them."
        )
      }
    )

    if (nrow(bn) == 0) {
      no_projects <- if (nrow(due_today) == 0) {
        p(em("No active projects with a deadline yet."))
      }
      return(tagList(no_projects, notes))
    }

    pace_colour <- function(pace) {
      if (pace > 3) {
        urgency_colours[["red"]]
      } else if (pace > 2) {
        urgency_colours[["amber"]]
      } else {
        urgency_colours[["safe"]]
      }
    }

    # The required pace is in estimated hours. Scale it by how long finished
    # stages really took against their original estimates (weighted by
    # size), once there are enough of them for the ratio to mean something.
    ea <- estimate_accuracy(stages_r(), sessions_r(), projects_r())
    ratio <- if (nrow(ea) >= 3 && sum(ea$original_est_hours) > 0) {
      sum(ea$actual_hours) / sum(ea$original_est_hours)
    } else {
      NA
    }

    # Today's gap between the burndown's actual and ideal lines.
    today <- burndown_r() %>% filter(date == Sys.Date())
    behind <- today$hours[today$line == "Actual"] -
      today$hours[today$line == "Ideal"]
    behind_text <- if (abs(behind) < 0.5) {
      "On track"
    } else {
      paste0(round(abs(behind), 1), "h ", if (behind > 0) "behind" else "ahead")
    }
    behind_colour <- if (behind > 10) {
      urgency_colours[["red"]]
    } else if (behind >= 0.5) {
      urgency_colours[["amber"]]
    } else {
      urgency_colours[["safe"]]
    }

    stat <- function(value, colour, label) {
      div(
        div(
          class = "stat-value", style = paste0("color:", colour, ";"), value
        ),
        p(class = "caption", label)
      )
    }
    tagList(
      div(
        class = "stat-row",
        stat(
          paste0(round(bn$required_pace, 2), " h/day"),
          pace_colour(bn$required_pace),
          "needed from today to hit every deadline, going by your estimates"
        ),
        if (!is.na(ratio)) {
          stat(
            paste0(round(bn$required_pace * ratio, 2), " h/day"),
            pace_colour(bn$required_pace * ratio),
            paste0(
              "in real knitting time: your ", nrow(ea), " finished stages ",
              "took ", round(abs(ratio - 1) * 100), "% ",
              if (ratio >= 1) "longer" else "less time", " than estimated"
            )
          )
        },
        stat(
          behind_text, behind_colour,
          "compared with the ideal line on the burndown below"
        )
      ),
      p(
        class = "note",
        paste0(
          "Bottleneck: ", bn$name, " (deadline ",
          format(bn$deadline, "%d %b %Y"), ", ",
          round(bn$cum_hours_needed, 1), "h needed across everything due by ",
          "then, in ", bn$days_to_here, " days)."
        )
      ),
      notes
    )
  })

  output$burndown_plot <- renderPlotly({
    bd <- burndown_r()
    if (nrow(bd) == 0) {
      return(plotly_empty())
    }
    plot_ly(
      bd,
      x = ~date, y = ~hours, color = ~line,
      colors = c(Actual = urgency_colours[["red"]], Ideal = muted_colour)
    ) %>%
      add_lines(
        linetype = ~line, linetypes = c(Actual = "solid", Ideal = "dash")
      ) %>%
      layout(
        xaxis = list(title = ""), yaxis = list(title = "Total hours remaining")
      )
  })

  # ---- What to knit now ----

  output$recommend_table <- renderDT({
    rec <- recommend_projects(
      projects_r(), stages_r(), progress_r(),
      daily_pace = input$rec_hours_per_day
    ) %>%
      select(-project_id)
    dt <- datatable(
      rec,
      options = list(dom = "t", paging = FALSE), rownames = FALSE
    )
    if (nrow(rec) == 0) {
      return(dt)
    }
    dt %>%
      formatRound("required_pace", 2) %>%
      format_urgency("critical_slack_days")
  })

  observeEvent(input$rec_use_mean, {
    hpd <- hours_per_day(sessions_r())
    if (nrow(hpd) == 0) {
      showNotification(
        "No sessions logged yet - nothing to average.",
        type = "warning", duration = 4
      )
      return()
    }
    updateNumericInput(
      session, "rec_hours_per_day", value = round(mean(hpd$total_hours), 2)
    )
  })

  # ---- Log a session ----

  observeEvent(input$log_project, {
    st <- stages_r() %>%
      filter(project_id == input$log_project) %>%
      arrange(stage_order)
    choices <- if (nrow(st) == 0) {
      character(0)
    } else {
      setNames(st$stage_id, stage_label(st))
    }
    updateSelectInput(session, "log_stage", choices = choices)
  }, ignoreNULL = FALSE)

  output$log_row_progress_ui <- renderUI({
    req(input$log_stage)
    st <- stages_r() %>% filter(stage_id == input$log_stage)
    if (is.na(st$total_rows[1])) {
      return(NULL)
    }
    p(strong(paste0(
      "Currently at row ", coalesce(st$rows_done[1], 0), " of ",
      st$total_rows[1], "."
    )))
  })

  # Caps "now at row #" at the stage's total_rows.
  observeEvent(input$log_stage, {
    st <- stages_r() %>% filter(stage_id == input$log_stage)
    updateNumericInput(session, "log_rows_done", max = st$total_rows[1])
  })

  observeEvent(input$log_submit, {
    req(input$log_project, input$log_stage)
    append_session(
      date = input$log_date, project_id = input$log_project,
      stage_id = input$log_stage, hours = input$log_hours,
      location = input$log_location, energy = input$log_energy,
      notes = input$log_notes
    )
    if (input$log_stage_status != "(leave unchanged)") {
      update_stage_status(input$log_stage, input$log_stage_status)
    }
    if (!is.na(input$log_rows_done)) {
      update_stage_rows(input$log_stage, input$log_rows_done)
    }
    proj_name <- projects_r() %>%
      filter(project_id == input$log_project) %>%
      pull(name)
    stage_name <- stages_r() %>%
      filter(stage_id == input$log_stage) %>%
      pull(stage_name)
    note <- done_hours_note(input$log_stage, input$log_stage_status)

    updateNumericInput(session, "log_hours", value = 1)
    updateNumericInput(session, "log_rows_done", value = NA)
    updateTextAreaInput(session, "log_notes", value = "")
    saved(
      paste0(
        "Logged ", input$log_hours, "h to ", proj_name, " — ", stage_name, note
      ),
      duration = 5
    )
  })

  output$recent_sessions <- renderDT({
    s <- sessions_r() %>%
      left_join(select(projects_r(), project_id, name), by = "project_id") %>%
      arrange(desc(date)) %>%
      select(date, name, stage_id, hours, location, energy, notes)
    datatable(s, options = list(pageLength = 8), rownames = FALSE)
  })

  # ---- Manage stages ----

  observeEvent(input$ns_submit, {
    req(input$ns_project, input$ns_name)
    add_stage(
      input$ns_project, input$ns_name, input$ns_category, input$ns_order,
      input$ns_portability, input$ns_focus, input$ns_est_hours,
      input$ns_total_rows, input$ns_stage_deadline
    )
    proj_name <- projects_r() %>%
      filter(project_id == input$ns_project) %>%
      pull(name)
    updateTextInput(session, "ns_name", value = "")
    updateDateInput(session, "ns_stage_deadline", value = NA)
    saved(paste0("Added stage \"", input$ns_name, "\" to ", proj_name))
  })

  output$stages_table <- renderDT({
    projs <- upcoming_projects(projects_r(), include_undated = TRUE) %>%
      select(project_id, name)
    st <- stages_r() %>%
      inner_join(projs, by = "project_id") %>%
      arrange(name, stage_order) %>%
      select(
        name, stage_order, stage_name, stage_category, portability, focus,
        est_hours, status, stage_deadline, total_rows, rows_done
      )
    datatable(st, options = list(pageLength = 10), rownames = FALSE)
  })

  observe({
    p <- upcoming_projects(projects_r(), include_undated = TRUE)
    st <- stages_r() %>%
      filter(project_id %in% p$project_id) %>%
      arrange(project_id, stage_order)
    if (nrow(st) == 0) {
      updateSelectInput(session, "edit_stage", choices = character(0))
      updateSelectInput(session, "frog_stage", choices = character(0))
    } else {
      labels <- paste0(
        p$name[match(st$project_id, p$project_id)], " — ", stage_label(st)
      )
      update_choices("edit_stage", setNames(st$stage_id, labels))
      update_choices("frog_stage", setNames(st$stage_id, labels))
    }
  })

  # Loads the selected stage's current values into the edit form.
  observeEvent(input$edit_stage, {
    req(input$edit_stage)
    st <- stages_r() %>% filter(stage_id == input$edit_stage)
    if (nrow(st) == 0) {
      return(NULL)
    }
    st <- st[1, ]

    updateTextInput(session, "edit_name", value = st$stage_name)
    updateSelectizeInput(
      session, "edit_category",
      choices = choices_with_current(stage_categories, st$stage_category),
      selected = st$stage_category
    )
    updateSelectInput(session, "edit_status", selected = st$status)
    updateSliderInput(session, "edit_portability", value = st$portability)
    updateSliderInput(session, "edit_focus", value = st$focus)
    updateNumericInput(session, "edit_est_hours", value = st$est_hours)
    updateNumericInput(session, "edit_total_rows", value = st$total_rows)
    updateDateInput(session, "edit_stage_deadline", value = st$stage_deadline)
  })

  observeEvent(input$edit_submit, {
    req(input$edit_stage)
    edit_stage(
      input$edit_stage, input$edit_name, input$edit_category,
      input$edit_portability, input$edit_focus, input$edit_est_hours,
      input$edit_total_rows, input$edit_status, input$edit_stage_deadline
    )
    note <- done_hours_note(input$edit_stage, input$edit_status)
    saved(
      paste0("Saved changes to stage: ", input$edit_name, note),
      duration = 5
    )
  })

  # The stage picked to frog, with how many hours currently count as its
  # progress (logged knitting minus anything already frogged).
  frog_stage_r <- reactive({
    req(input$frog_stage)
    st <- stages_r() %>% filter(stage_id == input$frog_stage)
    progress <- progress_r()
    st$counted <- sum(progress$hours[progress$stage_id %in% input$frog_stage])
    st
  })

  output$frog_stage_info <- renderUI({
    st <- frog_stage_r()
    rows <- if (is.na(st$total_rows)) {
      ""
    } else {
      paste0(", at row ", coalesce(st$rows_done, 0L), " of ", st$total_rows)
    }
    p(class = "caption", paste0(
      round(st$counted, 2), "h of knitting currently counts towards this ",
      "stage (estimate ", st$est_hours, "h", rows, ")."
    ))
  })

  # Defaults to frogging the whole stage; lower the hours (or, for
  # row-tracked stages, enter the row you're back to) for a partial frog.
  observeEvent(input$frog_stage, {
    st <- frog_stage_r()
    counted <- round(st$counted, 2)
    updateNumericInput(
      session, "frog_hours_lost",
      value = counted, max = counted
    )
    updateNumericInput(
      session, "frog_rows",
      value = if (is.na(st$total_rows)) NA else 0, max = st$rows_done
    )
  })

  # On a row-tracked stage, scales the hours lost to the share of rows frogged.
  observeEvent(input$frog_rows, {
    st <- frog_stage_r()
    req(
      !is.na(input$frog_rows), !is.na(st$total_rows),
      coalesce(st$rows_done, 0L) > 0
    )
    share <- (st$rows_done - min(input$frog_rows, st$rows_done)) / st$rows_done
    updateNumericInput(
      session, "frog_hours_lost",
      value = round(st$counted * share, 2)
    )
  })

  observeEvent(input$frog_submit, {
    st <- frog_stage_r()
    hours_lost <- min(max(coalesce(input$frog_hours_lost, 0), 0), st$counted)
    frogging_hours <- max(coalesce(input$frog_time, 0), 0)
    if (hours_lost == 0 && frogging_hours == 0) {
      showNotification(
        paste(
          "Nothing to record: enter the hours of knitting lost or the time",
          "spent frogging."
        ),
        type = "warning", duration = 5
      )
      return()
    }
    back_to_row <- min(input$frog_rows, coalesce(st$rows_done, 0L))
    add_frog(
      input$frog_date, st$stage_id, hours_lost, frogging_hours, back_to_row,
      input$frog_notes
    )
    updateNumericInput(session, "frog_time", value = 0)
    updateTextInput(session, "frog_notes", value = "")
    frogging_note <- if (frogging_hours > 0) {
      paste0(" and logged ", frogging_hours, "h of frogging time")
    } else {
      ""
    }
    saved(
      paste0(
        "Frogged ", round(hours_lost, 2), "h of ", st$stage_name, frogging_note
      ),
      duration = 5
    )
  })

  output$frogs_table <- renderDT({
    f <- frogs_r() %>%
      left_join(select(projects_r(), project_id, name), by = "project_id") %>%
      left_join(select(stages_r(), stage_id, stage_name), by = "stage_id") %>%
      arrange(desc(date)) %>%
      select(date, name, stage_name, hours_lost, frogging_hours, notes)
    datatable(f, options = list(dom = "tp", pageLength = 5), rownames = FALSE)
  })

  # ---- Analytics ----

  output$hours_per_day_plot <- renderPlotly({
    hpd <- hours_per_day(sessions_r())
    if (nrow(hpd) == 0) {
      return(plotly_empty())
    }
    hpd <- hpd %>%
      mutate(running_mean = cumsum(total_hours) / seq_along(total_hours))
    mean_now <- round(tail(hpd$running_mean, 1), 2)
    # The bar colour goes on the bars alone: set on plot_ly() itself, the
    # lines would inherit it as dots along them.
    p <- plot_ly(hpd, x = ~date) %>%
      add_bars(
        y = ~total_hours, marker = list(color = accent), name = "Hours logged"
      ) %>%
      add_lines(
        y = ~running_mean,
        line = list(color = text_colour, dash = "dash"),
        name = paste0("Running mean (now ", mean_now, "h/day)")
      )

    hrp <- historical_required_pace(projects_r(), stages_r(), progress_r())
    if (nrow(hrp) > 0) {
      # Today's figure is NA when every deadline left is today.
      pace_now <- tail(hrp$required_pace, 1)
      pace_now_text <- if (!is.na(pace_now)) {
        paste0(" (now ", round(pace_now, 2), "h/day)")
      }
      p <- p %>%
        add_lines(
          data = hrp, x = ~date, y = ~required_pace,
          line = list(color = urgency_colours[["red"]], dash = "dot"),
          name = paste0("Needed to hit all deadlines", pace_now_text)
        )
    }

    p %>%
      layout(
        xaxis = list(title = ""), yaxis = list(title = "Hours logged"),
        showlegend = TRUE
      )
  })

  output$hours_per_project_plot <- renderPlotly({
    hp <- total_hours_per_project(sessions_r(), projects_r())
    plot_ly(
      hp,
      x = ~name, y = ~total_hours, type = "bar", marker = list(color = ~colour)
    ) %>%
      layout(
        xaxis = list(title = ""), yaxis = list(title = "Total hours"),
        showlegend = FALSE
      )
  })

  output$hours_per_stage_table <- renderDT({
    hs <- hours_per_stage_by_weight(sessions_r(), stages_r(), projects_r())
    datatable(hs, options = list(pageLength = 10), rownames = FALSE)
  })

  # Stages over 20% off their estimate are shaded: green when quicker, red
  # when slower.
  output$estimate_accuracy_table <- renderDT({
    ea <- estimate_accuracy(stages_r(), sessions_r(), projects_r())
    dt <- datatable(ea, options = list(pageLength = 10), rownames = FALSE)
    if (nrow(ea) == 0) {
      return(dt)
    }
    dt %>%
      formatStyle(
        "diff_pct",
        backgroundColor = styleInterval(
          c(-20, 20),
          c(urgency_colours[["safe"]], "white", urgency_colours[["red"]])
        ),
        color = styleInterval(c(-20, 20), c("white", text_colour, "white"))
      )
  })
}

shinyApp(ui, server)
