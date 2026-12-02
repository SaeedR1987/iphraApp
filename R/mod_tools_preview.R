# -----------------------------------------------------------------------------
# Module: Tools Preview (read-only preview of a selected tool)
# -----------------------------------------------------------------------------
#
# Right-hand pane of the Tool Design tab. A select input picks one of the
# tools currently in the protocol; read-only tables show its revised survey,
# choices and settings, a summary of the selected indicators, and the issues
# stored in the tool's private `..issues` field (populated by `validate()`).

#' tools_preview UI Function
#'
#' @param id Module id.
#' @noRd
mod_tools_preview_ui <- function(id) {
  ns <- shiny::NS(id)

  shinydashboard::box(
    title = "Tool Preview",
    width = 12,
    shiny::selectInput(ns("tool"), "Tool to display", choices = character(0), width = "100%"),
    shiny::tabsetPanel(
      id = ns("preview_tabs"),
      shiny::tabPanel("Survey", rhandsontable::rHandsontableOutput(ns("survey_tbl"))),
      shiny::tabPanel("Choices", rhandsontable::rHandsontableOutput(ns("choices_tbl"))),
      shiny::tabPanel(
        "Settings",
        shiny::br(),
        rhandsontable::rHandsontableOutput(ns("settings_hot")),
        shiny::br(),
        shiny::actionButton(ns("settings_save"), "Save settings", class = "btn-primary btn-sm", icon = shiny::icon("save"))
      ),
      shiny::tabPanel("Summary", rhandsontable::rHandsontableOutput(ns("summary_tbl"))),
            shiny::tabPanel("Issues", rhandsontable::rHandsontableOutput(ns("issues_tbl")))
    )
  )
}

#' tools_preview Server Functions
#'
#' @param id Module id.
#' @param active_tab Reactive returning the active tool tab (role).
#' @noRd
mod_tools_preview_server <- function(id, active_tab = function() NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    protocol_r <- phr_get_module_reactive("protocol", session)

    defs <- iphra_tool_definitions()
    all_roles <- vapply(defs, function(t) t$name, character(1))
    labels <- vapply(defs, function(t) t$label, character(1))

    current_roles <- shiny::reactive({
      r <- tryCatch(as.character(protocol_r()$get_tool_names()), error = function(e) character(0))
      intersect(all_roles, r)
    })

    shiny::observe({
      roles <- current_roles()
      choices <- stats::setNames(roles, labels[match(roles, all_roles)])
      keep <- shiny::isolate(input$tool)
      sel <- if (!is.null(keep) && keep %in% roles) keep else if (length(roles)) roles[1] else NULL
      shiny::updateSelectInput(session, "tool", choices = choices, selected = sel)
    })

    # Follow the active tool tab.
    shiny::observeEvent(active_tab(), {
      at <- active_tab()
      if (!is.null(at) && at %in% shiny::isolate(current_roles())) {
        shiny::updateSelectInput(session, "tool", selected = at)
      }
    }, ignoreNULL = TRUE)

    tool_r <- shiny::reactive({
      protocol_r()
      role <- input$tool
      shiny::req(role, role %in% current_roles())
      p <- protocol_r()
      tool <- tryCatch(p$tools[[role]], error = function(e) NULL)
      if (is.null(tool)) tool <- tryCatch(p$tools[[role]], error = function(e) NULL)
      tool
    })

    sheet <- function(field) {
      tool <- tool_r()
      df <- iphra_tool_field(tool, field)
      if (!is.data.frame(df)) df <- data.frame()
      df
    }

    render_tbl <- function(df, empty_msg) {
      if (nrow(df) == 0 && ncol(df) == 0) {
        df <- data.frame(Message = empty_msg)
      }
      hot_view(df)
    }

    # Read-only handsontable; the fixed height gives vertical and horizontal scrolling.
    hot_view <- function(df) {
      df[] <- lapply(df, function(x) if (is.factor(x) || is.list(x)) as.character(x) else x)
      rhandsontable::rhandsontable(
        df, rowHeaders = NULL, readOnly = TRUE, useTypes = FALSE,
        height = 520, width = "100%", stretchH = "none"
      ) |>
        rhandsontable::hot_cols(colWidths = 150, manualColumnResize = TRUE) |>
        rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
    }

    output$survey_tbl <- rhandsontable::renderRHandsontable(render_tbl(sheet("revised_survey"), "No survey available."))
    output$choices_tbl <- rhandsontable::renderRHandsontable(render_tbl(sheet("revised_choices"), "No choices available."))
    settings_langs <- function(tool) {
      sv <- tryCatch(tool$get(field = "..revised_survey"), error = function(e) NULL)
      sub("^label::", "", grep("^label::", names(sv), value = TRUE))
    }

    output$settings_hot <- rhandsontable::renderRHandsontable({
      tool <- tool_r()
      st <- sheet("revised_settings")
      if (!nrow(st)) {
        st <- data.frame(form_title = NA_character_, version = NA_character_, default_language = NA_character_, stringsAsFactors = FALSE)
      }
      st <- st[1, , drop = FALSE]
      rownames(st) <- NULL
      st$version <- suppressWarnings(as.numeric(st$version))
      h <- rhandsontable::rhandsontable(st, rowHeaders = NULL, stretchH = "all", useTypes = FALSE, height = 120)
      for (cl in setdiff(names(st), c("form_title", "version", "default_language"))) {
        h <- rhandsontable::hot_col(h, cl, readOnly = TRUE)
      }
      if ("form_title" %in% names(st)) h <- rhandsontable::hot_col(h, "form_title", type = "text")
      if ("version" %in% names(st)) h <- rhandsontable::hot_col(h, "version", type = "numeric", format = "0.[0000]")
      if ("default_language" %in% names(st)) {
        h <- rhandsontable::hot_col(h, "default_language", type = "dropdown", source = settings_langs(tool), strict = TRUE, allowInvalid = FALSE)
      }
      h
    })

    shiny::observeEvent(input$settings_save, {
      tool <- tool_r()
      hot <- input$settings_hot
      shiny::req(tool, hot)
      phrutils::phr_try({
        new <- rhandsontable::hot_to_r(hot)
        st <- tool$get(field = "..revised_settings")
        if (!is.data.frame(st) || !nrow(st)) {
          st <- data.frame(form_title = NA_character_, version = NA_character_, default_language = NA_character_, stringsAsFactors = FALSE)
        }
        old_lang <- as.character(st$default_language[1])
        st[["form_title"]] <- as.character(new$form_title[1])
        st[["version"]] <- as.character(new$version[1])
        tool$set(field = "..revised_settings", value = st)
        lang <- as.character(new$default_language[1])
        if (!is.na(lang) && nzchar(lang) && !identical(lang, old_lang)) {
          tool$change_default_language(language = lang)
        }
        phr_touch_module("protocol", session)
        shiny::showNotification("Settings updated.")
      },
      on_error = "warn",
      origin = "Tools Preview: Save settings",
      hint = "Check form_title, version and default_language.")
    })

    output$summary_tbl <- rhandsontable::renderRHandsontable({
      empty <- data.frame(Indicator = character(0), Minutes = numeric(0), stringsAsFactors = FALSE)
      tool <- tool_r()
      codes <- as.character(tryCatch(tool$get(field = "..selected_indicator_codes"), error = function(e) NULL))
      survey <- sheet("revised_survey")
      if (!length(codes) || !all(c("indicator_code", "time_seconds") %in% names(survey))) {
        return(hot_view(empty))
      }

      bank <- tryCatch(
        protocol_r()$get(field = "framework", member = "modified_indicator_bank"),
        error = function(e) NULL
      )
      name_of <- function(code) {
        if (is.data.frame(bank) && all(c("indicator_code", "indicator_name") %in% names(bank))) {
          nm <- bank$indicator_name[match(code, bank$indicator_code)]
          ifelse(is.na(nm), code, nm)
        } else {
          code
        }
      }

      secs <- tapply(as.numeric(survey$time_seconds), survey$indicator_code, sum, na.rm = TRUE)
      mins <- as.numeric(secs[codes]) / 60
      mins[is.na(mins)] <- 0
      out <- data.frame(Indicator = name_of(codes), Minutes = mins, stringsAsFactors = FALSE)
      hot_view(rbind(out, data.frame(Indicator = "Total", Minutes = sum(mins), stringsAsFactors = FALSE)))
    })

    output$issues_tbl <- rhandsontable::renderRHandsontable({
      tool <- tool_r()
      issues <- tryCatch(tool$get(field = "..issues"), error = function(e) NULL)
      if (!is.data.frame(issues) || nrow(issues) == 0) {
        issues <- data.frame(
          check = character(0), sheet = character(0), row = integer(0),
          column = character(0), message = character(0), stringsAsFactors = FALSE
        )
      }
      if (nrow(issues) == 0) {
        issues <- data.frame(Message = "No issues recorded. Run Validate Tool to check.")
      }
      hot_view(issues)
    })
  })
}
