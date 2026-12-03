#' Generate survey weights modal for the Data Standardization step.
#'
#' Lets the user build the group / population inputs of
#' `HouseholdData$generate_weights()` either from a sampling frame (stored in
#' the protocol, or loaded from csv / excel) or manually in a table.
#' @noRd

#' Build `values` / `population` from a data frame of groups and sizes.
#' Rows are aggregated (summed) per group; blank groups are dropped.
#' @noRd
iphra_weights_inputs <- function(groups, population) {
  groups <- trimws(as.character(groups))
  population <- suppressWarnings(as.numeric(population))
  keep <- !is.na(groups) & nzchar(groups)
  groups <- groups[keep]
  population <- population[keep]
  if (!length(groups)) stop("No groups were defined.", call. = FALSE)
  if (anyNA(population)) stop("Population sizes must be numeric for every group.", call. = FALSE)
  if (any(population < 0)) stop("Population sizes must be non-negative.", call. = FALSE)
  pop <- tapply(population, groups, sum)
  list(values = names(pop), population = as.numeric(pop))
}

iphra_read_table_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  switch(
    ext,
    csv = utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    xlsx = , xls = as.data.frame(readxl::read_excel(path)),
    stop("Unsupported file type.", call. = FALSE)
  )
}

#' Compare group values with the values found in a data column.
#' @return list(ok, missing_in_data, missing_in_groups)
#' @noRd
iphra_weights_check <- function(values, data_values) {
  dv <- unique(as.character(data_values))
  dv <- dv[!is.na(dv) & nzchar(dv)]
  miss_data <- setdiff(values, dv)
  list(ok = length(miss_data) == 0, missing_in_data = miss_data,
       missing_in_groups = setdiff(dv, values))
}

#' Preview design weights per group: (N_g / N) / (n_g / n).
#' @noRd
iphra_weights_preview <- function(values, population, data_values) {
  dv <- as.character(data_values)
  dv <- dv[!is.na(dv) & nzchar(dv)]
  n_g <- vapply(values, function(v) sum(dv == v), numeric(1))
  N <- sum(population)
  n <- sum(n_g)
  w <- ifelse(n_g > 0 & N > 0 & n > 0, (population / N) / (n_g / n), NA_real_)
  data.frame(group = values, population_size = population, sample_n = n_g,
             weight = round(w, 4), stringsAsFactors = FALSE)
}

#' Make sure generated weights live in a column called "weight" (mapped to the
#' `weight` role). `HouseholdData$generate_weights()` writes "survey_weight"
#' unless a weight column is already mapped.
#' @return the weight column name now in use
#' @noRd
iphra_weights_rename <- function(obj, stage) {
  priv <- obj$.__enclos_env__$private
  wcol <- priv$..variable_map[["weight"]]
  field <- c(raw = "..raw_data", standardized = "..standardized_data", clean = "..clean_data")[[stage]]
  df <- priv[[field]]
  if (identical(wcol, "survey_weight") && is.data.frame(df) &&
      "survey_weight" %in% names(df) && !"weight" %in% names(df)) {
    names(df)[names(df) == "survey_weight"] <- "weight"
    priv[[field]] <- df
    priv$..variable_map[["weight"]] <- "weight"
    wcol <- "weight"
  }
  wcol
}

iphra_weights_modal <- function(ns, tx, has_stored, saved = NULL) {
  src_choices <- c(file = tx("Load from file"))
  if (has_stored) src_choices <- c(stored = tx("Use stored sampling frame"), src_choices)
  src_sel <- if (!is.null(saved$source) && saved$source %in% names(src_choices)) saved$source else names(src_choices)[1]
  shiny::modalDialog(
    title = tx("Generate Weights"), size = "l", easyClose = FALSE,
    phrshiny::phr_toolbar(
      shiny::radioButtons(
        ns("gw_mode"), label = NULL, inline = TRUE,
        choices = stats::setNames(c("frame", "manual"), c(tx("From sampling frame"), tx("Manually"))),
        selected = saved$mode %||% "frame"
      )
    ),
    shiny::uiOutput(ns("gw_validation")),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'frame'", ns("gw_mode")),
      shiny::radioButtons(ns("gw_source"), label = NULL, inline = TRUE,
                          choices = stats::setNames(names(src_choices), unname(src_choices)),
                          selected = src_sel),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'file'", ns("gw_source")),
        shiny::fileInput(ns("gw_file"), label = NULL, accept = c(".csv", ".xlsx", ".xls"), width = "100%")
      ),
      shiny::uiOutput(ns("gw_frame_ui")),
      shiny::fluidRow(
        shiny::column(
          6, shiny::uiOutput(ns("gw_frame_sum_title")),
          rhandsontable::rHandsontableOutput(ns("gw_frame_sum"), width = "100%", height = "auto")
        ),
        shiny::column(
          6, shiny::uiOutput(ns("gw_frame_ref_title")),
          rhandsontable::rHandsontableOutput(ns("gw_frame_ref"), width = "100%", height = "auto")
        )
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'manual'", ns("gw_mode")),
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::actionButton(ns("gw_add_row"), tx("Add row"), icon = shiny::icon("plus")),
          shiny::actionButton(ns("gw_del_row"), tx("Remove selected row"), icon = shiny::icon("minus")),
          shiny::br(), shiny::br(),
          rhandsontable::rHandsontableOutput(ns("gw_manual"), width = "100%", height = "auto")
        ),
        shiny::column(
          6,
          shiny::uiOutput(ns("gw_manual_col_ui")),
          rhandsontable::rHandsontableOutput(ns("gw_ref"), width = "100%", height = "auto")
        )
      )
    ),
    shiny::uiOutput(ns("gw_preview_title")),
    rhandsontable::rHandsontableOutput(ns("gw_preview"), width = "100%", height = "auto"),
    footer = shiny::tagList(
      shiny::modalButton(tx("Close")),
      shiny::actionButton(ns("gw_validate"), tx("Validate"), icon = shiny::icon("circle-check")),
      shiny::actionButton(ns("gw_check"), tx("Check"), icon = shiny::icon("table")),
      shiny::actionButton(ns("gw_run"), tx("Generate Weights"),
                          icon = shiny::icon("weight-scale"), class = "btn-primary")
    )
  )
}

iphra_generate_weights_server <- function(input, output, session, iphra_session,
                                          current, sel_stage, tx, on_done) {
  ns <- session$ns
  protocol_r <- tryCatch(iphra_session$get_module_reactive("protocol"),
                         error = function(e) function() NULL)

  stored_frame <- function() {
    x <- tryCatch(protocol_r()$get(field = "sampling_frame", member = "..log_df"),
                  error = function(e) NULL)
    if (is.data.frame(x) && nrow(x) > 0) x else NULL
  }

  file_frame <- shiny::reactiveVal(NULL)
  blank_manual <- function() data.frame(group = rep("", 3), population_size = rep(NA_real_, 3),
                                        stringsAsFactors = FALSE)
  manual <- shiny::reactiveVal(blank_manual())
  manual_sel <- shiny::reactiveVal(NULL)
  saved <- shiny::reactiveVal(NULL)
  validation <- shiny::reactiveVal(NULL)

  # Weights go to the standardized data when it exists.
  wstage <- function() {
    if ("standardized" %in% iphra_available_stages(current())) "standardized" else sel_stage()
  }

  hh_data <- shiny::reactive({
    obj <- current()
    shiny::req(obj)
    df <- tryCatch(obj$get_data(wstage()), error = function(e) NULL)
    if (is.data.frame(df)) df else NULL
  })
  hh_cols <- function() {
    df <- hh_data()
    if (is.null(df)) character(0) else names(df)
  }
  mapped_stratum <- function() {
    obj <- current()
    s <- tryCatch(obj$get(field = "..variable_map")$stratum, error = function(e) NULL)
    if (is.null(s)) s <- tryCatch(obj$.variable_map$stratum, error = function(e) NULL)
    s
  }
  pick <- function(choices, preferred) {
    hit <- intersect(preferred, choices)
    if (length(hit)) hit[1] else if (length(choices)) choices[1] else NULL
  }

  shiny::observeEvent(input$gw_open, {
    shiny::req(inherits(current(), "HouseholdData"))
    sv <- iphra_session$get_weight_settings(input$dataset)
    saved(sv)
    validation(NULL)
    manual_sel(NULL)
    preview(NULL)
    file_frame(if (!is.null(sv) && identical(sv$source, "file")) sv$frame else NULL)
    manual(if (!is.null(sv) && is.data.frame(sv$manual)) sv$manual else blank_manual())
    shiny::showModal(iphra_weights_modal(ns, tx, has_stored = !is.null(stored_frame()), saved = sv))
  })

  shiny::observeEvent(input$gw_file, {
    f <- input$gw_file
    shiny::req(f)
    res <- tryCatch(iphra_read_table_file(f$datapath, f$name), error = function(e) e)
    if (inherits(res, "error")) {
      shiny::showNotification(paste0(tx("Generate Weights"), ": ", conditionMessage(res)),
                              type = "error", duration = 10)
      file_frame(NULL)
    } else {
      file_frame(res)
    }
  })

  frame_df <- shiny::reactive({
    if (identical(input$gw_source, "stored")) stored_frame() else file_frame()
  })

  output$gw_frame_ui <- shiny::renderUI({
    sf <- frame_df()
    if (is.null(sf)) {
      return(shiny::p(class = "text-muted", tx("Load or select a sampling frame to continue.")))
    }
    cols <- names(sf)
    dcols <- hh_cols()
    sv <- saved()
    sel <- function(v, fallback) if (!is.null(v) && v %in% c(cols, dcols)) v else fallback
    shiny::tagList(
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput(
          ns("gw_frame_group"), tx("Sampling frame: stratum / group column"), choices = cols,
          selected = sel(sv$group_col, pick(cols, c("stratum", "group"))))),
        shiny::column(4, shiny::selectInput(
          ns("gw_frame_pop"), tx("Sampling frame: population size column"), choices = cols,
          selected = sel(sv$pop_col, pick(cols, c("population_size", "population", "pop"))))),
        shiny::column(4, shiny::selectInput(
          ns("gw_frame_target"), tx("Household data: matching column"), choices = dcols,
          selected = sel(sv$target_col, pick(dcols, mapped_stratum()))))
      ),
      shiny::p(class = "text-muted", paste0(tx("Sampling frame rows"), ": ", nrow(sf)))
    )
  })

  output$gw_manual <- rhandsontable::renderRHandsontable({
    rhandsontable::rhandsontable(manual(), rowHeaders = NULL, stretchH = "all", height = 300) |>
      rhandsontable::hot_col("group", type = "text") |>
      rhandsontable::hot_col("population_size", type = "numeric", format = "0,0")
  })
  shiny::observeEvent(input$gw_manual, {
    x <- tryCatch(rhandsontable::hot_to_r(input$gw_manual), error = function(e) NULL)
    if (is.data.frame(x)) manual(x)
  })
  shiny::observeEvent(input$gw_manual_select, {
    manual_sel(input$gw_manual_select$select$r)
  })
  shiny::observeEvent(input$gw_add_row, {
    manual(rbind(manual(), data.frame(group = "", population_size = NA_real_, stringsAsFactors = FALSE)))
  })
  shiny::observeEvent(input$gw_del_row, {
    x <- manual()
    r <- manual_sel() %||% nrow(x)
    if (nrow(x) > 0 && r >= 1 && r <= nrow(x)) manual(x[-r, , drop = FALSE])
  })

  output$gw_manual_col_ui <- shiny::renderUI({
    dcols <- hh_cols()
    sv <- saved()
    sel <- if (!is.null(sv$target_col) && sv$target_col %in% dcols) sv$target_col else pick(dcols, mapped_stratum())
    shiny::selectInput(ns("gw_manual_target"), tx("Household data: matching column"),
                       choices = dcols, selected = sel, width = "100%")
  })
  ref_table <- function(col) {
    df <- hh_data()
    shiny::req(col, df, col %in% names(df))
    tb <- as.data.frame(table(df[[col]], useNA = "no"), stringsAsFactors = FALSE)
    names(tb) <- c(tx("Value"), tx("Count"))
    rhandsontable::rhandsontable(tb, readOnly = TRUE, rowHeaders = NULL, stretchH = "all", height = 220)
  }
  output$gw_ref <- rhandsontable::renderRHandsontable(ref_table(input$gw_manual_target))
  output$gw_frame_ref <- rhandsontable::renderRHandsontable(ref_table(input$gw_frame_target))
  output$gw_frame_ref_title <- shiny::renderUI({
    shiny::req(input$gw_frame_target)
    shiny::strong(tx("Household data: unique values and counts"))
  })

  output$gw_frame_sum <- rhandsontable::renderRHandsontable({
    sf <- frame_df()
    shiny::req(sf, input$gw_frame_group, input$gw_frame_pop,
               input$gw_frame_group %in% names(sf), input$gw_frame_pop %in% names(sf))
    pop <- suppressWarnings(as.numeric(sf[[input$gw_frame_pop]]))
    tb <- stats::aggregate(pop, by = list(group = as.character(sf[[input$gw_frame_group]])),
                           FUN = sum, na.rm = TRUE)
    names(tb) <- c(tx("Group"), tx("Population size"))
    rhandsontable::rhandsontable(tb, readOnly = TRUE, rowHeaders = NULL, stretchH = "all", height = 220) |>
      rhandsontable::hot_col(2, format = "0,0")
  })
  output$gw_frame_sum_title <- shiny::renderUI({
    shiny::req(frame_df(), input$gw_frame_group)
    shiny::strong(tx("Sampling frame: population per group"))
  })

  preview <- shiny::reactiveVal(NULL)
  output$gw_preview_title <- shiny::renderUI({
    shiny::req(preview())
    shiny::strong(tx("Weights preview"))
  })
  output$gw_preview <- rhandsontable::renderRHandsontable({
    pv <- preview()
    shiny::req(pv)
    names(pv) <- c(tx("Group"), tx("Population size"), tx("Sample count"), tx("Weight"))
    rhandsontable::rhandsontable(pv, readOnly = TRUE, rowHeaders = NULL, stretchH = "all", height = 220) |>
      rhandsontable::hot_col(2, format = "0,0") |>
      rhandsontable::hot_col(4, format = "0.0000")
  })
  shiny::observeEvent(input$gw_check, {
    prep <- prepare()
    if (inherits(prep, "error")) {
      preview(NULL)
      validation(list(type = "danger", msg = paste0(tx("Not valid"), ": ", conditionMessage(prep))))
      return()
    }
    preview(iphra_weights_preview(prep$values, prep$population, hh_data()[[prep$target]]))
  })

  prepare <- function() {
    tryCatch({
      mode <- input$gw_mode
      if (identical(mode, "manual")) {
        m <- manual()
        target <- input$gw_manual_target
        in_ <- iphra_weights_inputs(m$group, m$population_size)
      } else {
        sf <- frame_df()
        if (is.null(sf)) stop("No sampling frame available.", call. = FALSE)
        gcol <- input$gw_frame_group; pcol <- input$gw_frame_pop
        target <- input$gw_frame_target
        if (is.null(gcol) || is.null(pcol)) stop("Select the group and population columns.", call. = FALSE)
        in_ <- iphra_weights_inputs(sf[[gcol]], sf[[pcol]])
      }
      if (is.null(target) || !nzchar(target)) stop("Select the matching Household data column.", call. = FALSE)
      df <- hh_data()
      if (is.null(df) || !target %in% names(df)) stop("The selected column was not found in the data.", call. = FALSE)
      c(in_, list(target = target, check = iphra_weights_check(in_$values, df[[target]])))
    }, error = function(e) e)
  }

  output$gw_validation <- shiny::renderUI({
    v <- validation()
    if (is.null(v)) return(NULL)
    shiny::div(class = paste0("alert alert-", v$type), role = "alert", v$msg)
  })

  shiny::observeEvent(input$gw_validate, {
    prep <- prepare()
    if (inherits(prep, "error")) {
      validation(list(type = "danger", msg = paste0(tx("Not valid"), ": ", conditionMessage(prep))))
      return()
    }
    ck <- prep$check
    if (!ck$ok) {
      validation(list(type = "danger", msg = paste0(
        tx("Not valid: these groups were not found in the data column"), " '", prep$target, "': ",
        paste(utils::head(ck$missing_in_data, 10), collapse = ", "))))
    } else if (length(ck$missing_in_groups)) {
      validation(list(type = "warning", msg = paste0(
        tx("Valid, but these values in the data column will receive NA weights"), ": ",
        paste(utils::head(ck$missing_in_groups, 10), collapse = ", "))))
    } else {
      validation(list(type = "success", msg = paste0(
        tx("Valid: all groups match the values in the data column"), " '", prep$target, "'.")))
    }
  })

  shiny::observeEvent(input$gw_run, {
    obj <- current()
    shiny::req(obj)
    fail <- function(msg) shiny::showNotification(
      paste0(tx("Generate Weights"), ": ", msg), type = "error", duration = 15)

    prep <- prepare()
    if (inherits(prep, "error")) return(fail(conditionMessage(prep)))
    if (!prep$check$ok) {
      return(fail(paste0(tx("these groups were not found in the data column"), " '", prep$target, "': ",
                         paste(utils::head(prep$check$missing_in_data, 10), collapse = ", "))))
    }

    stage <- wstage()
    res <- tryCatch(
      obj$generate_weights(values = prep$values, population = prep$population,
                           target_col = prep$target, stage = stage),
      error = function(e) e
    )
    bad <- inherits(res, "error") ||
      isTRUE(tryCatch(phrutils::phr_failed(res), error = function(e) FALSE))
    if (bad) {
      fail(if (inherits(res, "error")) conditionMessage(res) else tx("the step reported a failure, see the log."))
    } else {
      wcol <- tryCatch(iphra_weights_rename(obj, stage), error = function(e) "survey_weight")
      mode <- input$gw_mode
      iphra_session$set_weight_settings(input$dataset, list(
        mode = mode,
        source = if (identical(mode, "frame")) input$gw_source else NULL,
        frame = if (identical(mode, "frame") && identical(input$gw_source, "file")) file_frame() else NULL,
        group_col = input$gw_frame_group,
        pop_col = input$gw_frame_pop,
        target_col = prep$target,
        manual = manual(),
        weight_col = wcol
      ))
      shiny::showNotification(paste0(tx("Generate Weights"), ": ", tx("done"), " ('", wcol, "', ", stage, ")"),
                              type = "message")
      shiny::removeModal()
      on_done()
    }
  })
}
