#' Data import module
#'
#' Lets the user pick an Excel or CSV file, map each sheet to a `phr` Data
#' class in an Import Manager modal, and browse the imported datasets in a
#' read-only table. Imported Data objects are stored in the `PHRSession`
#' under the `"datasets"` module (a named list of `phr::Data` objects).
#'
#' @param id Module id.
#' @param lang_r Reactive returning the active UI language.
#' @noRd
mod_data_import_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("toolbar")),
    shiny::uiOutput(ns("empty")),
    shiny::uiOutput(ns("viewer"))
  )
}

#' Data types a sheet can be imported as (datasets of the Household tool).
#'
#' `hh` marks classes that accept a household-link column (`hh_uuid`);
#' `pattern` is used to pre-select the matching sheet.
#' @noRd
iphra_data_types <- function() {
  list(
    household = list(label = "Household data", class = "HouseholdData", hh = FALSE, pattern = "household|hh|main"),
    individual = list(label = "Individual / roster data", class = "IndividualData", hh = TRUE, pattern = "roster|individual|member|person"),
    death = list(label = "Deaths (individual)", class = "DeathIndividualData", hh = TRUE, pattern = "death|mortal"),
    health = list(label = "Health (individual)", class = "HealthIndividualData", hh = TRUE, pattern = "health"),
    nutrition = list(label = "Nutrition (individual)", class = "NutritionIndividualData", hh = TRUE, pattern = "nutri|muac|child"),
    woman = list(label = "Women (individual)", class = "WomanIndividualData", hh = TRUE, pattern = "wom[ae]n|repro"),
    water = list(label = "Water containers", class = "WaterContainerData", hh = TRUE, pattern = "water|container")
  )
}

#' Resolve an exported phr data class generator, with a clear error if the
#' installed phr build lacks it.
#' @noRd
iphra_phr_class <- function(name) {
  if (!name %in% getNamespaceExports("phr")) {
    stop("phr does not provide the data class '", name, "'. Update the phr package.", call. = FALSE)
  }
  getExportedValue("phr", name)
}

#' Dataset slots of the Import Datasets modal, grouped by tool.
#'
#' The Household tool has one slot per linked dataset type; every other tool
#' has a single slot imported as a generic `phr::Data` object.
#' @noRd
iphra_dataset_slots <- function() {
  hh_types <- iphra_data_types()
  slots <- lapply(names(hh_types), function(k) {
    t <- hh_types[[k]]
    list(key = k, group = "tool_household_iphra_v2", label = t$label,
         class = t$class, hh = t$hh, pattern = t$pattern)
  })
  for (d in iphra_tool_definitions()) {
    if (identical(d$code, "household")) next
    slots[[length(slots) + 1L]] <- list(
      key = d$code, group = d$name, label = paste(d$label, "data"),
      class = "Data", hh = FALSE, pattern = ""
    )
  }
  slots
}

#' Link newly imported datasets to the HouseholdData object.
#'
#' Uses the household imported in this batch, or else one already loaded, and
#' calls `add_linked_dataset()` for every other newly imported dataset.
#' @param new_objs Named list of `list(type, obj)` created in this import.
#' @param existing Named list of all loaded datasets.
#' @return Character vector of problem messages (empty on success).
#' @noRd
iphra_link_datasets_to_household <- function(new_objs, existing) {
  link_names <- c(
    individual = "roster", death = "deaths", health = "health",
    nutrition = "nutrition", woman = "women", water = "water_containers"
  )
  is_hh <- function(o) inherits(o, "HouseholdData")
  hh <- Filter(is_hh, lapply(new_objs, `[[`, "obj"))
  if (!length(hh)) hh <- Filter(is_hh, existing)
  if (!length(hh)) return(character(0))
  hh <- hh[[1]]

  problems <- character(0)
  for (nm in names(new_objs)) {
    link_name <- link_names[new_objs[[nm]]$type]
    if (is.na(link_name)) next
    res <- tryCatch(
      hh$add_linked_dataset(name = unname(link_name), other_object = new_objs[[nm]]$obj,
                            by_self_role = "uuid", by_other_role = "hh_uuid"),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      problems <- c(problems, paste0(nm, " (link to Household data): ", conditionMessage(res)))
    }
  }
  problems
}

#' Read every sheet of an Excel workbook, or the single table of a CSV.
#' @return Named list of data frames (empty sheets dropped).
#' @noRd
iphra_read_import_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  out <- if (ext %in% c("xlsx", "xlsm", "xls")) {
    sheets <- readxl::excel_sheets(path)
    res <- lapply(sheets, function(s) {
      as.data.frame(readxl::read_excel(path, sheet = s, .name_repair = "unique"),
                    stringsAsFactors = FALSE, check.names = FALSE)
    })
    stats::setNames(res, sheets)
  } else if (ext %in% c("csv", "txt")) {
    df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8-BOM", na.strings = c("", "NA"))
    stats::setNames(list(df), tools::file_path_sans_ext(name))
  } else {
    stop("Unsupported file type: .", ext)
  }
  out[vapply(out, function(d) ncol(d) > 0L, logical(1))]
}

# First column matching one of `patterns` (case-insensitive, in priority order).
iphra_guess_column <- function(cols, patterns) {
  hit <- match(tolower(patterns), tolower(cols))
  hit <- hit[!is.na(hit)]
  if (length(hit)) cols[hit[1]] else NULL
}

# Table of a Data object at the given stage (raw = as imported).
iphra_dataset_frame <- function(obj, stage = "raw") {
  df <- obj$get_data(stage)
  if (is.null(df)) NULL else as.data.frame(df)
}

# Make every column safe for display in rhandsontable.
iphra_display_frame <- function(df) {
  df[] <- lapply(df, function(x) {
    if (inherits(x, c("POSIXct", "POSIXlt", "Date"))) format(x)
    else if (is.numeric(x) || is.logical(x) || is.character(x)) x
    else as.character(x)
  })
  df
}

mod_data_import_server <- function(id, lang_r = function() "en") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    iphra_session <- get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))
    max_rows <- 5000L

    options(shiny.maxRequestSize = max(getOption("shiny.maxRequestSize", 5 * 1024^2),
                                       500 * 1024^2))

    datasets_r <- iphra_session$get_module_reactive("datasets")
    datasets <- shiny::reactive(datasets_r() %||% list())
    tools_r <- iphra_session$get_module_reactive("imported_tools")
    tools_imported <- shiny::reactive(tools_r() %||% list())

    go_to_import <- function() {
      shiny::updateNavbarPage(session$rootScope(), "workflow_nav", selected = "import")
    }

    # ---- toolbar and empty state ------------------------------------------
    output$toolbar <- shiny::renderUI({
      phrshiny::phr_actions_panel(
        shiny::actionButton(
          ns("open_import"), tx("Import Dataset(s)"),
          icon = shiny::icon("upload"), class = "btn-primary"
        ),
        shiny::actionButton(
          ns("open_tool_import"), tx("Import Data Collection Tool(s)"),
          icon = shiny::icon("file-import"), class = "btn-primary"
        ),
        if (length(tools_imported())) {
          shiny::span(class = "phr-toolbar__info",
                      paste0(length(tools_imported()), " ", tx("tool(s) imported:"), " ",
                             paste(names(tools_imported()), collapse = ", ")))
        }
      )
    })

    output$empty <- shiny::renderUI({
      if (length(datasets()) || length(tools_imported())) return(NULL)
      phrshiny::phr_info_panel(
        tx("Select an Excel or CSV file, then choose which type of dataset each sheet should be imported as."),
        title = tx("No datasets imported yet")
      )
    })

    # ---- viewer tabset (tabs shown only when their content exists) --------
    viewer_flags <- shiny::reactiveVal(c(data = FALSE, tools = FALSE))
    shiny::observe({
      flags <- c(data = length(datasets()) > 0, tools = length(tools_imported()) > 0)
      if (!identical(shiny::isolate(viewer_flags()), flags)) viewer_flags(flags)
    })

    output$viewer <- shiny::renderUI({
      flags <- viewer_flags()
      tabs <- list()
      if (flags[["data"]]) {
        tabs <- c(tabs, list(shiny::tabPanel(
          tx("Dataset Viewer"), value = "dataset_viewer",
          shiny::br(),
          shiny::div(
            style = "display:flex; gap:12px; flex-wrap:wrap; align-items:flex-start; margin-bottom:8px;",
            shiny::div(style = "min-width:320px;", shiny::uiOutput(ns("dataset_select_ui"))),
            shiny::actionButton(ns("remove_dataset"), tx("Remove dataset"),
                                icon = shiny::icon("trash"), class = "btn-default"),
            shiny::div(style = "flex:1; min-width:0;", shiny::uiOutput(ns("filters")))
          ),
          shiny::div(
            style = "margin-bottom:8px;",
            shiny::uiOutput(ns("stage_ui"), inline = TRUE),
            shiny::span(class = "phr-toolbar__info", shiny::textOutput(ns("dataset_info"), inline = TRUE))
          ),
          rhandsontable::rHandsontableOutput(ns("table"), height = "auto")
        )))
      }
      if (flags[["tools"]]) {
        tabs <- c(tabs, list(shiny::tabPanel(
          tx("Imported Tool Viewer"), value = "tool_viewer",
          shiny::br(),
          shiny::div(
            style = "display:flex; gap:12px; flex-wrap:wrap; align-items:flex-start; margin-bottom:8px;",
            shiny::div(style = "min-width:280px;", shiny::uiOutput(ns("tool_select_ui"))),
            shiny::div(style = "min-width:160px;", shiny::uiOutput(ns("tool_sheet_ui"))),
            shiny::div(style = "flex:1; min-width:0;", shiny::uiOutput(ns("tool_filters")))
          ),
          shiny::div(
            style = "margin-bottom:8px;",
            shiny::span(class = "phr-toolbar__info", shiny::textOutput(ns("tool_info"), inline = TRUE))
          ),
          rhandsontable::rHandsontableOutput(ns("tool_table"), height = "auto")
        )))
      }
      if (!length(tabs)) return(NULL)
      do.call(shiny::tabsetPanel, c(
        list(id = ns("viewer_tabs"), selected = shiny::isolate(input$viewer_tabs)),
        tabs
      ))
    })

    output$dataset_select_ui <- shiny::renderUI({
      ds <- datasets()
      if (!length(ds)) return(NULL)
      choices <- stats::setNames(names(ds), vapply(names(ds), function(n) {
        paste0(n, " (", class(ds[[n]])[1], ")")
      }, character(1)))
      shiny::selectInput(
        ns("dataset"), label = NULL, choices = choices,
        selected = shiny::isolate(input$dataset), width = "100%"
      )
    })

    current <- shiny::reactive({
      ds <- datasets()
      nm <- input$dataset
      if (is.null(nm) || !nm %in% names(ds)) return(NULL)
      ds[[nm]]
    })

    available_stages <- shiny::reactive({
      datasets()
      iphra_available_stages(current())
    })

    output$stage_ui <- shiny::renderUI({
      st <- available_stages()
      if (!length(st)) return(NULL)
      sel <- shiny::isolate(input$stage)
      if (is.null(sel) || !sel %in% st) sel <- st[1]
      shiny::div(
        style = "display:inline-block; vertical-align:middle; margin:0 8px;",
        shiny::radioButtons(ns("stage"), label = NULL, inline = TRUE,
                            choices = stats::setNames(st, vapply(st, tx, character(1))),
                            selected = sel)
      )
    })

    stage <- shiny::reactive({
      if (!is.null(input$stage) && input$stage %in% available_stages()) input$stage else "raw"
    })

    # Stage table with the object's UUID column moved to the far left.
    stage_frame <- shiny::reactive({
      obj <- current()
      shiny::req(obj)
      df <- iphra_dataset_frame(obj, stage())
      shiny::req(df)
      uuid <- tryCatch(obj$get(field = "..uuid"), error = function(e) NULL)
      if (is.character(uuid) && length(uuid) == 1L && uuid %in% names(df)) {
        df <- df[, c(uuid, setdiff(names(df), uuid)), drop = FALSE]
      } else uuid <- NULL
      attr(df, "uuid") <- uuid
      df
    })

    output$filters <- shiny::renderUI({
      if (!length(datasets())) return(NULL)
      cols <- names(stage_frame())
      shiny::div(
        style = "display:flex; gap:12px; flex-wrap:wrap; margin-bottom:8px;",
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("col_search"), label = NULL, width = "100%",
                           value = shiny::isolate(input$col_search) %||% "",
                           placeholder = tx("Search columns..."))
        ),
        shiny::div(
          style = "min-width:200px;",
          shiny::selectInput(
            ns("filter_col"), label = NULL, width = "100%",
            choices = c(stats::setNames("", tx("Filter rows by column...")), cols),
            selected = shiny::isolate(input$filter_col)
          )
        ),
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("filter_val"), label = NULL, width = "100%",
                           value = shiny::isolate(input$filter_val) %||% "",
                           placeholder = tx("Value contains..."))
        )
      )
    })

    # Columns narrowed by the column search (UUID always kept), rows by value filter.
    view_frame <- shiny::reactive({
      df <- stage_frame()
      uuid <- attr(df, "uuid")
      fc <- input$filter_col %||% ""
      fv <- trimws(input$filter_val %||% "")
      if (nzchar(fc) && nzchar(fv) && fc %in% names(df)) {
        hit <- grepl(tolower(fv), tolower(as.character(df[[fc]])), fixed = TRUE)
        df <- df[which(hit), , drop = FALSE]
      }
      q <- tolower(trimws(input$col_search %||% ""))
      if (nzchar(q)) {
        keep <- grepl(q, tolower(names(df)), fixed = TRUE) | names(df) %in% uuid
        df <- df[, keep, drop = FALSE]
      }
      attr(df, "uuid") <- uuid
      df
    })

    output$dataset_info <- shiny::renderText({
      obj <- current()
      shiny::req(obj)
      df <- view_frame()
      paste0(class(obj)[1], " \u2022 ", format(nrow(df), big.mark = ","), " ", tx("rows"),
             " \u00d7 ", ncol(df), " ", tx("columns"),
             if (nrow(df) > max_rows) paste0(" \u2022 ", tx("showing first"), " ",
                                              format(max_rows, big.mark = ",")))
    })

    output$table <- rhandsontable::renderRHandsontable({
      df <- view_frame()
      shiny::req(ncol(df) > 0)
      fixed <- if (!is.null(attr(df, "uuid"))) 1L else 0L
      df <- iphra_display_frame(utils::head(df, max_rows))
      tbl <- rhandsontable::rhandsontable(
        df, readOnly = TRUE, height = 520, rowHeaders = NULL,
        highlightRow = TRUE, highlightCol = TRUE, stretchH = "none"
      ) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE,
                                format = "0.[########]", fixedColumnsLeft = fixed)
      # Sort arrow in each header (new Handsontable: indicator; old: sortIndicator)
      tbl$x$columnSorting <- list(indicator = TRUE, headerAction = TRUE, sortEmptyCells = TRUE)
      tbl$x$sortIndicator <- TRUE
      tbl
    })

    # ---- Imported Tool Viewer ----------------------------------------------
    output$tool_select_ui <- shiny::renderUI({
      tl <- tools_imported()
      if (!length(tl)) return(NULL)
      shiny::selectInput(
        ns("tool_pick"), label = NULL, choices = names(tl),
        selected = shiny::isolate(input$tool_pick), width = "100%"
      )
    })

    output$tool_sheet_ui <- shiny::renderUI({
      shiny::selectInput(
        ns("tool_sheet"), label = NULL, width = "100%",
        choices = stats::setNames(c("survey", "choices", "settings"),
                                  c(tx("Survey"), tx("Choices"), tx("Settings"))),
        selected = shiny::isolate(input$tool_sheet) %||% "survey"
      )
    })

    tool_frame <- shiny::reactive({
      tl <- tools_imported()
      nm <- input$tool_pick
      shiny::req(nm, nm %in% names(tl), input$tool_sheet)
      df <- iphra_tool_field(tl[[nm]]$tool, input$tool_sheet)
      shiny::req(is.data.frame(df), ncol(df) > 0)
      df <- as.data.frame(df)
      fixed <- 0L
      if ("name" %in% names(df)) {
        df <- df[, c("name", setdiff(names(df), "name")), drop = FALSE]
        fixed <- 1L
      }
      attr(df, "fixed") <- fixed
      df
    })

    output$tool_filters <- shiny::renderUI({
      cols <- names(tool_frame())
      shiny::div(
        style = "display:flex; gap:12px; flex-wrap:wrap;",
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("tool_col_search"), label = NULL, width = "100%",
                           value = shiny::isolate(input$tool_col_search) %||% "",
                           placeholder = tx("Search columns..."))
        ),
        shiny::div(
          style = "min-width:200px;",
          shiny::selectInput(
            ns("tool_filter_col"), label = NULL, width = "100%",
            choices = c(stats::setNames("", tx("Filter rows by column...")), cols),
            selected = shiny::isolate(input$tool_filter_col)
          )
        ),
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("tool_filter_val"), label = NULL, width = "100%",
                           value = shiny::isolate(input$tool_filter_val) %||% "",
                           placeholder = tx("Value contains..."))
        )
      )
    })

    tool_view_frame <- shiny::reactive({
      df <- tool_frame()
      fc <- input$tool_filter_col %||% ""
      fv <- trimws(input$tool_filter_val %||% "")
      if (nzchar(fc) && nzchar(fv) && fc %in% names(df)) {
        hit <- grepl(tolower(fv), tolower(as.character(df[[fc]])), fixed = TRUE)
        df <- df[which(hit), , drop = FALSE]
      }
      q <- tolower(trimws(input$tool_col_search %||% ""))
      if (nzchar(q)) df <- df[, grepl(q, tolower(names(df)), fixed = TRUE) | names(df) == "name", drop = FALSE]
      df
    })

    output$tool_info <- shiny::renderText({
      df <- tool_view_frame()
      paste0(format(nrow(df), big.mark = ","), " ", tx("rows"), " \u00d7 ", ncol(df), " ", tx("columns"))
    })

    output$tool_table <- rhandsontable::renderRHandsontable({
      df <- tool_view_frame()
      shiny::req(ncol(df) > 0)
      fixed <- if (identical(names(df)[1], "name")) 1L else 0L
      df <- iphra_display_frame(utils::head(df, max_rows))
      tbl <- rhandsontable::rhandsontable(
        df, readOnly = TRUE, height = 520, rowHeaders = NULL,
        highlightRow = TRUE, highlightCol = TRUE, stretchH = "none"
      ) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE, fixedColumnsLeft = fixed)
      tbl$x$columnSorting <- list(indicator = TRUE, headerAction = TRUE, sortEmptyCells = TRUE)
      tbl$x$sortIndicator <- TRUE
      tbl
    })

    # ---- Import Datasets modal: one group per tool, one slot per dataset ------
    slots <- iphra_dataset_slots()
    ds_parsed <- shiny::reactiveValues()

    shiny::observeEvent(input$open_import, {
      for (s in slots) ds_parsed[[s$key]] <- NULL
      go_to_import()
      shiny::showModal(import_manager_modal())
    })

    hh_group <- "tool_household_iphra_v2"
    src_key <- function(sl) if (identical(sl$group, hh_group)) "household" else sl$key
    has_file <- function(sl) !identical(sl$group, hh_group) || identical(sl$key, "household")

    for (s in slots) local({
      sl <- s
      key <- sl$key
      skey <- src_key(sl)
      none <- "__none__"

      if (has_file(sl)) shiny::observeEvent(input[[paste0("dfile_", key)]], {
        f <- input[[paste0("dfile_", key)]]
        parsed <- tryCatch(iphra_read_import_file(f$datapath[1], f$name[1]), error = function(e) e)
        if (inherits(parsed, "error") || !length(parsed)) {
          ds_parsed[[key]] <- NULL
          shiny::showNotification(
            paste(tx("Could not read the file:"), f$name[1],
                  if (inherits(parsed, "error")) conditionMessage(parsed)
                  else tx("No data sheets found.")),
            type = "error", duration = 10
          )
          return()
        }
        ds_parsed[[key]] <- list(file = f$name[1], sheets = parsed)
      })

      output[[paste0("dsel_", key)]] <- shiny::renderUI({
        p <- ds_parsed[[skey]]
        if (is.null(p)) {
          return(shiny::span(class = "text-muted", style = "grid-column: span 2;",
                             if (identical(skey, key)) tx("Select a file to choose its sheet.")
                             else tx("Load the Household data file first.")))
        }
        sheet_names <- names(p$sheets)
        hit <- if (nzchar(sl$pattern)) sheet_names[grepl(sl$pattern, tolower(sheet_names))] else character(0)
        linked <- !identical(skey, key) || identical(key, "household")
        guess <- if (length(hit)) hit[1] else if (linked && !identical(key, "household")) NULL else sheet_names[1]
        choices <- stats::setNames(sheet_names, sheet_names)
        if (!identical(key, "household") && identical(skey, "household")) {
          choices <- c(stats::setNames(none, tx("(skip)")), choices)
        }
        shiny::tagList(
          shiny::textInput(
            ns(paste0("dname_", key)), NULL, width = "100%", placeholder = tx("Dataset name"),
            value = if (is.null(guess)) "" else if (identical(skey, key) && length(sheet_names) == 1L)
              tools::file_path_sans_ext(p$file) else guess
          ),
          shiny::selectInput(
            ns(paste0("dsheet_", key)), NULL, choices,
            selected = guess %||% none, width = "100%"
          )
        )
      })

      output[[paste0("dcols_", key)]] <- shiny::renderUI({
        p <- ds_parsed[[skey]]
        sh <- input[[paste0("dsheet_", key)]]
        if (is.null(p) || is.null(sh) || !sh %in% names(p$sheets)) return(NULL)
        cols <- names(p$sheets[[sh]])
        uuid_guess <- iphra_guess_column(cols, c("uuid", "_uuid", "person_id", "individual_id",
                                                 "instanceID", "_id", "hhid", "hh_id", "id"))
        hh_guess <- iphra_guess_column(cols, c("hh_uuid", "_parent_index", "parent_uuid",
                                               "_submission__uuid", "hhid", "hh_id"))
        shiny::tagList(
          shiny::selectInput(
            ns(paste0("duuid_", key)), NULL, width = "100%",
            choices = c(stats::setNames("__generate__", tx("(generate row IDs)")), cols),
            selected = uuid_guess %||% "__generate__"
          ),
          if (isTRUE(sl$hh)) shiny::selectInput(
            ns(paste0("dhh_", key)), NULL, width = "100%",
            choices = c(stats::setNames(none, tx("(none)")), cols),
            selected = hh_guess %||% none
          )
        )
      })
    })

    import_manager_modal <- function() {
      contents <- function(id) shiny::uiOutput(
        ns(id), container = function(...) shiny::div(style = "display:contents;", ...)
      )
      head <- shiny::div(
        class = "iphra-ds-grid iphra-ds-head",
        shiny::span(tx("Data type")), shiny::span(tx("File")),
        shiny::span(tx("Dataset name")), shiny::span(tx("Sheet")),
        shiny::span(tx("Unique ID column")), shiny::span(tx("Household identifier"))
      )
      make_row <- function(s) {
        shiny::div(
          class = "iphra-ds-grid iphra-ds-row",
          shiny::span(class = "iphra-ds-label", tx(s$label)),
          if (has_file(s)) shiny::fileInput(
            ns(paste0("dfile_", s$key)), label = NULL, width = "100%",
            buttonLabel = tx("Browse..."), placeholder = tx("No file"),
            accept = c(".xlsx", ".xls", ".xlsm", ".csv", ".txt")
          ) else shiny::span(class = "text-muted", style = "font-size:11px;", tx("Sheet of Household file")),
          contents(paste0("dsel_", s$key)),
          contents(paste0("dcols_", s$key))
        )
      }
      hh_rows <- lapply(Filter(function(s) identical(s$group, hh_group), slots), make_row)
      other_groups <- lapply(Filter(function(d) !identical(d$code, "household"), iphra_tool_definitions()),
        function(d) {
          mine <- Filter(function(s) identical(s$group, d$name), slots)
          shiny::div(class = "iphra-ds-group",
                     shiny::div(class = "iphra-ds-title", tx(d$label)),
                     lapply(mine, make_row))
        })
      tabs <- shiny::tabsetPanel(
        id = ns("import_tabs"),
        shiny::tabPanel(tx("Household data"), shiny::div(style = "padding-top:6px;", head, hh_rows)),
        shiny::tabPanel(tx("Other tools"), shiny::div(style = "padding-top:6px;", head, other_groups))
      )
      css <- shiny::tags$style(shiny::HTML("
        .modal-dialog:has(.iphra-ds-modal){width:1250px;max-width:96%;}
        .iphra-ds-modal .iphra-ds-grid{display:grid;align-items:center;column-gap:8px;
          grid-template-columns:150px 1.1fr 1fr 1fr 1fr 1fr;}
        .iphra-ds-modal .form-group{margin:0 !important;}
        .iphra-ds-modal .iphra-ds-row{padding:2px 0;border-bottom:1px solid #f0f0f0;}
        .iphra-ds-modal .iphra-ds-label{font-weight:600;font-size:12px;}
        .iphra-ds-modal .iphra-ds-head{font-size:11px;color:#777;font-weight:600;}
        .iphra-ds-modal .iphra-ds-title{font-weight:700;margin:8px 0 2px;border-bottom:2px solid #ddd;}
        .iphra-ds-modal .shiny-input-container .input-group{flex-wrap:nowrap;}
        .iphra-ds-modal .progress{height:3px;margin:0;}
        .iphra-ds-modal .form-control,.iphra-ds-modal .btn{height:28px;padding:2px 8px;font-size:12px;}
        .iphra-ds-modal .selectize-input{min-height:28px;padding:4px 8px;}
      "))

      shiny::modalDialog(
        title = tx("Import Dataset(s)"),
        size = "l", easyClose = FALSE,
        shiny::div(
          class = "iphra-ds-modal", css,
          shiny::p(class = "text-muted", style = "margin:0 0 4px;",
                   tx("Household datasets are sheets of one Excel file: load it, then assign a sheet to each dataset type. Rows without a file or sheet are ignored.")),
          tabs
        ),
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_import"), tx("Import"), class = "btn-primary")
        )
      )
    }

    # ---- build Data objects and store them in the session -------------------
    run_import <- function() {
      existing <- shiny::isolate(datasets())
      added <- character(0)
      problems <- character(0)
      none <- function(x) is.null(x) || identical(x, "__none__")

      new_objs <- list()
      for (sl in slots) {
        fl <- ds_parsed[[src_key(sl)]]
        if (is.null(fl)) next
        sheet <- input[[paste0("dsheet_", sl$key)]]
        if (none(sheet) || !sheet %in% names(fl$sheets)) next
        df <- fl$sheets[[sheet]]
        nm <- trimws(input[[paste0("dname_", sl$key)]] %||% "")
        if (!nzchar(nm)) nm <- sheet
        base <- nm
        k <- 1L
        while (nm %in% c(names(existing), added)) {
          k <- k + 1L
          nm <- paste0(base, " (", k, ")")
        }

        uuid_col <- input[[paste0("duuid_", sl$key)]] %||% "__generate__"
        if (identical(uuid_col, "__generate__")) {
          uuid_col <- if ("uuid" %in% names(df)) "row_uuid" else "uuid"
          df[[uuid_col]] <- as.character(seq_len(nrow(df)))
        }
        gen <- iphra_phr_class(sl$class)
        args <- list(data = df, dataset_name = nm, uuid = uuid_col)
        hh_col <- input[[paste0("dhh_", sl$key)]]
        if (isTRUE(sl$hh) && !is.null(hh_col) && !identical(hh_col, "__none__")) {
          args$hh_uuid <- hh_col
        }

        obj <- tryCatch(do.call(gen$new, args), error = function(e) e)
        if (inherits(obj, "error") || !inherits(obj, "Data")) {
          problems <- c(problems, paste0(
            nm, ": ", if (inherits(obj, "error")) conditionMessage(obj)
            else tx("the dataset could not be created. Check the unique ID column.")
          ))
          next
        }
        diag_res <- tryCatch({
          tryCatch(obj$.__enclos_env__$private$..map_schema_vars(stage = "raw"), error = function(e) NULL)
          obj$data_diagnose(stage = "raw")
        }, error = function(e) e)
        if (inherits(diag_res, "error")) {
          problems <- c(problems, paste0(nm, " (", tx("Diagnose"), "): ", conditionMessage(diag_res)))
        }
        existing[[nm]] <- obj
        new_objs[[nm]] <- list(type = sl$key, obj = obj)
        added <- c(added, nm)
      }

      problems <- c(problems, iphra_link_datasets_to_household(new_objs, existing))

      if (length(problems)) {
        shiny::showNotification(paste(problems, collapse = "\n"), type = "error", duration = 15)
      }
      if (length(added)) {
        if (length(existing) > length(shiny::isolate(datasets()))) {
          iphra_session$set_module("datasets", existing)
        }
        shiny::showNotification(
          paste(tx("Imported:"), paste(added, collapse = ", ")), type = "message"
        )
        if (length(existing)) shiny::updateSelectInput(session, "dataset", selected = utils::tail(names(existing), 1))
        shiny::removeModal()
      } else if (!length(problems)) {
        shiny::showNotification(tx("No sheets were selected for import."), type = "warning")
      }
    }

    # Any unexpected failure stops the import; phr_try logs it to the session
    # change log (via the phrutils sink) and notifies the user, instead of
    # crashing the app.
    shiny::observeEvent(input$confirm_import, {
      phrutils::phr_try(
        run_import(),
        on_error = "warn",
        origin = "Data Import: confirm_import",
        hint = tx("Check the selected files, sheets and ID columns, then try again.")
      )
    })
    tool_defs <- iphra_tool_definitions()

    guess_role <- function(sheets, role) {
      hit <- names(sheets)[tolower(trimws(names(sheets))) == role]
      if (length(hit)) hit[1] else "__none__"
    }

    tool_parsed <- shiny::reactiveValues()

    shiny::observeEvent(input$open_tool_import, {
      for (d in tool_defs) tool_parsed[[d$name]] <- NULL
      go_to_import()
      shiny::showModal(tool_import_modal())
    })

    # One file picker + sheet mapping per tool type.
    for (d in tool_defs) local({
      role <- d$name
      file_id <- paste0("tfile_", role)

      shiny::observeEvent(input[[file_id]], {
        f <- input[[file_id]]
        parsed <- tryCatch(iphra_read_import_file(f$datapath[1], f$name[1]), error = function(e) e)
        if (inherits(parsed, "error") || !length(parsed)) {
          tool_parsed[[role]] <- NULL
          shiny::showNotification(
            paste(tx("Could not read the file:"), f$name[1],
                  if (inherits(parsed, "error")) conditionMessage(parsed)
                  else tx("No data sheets found.")),
            type = "error", duration = 10
          )
          return()
        }
        tool_parsed[[role]] <- list(file = f$name[1], sheets = parsed)
      })

      output[[paste0("tsheets_", role)]] <- shiny::renderUI({
        p <- tool_parsed[[role]]
        if (is.null(p)) {
          return(shiny::span(class = "text-muted", tx("Select a file to choose its sheets.")))
        }
        sheet_choices <- c(stats::setNames("__none__", tx("(none)")),
                           stats::setNames(names(p$sheets), names(p$sheets)))
        pick <- function(kind, label) {
          shiny::column(3, shiny::selectInput(
            ns(paste0("t", kind, "_", role)), label, sheet_choices,
            selected = guess_role(p$sheets, kind), width = "100%"
          ))
        }
        shiny::fluidRow(
          pick("survey", tx("Survey sheet")),
          shiny::column(3, shiny::textInput(
            ns(paste0("tname_", role)), tx("Tool name"), width = "100%",
            value = tools::file_path_sans_ext(p$file)
          )),
          pick("choices", tx("Choices sheet")),
          pick("settings", tx("Settings sheet (optional)"))
        )
      })
    })

    tool_import_modal <- function() {
      blocks <- lapply(tool_defs, function(d) {
        shiny::div(
          style = "border-bottom:1px solid #e5e5e5; padding-bottom:6px; margin-bottom:10px;",
          shiny::h5(shiny::strong(tx(d$label))),
          shiny::fluidRow(
            shiny::column(5, shiny::fileInput(
              ns(paste0("tfile_", d$name)), label = NULL, width = "100%",
              buttonLabel = tx("Browse..."), placeholder = tx("No file selected"),
              accept = c(".xlsx", ".xls", ".xlsm")
            )),
            shiny::column(7, shiny::uiOutput(ns(paste0("tsheets_", d$name))))
          )
        )
      })

      shiny::modalDialog(
        title = tx("Import Data Collection Tool(s)"),
        size = "l", easyClose = FALSE,
        shiny::p(class = "text-muted",
                 tx("For each tool type you want to import, select its Excel file, then choose the sheets holding the survey, choices and (optionally) settings. Tool types without a file are ignored.")),
        blocks,
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_tool_import"), tx("Import"), class = "btn-primary")
        )
      )
    }

    shiny::observeEvent(input$confirm_tool_import, {
      existing <- shiny::isolate(tools_imported())
      added <- character(0)
      problems <- character(0)
      last_tool <- NULL
      none <- function(x) is.null(x) || identical(x, "__none__")

      for (d in tool_defs) {
        type <- d$name
        fl <- tool_parsed[[type]]
        if (is.null(fl)) next
        s_sv <- input[[paste0("tsurvey_", type)]]
        s_ch <- input[[paste0("tchoices_", type)]]
        s_st <- input[[paste0("tsettings_", type)]]
        picked <- c(s_sv, s_ch, s_st)
        if (none(s_sv) || none(s_ch) || anyDuplicated(picked[!vapply(picked, none, logical(1))])) {
          problems <- c(problems, paste0(
            tx(d$label), ": ", tx("assign a different sheet to survey and choices (settings is optional).")
          ))
          next
        }
        settings <- if (none(s_st)) NULL else fl$sheets[[s_st]]
        tool_name <- trimws(input[[paste0("tname_", type)]] %||% "")
        if (!nzchar(tool_name)) tool_name <- tools::file_path_sans_ext(fl$file)
        tool <- tryCatch(
          phr::Tool$new(name = tool_name,
                        survey = fl$sheets[[s_sv]],
                        choices = fl$sheets[[s_ch]],
                        settings = settings),
          error = function(e) e
        )
        if (inherits(tool, "error")) {
          problems <- c(problems, paste0(tx(d$label), ": ", conditionMessage(tool)))
          next
        }
        # Re-importing a tool type replaces the previous version.
        old <- vapply(existing, function(e) identical(e$tool_type, type), logical(1))
        existing <- existing[!old]
        nm <- tool_name
        k <- 1L
        while (nm %in% c(names(existing), added)) {
          k <- k + 1L
          nm <- paste0(tool_name, " (", k, ")")
        }
        existing[[nm]] <- list(tool_type = type, file = fl$file, tool = tool)
        added <- c(added, nm)
        last_tool <- tool
      }

      if (length(problems)) {
        shiny::showNotification(paste(problems, collapse = "\n"), type = "error", duration = 15)
      }
      if (length(added)) {
        iphra_session$set_module("imported_tools", existing)
        # Keep the latest tool available to modules that use a single tool.
        iphra_session$set_module("imported_tool", last_tool)
        shiny::showNotification(
          paste(tx("Imported:"), paste(added, collapse = ", ")), type = "message"
        )
        shiny::removeModal()
      } else if (!length(problems)) {
        shiny::showNotification(tx("No tools were selected for import."), type = "warning")
      }
    })

    # ---- remove a dataset ----------------------------------------------------
    shiny::observeEvent(input$remove_dataset, {
      shiny::req(input$dataset)
      shiny::showModal(shiny::modalDialog(
        title = tx("Remove dataset"), size = "s",
        paste(tx("Remove this dataset from the project?"), input$dataset),
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_remove"), tx("Remove dataset"), class = "btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$confirm_remove, {
      ds <- shiny::isolate(datasets())
      ds[[input$dataset]] <- NULL
      iphra_session$set_module("datasets", ds)
      shiny::removeModal()
    })
  })
}
