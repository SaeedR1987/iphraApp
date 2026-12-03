 suppressPackageStartupMessages({
   library(shiny)
   # other libraries
 })

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

  # Active UI language; all translatable UI renders from this, so changing it
  # never reloads the page or touches session state.
  lang_r <- phrshiny::phr_lang_server(input, session)

  volumes <- c(Home = fs::path_home())

  shinyFiles::shinyFileSave(
    input,
    "save_tor",
    roots = volumes,
    session = session
  )

  shinyFiles::shinyFileSave(
    input,
    "save_project",
    roots = volumes,
    session = session
  )



  output$app_menu <- renderUI(iphra_menu_ui(lang_r()))
  output$app_title <- renderText(phrutils::phr_txt(
    "Integrated Public Health Rapid Assessment (IPHRA) App", lang = lang_r()
  ))
  data_config <- iphra_data_config()
  phrshiny::mod_phr_data_import_server("data_import", data_config, lang_r)

  phrshiny::mod_phr_data_standardization_server("data_standardization", data_config, lang_r)

  phrshiny::mod_phr_data_quality_server("data_quality", data_config, lang_r)

  phrshiny::mod_phr_data_cleaning_server("data_cleaning", lang_r)

  mod_analysis_quant_server("analysis_quant", lang_r)

  phrshiny::phr_shell_server(
    input, session,
    save_project = iphra_save_project_file,
    log_prefix = "iphra_logs_",
    about_title = "About IPHRA",
    about = function() {
      tagList(
        h3("IPHRA - Integrated Public Health Risk Assessment"),
        p(phrutils::phr_txt("Version: 0.0.0.9000")),
        p(phrutils::phr_txt("A Shiny application for conducting Integrated Public Health Risk Assessments.")),
        hr(),
        p(tags$strong(phrutils::phr_txt("Author:")), " Saeed Rahman"),
        p(tags$strong(phrutils::phr_txt("License:")), " CC BY 4.0"),
        hr(),
        p(phrutils::phr_txt("Provides tools for survey design, data collection monitoring, quality assurance, data cleaning, analysis, and reporting for multi-sectoral humanitarian health assessments."))
      )
    }
  )
  # ────────────────────────────────────────────────────────────────────────────
  # MODULE SERVERS
  # ────────────────────────────────────────────────────────────────────────────

  # Your application server logic

  # GLOBAL ####

  # ---- Initialize Session State ----
  phrshiny::phr_echo_notifications(prod = golem::app_prod())
  iphra_check_phr_api()

  phrshiny::phr_configure_session(
    app_package = "iphraApp",
    settings = list(livelihoods_mapping = iphra_default_livelihoods_mapping()),
    alias_module = "protocol"
  )

  iphra_session <- phrshiny::phr_startup_guard(app_label = "iphraApp", expr = 
    phrshiny::phr_init_session(session, project_name = "IPHRA"),
    stage = "init_session", session = session
  )

  phrshiny::phr_startup_guard(app_label = "iphraApp", expr = 
    phrshiny::phr_set_module(module_name = "protocol",
               module_object = IPHRAProtocol$new(
                 assessment_title = "IPHRA",
                 country_name = "TBD",
                 month_year = "2026-01-01"
               ),
               session = session),
    stage = "IPHRAProtocol$new / set_module", session = session
  )

  protocol_r <- phrshiny::phr_get_module_reactive("protocol", session)

  phrshiny::phr_workflow_server(input, output, session, iphra_workflow(), iphra_session, lang_r,
    group_titles = c(analysis = "Data Analysis"))



  # ────────────────────────────────────────────────────────────────────────────
  # REACH Terms of Reference — Export via generate_quarto_doc()
  # ────────────────────────────────────────────────────────────────────────────
  # The "REACH Terms of Reference" menu item in the Export dropdown (see
  # app_ui.R) clicks a hidden shinyFiles::shinySaveButton with id = "save_tor"
  # directly. That opens the shinyFiles save dialog. When the user confirms
  # a save location, `input$save_tor` transitions to a completed state and
  # this observer runs generate_quarto_doc() writing to that location.
  #
  # NOTE: previously this was wrapped in a modalDialog containing the
  # shinySaveButton. Nesting the shinyFiles dialog inside another modalDialog
  # caused z-index / focus conflicts that prevented the "Save" click from
  # committing the selection, so parseSavePath() always returned 0 rows and
  # generate_quarto_doc() was never called.

  observeEvent(input$save_tor, {

    phrutils::phr_try({

      save_path <- shinyFiles::parseSavePath(
        volumes,
        input$save_tor
      )

      # Ignore the initial / "select" state emitted by shinySaveButton before
      # the user has actually confirmed a filename in the save dialog.
      req(nrow(save_path) > 0)

      outfile <- save_path$datapath[1]

      protocol <- protocol_r()
      if (is.null(protocol)) {
        phrutils::phr_warning(
          phrutils::phr_txt("Protocol object is not available — cannot export."),
          origin = "Export: REACH Terms of Reference"
        )
        return(NULL)
      }

      phrutils::phr_message(
        paste("Rendering REACH Terms of Reference to:", outfile),
        origin = "Export: REACH Terms of Reference"
      )

      # Quarto rendering can take several seconds; show a progress indicator
      # so the user knows the export is running.
      showModal(
        modalDialog(
          title = phrutils::phr_txt("Generating REACH Terms of Reference"),
          tagList(
            tags$p(phrutils::phr_txt("Please wait while the document is generated.")),
            tags$div(
              style = "text-align:center; padding:20px;",
              tags$i(
                class = "fa fa-spinner fa-spin fa-3x"
              )
            )
          ),
          footer = NULL,
          easyClose = FALSE
        )
      )

      on.exit(removeModal(), add = TRUE)

      # write.csv(protocol$.audience_table_df, "audience_matrix_text2.csv")
      #
      # if(!is.null(protocol$metadata$audience_matrix)) {
      #   write.csv(protocol$metadata$audience_matrix, "audience_matrix_text3.csv")
      # } else {
      #   text <- "audience matrix is null"
      #   write.csv(text, "audience_matrix_text3.csv")
      # }

      protocol$generate_quarto_doc(
        output_file = outfile
      )

      phrutils::phr_message(
        paste("REACH Terms of Reference saved to:", outfile),
        origin = "Export: REACH Terms of Reference"
      )

      showNotification(
        paste(phrutils::phr_txt("REACH Terms of Reference saved to:"), outfile),
        type = "message",
        duration = 6
      )

    }, on_error = "warn", origin = "Export: REACH Terms of Reference")

  })



  # NOTE: `phrshiny::phr_set_module()` above registers the protocol's reactive
  # "version" signal (`phr_session$get_module_signal("protocol")`).
  # Any code that mutates the protocol object (e.g. `protocol$add_tools()`)
  # must call `phrshiny::phr_touch_module("protocol", session)` afterwards so
  # dependent modules re-evaluate. Read the protocol reactively via
  # `phrshiny::phr_get_module_reactive("protocol", session)` instead of caching a
  # one-time snapshot of the object. See `R/utils_session.R` for details.

  # phr_get_log_store(session)

  # GOALS AND OBJECTIVES ####

  phrshiny::mod_phr_goals_server("goals", config = iphra_goals_config())

  # TOOLS ####

  phrshiny::mod_phr_tools_master_server("tools_master", tools = iphra_tool_definitions(), editors_config = iphra_tools_editors_config(), export_prefix = "iphra_tools", active_tab = shiny::reactive(input$tool_tabs))
  phrshiny::mod_phr_tools_preview_server("tools_preview", tools = iphra_tool_definitions(), active_tab = shiny::reactive(input$tool_tabs))

  tool_specs <- iphra_tool_picker_specs()
  for (sp in tool_specs) {
    phrshiny::mod_phr_tool_picker_server(
      sp$id, role = sp$role, present_field = sp$present_field,
      bank_tool = sp$bank_tool, label = sp$tab_label
    )
  }





  # PLANNING ####

  mod_planning_sample_size_server("planning_sample_size")

  # TOOLs TAB ####

  # Only rebuild the tabset when the set of tools (or language) changes, not
  # on every protocol touch (e.g. each drag-and-drop), which would reset the UI.
  tool_flags_rv <- reactiveVal(NULL)
  observe({
    protocol <- protocol_r()
    flags <- vapply(
      vapply(tool_specs, function(sp) sp$present_field, character(1)),
      function(f) isTRUE(protocol[[f]]), logical(1)
    )
    if (!identical(isolate(tool_flags_rv()), flags)) tool_flags_rv(flags)
  })

  output$tool_tabs <- renderUI({

    lang_r()  # re-render tab titles when the language changes
    tool_flags_rv()
    protocol <- isolate(protocol_r())

    tabs <- list()
    for (sp in tool_specs) {
      if (isTRUE(protocol[[sp$present_field]])) {
        tabs <- c(tabs, list(tabPanel(
          phrutils::phr_txt(sp$tab_label),
          value = sp$role,
          phrshiny::mod_phr_tool_picker_ui(sp$id)
        )))
      }
    }

    do.call(
      tabsetPanel,
      c(
        list(id = "tool_tabs", selected = isolate(selected_tool_tab())),
        tabs
      )
    )

  })

  selected_tool_tab <- reactiveVal(NULL)

  observeEvent(input$tool_tabs, {
    selected_tool_tab(input$tool_tabs)
  })

  # PROJECT FILE MANAGEMENT ####

  # ---- Save Project Handler ----
  # The "Save Project" and "Save Project As..." menu items in app_ui.R click
  # a hidden shinyFiles::shinySaveButton (id = "save_project"), which opens
  # the shinyFiles save dialog. When the user confirms a destination,
  # `input$save_project` transitions to a completed state and this observer
  # writes the current session state to a `.iphra` file at that path via
  # iphra_save_project_file().
  observeEvent(input$save_project, {
    phrutils::phr_try({
      save_path <- shinyFiles::parseSavePath(
        volumes,
        input$save_project
      )

      # Ignore the initial / "select" state emitted by shinySaveButton before
      # the user has actually confirmed a filename in the save dialog.
      req(nrow(save_path) > 0)

      outfile <- save_path$datapath[1]

      phrutils::phr_message(
        phrutils::phr_txt("Save project initiated."),
        origin = phrutils::phr_txt("Project File Manager")
      )

      written_path <- iphra_save_project_file(outfile, session = session)

      phrutils::phr_message(
        paste(phrutils::phr_txt("Project saved to:"), written_path),
        origin = phrutils::phr_txt("Project File Manager")
      )

      showNotification(
        paste(phrutils::phr_txt("Project saved to:"), written_path),
        type = "message",
        duration = 6
      )
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Save"),
    hint = phrutils::phr_txt("Check file permissions and session state if save fails.")
    )
  })

  # ---- Load Project Handler ----
  # The "Open Project" menu item is a shiny::fileInput (id =
  # "load_project_file") restricted to `.iphra` files. When the user picks a
  # file, `input$load_project_file` becomes a data frame with a `datapath`
  # column pointing to the uploaded copy; iphra_load_project_file() reads
  # that copy and reinitializes the current session's serializable state.
  observeEvent(input$load_project_file, {
    phrutils::phr_try({
      req(input$load_project_file)

      phrutils::phr_message(
        phrutils::phr_txt("Load project initiated."),
        origin = phrutils::phr_txt("Project File Manager")
      )

      file_path <- input$load_project_file$datapath

      if (!file.exists(file_path)) {
        phrutils::phr_error(
          phrutils::phr_txt("Selected file does not exist."),
          origin = phrutils::phr_txt("Project File Manager")
        )
        return(NULL)
      }

      iphra_load_project_file(file_path, session = session)

      phrutils::phr_message(
        paste(phrutils::phr_txt("Project loaded:"), iphra_session$get_project_name()),
        origin = phrutils::phr_txt("Project File Manager")
      )

      showNotification(
        paste(phrutils::phr_txt("Project loaded:"), iphra_session$get_project_name()),
        type = "message",
        duration = 6
      )
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Load"),
    hint = phrutils::phr_txt("Ensure file is a valid IPHRA project file (.iphra).")
    )
  })




}
