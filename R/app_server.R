 suppressPackageStartupMessages({
   library(shiny)
   # other libraries
 })

phrutils::phr_load_translations(
 path = system.file("resources", "translations.json", package = "iphraApp")
)

# Placeholder for current language (can later live in session$userData)
phr_current_lang <- "en"

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

  session$userData$lang <- reactiveVal("en")

  # Active UI language. All translatable UI (navbar menu, titles, tab
  # labels, tool tabs) renders from this, so changing it never reloads the
  # page or touches session state.
  lang_r <- reactive({
    lang <- input$global_language
    if (is.null(lang) || !lang %in% c("en", "fr", "es", "ar")) lang <- "en"
    # Set here (not only in the observer) so any output that depends on
    # `lang_r()` and calls `phr_txt()` without `lang` sees the new language.
    phr_env <- get(".phr_env", envir = asNamespace("phrutils"))
    phr_env$current_lang <- lang
    lang
  })

  # Translations are loaded once at package load in `.onLoad()` (R/zzz.R).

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



  # ────────────────────────────────────────────────────────────────────────────
  # PLACEHOLDER OBSERVERS FOR NEW NAVBAR ITEMS
  # ────────────────────────────────────────────────────────────────────────────
  # These observers handle the new navbar menu items.
  # Most are placeholders for future functionality.

  # File Menu Observers
  observeEvent(input$new_project_btn, {
    phrutils::phr_try({
      # TODO: Implement new project creation
      showNotification(phrutils::phr_txt("New Project functionality coming soon"), type = "message")
      iphra_message("New Project button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: New Project")
  })

  observeEvent(input$save_project_as_btn, {
    # The "Save Project As..." menu item opens the hidden shinyFiles save
    # dialog directly via onclick (see app_ui.R); the actual save is handled
    # by the input$save_project observer below. This observer is intentionally
    # a no-op and only exists to swallow any legacy click events.
  })

  # Language selector (navbar dropdown): record the choice in
  # `session$userData$lang`, the project settings and the phrutils
  # environment. The translated UI re-renders reactively via `lang_r()`.
  observeEvent(input$global_language, {
    lang <- lang_r()

    phrutils::set_phr_language(lang, session)

    settings <- session$userData$settings
    if (!is.null(settings)) {
      settings$language <- lang
    }

    phr_env <- get(".phr_env", envir = asNamespace("phrutils"))
    phr_env$current_lang <- lang
  }, ignoreInit = TRUE)

  output$app_menu <- renderUI(iphra_menu_ui(lang_r()))
  output$app_title <- renderText(phrutils::phr_txt(
    "Integrated Public Health Rapid Assessment (IPHRA) App", lang = lang_r()
  ))
  output$tab_title_goals <- renderText(
    phrutils::phr_txt("Goals and Objectives", lang = lang_r())
  )
  output$tab_title_tools <- renderText(
    phrutils::phr_txt("Tool Design", lang = lang_r())
  )
  output$tab_title_planning <- renderText(
    phrutils::phr_txt("Planning and Sampling", lang = lang_r())
  )

  output$tab_title_import <- renderText(
    phrutils::phr_txt("Data Import", lang = lang_r(), default = "Data Import")
  )
  mod_data_import_server("data_import", lang_r)

  output$tab_title_standardization <- renderText(
    phrutils::phr_txt("Data Standardization", lang = lang_r(), default = "Data Standardization")
  )
  mod_data_standardization_server("data_standardization", lang_r)

  output$tab_title_quality <- renderText(
    phrutils::phr_txt("Data Monitoring and Quality", lang = lang_r(),
                      default = "Data Monitoring and Quality")
  )
  mod_data_quality_server("data_quality", lang_r)

  output$tab_title_cleaning <- renderText(
    phrutils::phr_txt("Data Cleaning", lang = lang_r(), default = "Data Cleaning")
  )
  mod_data_cleaning_server("data_cleaning", lang_r)

  mod_analysis_quant_server("analysis_quant", lang_r)
  output$tab_title_analysis_quant <- renderText(
    phrutils::phr_txt("Quantitative Data Analysis", lang = lang_r(), default = "Quantitative Data Analysis")
  )

  # ---- Quick Save Handler ----
  # The "Save Project" menu item sets `input$save_project_btn` on click. If
  # the project has already been saved to a known path (recorded in
  # `session$userData$project$path`), we quick-save silently to that path
  # without prompting. Otherwise we open the shinyFiles save dialog exactly
  # as "Save Project As..." would, so the user can pick a destination.
  observeEvent(input$save_project_btn, {
    phrutils::phr_try({
      current_path <- shiny::isolate(session$userData$project$path)

      is_writable_dir <- function(p) {
        d <- dirname(p)
        dir.exists(d) && file.access(d, mode = 2) == 0
      }

      if (is.character(current_path) &&
          length(current_path) == 1 &&
          nzchar(current_path) &&
          is_writable_dir(current_path)) {

        written_path <- iphra_save_project_file(current_path, session = session)

        iphra_message(
          paste(phrutils::phr_txt("Project saved to:"), written_path),
          origin = phrutils::phr_txt("Project File Manager")
        )

        showNotification(
          paste(phrutils::phr_txt("Project saved to:"), written_path),
          type = "message",
          duration = 6
        )
      } else {
        # No known path yet — fall back to opening the shinyFiles save
        # dialog by clicking the hidden shinySaveButton client-side.
        session$sendCustomMessage("iphra_click_element", "save_project")
      }
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Save"),
    hint = phrutils::phr_txt("Check file permissions and session state if save fails.")
    )
  })

  observeEvent(input$import_data_type, {
    phrutils::phr_try({
      # TODO: Implement data import dialogs
      showNotification(paste(phrutils::phr_txt("Import"), input$import_data_type, phrutils::phr_txt("functionality coming soon")), type = "message")
      iphra_message(paste("Import data type:", input$import_data_type, "(placeholder)"), origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Import Data")
  })

  observeEvent(input$project_properties_btn, {
    phrutils::phr_try({
      # TODO: Implement project properties dialog
      showNotification(phrutils::phr_txt("Project Properties functionality coming soon"), type = "message")
      iphra_message("Project Properties button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Project Properties")
  })

  observeEvent(input$exit_app_btn, {
    phrutils::phr_try({
      # TODO: Implement exit confirmation
      showNotification(phrutils::phr_txt("Exit functionality coming soon - close browser tab to exit"), type = "message")
      iphra_message("Exit button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Exit")
  })

  # Edit Menu Observers
  observeEvent(input$undo_btn, {
    phrutils::phr_try({
      # TODO: Implement undo functionality
      showNotification(phrutils::phr_txt("Undo functionality coming soon"), type = "message")
      iphra_message("Undo button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Undo")
  })

  observeEvent(input$redo_btn, {
    phrutils::phr_try({
      # TODO: Implement redo functionality
      showNotification(phrutils::phr_txt("Redo functionality coming soon"), type = "message")
      iphra_message("Redo button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Redo")
  })

  observeEvent(input$find_replace_btn, {
    phrutils::phr_try({
      # TODO: Implement find and replace dialog
      showNotification(phrutils::phr_txt("Find and Replace functionality coming soon"), type = "message")
      iphra_message("Find and Replace button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Find Replace")
  })

  observeEvent(input$clear_all_data_btn, {
    phrutils::phr_try({
      # TODO: Implement clear all data with confirmation
      showNotification(phrutils::phr_txt("Clear All Data functionality coming soon"), type = "warning")
      iphra_message("Clear All Data button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Clear All Data")
  })

  observeEvent(input$preferences_btn, {
    phrutils::phr_try({
      # TODO: Implement preferences dialog
      showNotification(phrutils::phr_txt("Preferences functionality coming soon"), type = "message")
      iphra_message("Preferences button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Preferences")
  })

  observeEvent(input$debug_toggle, {
    phrutils::phr_try({
      showModal(mod_log_viewer_ui("log_viewer"))
      iphra_message("Debug Console opened", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Debug Console")
  })
  mod_log_viewer_server("log_viewer", open = function() input$debug_toggle)

  # View Menu Observers
  observeEvent(input$toggle_sidebar_btn, {
    phrutils::phr_try({
      # TODO: Implement sidebar toggle
      showNotification(phrutils::phr_txt("Toggle Sidebar functionality coming soon"), type = "message")
      iphra_message("Toggle Sidebar button clicked (placeholder)", origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Toggle Sidebar")
  })

  observeEvent(input$toggle_status_bar_btn, {
    phrutils::phr_try({
      # TODO: Implement status bar toggle
      showNotification(phrutils::phr_txt("Toggle Status Bar functionality coming soon"), type = "message")
      iphra_message("Toggle Status Bar button clicked (placeholder)", origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Toggle Status Bar")
  })

  observeEvent(input$theme_select, {
    phrutils::phr_try({
      # TODO: Implement theme switching
      theme <- input$theme_select
      showNotification(paste(phrutils::phr_txt("Theme:"), theme, phrutils::phr_txt("(coming soon)")), type = "message")
      iphra_message(paste("Theme selected:", theme, "(placeholder)"), origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Theme")
  })

  # Export Menu Observers
  observeEvent(input$export_doc, {
    phrutils::phr_try({
      # TODO: Implement document export
      doc_type <- input$export_doc
      showNotification(paste(phrutils::phr_txt("Export"), doc_type, phrutils::phr_txt("coming soon")), type = "message")
      iphra_message(paste("Export document:", doc_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Document")
  })

  observeEvent(input$export_data, {
    phrutils::phr_try({
      # TODO: Implement data export
      data_type <- input$export_data
      showNotification(paste(phrutils::phr_txt("Export"), data_type, phrutils::phr_txt("data coming soon")), type = "message")
      iphra_message(paste("Export data:", data_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Data")
  })

  observeEvent(input$export_analysis, {
    phrutils::phr_try({
      # TODO: Implement analysis export
      analysis_type <- input$export_analysis
      showNotification(paste(phrutils::phr_txt("Export"), analysis_type, phrutils::phr_txt("analysis coming soon")), type = "message")
      iphra_message(paste("Export analysis:", analysis_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Analysis")
  })

  observeEvent(input$export_ppt, {
    phrutils::phr_try({
      # TODO: Implement PPT export
      showNotification(phrutils::phr_txt("PowerPoint export coming soon"), type = "message")
      iphra_message("Export PPT button clicked (placeholder)", origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: PPT")
  })

  observeEvent(input$export_all_btn, {
    phrutils::phr_try({
      # TODO: Implement export all
      showNotification(phrutils::phr_txt("Export All functionality coming soon"), type = "message")
      iphra_message("Export All button clicked (placeholder)", origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Export All")
  })

  observeEvent(input$export_format, {
    phrutils::phr_try({
      # TODO: Implement export format selection
      format <- input$export_format
      showNotification(paste(phrutils::phr_txt("Export format set to:"), format), type = "message")
      iphra_message(paste("Export format set:", format, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Format")
  })

  # Help Menu Observers
  observeEvent(input$documentation_btn, {
    phrutils::phr_try({
      # TODO: Open documentation
      showNotification(phrutils::phr_txt("Documentation coming soon"), type = "message")
      iphra_message("Documentation button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Documentation")
  })

  observeEvent(input$tutorials_btn, {
    phrutils::phr_try({
      # TODO: Open tutorials
      showNotification(phrutils::phr_txt("Tutorials coming soon"), type = "message")
      iphra_message("Tutorials button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Tutorials")
  })

  observeEvent(input$keyboard_shortcuts_btn, {
    phrutils::phr_try({
      # TODO: Show keyboard shortcuts modal
      showNotification(phrutils::phr_txt("Keyboard Shortcuts coming soon"), type = "message")
      iphra_message("Keyboard Shortcuts button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Keyboard Shortcuts")
  })

  observeEvent(input$report_issue_btn, {
    phrutils::phr_try({
      # TODO: Open issue reporting dialog or link
      showNotification(phrutils::phr_txt("Report Issue functionality coming soon"), type = "message")
      iphra_message("Report Issue button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Report Issue")
  })

  observeEvent(input$check_updates_btn, {
    phrutils::phr_try({
      # TODO: Check for updates
      showNotification(phrutils::phr_txt("Check for Updates functionality coming soon"), type = "message")
      iphra_message("Check Updates button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Check Updates")
  })

  observeEvent(input$about_btn, {
    phrutils::phr_try({
      # Show about dialog
      showModal(modalDialog(
        title = phrutils::phr_txt("About IPHRA"),
        tagList(
          h3("IPHRA - Integrated Public Health Risk Assessment"),
          p(phrutils::phr_txt("Version: 0.0.0.9000")),
          p(phrutils::phr_txt("A Shiny application for conducting Integrated Public Health Risk Assessments.")),
          hr(),
          p(tags$strong(phrutils::phr_txt("Author:")), " Saeed Rahman"),
          p(tags$strong(phrutils::phr_txt("License:")), " CC BY 4.0"),
          hr(),
          p(phrutils::phr_txt("Provides tools for survey design, data collection monitoring, quality assurance, data cleaning, analysis, and reporting for multi-sectoral humanitarian health assessments."))
        ),
        footer = modalButton(phrutils::phr_txt("Close")),
        easyClose = TRUE
      ))
      iphra_message("About dialog opened", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: About")
  })

  # ────────────────────────────────────────────────────────────────────────────
  # MODULE SERVERS
  # ────────────────────────────────────────────────────────────────────────────

  # Your application server logic

  # GLOBAL ####

  # ---- Initialize Session State ----
  iphra_echo_phr_notifications()
  iphra_check_phr_api()

  iphra_session <- iphra_startup_guard(
    init_session(session, project_name = "IPHRA"),
    stage = "init_session", session = session
  )

  iphra_startup_guard(
    set_module(module_name = "protocol",
               module_object = IPHRAProtocol$new(
                 assessment_title = "IPHRA",
                 country_name = "TBD",
                 month_year = "2026-01-01"
               ),
               session = session),
    stage = "IPHRAProtocol$new / set_module", session = session
  )

  protocol_r <- phr_get_module_reactive("protocol", session)

  iphra_workflow_status_server(input, output, session, iphra_session, lang_r)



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



  # NOTE: `set_module()` above registers the protocol's reactive
  # "version" signal (`phr_session$get_module_signal("protocol")`).
  # Any code that mutates the protocol object (e.g. `protocol$add_tools()`)
  # must call `phr_touch_module("protocol", session)` afterwards so
  # dependent modules re-evaluate. Read the protocol reactively via
  # `phr_get_module_reactive("protocol", session)` instead of caching a
  # one-time snapshot of the object. See `R/utils_session.R` for details.

  # phr_get_log_store(session)

  # GOALS AND OBJECTIVES ####

  mod_goals_server("goals")

  # TOOLS ####

  mod_tools_master_server("tools_master", active_tab = shiny::reactive(input$tool_tabs))
  mod_tools_preview_server("tools_preview", active_tab = shiny::reactive(input$tool_tabs))

  mod_tools_household_server("tools_household")

  mod_tools_community_kii_server("tools_community_kii")
  mod_tools_community_obs_server("tools_community_obs")

  mod_tools_fsl_kii_server("tools_fsl_kii")
  mod_tools_market_vendor_kii_server("tools_market_vendor_kii")
  mod_tools_crop_livestock_obs_server("tools_crop_livestock_obs")

  mod_tools_health_kii_server("tools_health_kii")
  mod_tools_health_obs_server("tools_health_obs")
  mod_tools_nutrition_kii_server("tools_nutrition_kii")

  mod_tools_wash_kii_server("tools_wash_kii")
  mod_tools_water_point_obs_server("tools_water_point_obs")
  mod_tools_latrine_obs_server("tools_latrine_obs")





  # PLANNING ####

  mod_planning_sample_size_server("planning_sample_size")

  # TOOLs TAB ####

  # Only rebuild the tabset when the set of tools (or language) changes, not
  # on every protocol touch (e.g. each drag-and-drop), which would reset the UI.
  tool_flags_rv <- reactiveVal(NULL)
  observe({
    protocol <- protocol_r()
    flags <- vapply(
      c(".tool_household_iphra", ".tool_community_kii", ".tool_community_observation",
        ".tool_fsl_provider_kii", ".tool_market_kii", ".tool_crops_livestock_observation",
        ".tool_health_facility_kii", ".tool_health_facility_observation",
        ".tool_nutrition_facility_kii", ".tool_wash_provider_kii",
        ".tool_water_point_observation", ".tool_latrine_observation"),
      function(f) isTRUE(protocol[[f]]), logical(1)
    )
    if (!identical(isolate(tool_flags_rv()), flags)) tool_flags_rv(flags)
  })

  output$tool_tabs <- renderUI({

    lang_r()  # re-render tab titles when the language changes
    tool_flags_rv()
    protocol <- isolate(protocol_r())

    tabs <- list()

    if (isTRUE(protocol$.tool_household_iphra)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Household Survey"),
            value = "tool_household_iphra_v2",
            mod_tools_household_ui("tools_household")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_community_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Community Key Informant"),
            value = "tool_kii_community_iphra_v2",
            mod_tools_community_kii_ui("tools_community_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_community_observation)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Community Observation"),
            value = "tool_obs_community_iphra_v2",
            mod_tools_community_obs_ui("tools_community_obs")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_fsl_provider_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("FSL Provider Key Informant"),
            value = "tool_kii_fsl_service_provider_iphra_v2",
            mod_tools_fsl_kii_ui("tools_fsl_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_market_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Market Vendor Key Informant"),
            value = "tool_kii_markets_iphra_v2",
            mod_tools_market_vendor_kii_ui("tools_market_vendor_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_crops_livestock_observation)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Crop and Livestock Observation"),
            value = "tool_obs_crop_livestock_iphra_v1",
            mod_tools_crop_livestock_obs_ui("tools_crop_livestock_obs")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_health_facility_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Health Facility Key Informant"),
            value = "tool_kii_health_service_provider_iphra_v2",
            mod_tools_health_kii_ui("tools_health_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_health_facility_observation)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Health Facility Observation"),
            value = "tool_obs_health_facility_iphra_v2",
            mod_tools_health_obs_ui("tools_health_obs")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_nutrition_facility_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Nutrition Facility Key Informant"),
            value = "tool_kii_nutrition_service_provider_iphra_v2",
            mod_tools_nutrition_kii_ui("tools_nutrition_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_wash_provider_kii)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("WASH Provider Key Informant"),
            value = "tool_kii_wash_service_provider_iphra_v2",
            mod_tools_wash_kii_ui("tools_wash_kii")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_water_point_observation)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Water Point Observation"),
            value = "tool_obs_water_point_iphra_v2",
            mod_tools_water_point_obs_ui("tools_water_point_obs")
          )
        )
      )
    }

    if (isTRUE(protocol$.tool_latrine_observation)) {
      tabs <- c(
        tabs,
        list(
          tabPanel(
            phrutils::phr_txt("Latrine Observation"),
            value = "tool_obs_latrine_iphra_v2",
            mod_tools_latrine_obs_ui("tools_latrine_obs")
          )
        )
      )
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

      iphra_message(
        phrutils::phr_txt("Save project initiated."),
        origin = phrutils::phr_txt("Project File Manager")
      )

      written_path <- iphra_save_project_file(outfile, session = session)

      iphra_message(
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

      iphra_message(
        phrutils::phr_txt("Load project initiated."),
        origin = phrutils::phr_txt("Project File Manager")
      )

      file_path <- input$load_project_file$datapath

      if (!file.exists(file_path)) {
        iphra_error(
          phrutils::phr_txt("Selected file does not exist."),
          origin = phrutils::phr_txt("Project File Manager")
        )
        return(NULL)
      }

      iphra_load_project_file(file_path, session = session)

      iphra_message(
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

  # LOGGING ####

  # output$log_table <- renderTable({
  #   iphra_get_logs()()
  # })



}
