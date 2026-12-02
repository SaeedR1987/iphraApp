#' tools_health_kii UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_tools_health_kii_ui <- function(id) {
  ns <- NS(id)
  tagList(

    shiny::conditionalPanel(
      condition = "output.tool_present == 'true'",
      ns = ns,
      shiny::fluidRow(
        shiny::column(4, shiny::uiOutput(ns("sector_filter_ui"))),
        shiny::column(4, shiny::uiOutput(ns("pillar_filter_ui"))),
        shiny::column(4, shiny::uiOutput(ns("subpillar_filter_ui")))
      ),
      shiny::fluidRow(
        shiny::column(
          2,
          shinydashboard::box(
            title = "Presets",
            width = 12,
            shiny::actionButton(ns("preset_obj_match"), "Match Objectives", class = "iphra-preset-btn"),
            shiny::actionButton(ns("preset_core"), "Core Tool", class = "iphra-preset-btn"),
            shiny::actionButton(ns("preset_full"), "Full Tool", class = "iphra-preset-btn")
          )
        ),
        shiny::column(5, shiny::uiOutput(ns("available_ui"))),
        shiny::column(5, shiny::uiOutput(ns("selected_ui")))
      )
    )
  )
}

#' tools_health_kii Server Functions
#'
#' @noRd
mod_tools_health_kii_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    protocol_r <- phr_get_module_reactive("protocol", session)

    objective_filters_r <- reactive({

      protocol_r()$framework$master_objectives_schema[
        ,
        c(
          "objective_code",
          "sector",
          "pillar",
          "sub_pillar"
        )
      ]

    })

    filters <- iphra_tool_filters_server(
      input, output, session,
      protocol_r = protocol_r,
      role = "tool_kii_health_service_provider_iphra_v2",
      all_indicators_fn = function() all_indicators()
    )
    filtered_available_indicators <- filters$available

    #OUTPUTS ####

    # ---- Tool presence flag for conditional UI ----

    output$tool_present <- shiny::renderText({
      if (isTRUE(protocol_r()$.tool_health_facility_kii)) "true" else "false"
    })

    shiny::outputOptions(output, "tool_present", suspendWhenHidden = FALSE)

    all_indicators <- shiny::reactive({

      req(!is.null(protocol_r()$framework$modified_objectives_schema))
      req(!is.null(protocol_r()$framework$modified_indicator_bank))

      objs <- protocol_r()$framework$modified_objectives_schema[
        , c("sector", "pillar", "sub_pillar", "objective_code")
      ]

      bank <- protocol_r()$framework$modified_indicator_bank[
        protocol_r()$framework$modified_indicator_bank$tool == "kii_health_facility",
        c("objective_code", "indicator_code", "indicator_name")
      ]

      dplyr::left_join(bank, objs, by = "objective_code")

    })

    selected <- shiny::reactiveVal(character(0))

    sector_selected <- reactiveVal(character())
    pillar_selected <- reactiveVal(character())
    subpillar_selected <- reactiveVal(character())

    selected_indicators <- shiny::reactive({
      inds <- all_indicators()
      sel  <- selected()

      inds[inds$indicator_code %in% sel, ]
    })



    # ---- UI for available list ----
    output$available_ui <- shiny::renderUI({

      labels <- filtered_available_indicators()

      sortable::rank_list(
        text = "Available Indicators",
        labels = unique(labels$indicator_name[!labels$indicator_code %in% selected()]),
        input_id = ns("available"),
        options = sortable::sortable_options(group = ns("indicators"))
      )
    })

    # ---- UI for selected list
    output$selected_ui <- shiny::renderUI({
      inds <- all_indicators()

      sortable::rank_list(
        text = "Selected Indicators (drag to reorder)",
        labels = inds$indicator_name[match(selected(), inds$indicator_code)],
        input_id = ns("selected"),
        options = sortable::sortable_options(group = ns("indicators"))
      )
    })

    output$summary_table <- shiny::renderTable({

      sel_df <- selected_indicators()

      empty <- data.frame(
        Indicator = character(0),
        Minutes   = numeric(0),
        stringsAsFactors = FALSE
      )

      if (nrow(sel_df) == 0) return(empty)

      survey <- iphra_tool_field(protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]], "revised_survey")
      if (is.null(survey) || !is.data.frame(survey) || nrow(survey) == 0 ||
          !all(c("indicator_code", "time_seconds") %in% names(survey))) {
        return(empty)
      }

      seconds_by_code <- tapply(
        as.numeric(survey$time_seconds),
        survey$indicator_code,
        sum,
        na.rm = TRUE
      )

      sel_df <- sel_df[!duplicated(sel_df$indicator_code), ]

      per_indicator <- data.frame(
        Indicator = sel_df$indicator_name,
        Minutes = as.numeric(
          seconds_by_code[as.character(sel_df$indicator_code)]
        ) / 60,
        stringsAsFactors = FALSE
      )

      per_indicator$Minutes[is.na(per_indicator$Minutes)] <- 0

      totals <- data.frame(
        Indicator = "Total",
        Minutes   = sum(per_indicator$Minutes),
        stringsAsFactors = FALSE
      )

      rbind(per_indicator, totals)
    })

    # ---- Set reactiveVals when filters change ----
    observeEvent(input$sector_filter, {
      sector_selected(input$sector_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..selected_sectors",
                       value = input$sector_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..available_sectors",
                       value = sort(unique(objective_filters_r()$sector)))

    })

    observeEvent(input$pillar_filter, {
      pillar_selected(input$pillar_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..selected_pillars",
                       value = input$pillar_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..available_pillars",
                       value = sort(unique(objective_filters_r()$pillar)))
    })

    observeEvent(input$subpillar_filter, {
      subpillar_selected(input$subpillar_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..selected_subpillars",
                       value = input$subpillar_filter)

      protocol_r()$set(field = "tools",
                       role = "tool_kii_health_service_provider_iphra_v2",
                       member = "..available_subpillars",
                       value = sort(unique(objective_filters_r()$sub_pillar)))
    })

    # OBSERVES ####

    # ---- Restore filters + selected indicators when a project file is loaded ----
    observeEvent(session$userData$flags$project_loaded, {
      req(isolate(session$userData$flags$project_loaded) > 0)

      proto <- isolate(protocol_r())
      tool  <- proto$tools[["tool_kii_health_service_provider_iphra_v2"]]
      if (is.null(tool)) return()

      filters$restore()

      codes <- as.character(iphra_tool_field(tool, "selected_indicator_codes") %||% character(0))
      if (length(codes) > 0) {
        bank <- isolate(all_indicators())
        selected(codes)
      }
    }, ignoreInit = TRUE)

    # ---- Keep Tool in sync with the filters ----
    observeEvent(input$sector_filter, {
      iphra_save_tool_field(
        protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]],
        "selected_sectors", input$sector_filter
      )
    }, ignoreNULL = FALSE)

    observeEvent(input$pillar_filter, {
      iphra_save_tool_field(
        protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]],
        "selected_pillars", input$pillar_filter
      )
    }, ignoreNULL = FALSE)

    observeEvent(input$subpillar_filter, {
      iphra_save_tool_field(
        protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]],
        "selected_subpillars", input$subpillar_filter
      )
    }, ignoreNULL = FALSE)

    # ---- Keep Tool in sync with the currently available indicators ----
    observeEvent(filtered_available_indicators(), {
      iphra_save_tool_field(
        protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]],
        "available_indicator_codes",
        unique(filtered_available_indicators()$indicator_code)
      )
    }, ignoreNULL = FALSE)

    # ---- Keep Tool in sync with selected
    selected_input_d <- shiny::debounce(shiny::reactive(input$selected), 300)
    sync_state <- new.env()
    observeEvent(selected_input_d(), {
      phrutils::phr_try({

        inds <- all_indicators()
        codes <- as.character(inds$indicator_code[match(as.character(selected_input_d()), inds$indicator_name)])
        codes <- codes[!is.na(codes)]
        if (identical(codes, sync_state$codes)) return(NULL)
        sync_state$codes <- codes
        selected(codes)

        indicators_selected <- selected_indicators()

        tool <- protocol_r()$tools[["tool_kii_health_service_provider_iphra_v2"]]
        if (!is.null(tool)) {
          tool$set(
            field = "..selected_indicator_codes",
            value = as.character(indicators_selected$indicator_code)
          )
        }

        if (is.null(indicators_selected) || nrow(indicators_selected) == 0) {
          return(NULL)
        }

        protocol_r()$tools$tool_kii_health_service_provider_iphra_v2$filter_survey_by_indicator(indicator_codes = indicators_selected$indicator_code)

        phr_touch_module("protocol")

        phrutils::phr_message(
          paste0(
            phrutils::phr_txt("Selection synchronized with: "),
            paste(selected_input_d(), collapse = ", ")
          ),
          origin = phrutils::phr_txt("Health Facility KII Tool: Selection Sync")
        )
      },
      on_error = "warn",
      origin = phrutils::phr_txt("Health Facility KII Tool: Selection Sync"),
      hint = phrutils::phr_txt("Ensure the drag-and-drop or selection input is properly bound.")
      )
    })
    # ---- Presets (KII)

    # Preset: Objectives
    observeEvent(input$preset_obj_health_facility_kii, {
      phrutils::phr_try({

        # 1️⃣ VALIDATION & PRECONDITIONS

        result <- phrutils::phr_try_step({

          phrutils::phr_message(
            phrutils::phr_txt("Validation checks passed (dummy mode)."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Objectives")
          )

        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_obj_health_facility_kii/Validation")
        if (phrutils::phr_failed(result)) return(result)


        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY

        result <- phrutils::phr_try_step({

          selected_kii(c(
            indicators_kii$Demographics,
            indicators_kii$FSL_Core,
            indicators_kii$WASH_Core,
            indicators_kii$Health_Core,
            indicators_kii$Shelter_Core
          ))
          phrutils::phr_message(
            phrutils::phr_txt("Health Facility KII objectives preset applied successfully."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Objectives")
          )

          # --- Future: update project session state for KII objectives ---
          # session$userData$project$set_selection("kii", selected_kii())


        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_obj_health_facility_kii/Core Logic")
        if (phrutils::phr_failed(result)) return(result)


        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS

        result <- phrutils::phr_try_step({

          phrutils::phr_message(
            phrutils::phr_txt("Health Facility KII objectives preset selection completed."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Objectives")
          )
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_obj_health_facility_kii/Result Handling")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Health Facility KII Tool: Preset Objectives"),
      hint = phrutils::phr_txt("Verify that indicators_kii object is correctly defined and accessible.")
      )
    })

    # Preset: Core
    observeEvent(input$preset_core_obs, {
      phrutils::phr_try({



        # 1️⃣ VALIDATION

        result <- phrutils::phr_try_step({
          phrutils::phr_message(
            phrutils::phr_txt("Validation checks passed (dummy mode)."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Core")
          )
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_core_health_facility_kii/Validation")
        if (phrutils::phr_failed(result)) return(result)


        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({
          selected_kii(c(
            indicators_kii$FSL_Core,
            indicators_kii$WASH_Core,
            indicators_kii$Health_Core,
            indicators_kii$Nutrition_Core,
            indicators_kii$Shelter_Core
          ))
          phrutils::phr_message(
            phrutils::phr_txt("Health Facility KII core preset applied successfully."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Core")
          )

          # --- Future: propagate selection to session for KII core indicators ---
          # session$userData$project$set_selection("kii_core", selected_kii())
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_core_health_facility_kii/Core Logic")
        if (phrutils::phr_failed(result)) return(result)


        # 3️⃣ RESULT HANDLING

        result <- phrutils::phr_try_step({
          phrutils::phr_message(
            phrutils::phr_txt("Health Facility KII core preset selection completed."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Core")
          )
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_core_health_facility_kii/Result Handling")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Health Facility KII Tool: Preset Core"),
      hint = phrutils::phr_txt("Check that indicators_kii core components exist and are populated.")
      )
    })


    # Preset: Full
    observeEvent(input$preset_full_obs, {
      phrutils::phr_try({

        # 1️⃣ VALIDATION

        result <- phrutils::phr_try_step({
          phrutils::phr_message(
            phrutils::phr_txt("Validation checks passed (dummy mode)."),
            origin = phrutils::phr_txt("Crop and Livestock Observation Tool: Preset Full")
          )
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_full_health_facility_kii/Validation")
        if (phrutils::phr_failed(result)) return(result)


        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({
          selected_kii(all_indicators_kii())
          phrutils::phr_message(
            phrutils::phr_txt("Full Health Facility KII preset applied successfully."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Full")
          )

          # --- Future: sync with project session-level KII data ---
          # session$userData$project$set_selection("kii_full", selected_kii())
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_full_health_facility_kii/Core Logic")
        if (phrutils::phr_failed(result)) return(result)


        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS

        result <- phrutils::phr_try_step({
          phrutils::phr_message(
            phrutils::phr_txt("Full Health Facility KII preset selection completed."),
            origin = phrutils::phr_txt("Health Facility KII Tool: Preset Full")
          )
        }, step = "mod_tools_health_facility_kii_server/observeEvent_preset_full_health_facility_kii/Result Handling")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Health Facility KII Tool: Preset Full"),
      hint = phrutils::phr_txt("Ensure all_indicators_kii object is properly defined in the environment.")
      )
    })

  })

}
