#' planning_sample_size UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_planning_sample_size_ui <- function(id) {
  ns <- NS(id)
  act_btn <- function(x, color) {
    tagAppendAttributes(x, class = paste("phr-act", paste0("phr-act--", color)))
  }
  tagList(

    shinyjs::useShinyjs(),
    br(),


    # MAIN SPLIT LAYOUT

    fluidRow(


      # LEFT SIDE (3/4 WIDTH): Tabset

      column(width = 9,

             tabsetPanel(
               id = ns("sample_tabs"),
               type = "tabs",

               # TAB 1: SAMPLE SIZE

               tabPanel(
                 title = "Sample Size",
                 br(),

                 # Top-level controls
                 phrshiny::phr_actions_panel(
                   label = "Sampling Inputs",
                 div(
                   style = "width:100%; display:grid; grid-template-columns:repeat(5, minmax(0, 1fr)); grid-template-rows:auto auto; grid-auto-flow:column; column-gap:16px;",
                   textInput(ns("population_name"), "Population Name:",
                             value = "Population A", width = "100%"),
                   div(),
                   numericInput(ns("total_households"), "Total Households:",
                                value = 1000, min = 1, width = "100%"),
                   numericInput(ns("total_population"), "Total Population:",
                                value = 5000, min = 1, width = "100%"),
                   selectInput(
                     ns("sampling_method_site"),
                     "Site/Cluster Sampling Method:",
                     choices = c(
                       "SRS - equal allocation" = "simple_random_even",
                       "SRS - proportional allocation" = "simple_random_proportional",
                       "Systematic - equal allocation" = "systematic_even",
                       "Systematic - proportional allocation" = "systematic_proportional",
                       "All sites - proportional" = "proportional",
                       "Cluster (PPS)" = "cluster"
                     ),
                     multiple = FALSE,
                     width = "100%"
                   ),
                   selectInput(
                     ns("sampling_method_hh"),
                     "Household Sampling Method:",
                     choices = c(
                       "SRS" = "simple_random",
                       "Systematic" = "systematic",
                       "RLC" = "rlc"
                     ),
                     multiple = FALSE,
                     width = "100%"
                   ),
                   numericInput(ns("n_sites"), "Sites to Sample (Non-Cluster):",
                                value = 6, min = 1, width = "100%"),
                   shinyWidgets::pickerInput(
                     ns("sample_to_add"),
                     "Select Calculation(s) to Add:",
                     choices = c(
                       "Household" = "household",
                       "Individual" = "individual",
                       "Rate" = "rate",
                       "Plan" = "plan"
                     ),
                     selected = c("household", "individual", "rate", "plan"),
                     multiple = TRUE,
                     width = "100%",
                     options = shinyWidgets::pickerOptions(
                       actionsBox = TRUE,
                       noneSelectedText = "None selected"
                     )
                   ),
                   div(
                     style = "display:flex; align-items:flex-end; padding-bottom:15px;",
                     tagAppendAttributes(
                       actionButton(ns("add_sample"), "Add Sample", icon = icon("plus")),
                       class = "phr-act phr-act--blue", style = "height:34px;"
                     )
                   ),
                   div(
                     style = "display:flex; align-items:flex-end; padding-bottom:15px;",
                     tagAppendAttributes(
                       actionButton(ns("complete_size"), "Mark Complete", icon = icon("flag-checkered")),
                       class = "phr-act phr-act--green", style = "height:34px;"
                     )
                   )
                 )
                 ),
                 hr(),

                 # Four planning calculators
                 fluidRow(

                   # Household-level
                   column(width = 3, class = "phr-calc-col",
                          wellPanel(
                            class = "phr-calc-panel",
                            h4("Household-level Sample Size", class = "phr-section-title"),
                            selectInput(ns("pop_indicator"), "Select Indicator:",
                                        choices = c("General", "Other")),
                            numericInput(ns("pop_expected_prevalence"),
                                         "Expected Prevalence (%):", value = 10, min = 0, max = 100),
                            numericInput(ns("pop_precision"), "Desired Precision (%):",
                                         value = 5, min = 0.1, max = 50),
                            numericInput(ns("pop_nonresponse"), "Non-response Rate (%):",
                                         value = 10, min = 0, max = 100),
                            numericInput(ns("pop_design_effect"), "Design Effect:",
                                         value = 1, min = 1),
                            checkboxInput(ns("pop_fpc"), "Apply FPC?", value = FALSE),
                            actionButton(ns("pop_calculate"), "Calculate"),
                            h5("Result", style = "margin-top:10px;"),
                            verbatimTextOutput(ns("pop_result"))

                          )
                   ),

                   # Individual-level
                   column(width = 3, class = "phr-calc-col",
                          wellPanel(
                            class = "phr-calc-panel",
                            h4("Individual-level Sample Size", class = "phr-section-title"),
                            selectInput(ns("ind_indicator"), "Select Indicator:",
                                        choices = c("GAM by MUAC", "Other"),
                                        selected = "GAM by MUAC"),
                            numericInput(ns("ind_expected_prevalence"),
                                         "Expected Prevalence (%):", value = 10, min = 0, max = 100),
                            numericInput(ns("ind_precision"), "Desired Precision (%):",
                                         value = 5, min = 0.1, max = 50),
                            numericInput(ns("ind_nonresponse"), "Non-response Rate (%):",
                                         value = 10, min = 0, max = 100),
                            numericInput(ns("ind_design_effect"), "Design Effect:",
                                         value = 1, min = 1),
                            numericInput(ns("ind_avg_hh_size"), "Average Household Size:",
                                         value = 5, min = 1),
                            numericInput(ns("ind_subpop_prop"),
                                         "Proportion of Sub-population (%):", value = 100, min = 0, max = 100),
                            checkboxInput(ns("ind_fpc"), "Apply FPC?", value = FALSE),
                            actionButton(ns("ind_calculate"), "Calculate"),
                            h5("Result", style = "margin-top:10px;"),

                            tags$b("Total People"),
                            verbatimTextOutput(ns("ind_total_people")),

                            tags$b("Total Households"),
                            verbatimTextOutput(ns("ind_total_households"))
                          )
                   ),

                   # Rate-level
                   column(width = 3, class = "phr-calc-col",
                          wellPanel(
                            class = "phr-calc-panel",
                            h4("Rate Sample Size", class = "phr-section-title"),
                            selectInput(ns("rate_indicator"), "Select Indicator:",
                                        choices = c("Crude Death Rate", "Other"),
                                        selected = "Crude Death Rate"),
                            numericInput(ns("rate_expected_rate"),
                                         "Expected Death Rate:", value = 0.5, min = 0, max = 100),
                            numericInput(ns("rate_precision"),
                                         "Desired Precision:", value = 0.1, min = 0.01, max = 50),
                            numericInput(ns("rate_nonresponse"),
                                         "Non-response Rate (%):", value = 10, min = 0, max = 100),
                            numericInput(ns("rate_design_effect"),
                                         "Design Effect:", value = 1, min = 1),
                            numericInput(ns("rate_recall_days"),
                                         "Number of Recall Days:", value = 30, min = 1),
                            numericInput(ns("rate_avg_hh_size"),
                                         "Average Household Size:", value = 5, min = 1),
                            checkboxInput(ns("rate_fpc"), "Apply FPC?", value = FALSE),
                            actionButton(ns("rate_calculate"), "Calculate"),
                            h5("Result", style = "margin-top:10px;"),

                            tags$b("Total Households"),
                            verbatimTextOutput(ns("rate_total_households")),

                            tags$b("Total People"),
                            verbatimTextOutput(ns("rate_total_people")),

                            tags$b("Total Person-Time"),
                            verbatimTextOutput(ns("rate_total_person_time"))
                          )
                   ),
                   # Plan level
                   column(
                     width = 3,
                     class = "phr-calc-col",

                     wellPanel(
                       class = "phr-calc-panel",

                       h4(
                         "Data Collection Planning",
                         class = "phr-section-title"
                       ),

                       numericInput(
                         ns("sample_size_plan"),
                         "Total Sample Size",
                         value = 1,
                         min = 1
                       ),

                       numericInput(
                         ns("n_teams"),
                         "Number of Teams",
                         value = 2,
                         min = 1
                       ),

                       numericInput(
                         ns("n_enum"),
                         "Enumerators per Team",
                         value = 3,
                         min = 1
                       ),

                       numericInput(
                         ns("clusters_per_day"),
                         "Clusters per Day",
                         value = 2,
                         min = 1
                       ),

                       numericInput(
                         ns("interview_time"),
                         "Interview Time (minutes)",
                         value = 30,
                         min = 1
                       ),

                       numericInput(
                         ns("travel_time"),
                         "Travel Time (minutes)",
                         value = 30,
                         min = 0
                       ),

                       numericInput(
                         ns("rest_time"),
                         "Rest Time (minutes)",
                         value = 60,
                         min = 0
                       ),

                       textInput(
                         ns("start_time"),
                         "Start Time",
                         value = "08:00"
                       ),

                       textInput(
                         ns("end_time"),
                         "End Time",
                         value = "17:00"
                       ),

                       actionButton(
                         ns("calc_plan"),
                         "Calculate"
                       ),

                       h5(
                         "Result",
                         style = "margin-top:10px;"
                       ),

                       tags$b("Interviews / Enumerator / Day"),
                       verbatimTextOutput(ns("num_interview_per_enumday_result")),

                       tags$b("Estimated Days"),
                       verbatimTextOutput(ns("num_days_dc_result")),

                       tags$b("Recommended Cluster Size"),
                       verbatimTextOutput(ns("psu_size_result")),

                       tags$b("Recommended Clusters"),
                       verbatimTextOutput(ns("num_psu_needed_result"))
                     )
                   )

                 )
               ),


               # TAB 3: SAMPLING

               tabPanel(
                 title = "Sampling",
                 br(),

                 phrshiny::phr_actions_panel(
                   label = "Sampling Controls",
                   tags$style(HTML(
                     ".phr-act{width:100%; min-height:34px; font-size:11px; padding:4px 5px;
                        line-height:1.2; white-space:normal; color:#333; border:1px solid rgba(0,0,0,.15);}
                      .phr-act--blue{background:#d6e8fa;} .phr-act--teal{background:#d3f0ec;}
                      .phr-act--purple{background:#e6dcf5;} .phr-act--yellow{background:#fbf0c4;}
                      .phr-act--orange{background:#fde0c8;} .phr-act--green{background:#d4efd6;}
                      .phr-act--red{background:#f8d0d0;} .phr-act--grey{background:#e4e7ea;}
                      .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}"
                   )),
                   div(
                     style = "width:100%; display:grid; grid-template-columns:repeat(3, minmax(100px, 1fr)) minmax(70px, 0.6fr) repeat(3, minmax(100px, 1fr)); gap:6px; align-items:center; padding-bottom:6px;",
                     act_btn(actionButton(ns("import_frame_btn"), "Import Frame", icon = icon("file-import")), "purple"),
                     act_btn(actionButton(ns("validate_frame"), "Validate Frame", icon = icon("circle-check")), "yellow"),
                     uiOutput(ns("reserve_btn_ui")),
                     div(
                       style = "margin-bottom:-15px;",
                       numericInput(ns("n_reserves"), NULL, value = 0, min = 0, width = "100%")
                     ),
                     act_btn(actionButton(ns("draw_sample"), "Draw Sample", icon = icon("dice")), "blue"),
                     act_btn(downloadButton(ns("export_sampling"), "Export Sampling"), "orange"),
                     act_btn(actionButton(ns("complete_sampling"), "Mark Complete", icon = icon("flag-checkered")), "green")
                   )
                 ),

                 br(),

                 div(
                   class = "phr-sampling-layout",

                   # Left table
                   div(
                     class = "phr-sampling-col phr-sampling-col--table",
                     h4("Imported Sampling Frame", class = "phr-section-title"),
                     div(
                       class = "phr-table-frame",
                       rhandsontable::rHandsontableOutput(ns('sampling_frame'))
                     )
                   ),

                   # Right table
                   div(
                     class = "phr-sampling-col phr-sampling-col--table",
                     h4("Sample Results", class = "phr-section-title"),
                     div(
                       class = "phr-table-frame",
                       rhandsontable::rHandsontableOutput(ns('sample_results'))
                     )
                   )
                 )
               )
             )
      ),


      # RIGHT SIDE (1/4 WIDTH): Always Visible Table

      column(width = 3, style = "min-width: 300px;",
             h4("Sample Table", style = "font-size:14px;"),

             fluidRow(
               column(
                 6,
                 selectInput(
                   ns("remove_target"),
                   "Select Population:",
                   choices = NULL,
                   width = "100%"
                 )
               ),
               column(
                 6,
                 br(),
                 actionButton(
                   ns("remove_sample"),
                   "Remove Row",
                   class = "btn-danger btn-sm",
                   width = "100%"
                 )
               )
             ),

             div(
               style = "max-height: 800px; overflow-y: auto;",
               rhandsontable::rHandsontableOutput(ns("samples_table"))
             )
      )
    )
  )
}

#' planning_sample_size Server Functions
#'
#' @noRd
mod_planning_sample_size_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    protocol_r <- phrshiny::phr_get_module_reactive("protocol", session)

    # INITIALIZATION

    updating_dropdown <- reactiveVal(FALSE)  # new flag to prevent re-entry loops

    # Initialize master data frame with all fields

    samples <- reactive({
      obj <- protocol_r()

      obj$get(
        field = "sample_object",
        member = "sample_table"
      )
    })

    # samples <- reactive({
    #   protocol_r()$get(field = "sample_object", member = "sample_table")
    # })

    sampling_frame_data <- reactive({
      protocol_r()$get(field = "sampling_frame", member = "..log_df")
    })

    sample_results_data <- reactive({
      protocol_r()$get(field = "sampling_frame", member = "drawn_sample_full")
    })

    pop_sample_size <- reactiveVal(NULL)

    ind_sample_size <- reactiveVal(NULL)

    rate_sample_size <- reactiveVal(NULL)

    num_interview_per_enumday <- reactiveVal(NULL)
    num_days_dc <- reactiveVal(NULL)
    num_psu_needed <- reactiveVal(NULL)
    psu_size <- reactiveVal(NULL)

    # RENDER filtered table for display

    output$samples_table <- rhandsontable::renderRHandsontable({

      tbl <- samples()

      req(tbl, nrow(tbl) > 0)

      # Use stratum_id as column names
      stratum_names <- tbl$stratum_id

      # Remove stratum_id from data
      tbl_t <- tbl[, setdiff(names(tbl), "stratum_id"), drop = FALSE]

      # Transpose
      tbl_t <- as.data.frame(t(tbl_t), stringsAsFactors = FALSE)

      # Set column names from stratum_id
      colnames(tbl_t) <- stratum_names

      rhandsontable::rhandsontable(
        tbl_t,
        readOnly = TRUE,
        rowHeaders = rownames(tbl_t), rowHeaderWidth = 120
      )

    })

    output$pop_result <- renderText({
      req(pop_sample_size())
      format(pop_sample_size(), big.mark = ",")
    })

    # output$ind_result <- renderText({
    #   req(ind_sample_size())
    #   format(ind_sample_size(), big.mark = ",")
    # })
    #
    # output$rate_result <- renderText({
    #   req(rate_sample_size())
    #   format(rate_sample_size(), big.mark = ",")
    # })

    output$ind_total_people <- renderText({
      req(ind_sample_size())

      format(ind_sample_size()[1], big.mark = ",")
    })

    output$ind_total_households <- renderText({
      req(ind_sample_size())

      format(ind_sample_size()[2], big.mark = ",")
    })

    output$rate_total_households <- renderText({
      req(rate_sample_size())

      format(rate_sample_size()[1], big.mark = ",")
    })

    output$rate_total_people <- renderText({
      req(rate_sample_size())

      format(rate_sample_size()[2], big.mark = ",")
    })

    output$rate_total_person_time <- renderText({
      req(rate_sample_size())

      format(rate_sample_size()[3], big.mark = ",")
    })

    output$num_interview_per_enumday_result <- renderText({
      req(num_interview_per_enumday())
      format(num_interview_per_enumday(), big.mark = ",")
    })
    output$num_days_dc_result <- renderText({
      req(num_days_dc())
      format(num_days_dc(), big.mark = ",")
    })
    output$num_psu_needed_result <- renderText({
      req(num_psu_needed())
      format(num_psu_needed(), big.mark = ",")
    })
    output$psu_size_result <- renderText({
      req(psu_size())
      format(psu_size(), big.mark = ",")
    })

    # ▶️ OUTPUT - SAMPLING FRAME ####
    output$sampling_frame <- rhandsontable::renderRHandsontable({

      df <- sampling_frame_data()
      if (is.null(df)) return(NULL)

      rhandsontable::rhandsontable(
        df,
        rowHeaders = NULL,
        width = "100%",
        height = 500
      ) |>
        rhandsontable::hot_cols(
          columnSorting = TRUE,
          stretchH = "all"
        )
    })

    # ▶️ OUTPUT - SAMPLE STRATUM TABLE ####
    output$sample_results <- rhandsontable::renderRHandsontable({

      cat("\nRendering sample_results\n")

      df <- sample_results_data()
      if (is.null(df)) {
        cat("sample_results received NULL\n")
        return(NULL)
      }

      print(dim(df))

      rhandsontable::rhandsontable(
        df,
        rowHeaders = NULL,
        width = "100%",
        height = 500,
        readOnly = TRUE   # ← prevents direct editing by user
      ) |>
        rhandsontable::hot_cols(
          columnSorting = TRUE,
          stretchH = "all"
        )
    })

    # ▶️ OBSERVE - ADD SAMPLE BUTTON ####

    observeEvent(input$add_sample, {
      phrutils::phr_try({

        protocol_r()$call(
          field = "sample_object",
          member = "add_stratum",

          # Core stratum information
          stratum_id = input$population_name,
          stratum_name = input$population_name,
          population_size = input$total_population,
          total_households = input$total_households,

          # Sampling design
          sampling_method_site = input$sampling_method_site,
          sampling_method_hh = input$sampling_method_hh,

          # n_psu = NA_real_,
          # cluster_size = NA_real_,
          n_sites = input$n_sites,

          # Survey planning
          teams = if ("plan" %in% input$sample_to_add) input$n_teams else NA_real_,
          avg_interview_time = if ("plan" %in% input$sample_to_add) input$interview_time else NA_real_,
          clusters_per_day = if ("plan" %in% input$sample_to_add) input$clusters_per_day else NA_real_,
          enumerators_per_team = if ("plan" %in% input$sample_to_add) input$n_enum else NA_real_,
          avg_rest_time = if ("plan" %in% input$sample_to_add) input$rest_time else NA_real_,
          avg_travel_time = if ("plan" %in% input$sample_to_add) input$travel_time else NA_real_,
          start_time = if ("plan" %in% input$sample_to_add) input$start_time else NA_character_,
          end_time = if ("plan" %in% input$sample_to_add) input$end_time else NA_character_,

          # # Household sample size inputs
          pop_indicator = if ("household" %in% input$sample_to_add) input$pop_indicator else "General",
          pop_expected_prevalence = if ("household" %in% input$sample_to_add) input$pop_expected_prevalence else NA_real_,
          pop_precision = if ("household" %in% input$sample_to_add) input$pop_precision else NA_real_,
          pop_nonresponse = if ("household" %in% input$sample_to_add) input$pop_nonresponse else NA_real_,
          pop_design_effect = if ("household" %in% input$sample_to_add) input$pop_design_effect else NA_real_,
          pop_fpc = if ("household" %in% input$sample_to_add) input$pop_fpc else FALSE,

          # Individual sample size inputs
          ind_indicator = if ("individual" %in% input$sample_to_add) input$ind_indicator else NA_character_,
          ind_expected_prevalence = if ("individual" %in% input$sample_to_add) input$ind_expected_prevalence else NA_real_,
          ind_precision = if ("individual" %in% input$sample_to_add) input$ind_precision else NA_real_,
          ind_nonresponse = if ("individual" %in% input$sample_to_add) input$ind_nonresponse else NA_real_,
          ind_design_effect = if ("individual" %in% input$sample_to_add) input$ind_design_effect else NA_real_,
          ind_avg_hh_size = if ("individual" %in% input$sample_to_add) input$ind_avg_hh_size else NA_real_,
          ind_subpop_prop = if ("individual" %in% input$sample_to_add) input$ind_subpop_prop else NA_real_,
          ind_fpc = if ("individual" %in% input$sample_to_add) input$ind_fpc else FALSE,

          # # Rate sample size inputs
          rate_indicator = if ("rate" %in% input$sample_to_add) input$rate_indicator else NA_character_,
          rate_expected_rate = if ("rate" %in% input$sample_to_add) input$rate_expected_rate else NA_real_,
          rate_precision = if ("rate" %in% input$sample_to_add) input$rate_precision else NA_real_,
          rate_nonresponse = if ("rate" %in% input$sample_to_add) input$rate_nonresponse else NA_real_,
          rate_design_effect = if ("rate" %in% input$sample_to_add) input$rate_design_effect else NA_real_,
          rate_recall_days = if ("rate" %in% input$sample_to_add) input$rate_recall_days else NA_real_,
          rate_avg_hh_size = if ("rate" %in% input$sample_to_add) input$rate_avg_hh_size else NA_real_,
          rate_fpc = if ("rate" %in% input$sample_to_add) input$rate_fpc else FALSE
        )

        protocol_r()$call(
          field = "sample_object",
          member = "calculate_sample_sizes"
        )

        phrshiny::phr_touch_module(module_name = "protocol", session = session)

        phrutils::phr_message("New sample added successfully.", origin = "Sample Module: Add Sample")

      }, on_error = "warn")
    })


    # ▶️ OBSERVE - UPDATE POPULATION DROPDOWN ####

    # ---- Sync remove_target dropdown with samples()
    observeEvent(samples(), {
      phrutils::phr_try({

        # 1️⃣ VALIDATION

        result <- phrutils::phr_try_step({
          if (isTRUE(updating_dropdown())) return()
        updating_dropdown(TRUE)
        on.exit(updating_dropdown(FALSE), add = TRUE)

        tbl <- samples()
        if (is.null(tbl) || nrow(tbl) == 0) return(NULL)
        }, step = "mod_planning_sample_size_server/unknown/Validation")
        if (phrutils::phr_failed(result)) return(result)

        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({
          choices <- unique(tbl$stratum_id)
        sel <- input$remove_target
        if (!sel %in% choices) sel <- tail(choices, 1)

        updateSelectInput(
          session,
          "remove_target",
          choices = choices,
          selected = sel
        )
        }, step = "mod_planning_sample_size_server/unknown/Core Logic")
        if (phrutils::phr_failed(result)) return(result)


},
      on_error = "warn",
      origin = phrutils::phr_txt("Remove Target Dropdown Sync"),
      hint = phrutils::phr_txt("Check reactive samples() or input bindings if this fails.")
      )
    },
    ignoreInit = FALSE)


    # ▶️ OBSERVE - REMOVE SAMPLE BUTTON ####

    observeEvent(input$remove_sample, {
      phrutils::phr_try({

        # 1️⃣ VALIDATION ----

        result <- phrutils::phr_try_step({
          current <- samples()
        if (is.null(current) || !nrow(current)) {
          phrutils::phr_warning("No rows to remove.",
                        origin = "Sample Module: Remove Sample",
                        hint = "Add a population first.")
          return(NULL)
        }

        target <- trimws(input$remove_target %||% "")
        if (target == "") {
          phrutils::phr_warning("No population selected to remove.",
                        origin = "Sample Module: Remove Sample",
                        hint = "Choose a population name from the dropdown.")
          return(NULL)
        }
        }, step = "mod_planning_sample_size_server/observeEvent_remove_sample/Validation")
        if (phrutils::phr_failed(result)) return(result)

        # 2️⃣ CORE LOGIC####

        result <- phrutils::phr_try_step({

          protocol_r()$call(
            field = "sample_object",
            member = "remove_stratum",
            strata_name = input$remove_target
          )

          phrshiny::phr_touch_module(module_name = "protocol", session = session)

        }, step = "mod_planning_sample_size_server/observeEvent_remove_sample/Core Logic")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Sample Module: Remove Sample"),
      hint   = phrutils::phr_txt("Check reactive sample frame or dropdown value if this fails.")
      )
    })


    # ▶️ OBSERVE - DESIGN EFFECT BLOCK ####

    # ---- Update Design Effect Field State based on Sampling Method
    observeEvent(input$sampling_method_site, {
      phrutils::phr_try({

        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({
          if (input$sampling_method_site == "cluster") {
          shinyjs::enable(ns("pop_design_effect"))
          shinyjs::enable(ns("ind_design_effect"))
          shinyjs::enable(ns("rate_design_effect"))
          shinyjs::runjs(sprintf(
            "$('#%s, #%s, #%s').prop('readonly', false);",
            ns('pop_design_effect'),
            ns('ind_design_effect'),
            ns('rate_design_effect')
          ))

        } else if (input$sampling_method_site == "simple_random_even" |
                   input$sampling_method_site == "simple_random_proportional" |
                   input$sampling_method_site == "systematic_even" |
                   input$sampling_method_site == "systematic_proportional" |
                   input$sampling_method_site == "proportional" |
                   input$sampling_method_site == "purposive") {
          shinyjs::disable(ns("pop_design_effect"))
          shinyjs::disable(ns("ind_design_effect"))
          shinyjs::disable(ns("rate_design_effect"))
          shinyjs::runjs(sprintf(
            "$('#%s, #%s, #%s').prop('readonly', true);",
            ns('pop_design_effect'),
            ns('ind_design_effect'),
            ns('rate_design_effect')
          ))
        }
        }, step = "mod_planning_sample_size_server/observeEvent_sampling_method/Core Logic")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Sample Module: Sampling Method Change"),
      hint = phrutils::phr_txt("Verify shinyjs bindings or ns() IDs if this fails.")
      )
    })

    observeEvent(input$calculate_all, {

      protocol_r()$call(
        field = "sample_object",
        member = "calculate_sample_sizes"
      )

      phrshiny::phr_touch_module(module_name = "protocol", session = session)

    })

    # ▶️ OBSERVE - CALCULATE HOUSEHOLD SAMPLE ####
    observeEvent(input$pop_calculate, {
      phrutils::phr_try({

        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({

          if(input$sampling_method_site == "simple_random_even" |
             input$sampling_method_site == "simple_random_proportional" |
             input$sampling_method_site == "systematic_even" |
             input$sampling_method_site == "systematic_proportional" |
             input$sampling_method_site == "purposive" |
             input$sampling_method_site == "proportional" ) {
            sample_design <- "simple_random"
          } else if(input$sampling_method_site == "cluster") {
            sample_design <- "cluster"
          } else {
            phrutils::phr_warning(message = "Inappropriate sampling design chosen. Stopping operation")
          }

          sample_n <- phr::calculate_sample_size_general(
            expected_proportion = input$pop_expected_prevalence,
            desired_precision = input$pop_precision,
            non_response_rate = input$pop_nonresponse,
            design = sample_design,
            design_effect = input$pop_design_effect,
            fpc = input$pop_fpc,
            total_population = input$total_population,
            number_clusters = NULL,
            confidence_level = 0.95
          )

          pop_sample_size(sample_n)

        # --- Future: Store result in session state ---
        # session$userData$project$sample$household <- sample
        }, step = "mod_planning_sample_size_server/observeEvent_pop_calculate/Core Logic")
        if (phrutils::phr_failed(result)) return(result)

      }, on_error = "warn",
      origin = phrutils::phr_txt("Planning: Household Sample"),
      hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails.")
      )
    })


    # ▶️ OBSERVE - CALCULATE INDIVIDUAL SAMPLE ####
    observeEvent(input$ind_calculate, {
      phrutils::phr_try({

        if(input$sampling_method_site == "simple_random_even" |
           input$sampling_method_site == "simple_random_proportional" |
           input$sampling_method_site == "systematic_even" |
           input$sampling_method_site == "systematic_proportional" |
           input$sampling_method_site == "purposive" |
           input$sampling_method_site == "proportional" ) {
          sample_design <- "simple_random"
        } else if(input$sampling_method_site == "cluster") {
          sample_design <- "cluster"
        } else {
          phrutils::phr_warning(message = "Inappropriate sampling design chosen. Stopping operation")
        }

        sample_n <- phr::calculate_sample_size_individual(
          expected_proportion = input$ind_expected_prevalence,
          desired_precision = input$ind_precision,
          non_response_rate = input$ind_nonresponse,
          design = sample_design,
          design_effect = input$ind_design_effect,
          fpc = input$ind_fpc,
          average_household_size = input$ind_avg_hh_size,
          sub_population_percent = input$ind_subpop_prop,
          total_population = input$total_population,
          num_clusters = NULL,
          confidence_level = 0.95
        )

        ind_sample_size(sample_n)

      }, on_error = "warn",
      origin = phrutils::phr_txt("Planning: Individual Sample"),
      hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails.")
      )
    })


    # ▶️ OBSERVE - CALCULATE RATE SAMPLE ####
    observeEvent(input$rate_calculate, {
      phrutils::phr_try({

        if(input$sampling_method_site == "simple_random_even" |
           input$sampling_method_site == "simple_random_proportional" |
           input$sampling_method_site == "systematic_even" |
           input$sampling_method_site == "systematic_proportional" |
           input$sampling_method_site == "purposive" |
           input$sampling_method_site == "proportional" ) {
          sample_design <- "simple_random"
        } else if(input$sampling_method_site == "cluster") {
          sample_design <- "cluster"
        } else {
          phrutils::phr_warning(message = "Inappropriate sampling design chosen. Stopping operation")
        }

        sample_n <- phr::calculate_sample_size_rate(
          expected_rate = input$rate_expected_rate,
          desired_precision = input$rate_precision,
          non_response_rate = input$rate_nonresponse,
          design = sample_design,
          design_effect = input$rate_design_effect,
          number_clusters = NULL,
          recall_days = input$rate_recall_days,
          average_household_size = input$rate_avg_hh_size,
          fpc = input$rate_fpc,
          total_population = input$total_population,
          confidence_level = 0.95,
          multiplier = 10000
        )

        rate_sample_size(sample_n)

}, on_error = "warn",
      origin = phrutils::phr_txt("Planning: Mortality Sample"),
      hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails.")
      )
    })

    # ▶️ OBSERVE - CALCULATE PLAN ####
    observeEvent(input$calc_plan, {
      phrutils::phr_try({

        if(input$sampling_method_site == "simple_random_even" |
           input$sampling_method_site == "simple_random_proportional" |
           input$sampling_method_site == "systematic_even" |
           input$sampling_method_site == "systematic_proportional" |
           input$sampling_method_site == "purposive" |
           input$sampling_method_site == "proportional" ) {
          sample_design <- "simple_random"
        } else if(input$sampling_method_site == "cluster") {
          sample_design <- "cluster"
        } else {
          phrutils::phr_warning(message = "Inappropriate sampling design chosen. Stopping operation")
        }

        plan_result <- phr::estimate_field_plan(
          sample_design = sample_design,
          number_of_teams = input$n_teams,
          enumerators_per_team = input$n_enum,
          number_of_psu_per_team_per_day = input$clusters_per_day,
          start_time = input$start_time,
          end_time = input$end_time,
          average_interview_time = input$interview_time,
          average_travel_time = input$travel_time,
          average_rest_time = input$rest_time,
          total_sample_size = NULL
        )

        num_interview_per_enumday(plan_result[["num_interview_per_enum_per_day"]])
        num_days_dc(plan_result[["num_days"]])

        if(sample_design == "cluster") {
          num_psu_needed(plan_result[["num_psu_needed"]])
          psu_size(plan_result[["psu_size"]])
        }

}, on_error = "warn",
      origin = phrutils::phr_txt("Planning: Survey Days"),
      hint = phrutils::phr_txt("Check time fields or numeric entries if this fails.")
      )
    })

    # ▶️ OBSERVE - IMPORT SAMPLING FRAME ####

    observeEvent(input$import_frame_btn, {
      showModal(modalDialog(
        title = "Import Sampling Frame",
        easyClose = TRUE,
        p(class = "text-muted",
          "Choose a CSV or Excel file with columns stratum, psu, population_size and inclusion."),
        fileInput(ns("import_frame"), label = NULL, accept = c(".csv", ".xlsx", ".xls"), width = "100%"),
        footer = modalButton("Cancel")
      ))
    })

    observeEvent(input$import_frame, {

      phrutils::phr_try({

        req(input$import_frame)

        file_path <- input$import_frame$datapath
        file_ext  <- tolower(tools::file_ext(input$import_frame$name))

        imported_df <- switch(
          file_ext,
          csv = read.csv(
            file_path,
            stringsAsFactors = FALSE
          ),
          xlsx = as.data.frame(
            readxl::read_excel(file_path)
          ),
          xls = as.data.frame(
            readxl::read_excel(file_path)
          ),
          stop("Unsupported file type.")
        ) |>
          dplyr::mutate(
            inclusion = ifelse(inclusion == "False", FALSE, TRUE))

        # Check required columns
        required_cols <- c(
          "stratum",
          "psu",
          "population_size",
          "inclusion"
        )

        missing_cols <- setdiff(required_cols, names(imported_df))

        if (length(missing_cols) > 0) {
          phrutils::phr_warning(
            sprintf(
              "Missing required columns: %s",
              paste(missing_cols, collapse = ", ")
            )
          )
          return()
        }

        # Optional columns must be NA_real_ if present
        for (col in c("sampled_psu", "allocated_sample")) {
          if (col %in% names(imported_df)) {
            imported_df[[col]] <- NA_real_
          }
        }

        # ---- Coerce required column types

        imported_df$stratum <- as.character(imported_df$stratum)
        imported_df$psu <- as.character(imported_df$psu)

        imported_df$population_size <- suppressWarnings(
          as.numeric(imported_df$population_size)
        )

        imported_df$inclusion <- dplyr::case_when(
          imported_df$inclusion %in% c(TRUE, "TRUE", "true", 1, "1") ~ TRUE,
          imported_df$inclusion %in% c(FALSE, "FALSE", "false", 0, "0") ~ FALSE,
          TRUE ~ NA
        )

        # if (any(is.na(imported_df$inclusion))) {
        #   phrutils::phr_warning(
        #     "Some values in 'inclusion' could not be converted to logical (TRUE/FALSE)."
        #   )
        #   return()
        # }

        # ---- Validate coercion results

        bad_population_size <- !is.na(imported_df$population_size) &
          !is.finite(imported_df$population_size)

        if (any(bad_population_size)) {
          phrutils::phr_warning(
            "Invalid values detected in 'population_size'. Values could not be converted to numeric."
          )
          return()
        }

        bad_inclusion <- !is.na(imported_df$inclusion) &
          !imported_df$inclusion %in% c(TRUE, FALSE)

        if (any(bad_inclusion)) {
          phrutils::phr_warning(
            "Invalid values detected in 'inclusion'. Values must be coercible to TRUE/FALSE."
          )
          return()
        }

        protocol_r()$set(
          field = "sampling_frame",
          member = "..log_df",
          value = imported_df
        )

        phrshiny::phr_touch_module(
          module_name = "protocol",
          session = session
        )

      },
      on_error = "warn",
      origin = "Sample Module: Import Sampling Frame",
      hint = "Verify file format and sampling frame structure."
      )

      removeModal()

    })



    # ▶️ OBSERVE - RESERVE CLUSTER TOGGLE ####
    reserves_on <- reactiveVal(FALSE)

    observeEvent(input$toggle_reserves, {
      reserves_on(!isTRUE(reserves_on()))
    })

    output$reserve_btn_ui <- renderUI({
      on <- isTRUE(reserves_on())
      tagAppendAttributes(
        actionButton(
          ns("toggle_reserves"),
          if (on) "Reserve Clusters: On" else "Reserve Clusters: Off",
          icon = icon(if (on) "toggle-on" else "toggle-off")
        ),
        class = paste("phr-act", if (on) "phr-act--teal" else "phr-act--grey")
      )
    })

    observe({
      shinyjs::toggleState("n_reserves", condition = isTRUE(reserves_on()))
    })

    # ▶️ OBSERVE - EXPORT SAMPLING ####
    output$export_sampling <- downloadHandler(
      filename = function() paste0("sampling_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        get_member <- function(m) {
          x <- tryCatch(protocol_r()$get(field = "sampling_frame", member = m), error = function(e) NULL)
          if (is.data.frame(x)) x else data.frame()
        }
        writexl::write_xlsx(
          list(
            SamplingFrame = get_member("..log_df"),
            DrawnSample = get_member("drawn_sample"),
            DrawnSampleFull = get_member("drawn_sample_full")
          ),
          path = file
        )
      }
    )

    # ▶️ OBSERVE - VALIDATE SAMPLING FRAME ####
    observeEvent(input$validate_frame, {
      res <- tryCatch(
        protocol_r()$call(field = "sampling_frame", member = "validate"),
        error = function(e) e
      )
      failed <- inherits(res, "error") || isFALSE(res) ||
        isTRUE(tryCatch(phrutils::phr_failed(res), error = function(e) FALSE))
      if (failed) {
        msg <- if (inherits(res, "error")) conditionMessage(res) else
          phrutils::phr_txt("the sampling frame is not valid, see the log.")
        showNotification(paste0(phrutils::phr_txt("Validate"), ": ", msg),
                         type = "error", duration = 15)
      } else {
        showNotification(
          paste0(phrutils::phr_txt("Validate"), ": ", phrutils::phr_txt("sampling frame is valid")),
          type = "message")
      }
      phrshiny::phr_touch_module(module_name = "protocol", session = session)
    })

    # ▶️ OBSERVE - MARK COMPLETE ####
    size_complete <- iphra_planning_complete_rv(session, "size")
    sampling_complete <- iphra_planning_complete_rv(session, "sampling")

    observeEvent(input$complete_size, {
      size_complete(!isTRUE(size_complete()))
    })
    observeEvent(input$complete_sampling, {
      sampling_complete(!isTRUE(sampling_complete()))
    })

    observe({
      done <- isTRUE(size_complete())
      updateActionButton(
        session, "complete_size",
        label = if (done) "Mark Incomplete" else "Mark Complete",
        icon = icon(if (done) "rotate-left" else "flag-checkered")
      )
    })
    observe({
      done <- isTRUE(sampling_complete())
      updateActionButton(
        session, "complete_sampling",
        label = if (done) "Mark Incomplete" else "Mark Complete",
        icon = icon(if (done) "rotate-left" else "flag-checkered")
      )
    })

    # ▶️ OBSERVE - DRAW SAMPLE ####
    observeEvent(input$draw_sample, {

      phrutils::phr_try({

        protocol_r()$call(
          field = "sampling_frame",
          member = "draw_sample",
          strata_table = protocol_r()$get(field = "sample_object", member = "sample_table"),
          seed = 987
        )

        "SUCCESS"

      },
      on_error = "warn",
      origin = "Sample Module: Draw Sample",
      hint = "Check sampling paramaters."
      )


    })


    # ▶️ OBSERVE - SAMPLING FRAME EDIT DETECTION ####

    observeEvent(input$sampling_frame, {
      phrutils::phr_try({

        updated_frame <- rhandsontable::hot_to_r(input$sampling_frame)

        protocol_r()$set(
          field = "sampling_frame",
          member = "..log_df",
          value = updated_frame)

        phrshiny::phr_touch_module(
          module_name = "protocol",
          session = session
          )
        },
      on_error = "warn",
      origin = phrutils::phr_txt("Sample Module: Sampling Frame Update"),
      hint   = phrutils::phr_txt("Ensure rhandsontable input is correctly bound or re-rendered if updates fail.")
      )
    })

  })
}

## To be copied in the UI
# mod_planning_sample_size_ui("planning_sample_size_1")

## To be copied in the server
# mod_planning_sample_size_server("planning_sample_size_1")
