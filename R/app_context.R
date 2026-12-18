# ==============================================================================
# app_context.R -- EVERYTHING that makes this app "IPHRA"
# ==============================================================================
#
# This is the one file to read (and edit) to understand how iphraApp turns the
# generic building blocks in `phrshiny` / `phr` / `phrutils` into a specific
# application. It is the model for the template shipped with phrshiny
# (`inst/templates/app_context_template.R`): copy it as the starting point of a
# new application, replace the IPHRA values section by section, and leave the
# rest of the app (`app_ui.R`, `app_server.R`, ...) as thin wiring.
#
# HOW THE PIECES FIT
#   phr        R6 classes: protocols, tools, sampling, analysis, calculations
#   phrutils   messages, translations, error handling
#   phrshiny   generic Shiny modules + workflow engine, configured by objects
#              like the ones built below
#   iphraApp   this app: `app_ui.R` / `app_server.R` call phrshiny modules and
#              hand them the configuration defined in THIS file
#
# SECTIONS (search for the "SECTION n" markers)
#   1  Identity and branding          file extension, titles, About text
#   2  Protocol                       which phr protocol class the app uses
#   3  Tool inventory                 the data collection tools and tool tabs
#   4  Tool contextualization         choice lists, LCSI, barriers, vaccination
#   5  Data modules                   datasets, sheets, linking, wording
#   6  Goals and objectives           assessment form, timeline, audience
#   7  Workflow and status            steps, sidebar, completion flags, status
#                                     rules
#   8  Generic helpers                nothing to change
#
# APP-SPECIFIC THINGS THAT LIVE OUTSIDE THIS FILE
#   R/class_iphra_protocol.R          the protocol class itself (section 2)
#   R/app_ui.R                        menu (`iphra_menu_ui`), header logo
#                                     (`www/img/iphra_logo.png`), browser tab
#                                     title, tab layout, hidden save buttons
#                                     (their `filetype`/`filename`)
#   inst/app/www/                     logo and CSS overrides
#   inst/resources/translations.json  iphraApp-only translation keys
#                                     (registered in R/zzz.R `.onLoad`)
#   DESCRIPTION / inst/golem-config.yml   package name (keep = `app_package`)
#   (api_requirements in app_context(), section 1)
#
# CHECKLIST FOR A NEW APPLICATION
#   1. Edit section 1. The function names in this file (`app_context()`,
#      `app_workflow()`, `app_tool_definitions()`, ...) are a STANDARD
#      interface used by app_ui.R / app_server.R: keep the names, change only
#      what they return. No search-and-replace is needed.
#   2. Create or choose your protocol class (section 2).
#   3. List your tools (section 3) and their contextualization (section 4).
#   4. Describe your datasets (section 5) and the goals form (section 6).
#   5. Define the workflow steps and their status rules (section 7).
#   6. Put any new wording in `inst/resources/translations.json`.
# ==============================================================================


# ==============================================================================
# SECTION 1 -- Identity and branding
# ==============================================================================
# Used by: app_server.R (title, About dialog, log file names, session set-up,
# project file extension / version) and app_ui.R (project file extension).
#
# To adapt:
#   * `file_ext`       extension of saved project files (no dot); used by the
#                      save dialog and the Open Project file input.
#   * `file_version`   on-disk format version; bump on a breaking change.
#   * `api_requirements` / `api_init_checks`  what the app needs from phr,
#                      phrutils, ...: exports that must exist and constructor
#                      arguments that must be accepted. Checked at start-up by
#                      `phrshiny::phr_check_api()`; add every function you call.
#   * `theme`          `css`: your stylesheet(s), loaded after phrshiny's; `vars`:
#                      design-token overrides (see ?phrshiny::phr_use_assets).
#   * `app_package`    must equal the package name in DESCRIPTION.
#   * `title`          translatable header text (add it to translations.json).
#   * `about`          function returning the UI shown by Help > About.
#   * `settings`       named list of extra app-wide settings kept in the session
#                      and project files (may be empty).
#   * `livelihoods`    optional (NULL to disable). `default_mapping`: data frame
#                      of `variable` (data column names, e.g. LCSI items),
#                      optional `dataset` and `value` (NA = any dataset / the
#                      whole variable) and `category`; `categories`: allowed
#                      category names. Users edit it in Settings > Customize
#                      Livelihoods; read/written with `phrshiny::phr_*_livelihoods_
#                      mapping()`.
app_context <- function() {
  list(
    file_ext = "iphra",
    file_version = "2.0.0",
    theme = list(
      css = "www/css/app-theme.css",  # app-specific styling, loaded after phrshiny's
      vars = list()                   # token overrides, e.g. list(primary = "#1B5E9A")
    ),
    api_requirements = list(
      phr = c(
        "SurveyProtocol", "HouseholdTool", "KeyInformantTool", "ObservationTool",
        "calculate_sample_size_general", "calculate_sample_size_individual",
        "calculate_sample_size_rate", "estimate_field_plan"
      ),
      phrutils = c(
        "phr_txt", "phr_load_translations", "set_phr_language", "phr_message",
        "phr_warning", "phr_error", "phr_assert", "phr_try", "phr_try_step"
      )
    ),
    api_init_checks = list(
      list(package = "phr", class = "SurveyProtocol",
           args = c("assessment_title", "country_name", "month_year",
                    "framework_type"))
    ),
    app_package = "iphraApp",
    app_label = "iphraApp",
    project_name = "IPHRA",
    title = "Integrated Public Health Rapid Assessment (IPHRA) App",
    log_prefix = "iphra_logs_",
    about_title = "About IPHRA",
    about = function() {
      shiny::tagList(
        shiny::h3("IPHRA - Integrated Public Health Risk Assessment"),
        shiny::p(phrutils::phr_txt("Version: 0.0.0.9000")),
        shiny::p(phrutils::phr_txt("A Shiny application for conducting Integrated Public Health Risk Assessments.")),
        shiny::hr(),
        shiny::p(shiny::tags$strong(phrutils::phr_txt("Author:")), " Saeed Rahman"),
        shiny::p(shiny::tags$strong(phrutils::phr_txt("License:")), " CC BY 4.0"),
        shiny::hr(),
        shiny::p(phrutils::phr_txt("Provides tools for survey design, data collection monitoring, quality assurance, data cleaning, analysis, and reporting for multi-sectoral humanitarian health assessments."))
      )
    },
    settings = function() list(),
    livelihoods = list(
      default_mapping = data.frame(
        variable = c(
          "fsl_lcsi_stress1", "fsl_lcsi_stress2", "fsl_lcsi_stress3", "fsl_lcsi_stress4",
          "fsl_lcsi_crisis1", "fsl_lcsi_crisis2", "fsl_lcsi_crisis3",
          "fsl_lcsi_emergency1", "fsl_lcsi_emergency2", "fsl_lcsi_emergency3"
        ),
        category = "none",
        stringsAsFactors = FALSE
      ),
      categories = c("livestock", "agriculture", "child-related", "asset-selling", "none")
    ),
    new_protocol = function() app_new_protocol(),
    new_report = function(protocol = NULL) IPHRAReport$new(protocol = protocol)
  )
}


# ==============================================================================
# SECTION 2 -- Protocol
# ==============================================================================
# The protocol is the central phr object of a session (metadata, framework,
# tools, sampling). IPHRA extends `phr::SurveyProtocol` in
# R/class_iphra_protocol.R. A new app can use `phr::SurveyProtocol` directly or
# subclass it, then change this factory. It is registered under the session
# module key "protocol", which the phrshiny modules look up by name.
app_new_protocol <- function() {
  IPHRAProtocol$new(
    assessment_title = "IPHRA",
    country_name = "TBD",
    month_year = "2026-01-01"
  )
}


# ==============================================================================
# SECTION 3 -- Tool inventory
# ==============================================================================
# Two lists that must stay in sync with the protocol's allowable tools
# (`IPHRAProtocol$get_allowable_tools()`).
#
# `app_tool_definitions()`
#   One entry per tool: `name` (the tool role/id stored in the protocol),
#   `label` (display name) and `code` (short prefix for sheet/file names).
#   Consumed by the tools master/preview modules, the data modules (section 5)
#   and the workflow status table (section 7).
#
# `app_tool_picker_specs()`
#   One row per tool tab shown under "Tools": `id` (module id), `role` (tool
#   name above), `present_field` (the protocol flag saying the tool is
#   selected), `bank_tool` (indicator-bank tool key) and `tab_label`
#   (translatable tab title). Consumed by `phrshiny::mod_phr_tool_picker_*`.
#
# To adapt: edit/remove/add rows; every `name`/`role` must be a tool your
# protocol knows about.
app_tool_definitions <- function() {
  list(
    list(name = "tool_household_iphra_v2",                     label = "Household",                       code = "household"),
    list(name = "tool_kii_community_iphra_v2",                 label = "Community KII",                   code = "kii_community"),
    list(name = "tool_obs_community_iphra_v2",                 label = "Community Observation",           code = "obs_community"),
    list(name = "tool_kii_fsl_service_provider_iphra_v2",      label = "FSL Service Provider KII",        code = "kii_fsl"),
    list(name = "tool_kii_markets_iphra_v2",                   label = "Markets KII",                     code = "kii_markets"),
    list(name = "tool_obs_crop_livestock_iphra_v1",            label = "Crop & Livestock Observation",    code = "obs_crop_livestock"),
    list(name = "tool_kii_health_service_provider_iphra_v2",   label = "Health Service Provider KII",     code = "kii_health"),
    list(name = "tool_obs_health_facility_iphra_v2",           label = "Health Facility Observation",     code = "obs_health"),
    list(name = "tool_kii_nutrition_service_provider_iphra_v2",label = "Nutrition Service Provider KII",  code = "kii_nutrition"),
    list(name = "tool_kii_wash_service_provider_iphra_v2",     label = "WASH Service Provider KII",       code = "kii_wash"),
    list(name = "tool_obs_water_point_iphra_v2",               label = "Water Point Observation",         code = "obs_water_point"),
    list(name = "tool_obs_latrine_iphra_v2",                   label = "Latrine Observation",             code = "obs_latrine")
  )
}

app_tool_picker_specs <- function() {
  s <- function(id, role, present, bank, tab) list(id = id, role = role, present_field = present, bank_tool = bank, tab_label = tab)
  list(
    s("tools_household", "tool_household_iphra_v2", ".tool_household_iphra", "household", "Household Survey"),
    s("tools_community_kii", "tool_kii_community_iphra_v2", ".tool_community_kii", "kii_community", "Community Key Informant"),
    s("tools_community_obs", "tool_obs_community_iphra_v2", ".tool_community_observation", "obs_community", "Community Observation"),
    s("tools_fsl_kii", "tool_kii_fsl_service_provider_iphra_v2", ".tool_fsl_provider_kii", "kii_fsl_provider", "FSL Provider Key Informant"),
    s("tools_market_vendor_kii", "tool_kii_markets_iphra_v2", ".tool_market_kii", "kii_market", "Market Vendor Key Informant"),
    s("tools_crop_livestock_obs", "tool_obs_crop_livestock_iphra_v1", ".tool_crops_livestock_observation", "obs_crop_livelihood", "Crop and Livestock Observation"),
    s("tools_health_kii", "tool_kii_health_service_provider_iphra_v2", ".tool_health_facility_kii", "kii_health_facility", "Health Facility Key Informant"),
    s("tools_health_obs", "tool_obs_health_facility_iphra_v2", ".tool_health_facility_observation", "obs_health_facility", "Health Facility Observation"),
    s("tools_nutrition_kii", "tool_kii_nutrition_service_provider_iphra_v2", ".tool_nutrition_facility_kii", "kii_nut_facility", "Nutrition Facility Key Informant"),
    s("tools_wash_kii", "tool_kii_wash_service_provider_iphra_v2", ".tool_wash_provider_kii", "kii_wash_provider", "WASH Provider Key Informant"),
    s("tools_water_point_obs", "tool_obs_water_point_iphra_v2", ".tool_water_point_observation", "obs_water_point", "Water Point Observation"),
    s("tools_latrine_obs", "tool_obs_latrine_iphra_v2", ".tool_latrine_observation", "obs_latrine", "Latrine Observation")
  )
}


# ==============================================================================
# SECTION 4 -- Tool contextualization (editors for the household tool)
# ==============================================================================
# Configures `phrshiny::phr_tools_editors_config()`: the choice-list, sectoral,
# barrier and vaccination editors. Each spec refers to indicator codes /
# choice-list names in the IPHRA tools; replace with your own or delete the
# arguments you do not need.
#
#   core_choice_lists   choice lists always editable, grouped (title in
#                       `core_titles`). `filter_lists` get a filter box.
#   sectoral_specs      question groups matched by a variable-name `pattern`
#                       with a `lists` choice list; `code` is the indicator
#                       code, `note` an optional help banner, `renderer` an
#                       optional JS cell renderer (here LCSI colouring).
#   barrier_specs       barrier tables: `code` = indicator code, `domains` =
#                       the barrier categories offered.
#   vaccination_specs   vaccine age eligibility: indicator `code`, age range
#                       `min`/`max` in `unit`.
#   is_household        predicate: which tool object gets these editors.
app_core_choice_lists <- function() {
  list(
    admin = c("admin1", "admin2", "admin3", "admin4", "cluster", "residency"),
    team = c("team", "enum_id")
  )
}

app_sectoral_specs <- function() {
  list(
    lcsi = list(
      title = "LCSI",
      pattern = "^fsl_lcsi_",
      names = NULL,
      lists = "coping_choice"
    )
  )
}

app_barrier_specs <- function() {
  access <- c("Physical Access", "Financial Access", "Social Access", "Other")
  list(
    health = list(
      title = "Health Barriers", code = "14801",
      domains = c(
        "Availability", "Geographic and Physical Access", "Financial Access",
        "Organizational and Information Access", "Acceptability"
      )
    ),
    fsl = list(title = "FSL Barriers", code = "11701", domains = access),
    market = list(title = "Market Barriers", code = "13501", domains = access),
    purchase = list(title = "Purchase Barriers", code = "13504", domains = access)
  )
}

app_vaccination_specs <- function() {
  list(
    measles = list(title = "Measles", code = "14704", min = 9, max = 59, unit = "months"),
    cholera = list(title = "Cholera", code = "14703", min = 2, max = 100, unit = "years")
  )
}

# JS cell renderer coloring LCSI rows by coping level (from the row's name).
app_lcsi_renderer <- function() {
  "function(instance, td, row, col, prop, value, cellProperties) {
    Handsontable.renderers.TextRenderer.apply(this, arguments);
    var n = String(instance.getDataAtCell(row, 0) || '');
    if (/_stress/.test(n)) { td.style.background = '#fff3a8'; td.style.color = '#000'; }
    else if (/_crisis/.test(n)) { td.style.background = '#f7b6b6'; td.style.color = '#000'; }
    else if (/_emergency/.test(n)) { td.style.background = '#8b0000'; td.style.color = '#fff'; }
  }"
}

app_tools_editors_config <- function() {
  lcsi_note <- shiny::div(
    class = "alert alert-warning", style = "padding:8px;",
    "For LCSI, define four stress-level, three crisis-level and three emergency-level coping behaviours.",
    shiny::tags$div(
      style = "margin-top:6px;",
      shiny::tags$span(style = "background:#fff3a8;padding:2px 6px;", "Stress"), " ",
      shiny::tags$span(style = "background:#f7b6b6;padding:2px 6px;", "Crisis"), " ",
      shiny::tags$span(style = "background:#8b0000;color:#fff;padding:2px 6px;", "Emergency")
    )
  )
  sectoral <- app_sectoral_specs()
  sectoral$lcsi$code <- "12701"
  sectoral$lcsi$note <- lcsi_note
  sectoral$lcsi$renderer <- app_lcsi_renderer()
  phrshiny::phr_tools_editors_config(
    core_lists = app_core_choice_lists(),
    core_titles = c(admin = "Admin and Strata", team = "Team and Enumerator"),
    filter_lists = c("admin1", "admin2", "admin3", "admin4", "cluster"),
    sectoral_specs = sectoral,
    barrier_specs = app_barrier_specs(),
    vaccination_specs = app_vaccination_specs(),
    is_household = function(tool) inherits(tool, "HouseholdTool")
  )
}


# ==============================================================================
# SECTION 5 -- Data modules (import, standardization, quality, cleaning)
# ==============================================================================
# Builds `phrshiny::phr_data_config()`, shared by all four data modules.
#
# In IPHRA the household tool is ONE Excel file whose sheets are the household
# dataset plus linked individual-level datasets; every other tool is a single
# generic `Data` dataset (generated from the tool list in section 3).
#
#   groups         one per tool. `shared_file = TRUE` => slots are sheets of
#                  one file. Each slot: `key`, `label`, `class` (phr data
#                  class), `link` (TRUE = linked to the parent dataset) and
#                  `pattern` (regex used to auto-match sheet names).
#   link_names     name each linked slot gets when attached to the parent.
#   link_by_self / link_by_other   key columns used to link child -> parent.
#   parent_class   class of the parent dataset.
#   uuid_patterns / link_patterns  regexes used to guess the id / link columns.
#   labels         wording that mentions the unit of analysis ("Household");
#                  change them for your own unit (e.g. "Facility").
#
# To adapt: a survey with a single flat dataset per tool needs only the
# `lapply(others, ...)` part; set `parent_class`/`link_*` to NULL-like values
# appropriate to your data.
app_data_config <- function() {
  hh_slot <- function(key, label, class, link, pattern) {
    list(key = key, label = label, class = class, link = link, pattern = pattern)
  }
  defs <- app_tool_definitions()
  others <- Filter(function(d) !identical(d$code, "household"), defs)

  groups <- c(
    list(list(
      id = "tool_household_iphra_v2", title = "Household", shared_file = TRUE,
      slots = list(
        hh_slot("household", "Household data", "HouseholdData", FALSE, "household|hh|main"),
        hh_slot("individual", "Individual / roster data", "IndividualData", TRUE, "roster|individual|member|person"),
        hh_slot("death", "Deaths (individual)", "DeathIndividualData", TRUE, "death|mortal"),
        hh_slot("health", "Health (individual)", "HealthIndividualData", TRUE, "health"),
        hh_slot("nutrition", "Nutrition (individual)", "NutritionIndividualData", TRUE, "nutri|muac|child"),
        hh_slot("woman", "Women (individual)", "WomanIndividualData", TRUE, "wom[ae]n|repro"),
        hh_slot("water", "Water containers", "WaterContainerData", TRUE, "water|container")
      )
    )),
    lapply(others, function(d) list(
      id = d$name, title = d$label,
      slots = list(hh_slot(d$code, paste(d$label, "data"), "Data", FALSE, ""))
    ))
  )

  phrshiny::phr_data_config(
    groups = groups,
    tools = defs,
    link_names = c(individual = "roster", death = "deaths", health = "health",
                   nutrition = "nutrition", woman = "women", water = "water_containers"),
    link_by_self = "uuid", link_by_other = "hh_uuid",
    parent_class = "HouseholdData",
    uuid_patterns = c("uuid", "_uuid", "person_id", "individual_id", "instanceID", "_id", "hhid", "hh_id", "id"),
    link_patterns = c("hh_uuid", "_parent_index", "parent_uuid", "_submission__uuid", "hhid", "hh_id"),
    labels = list(
      parent_data = "Household data",
      link_id = "Household identifier",
      shared_file_note = "Sheet of Household file",
      load_parent_first = "Load the Household data file first.",
      import_help = "Household datasets are sheets of one Excel file: load it, then assign a sheet to each dataset type. Rows without a file or sheet are ignored.",
      other_tab = "Other tools",
      weights_column = "Household data: matching column",
      weights_values = "Household data: unique values and counts",
      weights_no_column = "Select the matching Household data column.",
      monitor_empty_title = "No household data available",
      monitor_empty_text = "Import a Household dataset in the Data Import step to see monitoring summaries.",
      monitor_points = "Household points",
      monitor_no_gps = "No household GPS variables (gps_lat, gps_lon) are mapped in the variable map."
    )
  )
}


# ==============================================================================
# SECTION 6 -- Goals and objectives
# ==============================================================================
# Builds `phrshiny::phr_goals_config()` for the goals module. Panels:
#   * form panel(s)      `phr_goals_form_panel()` of sections of fields. Field
#                        names must match fields of your protocol metadata.
#                        Fixed goals use `locked = TRUE`; optional ones map to
#                        a protocol member via `member`.
#   * timeline panel     phases with dated milestones (ids stored as metadata).
#   * table panel        e.g. the audience/outputs matrix (columns + dropdowns).
#   goal_statements      text of the standard goals.
#   objective_presets    named sets of objective codes selectable in one click
#                        (codes refer to your objective/indicator framework).
#   complete_key         session flag set when the user marks the step complete
#                        (read by `app_goals_complete_rv`, section 7).
app_goals_config <- function() {
  fld <- phrshiny::phr_goals_field
  sec <- phrshiny::phr_goals_section
  dd <- function(name, source) list(name = name, type = "dropdown", source = source)

  general <- phrshiny::phr_goals_form_panel(
    "General Information",
    list(sec("Assessment Metadata", list(
      fld("assessment_title", "Assessment Title"),
      fld("country_name", "Country Name"),
      fld("month_year", "Month/Year"),
      fld("research_cycle_id", "Research Cycle ID"),
      fld("project_code", "Project Code"),
      fld("mandating_body", "Mandating Body"),
      fld("version_number", "Version Number", type = "numeric"),
      fld("release_date", "Release Date", type = "date")
    )))
  )

  rationale <- phrshiny::phr_goals_form_panel(
    "Rationale, Goals, Population and Geographic Scope",
    list(
      sec("Rationale for Assessment",
          list(fld("rationale", type = "textarea", maxlength = 200)),
          layout = "full", columns = 2L),
      sec("Assessment Goals", layout = "full", columns = 2L, goals = list(
        list(title = "Primary Goals", items = list(
          list(id = "goal_primary_1", value = TRUE, locked = TRUE,
               label = "1. To understand the severity of public health needs in the target population."),
          list(id = "goal_primary_2", value = TRUE, locked = TRUE,
               label = "2. To identify initial public health priorities and service gaps for response."))),
        list(title = "Secondary Goals", items = list(
          list(id = "goal_secondary_impact", value = FALSE, member = "secondary_ana_goal",
               label = "3. To inform the IMPACT acute needs analysis."))))),
      sec("Geographic Scope",
          list(fld("geographic_coverage", type = "textarea", maxlength = 200,
                   value = "The geographic coverage of the assessment includes: ")),
          layout = "full", columns = 2L),
      sec("Population and Stratification Plan", list(
        fld("type_emergency", "Type of Emergency", type = "select", multiple = TRUE,
            choices = c("Natural hazard", "Conflict", "Other")),
        fld("type_crisis", "Type of Crisis", type = "select", multiple = TRUE,
            choices = c("Sudden onset", "Slow onset", "Protracted"))),
        layout = "stacked"),
      sec(NULL, list(fld("population", "Population"), fld("stratification", "Stratification")),
          layout = "stacked")
    )
  )

  timeline <- phrshiny::phr_goals_timeline_panel(
    "Timelines and Milestones",
    list(
      list(phase = "Data Collection", milestones = list(
        list(id = "date_pilot_training", label = "Pilot Training"),
        list(id = "date_data_collection_start", label = "Data Collection Start"),
        list(id = "date_data_collection_end", label = "Data Collection End"))),
      list(phase = "Data Analysis", milestones = list(
        list(id = "date_data_analysis", label = "Data Analysis"),
        list(id = "date_data_validation", label = "Data Validation"))),
      list(phase = "Output Production", milestones = list(
        list(id = "date_preliminary_presentation", label = "Preliminary Presentation"),
        list(id = "date_outputs_validation", label = "Outputs Validation"),
        list(id = "date_outputs_publication", label = "Outputs Publication"),
        list(id = "date_final_presentation", label = "Final Presentation")))
    )
  )

  audience <- phrshiny::phr_goals_table_panel(
    "Audience, Outputs, Dissemination Plan", id = "audience_matrix",
    columns = list(
      dd("AudienceType", c("Strategic", "Coordination/Cluster", "Government Agency", "Donor",
                           "Operational Actor", "Community", "Other")),
      list(name = "Audience", type = "text"),
      dd("ExpectedOutputs", c("Preliminary Presentation", "Technical Report", "Brief",
                              "Factsheet", "Not Applicable")),
      list(name = "OutputCounts", type = "numeric"),
      dd("Dissemination", c("In-Person", "Email", "Remote Presentation", "Not Applicable")),
      dd("Access", c("Public", "Bilateral", "Restricted")),
      dd("Visibility", c("Public", "Restricted", "Not Applicable"))
    ),
    add_label = "Add Audience", remove_label = "Remove Audience"
  )

  phrshiny::phr_goals_config(
    info_panels = list(general, rationale, timeline, audience),
    goal_statements = c(
      "1. To understand the severity of public health needs in the target population.",
      "2. To identify initial public health priorities and service gaps for response."),
    objective_presets = list(Core = .iphra_mapped_codes("objective", "Core")),
    complete_key = "goals_complete"
  )
}


# ==============================================================================
# SECTION 7 -- Workflow and status
# ==============================================================================
# The workflow is the ordered list of steps in the sidebar, each with a
# traffic-light status (grey = n/a, red = not started, yellow = in progress,
# green = done) and an optional detail table. The engine is generic
# (`phrshiny::phr_workflow()` / `phr_workflow_server()`); IPHRA supplies:
#
# 7a. Completion flags -- session-wide reactiveVals that a module sets when the
#     user marks a sub-step complete and the workflow reads. Use the same
#     accessor in the module and in the status rule. Add one per new step.
#
# 7b. State evaluators -- pure functions turning protocol / dataset / analytics
#     objects into per-step state lists. They read IPHRA protocol fields
#     (`sample_object`, `sampling_frame`, `..metadata`, `framework`, ...) and
#     the hard-coded "required info" fields of the goals step
#     (`assessment_title`, `population`, `geographic_coverage`, `month_year`,
#     country). Edit these when your protocol's fields or "complete" criteria
#     differ.
#
# 7c. `app_workflow()` -- the steps (id, title, guidance, glyphicon, status
#     rule, detail table) and the sidebar layout (groups with `children`).
#     Step ids must match the `value` of the tab panels in app_ui.R. Steps
#     flagged `placeholder = TRUE` are shown but not yet implemented. Remove a
#     step by deleting it here, from the sidebar, and from app_ui.R.
#     Wording passed through `ctx$tx()` should be in the translation files.

# ---- 7a. Completion flags ----------------------------------------------------
app_planning_complete_rv <- function(session, which = c("size", "sampling")) {
  phrshiny::phr_planning_complete_rv(session, match.arg(which))
}
app_quality_complete_rv <- function(session) phrshiny::phr_quality_complete_rv(session)
app_std_complete_rv <- function(session) phrshiny::phr_std_complete_rv(session)
app_goals_complete_rv <- function(session) phrshiny::phr_session_rv(session, "goals_complete", FALSE)
app_tools_complete_rv <- function(session) phrshiny::phr_session_rv(session, "tools_complete", character(0))
app_tools_validated_rv <- function(session) phrshiny::phr_session_rv(session, "tools_validated", character(0))

# ---- 7b. State evaluators ----------------------------------------------------

# Planning and Sampling: has sample-size rows / a loaded frame / a drawn sample.
app_planning_state <- function(proto) {
  has_rows <- function(field, member) {
    x <- tryCatch(proto$get(field = field, member = member), error = function(e) NULL)
    is.data.frame(x) && nrow(x) > 0L
  }
  list(
    size_rows = has_rows("sample_object", "sample_table"),
    frame_loaded = has_rows("sampling_frame", "..log_df"),
    drawn = has_rows("sampling_frame", "drawn_sample_full")
  )
}

# Sub-step statuses ("red"/"yellow"/"green") for Sample Size and Sampling.
app_planning_substatus <- function(state, size_complete = FALSE, sampling_complete = FALSE) {
  size <- if (!isTRUE(state$size_rows)) "red" else if (isTRUE(size_complete)) "green" else "yellow"
  sampling <- if (!isTRUE(state$drawn)) "red" else if (isTRUE(sampling_complete)) "green" else "yellow"
  overall <- if (size == "green" && sampling == "green") "green"
  else if (size == "red" && sampling == "red") "red" else "yellow"
  list(size = size, sampling = sampling, overall = overall)
}

# Quantitative analysis, per analytics object: DAP (red absent, yellow present,
# green marked complete) and Analysis (red not generated, yellow generated,
# green marked complete).
app_quant_state <- function(analytics) {
  an <- analytics %||% list()
  if (!length(an)) return(list(per = list(), overall = "grey"))
  per <- lapply(an, function(obj) {
    dap <- tryCatch(obj$get(field = "..data_analysis_plan"), error = function(e) NULL)
    md <- if (is.null(dap)) NULL else phrshiny::phr_log_get(dap, "metadata")
    flag <- function(k) is.list(md) && isTRUE(md[[k]])
    df <- if (is.null(dap)) NULL else phrshiny::phr_log_get(dap, "log_df")
    has_dap <- is.data.frame(df) && nrow(df) > 0L
    res <- tryCatch(obj$get(field = "..analysis_results"), error = function(e) NULL)
    has_res <- length(res) > 0L
    list(
      dap = if (!has_dap) "red" else if (flag("dap_complete")) "green" else "yellow",
      analysis = if (!has_res) "red" else if (flag("complete")) "green" else "yellow"
    )
  })
  all_st <- unlist(per)
  overall <- if (all(all_st == "red")) "red" else if (all(all_st == "green")) "green" else "yellow"
  list(per = per, overall = overall)
}

# Data monitoring and quality, per analytics object: red = no monitoring
# tables, yellow = generated, green = marked complete (`complete` = keys).
app_quality_state <- function(datasets, analytics, complete = character(0)) {
  if (!length(datasets %||% list())) return(list(per = character(0), overall = "grey"))
  an <- analytics %||% list()
  per <- vapply(names(an), function(k) {
    m <- tryCatch(an[[k]]$tables$monitoring, error = function(e) NULL)
    if (!length(m)) "red" else if (k %in% complete) "green" else "yellow"
  }, character(1))
  overall <- if (!length(per) || all(per == "red")) "red"
  else if (all(per == "green")) "green" else "yellow"
  list(per = per, overall = overall)
}

# Tool design, per tool role: validated and indicators selected / complete.
app_tools_state <- function(proto, complete, validated) {
  roles <- tryCatch(as.character(proto$get_tool_names()), error = function(e) character(0))
  per <- lapply(roles, function(r) {
    tool <- tryCatch(proto$tools[[r]], error = function(e) NULL)
    codes <- if (is.null(tool)) character(0) else
      as.character(tryCatch(tool$get(field = "..selected_indicator_codes"), error = function(e) NULL) %||% character(0))
    codes <- codes[!is.na(codes) & nzchar(codes)]
    list(
      role = r,
      validate = if (r %in% validated) "green" else "red",
      indicators = if (!length(codes)) "red" else if (r %in% complete) "green" else "yellow"
    )
  })
  all_st <- unlist(lapply(per, function(p) c(p$validate, p$indicators)))
  overall <- if (!length(all_st) || all(all_st == "red")) "red"
  else if (all(all_st == "green")) "green" else "yellow"
  list(n = length(roles), per = per, overall = overall)
}

# Goals and objectives: list(info, info_any, primary, secondary, sources, any).
# `info_fields` below are the metadata fields required for "Assessment Info".
app_goals_state <- function(proto) {
  filled <- function(x) {
    !is.null(x) && length(x) > 0 && any(!is.na(x) & nzchar(trimws(as.character(x))))
  }
  meta <- tryCatch(proto$get(field = "..metadata"), error = function(e) NULL)
  info_fields <- c("assessment_title", "population", "geographic_coverage", "month_year")
  info <- !is.null(meta) &&
    all(vapply(info_fields, function(f) filled(meta[[f]]), logical(1))) &&
    (filled(meta$country_name) || filled(meta$country))
  info_any <- !is.null(meta) &&
    any(vapply(c(info_fields, "country_name", "country", "research_cycle_id", "rationale"),
               function(f) filled(meta[[f]]), logical(1)))
  fw <- function(m) tryCatch(proto$get(field = "framework", member = m), error = function(e) NULL)
  primary <- length(fw("primary_objectives")) > 0
  secondary <- length(fw("secondary_objectives")) > 0
  src <- fw("secondary_data_sources")
  sources <- is.data.frame(src) && nrow(src) > 0 &&
    any(!is.na(src$source) & nzchar(trimws(as.character(src$source))))
  list(info = info, info_any = info_any, primary = primary, secondary = secondary, sources = sources,
       any = info_any || primary || secondary || sources)
}

# ---- 7a. Sample size configuration --------------------------------------------

# Which sample size calculators, site/cluster and household sampling methods
# this app offers. Edit here to change the Planning > Sample Size options.
app_sample_size_config <- function() {
  calculators <- phrshiny::phr_default_sample_calculators()
  phrshiny::phr_sample_size_config(
    calculators = calculators,
    site_methods = phrshiny::phr_default_site_methods(),
    hh_methods = phrshiny::phr_default_hh_methods(),
    site_method_designs = phrshiny::phr_default_site_method_designs(),
    selected_calculators = names(calculators)
  )
}

# ---- 7c. Workflow definition -------------------------------------------------
app_workflow <- function() {
  step <- phrshiny::phr_workflow_step
  dot <- phrshiny::phr_status_dot
  tbl <- phrshiny::phr_status_table
  overall <- function(st) {
    if (!length(st) || all(st == "red")) "red" else if (all(st == "green")) "green" else "yellow"
  }
  flag <- function(o, f) isTRUE(tryCatch(o$get(field = f), error = function(e) FALSE))
  datasets <- function(ctx) ctx$module("datasets") %||% list()
  analytics <- function(ctx) ctx$module("analytics") %||% list()
  ds_cols <- function(ctx) names(datasets(ctx))

  goals_status <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return("grey")
    gs <- app_goals_state(p)
    if (!isTRUE(gs$any)) "red" else if (isTRUE(app_goals_complete_rv(ctx$session)())) "green" else "yellow"
  }
  goals_detail <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    tx <- ctx$tx
    gs <- app_goals_state(p)
    ttl <- c(red = tx("No content"), yellow = tx("Content added, not marked complete"),
             green = tx("Marked complete"))
    done <- isTRUE(app_goals_complete_rv(ctx$session)())
    st <- function(any_content) if (!any_content) "red" else if (done) "green" else "yellow"
    items <- list(
      list(tx("Assessment Info Complete"), st(gs$info_any)),
      list(tx("Primary Objectives Selected"), st(gs$primary)),
      list(tx("Secondary Objectives Selected"), st(gs$secondary)),
      list(tx("Secondary Sources Included"), st(gs$sources))
    )
    tbl(vapply(items, `[[`, "", 1),
        list(list(cells = lapply(items, function(i) dot(i[[2]], ttl[[i[[2]]]])))))
  }

  tools_st <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    app_tools_state(p, app_tools_complete_rv(ctx$session)(), app_tools_validated_rv(ctx$session)())
  }
  tools_detail <- function(ctx) {
    ts <- tools_st(ctx)
    if (is.null(ts) || !length(ts$per)) return(NULL)
    tx <- ctx$tx
    ttl_val <- c(red = tx("Not validated"), green = tx("Validated"))
    ttl_ind <- c(red = tx("No indicators selected"), yellow = tx("Indicators selected, not marked complete"),
                 green = tx("Marked complete"))
    defs <- app_tool_definitions()
    labels <- stats::setNames(vapply(defs, function(t) t$label, ""), vapply(defs, function(t) t$name, ""))
    tbl(
      vapply(ts$per, function(p) labels[[p$role]] %||% p$role, ""),
      list(
        list(label = tx("Validated"),
             cells = lapply(ts$per, function(p) dot(p$validate, ttl_val[[p$validate]]))),
        list(label = tx("Indicators Selected"),
             cells = lapply(ts$per, function(p) dot(p$indicators, ttl_ind[[p$indicators]])))
      )
    )
  }

  planning_st <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    app_planning_substatus(app_planning_state(p),
                             app_planning_complete_rv(ctx$session, "size")(),
                             app_planning_complete_rv(ctx$session, "sampling")())
  }
  planning_detail <- function(ctx) {
    ps <- planning_st(ctx)
    if (is.null(ps)) return(NULL)
    tx <- ctx$tx
    ttl <- list(
      size = c(red = tx("No samples in the Sample Table"), yellow = tx("Samples added, not marked complete"),
               green = tx("Marked complete")),
      sampling = c(red = tx("No sample drawn"), yellow = tx("Sample drawn, not marked complete"),
                   green = tx("Marked complete"))
    )
    tbl(c(tx("Sample Size"), tx("Sampling")),
        list(list(cells = list(dot(ps$size, ttl$size[[ps$size]]),
                               dot(ps$sampling, ttl$sampling[[ps$sampling]])))))
  }

  std_status <- function(ctx) {
    ds <- datasets(ctx)
    an_names <- as.character(names(analytics(ctx)))
    std_complete <- app_std_complete_rv(ctx$session)()
    std <- vapply(ds, function(o) "standardized" %in%
                    tryCatch(phrshiny::phr_available_stages(o), error = function(e) character(0)), logical(1))
    all_dots <- length(ds) > 0 && all(vapply(names(ds), function(nm) {
      flag(ds[[nm]], "..validated") && flag(ds[[nm]], "..standardized") &&
        any(startsWith(an_names, paste0(nm, " / ")))
    }, logical(1)))
    all_marked <- length(ds) > 0 && all(names(ds) %in% std_complete)
    if (all_dots || all_marked) "green" else if (!length(ds)) "grey" else if (!any(std)) "red" else "yellow"
  }
  std_detail <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return(NULL)
    tx <- ctx$tx
    an_names <- as.character(names(analytics(ctx)))
    dd <- function(ok, yes, no) dot(if (ok) "green" else "red", if (ok) tx(yes) else tx(no))
    row <- function(label, fn) list(label = label, cells = lapply(names(ds), function(nm) fn(nm, ds[[nm]])))
    tbl(names(ds), list(
      row(tx("Validation"), function(nm, o) dd(flag(o, "..validated"), "Validated", "Not validated")),
      row(tx("Standardization"), function(nm, o) dd(flag(o, "..standardized"), "Standardized", "Not standardized")),
      row(tx("Generate Analytics"), function(nm, o)
        dd(any(startsWith(an_names, paste0(nm, " / "))), "Analytics generated", "Not generated"))
    ))
  }

  quality_st <- function(ctx) {
    app_quality_state(datasets(ctx), analytics(ctx), app_quality_complete_rv(ctx$session)())
  }
  quality_detail <- function(ctx) {
    qs <- quality_st(ctx)
    tx <- ctx$tx
    ttl <- c(grey = tx("No data imported"), red = tx("Analytics and monitoring tables not generated"),
             yellow = tx("Monitoring tables generated, not marked complete"), green = tx("Marked complete"))
    keys <- names(qs$per)
    if (!length(keys)) {
      return(tbl(NULL, list(list(label = tx("Checks Reviewed"),
                                 cells = list(dot(qs$overall, ttl[[qs$overall]]))))))
    }
    tbl(keys, list(list(label = tx("Checks Reviewed"),
                        cells = lapply(keys, function(k) dot(qs$per[[k]], ttl[[qs$per[[k]]]])))),
        vertical = TRUE)
  }

  cleaning_status <- function(ctx) {
    ds <- datasets(ctx)
    st <- unlist(lapply(ds, function(o) c(phrshiny::phr_log_status(o, "cleaning"), phrshiny::phr_log_status(o, "deletion"),
                                          if (flag(o, "..cleaned")) "green" else "red")))
    if (!length(ds)) "grey" else overall(st)
  }
  cleaning_detail <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return(NULL)
    tx <- ctx$tx
    ttl <- c(red = tx("Not generated"), yellow = tx("Not marked complete"), green = tx("Marked complete"))
    log_row <- function(label, kind) list(
      label = label,
      cells = lapply(names(ds), function(nm) {
        s <- phrshiny::phr_log_status(ds[[nm]], kind)
        dot(s, ttl[[s]])
      }))
    tbl(names(ds), list(
      log_row(tx("Cleaning Log"), "cleaning"),
      log_row(tx("Deletion Log"), "deletion"),
      list(label = tx("Clean"), cells = lapply(names(ds), function(nm) {
        ok <- flag(ds[[nm]], "..cleaned")
        dot(if (ok) "green" else "red", if (ok) tx("Cleaned") else tx("Not cleaned"))
      }))
    ))
  }

  quant_status <- function(ctx) app_quant_state(analytics(ctx))
  quant_detail <- function(ctx) {
    qs <- quant_status(ctx)
    if (!length(qs$per)) return(NULL)
    tx <- ctx$tx
    ttl <- list(
      dap = c(red = tx("DAP not available"), yellow = tx("DAP available, not marked complete"),
              green = tx("Marked complete")),
      analysis = c(red = tx("Analysis not generated"), yellow = tx("Analysis generated, not marked complete"),
                   green = tx("Marked complete"))
    )
    keys <- names(qs$per)
    row <- function(label, kind) list(
      label = label,
      cells = lapply(keys, function(k) dot(qs$per[[k]][[kind]], ttl[[kind]][[qs$per[[k]][[kind]]]])))
    tbl(keys, list(row(tx("DAP Complete"), "dap"), row(tx("Analysis"), "analysis")), vertical = TRUE)
  }

  phrshiny::phr_workflow(
    steps = list(
      step("goals", "Goals and Objectives",
           "Define the assessment goals and objectives, then choose the tools to use.",
           "glyphicon-flag", status = goals_status, detail = goals_detail),
      step("tools", "Tool Design",
           "Add the data collection tools you need, then plan the sample.",
           "glyphicon-wrench",
           status = function(ctx) tools_st(ctx)$overall %||% "grey", detail = tools_detail),
      step("planning", "Planning and Sampling",
           "Plan the sample size and field days, then save from the File menu.",
           "glyphicon-calendar",
           status = function(ctx) planning_st(ctx)$overall %||% "grey", detail = planning_detail),
      step("import", "Data Import", "Import the collected data for this assessment.",
           "glyphicon-import",
           status = function(ctx) if (length(datasets(ctx))) "green" else "red"),
      step("standardization", "Data Standardization",
           "Standardize the imported data to the expected structure and variables.",
           "glyphicon-sort-by-attributes", status = std_status, detail = std_detail),
      step("quality", "Data Monitoring and Quality",
           "Monitor data collection and review data quality checks.",
           "glyphicon-check", status = function(ctx) quality_st(ctx)$overall, detail = quality_detail),
      step("cleaning", "Data Cleaning", "Clean the data and resolve quality issues.",
           "glyphicon-filter", status = cleaning_status, detail = cleaning_detail),
      step("analysis_quant", "Quantitative Data Analysis", "Analyse the quantitative data.",
           "glyphicon-stats", status = function(ctx) quant_status(ctx)$overall, detail = quant_detail),
      step("analysis_qual", "Qualitative Data Analysis", "Analyse the qualitative data.",
           "glyphicon-comment", placeholder = TRUE),
      step("analysis_integrated", "Integrated Analysis",
           "Combine quantitative and qualitative findings.",
           "glyphicon-th-large", placeholder = TRUE),
      step("reporting", "Reporting", "Prepare and export assessment reports.",
           "glyphicon-file")
    ),
    sidebar = list(
      list(value = "goals"), list(value = "tools"), list(value = "planning"),
      list(value = "import"), list(value = "standardization"),
      list(value = "quality"), list(value = "cleaning"),
      list(value = "analysis", title = "Data Analysis", icon = "glyphicon-signal",
           children = c("analysis_quant", "analysis_qual", "analysis_integrated")),
      list(value = "reporting")
    )
  )
}


# ==============================================================================
# SECTION 8 -- Generic helpers (nothing to change)
# ==============================================================================
# Null-coalescing operator used across the app.
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
