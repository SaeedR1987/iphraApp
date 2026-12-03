# IPHRA tool picker specs: one row per tool, consumed by
# `phrshiny::mod_phr_tool_picker_*()` (see `app_server.R`).
iphra_tool_picker_specs <- function() {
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

# --- Allowable tools + human-readable labels ---------------------------------
#
# Kept in sync with `phr::IPHRAProtocol$new()$get_allowable_tools()`.
# `code` is a short prefix used for sheet / file names on export.
iphra_tool_definitions <- function() {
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

# Household-tool contextualization specs (passed to the generic tool editors).
iphra_core_choice_lists <- function() {
  list(
    admin = c("admin1", "admin2", "admin3", "admin4", "cluster", "residency"),
    team = c("team", "enum_id")
  )
}

iphra_sectoral_specs <- function() {
  list(
    lcsi = list(
      title = "LCSI",
      pattern = "^fsl_lcsi_",
      names = NULL,
      lists = "coping_choice"
    )
  )
}

iphra_barrier_specs <- function() {
  access <- c("Physical Access", "Financial Access", "Social Access", "Other")
  list(
    health = list(
      title = "Health Barriers", code = "14401",
      domains = c(
        "Availability", "Geographic and Physical Access", "Financial Access",
        "Organizational and Information Access", "Acceptability"
      )
    ),
    fsl = list(title = "FSL Barriers", code = "11401", domains = access),
    market = list(title = "Market Barriers", code = "13101", domains = access),
    purchase = list(title = "Purchase Barriers", code = "13104", domains = access)
  )
}

iphra_vaccination_specs <- function() {
  list(
    measles = list(title = "Measles", code = "14304", min = 9, max = 59, unit = "months"),
    cholera = list(title = "Cholera", code = "14303", min = 2, max = 100, unit = "years")
  )
}

# JS cell renderer coloring LCSI rows by coping level (from the row's name).
iphra_lcsi_renderer <- function() {
  "function(instance, td, row, col, prop, value, cellProperties) {
    Handsontable.renderers.TextRenderer.apply(this, arguments);
    var n = String(instance.getDataAtCell(row, 0) || '');
    if (/_stress/.test(n)) { td.style.background = '#fff3a8'; td.style.color = '#000'; }
    else if (/_crisis/.test(n)) { td.style.background = '#f7b6b6'; td.style.color = '#000'; }
    else if (/_emergency/.test(n)) { td.style.background = '#8b0000'; td.style.color = '#fff'; }
  }"
}

# Config for `phrshiny::phr_tools_editors_server()`.
iphra_tools_editors_config <- function() {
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
  sectoral <- iphra_sectoral_specs()
  sectoral$lcsi$code <- "12301"
  sectoral$lcsi$note <- lcsi_note
  sectoral$lcsi$renderer <- iphra_lcsi_renderer()
  phrshiny::phr_tools_editors_config(
    core_lists = iphra_core_choice_lists(),
    core_titles = c(admin = "Admin and Strata", team = "Team and Enumerator"),
    filter_lists = c("admin1", "admin2", "admin3", "admin4", "cluster"),
    sectoral_specs = sectoral,
    barrier_specs = iphra_barrier_specs(),
    vaccination_specs = iphra_vaccination_specs(),
    is_household = function(tool) inherits(tool, "HouseholdTool")
  )
}