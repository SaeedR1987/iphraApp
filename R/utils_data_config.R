#' IPHRA configuration of the generic data modules
#'
#' The household tool is a shared Excel file whose sheets are the household
#' dataset and its linked individual-level datasets; every other tool is a
#' single generic `Data` dataset.
#' @noRd
iphra_data_config <- function() {
  hh_slot <- function(key, label, class, link, pattern) {
    list(key = key, label = label, class = class, link = link, pattern = pattern)
  }
  defs <- iphra_tool_definitions()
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
