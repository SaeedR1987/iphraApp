#' IPHRA configuration of the generic goals module
#'
#' Wording, field lists, choices and presets for `phrshiny::mod_phr_goals_*()`.
#'
#' @return A `phrshiny::phr_goals_config()`.
#' @noRd
iphra_goals_config <- function() {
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
    objective_presets = list(Core = c("101", "102", "103", "104")),
    complete_key = "goals_complete"
  )
}
