#' @title IPHRAObsHealthFacilityTool R6 Class
#' @description
#' IPHRA health facility observation tool
#' (\code{tool_obs_health_facility_iphra_v2.xlsx}). Extends
#' \code{phr::ObservationTool} and stores the indicator codes mapped as Core for
#' \code{obs_health_facility} in \code{..presets$core}.
#'
#' @importFrom R6 R6Class
#' @export
IPHRAObsHealthFacilityTool <- R6::R6Class(
  "IPHRAObsHealthFacilityTool",
  inherit = phr::ObservationTool,
  public = list(
    #' @description Initialize the tool and set its \code{core} preset.
    #' @param name Optional name for the tool.
    #' @param survey Optional data.frame to use as the master survey.
    #' @param choices Optional data.frame to use as the master choices.
    #' @param settings Optional data.frame to use as settings.
    #' @param ... Further arguments passed to the parent class.
    #' @return A new IPHRAObsHealthFacilityTool object.
    initialize = function(
      name = NULL,
      survey = NULL,
      choices = NULL,
      settings = NULL,
      ...
    ) {
      super$initialize(
        name = name,
        survey = survey,
        choices = choices,
        settings = settings,
        ...
      )
      self$set(
        field = "..presets",
        value = list(core = .iphra_mapped_codes("indicator", "Core", tool = "obs_health_facility"))
      )
      invisible(self)
    }
  )
)
