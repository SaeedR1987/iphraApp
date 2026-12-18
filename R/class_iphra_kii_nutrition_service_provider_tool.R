#' @title IPHRAKIINutritionServiceProviderTool R6 Class
#' @description
#' IPHRA nutrition service provider key informant tool
#' (\code{tool_kii_nutrition_service_provider_iphra_v2.xlsx}). Extends
#' \code{phr::KeyInformantTool} and stores the indicator codes mapped as Core for
#' \code{kii_nut_facility} in \code{..presets$core}.
#'
#' @importFrom R6 R6Class
#' @export
IPHRAKIINutritionServiceProviderTool <- R6::R6Class(
  "IPHRAKIINutritionServiceProviderTool",
  inherit = phr::KeyInformantTool,
  public = list(
    #' @description Initialize the tool and set its \code{core} preset.
    #' @param name Optional name for the tool.
    #' @param survey Optional data.frame to use as the master survey.
    #' @param choices Optional data.frame to use as the master choices.
    #' @param settings Optional data.frame to use as settings.
    #' @param ... Further arguments passed to the parent class.
    #' @return A new IPHRAKIINutritionServiceProviderTool object.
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
        value = list(core = .iphra_mapped_codes("indicator", "Core", tool = "kii_nut_facility"))
      )
      invisible(self)
    }
  )
)
