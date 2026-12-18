#' @title IPHRAKIIMarketsTool R6 Class
#' @description
#' IPHRA markets key informant tool (\code{tool_kii_markets_iphra_v2.xlsx}).
#' Extends \code{phr::KeyInformantTool} and stores the indicator codes mapped as
#' Core for \code{kii_market} in \code{..presets$core}.
#'
#' @importFrom R6 R6Class
#' @export
IPHRAKIIMarketsTool <- R6::R6Class(
  "IPHRAKIIMarketsTool",
  inherit = phr::KeyInformantTool,
  public = list(
    #' @description Initialize the tool and set its \code{core} preset.
    #' @param name Optional name for the tool.
    #' @param survey Optional data.frame to use as the master survey.
    #' @param choices Optional data.frame to use as the master choices.
    #' @param settings Optional data.frame to use as settings.
    #' @param ... Further arguments passed to the parent class.
    #' @return A new IPHRAKIIMarketsTool object.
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
        value = list(core = .iphra_mapped_codes("indicator", "Core", tool = "kii_market"))
      )
      invisible(self)
    }
  )
)
