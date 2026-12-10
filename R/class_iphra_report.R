#' IPHRAReport R6 Class
#'
#' @description
#' IPHRA-specific report. Extends \code{\link[phr]{Report}}, which holds a
#' protocol, datasets and data analytics objects.
#'
#' @importFrom R6 R6Class
#' @export
IPHRAReport <- R6::R6Class(
  "IPHRAReport",
  inherit = phr::Report,
  public = list(
    #' @description
    #' Creates a new IPHRAReport object.
    #' @param ... Arguments passed to \code{phr::Report$new()}.
    #' @return A new IPHRAReport object.
    initialize = function(...) {
      super$initialize(...)
      phrutils::phr_message(
        "IPHRAReport initialized.",
        origin = "IPHRAReport$initialize"
      )
      invisible(self)
    }
  )
)
