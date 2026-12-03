#' Check that the installed phr / phrutils expose what iphraApp uses
#'
#' Returns (and messages) every mismatch at once so an incompatible
#' phr/phrutils version is reported clearly instead of crashing mid-start-up.
#'
#' @return Invisibly, a character vector of problems (empty if none).
#' @noRd
iphra_check_phr_api <- function() {
  problems <- character()

  need <- list(
    phr = c(
      "SurveyProtocol", "HouseholdTool", "KeyInformantTool", "ObservationTool",
      "calculate_sample_size_general", "calculate_sample_size_individual",
      "calculate_sample_size_rate", "estimate_field_plan"
    ),
    phrutils = c(
      "phr_txt", "phr_load_translations", "set_phr_language", "phr_message",
      "phr_warning", "phr_error", "phr_assert", "phr_try", "phr_try_step"
    )
  )

  for (pkg in names(need)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      problems <- c(problems, paste0("Package '", pkg, "' is not installed."))
      next
    }
    exports <- getNamespaceExports(pkg)
    missing <- setdiff(need[[pkg]], exports)
    if (length(missing)) {
      problems <- c(problems, paste0(
        pkg, " (", as.character(utils::packageVersion(pkg)),
        ") no longer exports: ", paste(missing, collapse = ", ")
      ))
    }
  }

  # IPHRAProtocol$initialize forwards these args to SurveyProtocol$initialize
  if ("SurveyProtocol" %in% tryCatch(getNamespaceExports("phr"), error = function(e) character())) {
    init <- tryCatch(phr::SurveyProtocol$public_methods$initialize, error = function(e) NULL)
    if (is.function(init)) {
      fmls <- names(formals(init))
      if (!"..." %in% fmls) {
        sent <- c("assessment_title", "country_name", "month_year",
                  "framework_type", "reference_doc_filename")
        bad <- setdiff(sent, fmls)
        if (length(bad)) {
          problems <- c(problems, paste0(
            "phr::SurveyProtocol$initialize() has no argument(s): ",
            paste(bad, collapse = ", "),
            " (formals: ", paste(fmls, collapse = ", "), ")"
          ))
        }
      }
    }
  }

  if (length(problems)) {
    message(
      "[iphraApp] phr/phrutils compatibility problems detected:\n  - ",
      paste(problems, collapse = "\n  - ")
    )
  }
  invisible(problems)
}
