#' ANA Reference Resource Loaders
#'
#' @description
#' Functions that load the reference files owned by iphraApp for the ANA
#' (Area-based Needs Assessment) framework: \code{reference_objectives.xlsx},
#' \code{reference_indicator_bank.xlsx} and \code{ana_framework.svg}.  These
#' files live in \code{inst/resources} of this package (not in \pkg{phr}).
#'
#' @name ana_resources
NULL


# Locate a file in this package's resources folder. Falls back to the source
# tree so the loaders also work under devtools::load_all()/tests run from the
# package root.
.ana_resource_path <- function(file) {
  path <- system.file("resources", file, package = "iphraApp")
  if (!nzchar(path) || !file.exists(path)) {
    path <- file.path("inst", "resources", file)
  }
  if (!file.exists(path)) {
    path <- file.path("..", "..", "inst", "resources", file)
  }
  if (!file.exists(path)) {
    path <- file.path("resources", file)
  }
  if (file.exists(path)) path else ""
}


# Shared reader for the two reference spreadsheets.
.read_ana_reference_xlsx <- function(file, origin, label) {
  path <- .ana_resource_path(file)

  if (!nzchar(path)) {
    phrutils::phr_warning(
      origin = origin,
      message = paste0(
        "Could not locate ", file, "; returning empty ", label, "."
      ),
      hint = paste0(
        "Ensure the 'inst/resources/", file,
        "' file is present in the iphraApp installation."
      )
    )
    return(data.frame())
  }

  out <- phrutils::phr_try(
    readxl::read_xlsx(path),
    on_error = "warn",
    origin = origin,
    hint = paste0("Check that ", file, " is a valid Excel file.")
  )

  if (is.null(out) || nrow(out) == 0) {
    return(data.frame())
  }

  as.data.frame(out, stringsAsFactors = FALSE)
}


#' Load the default objective schema from the bundled reference file
#'
#' Reads the \code{reference_objectives.xlsx} resource file that ships with
#' iphraApp and returns its contents as a data frame.  Each row represents a
#' standard humanitarian objective.
#'
#' @return A data frame with objective schema columns:
#'   \code{objective_code}, \code{sector}, \code{pillar}, \code{sub_pillar},
#'   \code{short_objective}, \code{text_objective},
#'   \code{objective_research_question}, \code{objective_threshold_name},
#'   \code{objective_threshold_description}.
#'   Returns an empty data frame if the file cannot be found or read.
#' @export
load_objective_schema <- function() {
  .read_ana_reference_xlsx(
    "reference_objectives.xlsx",
    origin = "load_objective_schema",
    label = "objective schema"
  )
}


#' Load the indicator bank from the bundled reference file
#'
#' Reads the \code{reference_indicator_bank.xlsx} resource file that ships with
#' iphraApp and returns its contents as a data frame.  Each row represents a
#' standard indicator associated with a humanitarian objective.
#'
#' @return A data frame with indicator bank columns:
#'   \code{objective_code}, \code{data_source}, \code{indicator_code},
#'   \code{tool}, \code{indicator_name}, \code{indicator_definition},
#'   \code{indicator_numerator}, \code{indicator_denominator},
#'   \code{research_question}, \code{citation}, \code{threshold_name},
#'   \code{threshold_value}, \code{citation_threshold}.
#'   Returns an empty data frame if the file cannot be found or read.
#' @export
load_indicator_bank <- function() {
  .read_ana_reference_xlsx(
    "reference_indicator_bank.xlsx",
    origin = "load_indicator_bank",
    label = "indicator bank"
  )
}
