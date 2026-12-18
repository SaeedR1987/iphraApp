# ------------------------------------------------------------------------------
# Mapped objective / indicator codes for IPHRA presets
# ------------------------------------------------------------------------------
# `inst/resources/IPHRA_core_supplemental_mapping.xlsx` assigns each objective
# (sheet "Objectives", column `objective_status`) and indicator (sheet
# "Indicators", column `indicator_status`) to one or more presets. A status cell
# may hold several comma-separated values (e.g. "Core, WASH"). The IPHRA tool
# classes use these codes for `..presets` and the goals config for
# `objective_presets`.

#' Codes mapped to a preset status in the IPHRA mapping file
#'
#' @param type Character. \code{"indicator"} reads the \code{Indicators} sheet
#'   (\code{indicator_code}, \code{indicator_status}); \code{"objective"} reads
#'   the \code{Objectives} sheet (\code{objective_code},
#'   \code{objective_status}).
#' @param status Character. Status value to match, e.g. \code{"Core"}. Cells
#'   with comma-separated values match when any value equals \code{status}
#'   (case-insensitive, whitespace ignored).
#' @param tool Optional character. For indicators only: value of the
#'   \code{tool} column to restrict to (e.g. \code{"household"}).
#' @return Character vector of unique codes (empty if none or unreadable).
#' @keywords internal
#' @noRd
.iphra_mapped_codes <- function(
  type = c("indicator", "objective"),
  status = "Core",
  tool = NULL
) {
  type <- match.arg(type)
  path <- .ana_resource_path("IPHRA_core_supplemental_mapping.xlsx")
  if (!nzchar(path)) {
    return(character(0))
  }
  map <- tryCatch(
    as.data.frame(readxl::read_xlsx(
      path,
      sheet = if (type == "indicator") "Indicators" else "Objectives"
    )),
    error = function(e) NULL
  )
  code_col <- paste0(type, "_code")
  status_col <- paste0(type, "_status")
  req <- c(code_col, status_col, if (!is.null(tool)) "tool")
  if (is.null(map) || !all(req %in% names(map))) {
    return(character(0))
  }

  wanted <- tolower(trimws(status))
  has_status <- vapply(
    strsplit(as.character(map[[status_col]]), ",", fixed = TRUE),
    function(x) any(tolower(trimws(x)) == wanted),
    logical(1)
  )
  keep <- has_status & !is.na(map[[code_col]])
  if (!is.null(tool)) {
    keep <- keep & !is.na(map$tool) & trimws(map$tool) == tool
  }
  codes <- trimws(format(map[[code_col]][keep], scientific = FALSE))
  unique(codes[nzchar(codes)])
}

#' Indicator codes linked to objectives for a tool in the IPHRA mapping file
#'
#' @param objective_codes Objective codes (character or numeric), typically the
#'   framework's \code{primary_objectives}.
#' @param tool Character. Value of the mapping's \code{tool} column.
#' @return Character vector of unique indicator codes (empty if none).
#' @keywords internal
#' @noRd
.iphra_objective_indicator_codes <- function(objective_codes, tool) {
  objective_codes <- trimws(as.character(unlist(objective_codes)))
  path <- .ana_resource_path("IPHRA_core_supplemental_mapping.xlsx")
  if (!length(objective_codes) || !nzchar(path)) {
    return(character(0))
  }
  map <- tryCatch(
    as.data.frame(readxl::read_xlsx(path, sheet = "Indicators")),
    error = function(e) NULL
  )
  req <- c("indicator_code", "objective_code", "tool")
  if (is.null(map) || !all(req %in% names(map))) {
    return(character(0))
  }
  obj <- trimws(format(map$objective_code, scientific = FALSE))
  keep <- !is.na(map$tool) & trimws(map$tool) == tool &
    !is.na(map$objective_code) & obj %in% objective_codes &
    !is.na(map$indicator_code)
  unique(trimws(format(map$indicator_code[keep], scientific = FALSE)))
}

# Match Objectives handler for `phrshiny::mod_phr_tool_picker_server()`: the
# framework's primary objectives mapped to the tool's indicators.
.iphra_match_primary_codes <- function(protocol, tool) {
  primary <- tryCatch(protocol$framework$primary_objectives, error = function(e) NULL)
  .iphra_objective_indicator_codes(primary, tool)
}
