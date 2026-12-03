# App-specific session accessors (generic ones live in phrshiny)

#' @title Check if the Protocol Has a Given Tool
#' @description
#' Reactively checks whether a given tool is currently present on the
#' `IPHRAProtocol` object registered as the `"protocol"` module. Depends on
#' the protocol module's version signal, so it correctly re-evaluates inside
#' a `reactive()` / `render*()` block whenever tools are added or removed via
#' `protocol$add_tools()` / `protocol$remove_tools()` (followed by
#' `phrshiny::phr_touch_module("protocol", session)`).
#'
#' Must be called from within an active reactive context (e.g. inside
#' `shiny::reactive()`, `shiny::observe()`, `render*()`, or `shiny::isolate()`)
#' for the dependency to be established; the version counter is read
#' directly rather than via a freshly-constructed `shiny::reactive()`.
#'
#' @param tool_name Character string with the tool's identifier
#'   (e.g. `"tool_household_iphra_v2"`).
#' @param session Shiny session object.
#' @return Logical indicating whether the tool is present on the protocol.
#' @export
iphra_has_protocol_tool <- function(tool_name, session = shiny::getDefaultReactiveDomain()) {
  version <- phrshiny::phr_get_session(session)$get_module_signal("protocol")
  version()

  protocol <- phrshiny::phr_get_modules(session)[["protocol"]]
  if (is.null(protocol) || is.null(protocol$tools)) {
    return(FALSE)
  }
  tool_name %in% names(protocol$tools)
}

#' @title Get the Current Indicator Bank
#' @description
#' Reactively retrieves the modified indicator bank from the `IPHRAProtocol`
#' object's `framework`. Depends on the protocol module's version signal, so
#' it stays current when the protocol / framework changes.
#'
#' Must be called from within an active reactive context (see
#' `iphra_has_protocol_tool()` for details); the version counter is read
#' directly rather than via a freshly-constructed `shiny::reactive()`.
#'
#' @param session Shiny session object.
#' @return A data frame with the current modified indicator bank, or an
#'   empty data frame with `indicator_code`, `indicator_name`, and `tool`
#'   columns if the protocol or framework is not yet available.
#' @export
iphra_get_indicator_bank <- function(session = shiny::getDefaultReactiveDomain()) {
  empty_bank <- data.frame(
    indicator_code = character(0),
    indicator_name = character(0),
    tool = character(0),
    stringsAsFactors = FALSE
  )

  version <- phrshiny::phr_get_session(session)$get_module_signal("protocol")
  version()

  protocol <- phrshiny::phr_get_modules(session)[["protocol"]]
  if (is.null(protocol) || is.null(protocol$framework)) {
    return(empty_bank)
  }

  bank <- protocol$framework$modified_indicator_bank
  if (is.null(bank) || !is.data.frame(bank)) {
    return(empty_bank)
  }
  bank
}

# Livelihoods Mapping Functions


#' @title Get Default Livelihoods Mapping
#' @description
#' Returns a data frame with the default mapping of LCSI coping strategies
#' to categories. Used for initialization and reset operations.
#'
#' @return A data frame with columns: strategy (LCSI variable names) and
#'   category (mapping categories: livestock, agriculture, child-related,
#'   asset-selling, none)
#' @export
iphra_default_livelihoods_mapping <- function() {
  data.frame(
    strategy = c(
      "fsl_lcsi_stress1",
      "fsl_lcsi_stress2",
      "fsl_lcsi_stress3",
      "fsl_lcsi_stress4",
      "fsl_lcsi_crisis1",
      "fsl_lcsi_crisis2",
      "fsl_lcsi_crisis3",
      "fsl_lcsi_emergency1",
      "fsl_lcsi_emergency2",
      "fsl_lcsi_emergency3"
    ),
    category = rep("none", 10),
    stringsAsFactors = FALSE
  )
}

#' @title Get Livelihoods Category Choices
#' @description
#' Returns the valid category choices for livelihoods mapping.
#'
#' @return A character vector of valid category names.
#' @export
iphra_livelihoods_category_choices <- function() {
  c("livestock", "agriculture", "child-related", "asset-selling", "none")
}

#' @title Get Livelihoods Mapping
#' @description
#' Get the current livelihoods mapping from session settings.
#'
#' @param session Shiny session object.
#' @return A data frame with the current livelihoods mapping.
#' @export
iphra_get_livelihoods_mapping <- function(session = shiny::getDefaultReactiveDomain()) {
  settings <- phrshiny::phr_get_settings(session)
  if (is.null(settings$livelihoods_mapping)) {
    return(iphra_default_livelihoods_mapping())
  }
  settings$livelihoods_mapping
}

#' @title Set Livelihoods Mapping
#' @description
#' Set the livelihoods mapping in session settings.
#'
#' @param mapping A data frame with columns: strategy and category.
#' @param session Shiny session object.
#' @return Invisibly returns the mapping.
#' @export
iphra_set_livelihoods_mapping <- function(mapping,
                                           session = shiny::getDefaultReactiveDomain()) {
  settings <- phrshiny::phr_get_settings(session)
  settings$livelihoods_mapping <- mapping
  phrshiny::phr_set_unsaved_changes(TRUE, session)
  invisible(mapping)
}

#' @title Reset Livelihoods Mapping to Default
#' @description
#' Reset the livelihoods mapping to the default values.
#'
#' @param session Shiny session object.
#' @return The default livelihoods mapping data frame.
#' @export
iphra_reset_livelihoods_mapping <- function(session = shiny::getDefaultReactiveDomain()) {
  default_mapping <- iphra_default_livelihoods_mapping()
  iphra_set_livelihoods_mapping(default_mapping, session)
  default_mapping
}
