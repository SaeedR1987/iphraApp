


#' Session-wide "Planning and Sampling" completion flags (reactiveVals), one for
#' the Sample Size sub-step and one for the Sampling sub-step.
#' @noRd
iphra_planning_state <- function(proto) {
  has_rows <- function(field, member) {
    x <- tryCatch(proto$get(field = field, member = member), error = function(e) NULL)
    is.data.frame(x) && nrow(x) > 0L
  }
  list(
    size_rows = has_rows("sample_object", "sample_table"),
    frame_loaded = has_rows("sampling_frame", "..log_df"),
    drawn = has_rows("sampling_frame", "drawn_sample_full")
  )
}

#' Sub-step statuses ("red"/"yellow"/"green") for Sample Size and Sampling.
#' @noRd
iphra_planning_substatus <- function(state, size_complete = FALSE, sampling_complete = FALSE) {
  size <- if (!isTRUE(state$size_rows)) "red" else if (isTRUE(size_complete)) "green" else "yellow"
  sampling <- if (!isTRUE(state$drawn)) "red" else if (isTRUE(sampling_complete)) "green" else "yellow"
  overall <- if (size == "green" && sampling == "green") "green"
  else if (size == "red" && sampling == "red") "red" else "yellow"
  list(size = size, sampling = sampling, overall = overall)
}

#' Status of the Quantitative Data Analysis step per analytics object: DAP
#' (red absent, yellow present, green marked complete) and Analysis (red not
#' generated, yellow generated, green marked complete).
#' @noRd
iphra_quant_state <- function(analytics) {
  an <- analytics %||% list()
  if (!length(an)) return(list(per = list(), overall = "grey"))
  per <- lapply(an, function(obj) {
    dap <- tryCatch(obj$get(field = "..data_analysis_plan"), error = function(e) NULL)
    md <- if (is.null(dap)) NULL else phrshiny::phr_log_get(dap, "metadata")
    flag <- function(k) is.list(md) && isTRUE(md[[k]])
    df <- if (is.null(dap)) NULL else phrshiny::phr_log_get(dap, "log_df")
    has_dap <- is.data.frame(df) && nrow(df) > 0L
    res <- tryCatch(obj$get(field = "..analysis_results"), error = function(e) NULL)
    has_res <- length(res) > 0L
    list(
      dap = if (!has_dap) "red" else if (flag("dap_complete")) "green" else "yellow",
      analysis = if (!has_res) "red" else if (flag("complete")) "green" else "yellow"
    )
  })
  all_st <- unlist(per)
  overall <- if (all(all_st == "red")) "red" else if (all(all_st == "green")) "green" else "yellow"
  list(per = per, overall = overall)
}

#' Overall status per workflow step (named character vector). Steps without
#' criteria yet are "grey".
#' @noRd
iphra_quality_state <- function(datasets, analytics, complete = character(0)) {
  if (!length(datasets %||% list())) return(list(per = character(0), overall = "grey"))
  an <- analytics %||% list()
  per <- vapply(names(an), function(k) {
    m <- tryCatch(an[[k]]$tables$monitoring, error = function(e) NULL)
    if (!length(m)) "red" else if (k %in% complete) "green" else "yellow"
  }, character(1))
  overall <- if (!length(per) || all(per == "red")) "red"
  else if (all(per == "green")) "green" else "yellow"
  list(per = per, overall = overall)
}

#' Session-wide set of analytics object keys marked complete on the Data
#' Monitoring and Quality tab (reactiveVal holding a character vector).
#' @noRd
#' @noRd
iphra_tools_state <- function(proto, complete, validated) {
  roles <- tryCatch(as.character(proto$get_tool_names()), error = function(e) character(0))
  per <- lapply(roles, function(r) {
    tool <- tryCatch(proto$tools[[r]], error = function(e) NULL) %||%
      tryCatch(proto$tools[[r]], error = function(e) NULL)
    codes <- if (is.null(tool)) character(0) else
      as.character(tryCatch(tool$get(field = "..selected_indicator_codes"), error = function(e) NULL) %||% character(0))
    codes <- codes[!is.na(codes) & nzchar(codes)]
    list(
      role = r,
      validate = if (r %in% validated) "green" else "red",
      indicators = if (!length(codes)) "red" else if (r %in% complete) "green" else "yellow"
    )
  })
  all_st <- unlist(lapply(per, function(p) c(p$validate, p$indicators)))
  overall <- if (!length(all_st) || all(all_st == "red")) "red"
  else if (all(all_st == "green")) "green" else "yellow"
  list(n = length(roles), per = per, overall = overall)
}

#' Completion state of the Goals and Objectives step from a protocol object.
#' @return list(info, primary, secondary, sources, any)
#' @noRd
iphra_goals_state <- function(proto) {
  filled <- function(x) {
    !is.null(x) && length(x) > 0 && any(!is.na(x) & nzchar(trimws(as.character(x))))
  }
  meta <- tryCatch(proto$get(field = "..metadata"), error = function(e) NULL)
  info_fields <- c("assessment_title", "population", "geographic_coverage", "month_year")
  info <- !is.null(meta) &&
    all(vapply(info_fields, function(f) filled(meta[[f]]), logical(1))) &&
    (filled(meta$country_name) || filled(meta$country))
  info_any <- !is.null(meta) &&
    any(vapply(c(info_fields, "country_name", "country", "research_cycle_id", "rationale"),
               function(f) filled(meta[[f]]), logical(1)))
  fw <- function(m) tryCatch(proto$get(field = "framework", member = m), error = function(e) NULL)
  primary <- length(fw("primary_objectives")) > 0
  secondary <- length(fw("secondary_objectives")) > 0
  src <- fw("secondary_data_sources")
  sources <- is.data.frame(src) && nrow(src) > 0 &&
    any(!is.na(src$source) & nzchar(trimws(as.character(src$source))))
  list(info = info, info_any = info_any, primary = primary, secondary = secondary, sources = sources,
       any = info_any || primary || secondary || sources)
}

