#' IPHRA workflow definition: the steps, their status rules and the status
#' detail shown under each step's guidance. The generic engine lives in
#' phrshiny (`phr_workflow()` / `phr_workflow_server()`).
#' @noRd

# Session-wide completion flags shared between each module and its status.
iphra_planning_complete_rv <- function(session, which = c("size", "sampling")) {
  which <- match.arg(which)
  phrshiny::phr_session_rv(session, paste0("planning_", which, "_complete"), FALSE)
}
iphra_quality_complete_rv <- function(session) phrshiny::phr_session_rv(session, "quality_complete", character(0))
iphra_std_complete_rv <- function(session) phrshiny::phr_session_rv(session, "std_complete", character(0))
iphra_goals_complete_rv <- function(session) phrshiny::phr_session_rv(session, "goals_complete", FALSE)
iphra_tools_complete_rv <- function(session) phrshiny::phr_session_rv(session, "tools_complete", character(0))
iphra_tools_validated_rv <- function(session) phrshiny::phr_session_rv(session, "tools_validated", character(0))

iphra_workflow <- function() {
  step <- phrshiny::phr_workflow_step
  dot <- phrshiny::phr_status_dot
  tbl <- phrshiny::phr_status_table
  overall <- function(st) {
    if (!length(st) || all(st == "red")) "red" else if (all(st == "green")) "green" else "yellow"
  }
  flag <- function(o, f) isTRUE(tryCatch(o$get(field = f), error = function(e) FALSE))
  datasets <- function(ctx) ctx$module("datasets") %||% list()
  analytics <- function(ctx) ctx$module("analytics") %||% list()
  ds_cols <- function(ctx) names(datasets(ctx))

  goals_status <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return("grey")
    gs <- iphra_goals_state(p)
    if (!isTRUE(gs$any)) "red" else if (isTRUE(iphra_goals_complete_rv(ctx$session)())) "green" else "yellow"
  }
  goals_detail <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    tx <- ctx$tx
    gs <- iphra_goals_state(p)
    ttl <- c(red = tx("No content"), yellow = tx("Content added, not marked complete"),
             green = tx("Marked complete"))
    done <- isTRUE(iphra_goals_complete_rv(ctx$session)())
    st <- function(any_content) if (!any_content) "red" else if (done) "green" else "yellow"
    items <- list(
      list(tx("Assessment Info Complete"), st(gs$info_any)),
      list(tx("Primary Objectives Selected"), st(gs$primary)),
      list(tx("Secondary Objectives Selected"), st(gs$secondary)),
      list(tx("Secondary Sources Included"), st(gs$sources))
    )
    tbl(vapply(items, `[[`, "", 1),
        list(list(cells = lapply(items, function(i) dot(i[[2]], ttl[[i[[2]]]])))))
  }

  tools_st <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    iphra_tools_state(p, iphra_tools_complete_rv(ctx$session)(), iphra_tools_validated_rv(ctx$session)())
  }
  tools_detail <- function(ctx) {
    ts <- tools_st(ctx)
    if (is.null(ts) || !length(ts$per)) return(NULL)
    tx <- ctx$tx
    ttl_val <- c(red = tx("Not validated"), green = tx("Validated"))
    ttl_ind <- c(red = tx("No indicators selected"), yellow = tx("Indicators selected, not marked complete"),
                 green = tx("Marked complete"))
    defs <- iphra_tool_definitions()
    labels <- stats::setNames(vapply(defs, function(t) t$label, ""), vapply(defs, function(t) t$name, ""))
    tbl(
      vapply(ts$per, function(p) labels[[p$role]] %||% p$role, ""),
      list(
        list(label = tx("Validated"),
             cells = lapply(ts$per, function(p) dot(p$validate, ttl_val[[p$validate]]))),
        list(label = tx("Indicators Selected"),
             cells = lapply(ts$per, function(p) dot(p$indicators, ttl_ind[[p$indicators]])))
      )
    )
  }

  planning_st <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return(NULL)
    iphra_planning_substatus(iphra_planning_state(p),
                             iphra_planning_complete_rv(ctx$session, "size")(),
                             iphra_planning_complete_rv(ctx$session, "sampling")())
  }
  planning_detail <- function(ctx) {
    ps <- planning_st(ctx)
    if (is.null(ps)) return(NULL)
    tx <- ctx$tx
    ttl <- list(
      size = c(red = tx("No samples in the Sample Table"), yellow = tx("Samples added, not marked complete"),
               green = tx("Marked complete")),
      sampling = c(red = tx("No sample drawn"), yellow = tx("Sample drawn, not marked complete"),
                   green = tx("Marked complete"))
    )
    tbl(c(tx("Sample Size"), tx("Sampling")),
        list(list(cells = list(dot(ps$size, ttl$size[[ps$size]]),
                               dot(ps$sampling, ttl$sampling[[ps$sampling]])))))
  }

  std_status <- function(ctx) {
    ds <- datasets(ctx)
    an_names <- as.character(names(analytics(ctx)))
    std_complete <- iphra_std_complete_rv(ctx$session)()
    std <- vapply(ds, function(o) "standardized" %in%
                    tryCatch(phrshiny::phr_available_stages(o), error = function(e) character(0)), logical(1))
    all_dots <- length(ds) > 0 && all(vapply(names(ds), function(nm) {
      flag(ds[[nm]], "..validated") && flag(ds[[nm]], "..standardized") &&
        any(startsWith(an_names, paste0(nm, " / ")))
    }, logical(1)))
    all_marked <- length(ds) > 0 && all(names(ds) %in% std_complete)
    if (all_dots || all_marked) "green" else if (!length(ds)) "grey" else if (!any(std)) "red" else "yellow"
  }
  std_detail <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return(NULL)
    tx <- ctx$tx
    an_names <- as.character(names(analytics(ctx)))
    dd <- function(ok, yes, no) dot(if (ok) "green" else "red", if (ok) tx(yes) else tx(no))
    row <- function(label, fn) list(label = label, cells = lapply(names(ds), function(nm) fn(nm, ds[[nm]])))
    tbl(names(ds), list(
      row(tx("Validation"), function(nm, o) dd(flag(o, "..validated"), "Validated", "Not validated")),
      row(tx("Standardization"), function(nm, o) dd(flag(o, "..standardized"), "Standardized", "Not standardized")),
      row(tx("Generate Analytics"), function(nm, o)
        dd(any(startsWith(an_names, paste0(nm, " / "))), "Analytics generated", "Not generated"))
    ))
  }

  quality_st <- function(ctx) {
    iphra_quality_state(datasets(ctx), analytics(ctx), iphra_quality_complete_rv(ctx$session)())
  }
  quality_detail <- function(ctx) {
    qs <- quality_st(ctx)
    tx <- ctx$tx
    ttl <- c(grey = tx("No data imported"), red = tx("Analytics and monitoring tables not generated"),
             yellow = tx("Monitoring tables generated, not marked complete"), green = tx("Marked complete"))
    keys <- names(qs$per)
    if (!length(keys)) {
      return(tbl(NULL, list(list(label = tx("Checks Reviewed"),
                                 cells = list(dot(qs$overall, ttl[[qs$overall]]))))))
    }
    tbl(keys, list(list(label = tx("Checks Reviewed"),
                        cells = lapply(keys, function(k) dot(qs$per[[k]], ttl[[qs$per[[k]]]])))),
        vertical = TRUE)
  }

  cleaning_status <- function(ctx) {
    ds <- datasets(ctx)
    st <- unlist(lapply(ds, function(o) c(phrshiny::phr_log_status(o, "cleaning"), phrshiny::phr_log_status(o, "deletion"),
                                          if (flag(o, "..cleaned")) "green" else "red")))
    if (!length(ds)) "grey" else overall(st)
  }
  cleaning_detail <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return(NULL)
    tx <- ctx$tx
    ttl <- c(red = tx("Not generated"), yellow = tx("Not marked complete"), green = tx("Marked complete"))
    log_row <- function(label, kind) list(
      label = label,
      cells = lapply(names(ds), function(nm) {
        s <- phrshiny::phr_log_status(ds[[nm]], kind)
        dot(s, ttl[[s]])
      }))
    tbl(names(ds), list(
      log_row(tx("Cleaning Log"), "cleaning"),
      log_row(tx("Deletion Log"), "deletion"),
      list(label = tx("Clean"), cells = lapply(names(ds), function(nm) {
        ok <- flag(ds[[nm]], "..cleaned")
        dot(if (ok) "green" else "red", if (ok) tx("Cleaned") else tx("Not cleaned"))
      }))
    ))
  }

  quant_status <- function(ctx) iphra_quant_state(analytics(ctx))
  quant_detail <- function(ctx) {
    qs <- quant_status(ctx)
    if (!length(qs$per)) return(NULL)
    tx <- ctx$tx
    ttl <- list(
      dap = c(red = tx("DAP not available"), yellow = tx("DAP available, not marked complete"),
              green = tx("Marked complete")),
      analysis = c(red = tx("Analysis not generated"), yellow = tx("Analysis generated, not marked complete"),
                   green = tx("Marked complete"))
    )
    keys <- names(qs$per)
    row <- function(label, kind) list(
      label = label,
      cells = lapply(keys, function(k) dot(qs$per[[k]][[kind]], ttl[[kind]][[qs$per[[k]][[kind]]]])))
    tbl(keys, list(row(tx("DAP Complete"), "dap"), row(tx("Analysis"), "analysis")), vertical = TRUE)
  }

  phrshiny::phr_workflow(
    steps = list(
      step("goals", "Goals and Objectives",
           "Define the assessment goals and objectives, then choose the tools to use.",
           "glyphicon-flag", status = goals_status, detail = goals_detail),
      step("tools", "Tool Design",
           "Add the data collection tools you need, then plan the sample.",
           "glyphicon-wrench",
           status = function(ctx) tools_st(ctx)$overall %||% "grey", detail = tools_detail),
      step("planning", "Planning and Sampling",
           "Plan the sample size and field days, then save from the File menu.",
           "glyphicon-calendar",
           status = function(ctx) planning_st(ctx)$overall %||% "grey", detail = planning_detail),
      step("import", "Data Import", "Import the collected data for this assessment.",
           "glyphicon-import",
           status = function(ctx) if (length(datasets(ctx))) "green" else "red"),
      step("standardization", "Data Standardization",
           "Standardize the imported data to the expected structure and variables.",
           "glyphicon-sort-by-attributes", status = std_status, detail = std_detail),
      step("quality", "Data Monitoring and Quality",
           "Monitor data collection and review data quality checks.",
           "glyphicon-check", status = function(ctx) quality_st(ctx)$overall, detail = quality_detail),
      step("cleaning", "Data Cleaning", "Clean the data and resolve quality issues.",
           "glyphicon-filter", status = cleaning_status, detail = cleaning_detail),
      step("analysis_quant", "Quantitative Data Analysis", "Analyse the quantitative data.",
           "glyphicon-stats", status = function(ctx) quant_status(ctx)$overall, detail = quant_detail),
      step("analysis_qual", "Qualitative Data Analysis", "Analyse the qualitative data.",
           "glyphicon-comment", placeholder = TRUE),
      step("analysis_integrated", "Integrated Analysis",
           "Combine quantitative and qualitative findings.",
           "glyphicon-th-large", placeholder = TRUE),
      step("reporting", "Reporting", "Prepare and export assessment reports.",
           "glyphicon-file", placeholder = TRUE)
    ),
    sidebar = list(
      list(value = "goals"), list(value = "tools"), list(value = "planning"),
      list(value = "import"), list(value = "standardization"),
      list(value = "quality"), list(value = "cleaning"),
      list(value = "analysis", title = "Data Analysis", icon = "glyphicon-signal",
           children = c("analysis_quant", "analysis_qual", "analysis_integrated")),
      list(value = "reporting")
    )
  )
}
