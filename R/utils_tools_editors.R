# -----------------------------------------------------------------------------
# Tool editors: "Update Core Survey Questions" and "Contextualize Tool"
# "Contextualize Tool" modals of the Tool Design action card.
# -----------------------------------------------------------------------------
#
# `iphra_tools_editors_server()` is called from `mod_tools_master_server()` and
# registers the modal UIs, the rhandsontable renderers and the save handlers on
# the master module's namespace. Edits go through the Tool API:
#   * choice lists  -> Tool$update_choice_list()
#   * settings      -> revised_settings (+ Tool$change_default_language())
#   * question text -> revised_survey label::<language> columns

iphra_core_choice_lists <- function() {
  list(
    admin = c("admin1", "admin2", "admin3", "admin4", "cluster", "residency"),
    team = c("team", "enum_id")
  )
}

iphra_sectoral_specs <- function() {
  list(
    lcsi = list(
      title = "LCSI",
      pattern = "^fsl_lcsi_",
      names = NULL,
      lists = "coping_choice"
    )
  )
}

iphra_barrier_specs <- function() {
  access <- c("Physical Access", "Financial Access", "Social Access", "Other")
  list(
    health = list(
      title = "Health Barriers", code = "14401",
      domains = c(
        "Availability", "Geographic and Physical Access", "Financial Access",
        "Organizational and Information Access", "Acceptability"
      )
    ),
    fsl = list(title = "FSL Barriers", code = "11401", domains = access),
    market = list(title = "Market Barriers", code = "13101", domains = access),
    purchase = list(title = "Purchase Barriers", code = "13104", domains = access)
  )
}

iphra_vaccination_specs <- function() {
  list(
    measles = list(title = "Measles", code = "14304", min = 9, max = 59, unit = "months"),
    cholera = list(title = "Cholera", code = "14303", min = 2, max = 100, unit = "years")
  )
}

iphra_tool_codes <- function(tool) {
  as.character(iphra_tool_field(tool, "selected_indicator_codes") %||% character(0))
}

iphra_is_household <- function(tool) inherits(tool, "HouseholdTool")

# Contextualization settings that are not part of the XLSForm (barrier domains,
# vaccination age ranges) are kept on the tool object itself.
iphra_ctx_meta <- function(tool) {
  m <- attr(tool, "iphra_ctx_meta")
  if (is.null(m)) list() else m
}

iphra_ctx_meta_set <- function(tool, key, value) {
  m <- iphra_ctx_meta(tool)
  m[[key]] <- value
  attr(tool, "iphra_ctx_meta") <- m
  invisible(tool)
}

# Choice list used by the select question(s) of an indicator (NA if none).
iphra_indicator_list <- function(tool, code) {
  sv <- iphra_tool_field(tool, "revised_survey")
  if (is.data.frame(sv) && all(c("indicator_code", "type") %in% names(sv))) {
    ty <- as.character(sv$type[as.character(sv$indicator_code) %in% code])
    ty <- ty[grepl("^select_(one|multiple)\\s+", ty)]
    if (length(ty)) return(strsplit(trimws(sub("^select_(one|multiple)\\s+", "", ty[1])), "\\s+")[[1]][1])
  }
  ch <- iphra_tool_choices(tool)
  if (is.data.frame(ch) && all(c("list_name", "indicator_code") %in% names(ch))) {
    l <- ch$list_name[as.character(ch$indicator_code) %in% code & !is.na(ch$list_name)]
    if (length(l)) return(as.character(l[1]))
  }
  NA_character_
}

# Survey questions (select/text/note) attached to the given indicator codes.
iphra_indicator_questions <- function(tool, codes) {
  sv <- iphra_tool_field(tool, "revised_survey")
  if (!is.data.frame(sv) || !all(c("name", "type", "indicator_code") %in% names(sv))) return(character(0))
  ok <- as.character(sv$indicator_code) %in% codes & !is.na(sv$name) & !is.na(sv$type) &
    grepl("^(select_|text|integer|decimal|note)", sv$type)
  unique(as.character(sv$name[ok]))
}

# JS cell renderer coloring LCSI rows by coping level (from the row's name).
iphra_lcsi_renderer <- function() {
  "function(instance, td, row, col, prop, value, cellProperties) {
    Handsontable.renderers.TextRenderer.apply(this, arguments);
    var n = String(instance.getDataAtCell(row, 0) || '');
    if (/_stress/.test(n)) { td.style.background = '#fff3a8'; td.style.color = '#000'; }
    else if (/_crisis/.test(n)) { td.style.background = '#f7b6b6'; td.style.color = '#000'; }
    else if (/_emergency/.test(n)) { td.style.background = '#8b0000'; td.style.color = '#fff'; }
  }"
}

iphra_tool_field <- function(tool, field) {
  if (is.null(tool)) return(NULL)
  if (!startsWith(field, "..")) field <- paste0("..", field)
  tryCatch(tool$get(field = field), error = function(e) NULL)
}

iphra_blank_to_na <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df[] <- lapply(df, function(x) {
    x <- as.character(x)
    x[!nzchar(trimws(x))] <- NA_character_
    x
  })
  df
}

iphra_tool_languages <- function(tool) {
  sv <- iphra_tool_field(tool, "revised_survey")
  if (!is.data.frame(sv) || !ncol(sv)) sv <- iphra_tool_field(tool, "survey")
  sub("^label::", "", grep("^label::", names(sv), value = TRUE))
}

iphra_tool_choices <- function(tool) {
  ch <- iphra_tool_field(tool, "revised_choices")
  if (!is.data.frame(ch) || !nrow(ch)) ch <- iphra_tool_field(tool, "choices")
  ch
}

# Choice list as an editable data frame (name + label::<language> columns).
iphra_choice_list_df <- function(tool, list_name, extra_cols = character(0)) {
  cols <- c("name", paste0("label::", iphra_tool_languages(tool)), extra_cols)
  ch <- iphra_tool_choices(tool)
  df <- NULL
  if (is.data.frame(ch) && "list_name" %in% names(ch)) {
    df <- ch[ch$list_name %in% list_name, intersect(cols, names(ch)), drop = FALSE]
  }
  if (is.null(df) || !nrow(df)) {
    df <- as.data.frame(
      stats::setNames(rep(list(NA_character_), length(cols)), cols),
      stringsAsFactors = FALSE, check.names = FALSE
    )[0, , drop = FALSE]
  }
  for (cl in setdiff(cols, names(df))) df[[cl]] <- rep(NA_character_, nrow(df))
  df <- df[, cols, drop = FALSE]
  df[] <- lapply(df, as.character)
  rownames(df) <- NULL
  df
}

iphra_blank_rows <- function(df, n = 10L) {
  if (n <= 0L) return(df)
  add <- as.data.frame(
    stats::setNames(rep(list(rep(NA_character_, n)), ncol(df)), names(df)),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  rbind(df, add)
}

iphra_drop_empty_rows <- function(df) {
  df <- iphra_blank_to_na(df)
  keep <- rowSums(!is.na(df)) > 0
  out <- df[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Returns NULL on success, or a message describing why the list was rejected.
iphra_save_choice_list <- function(tool, list_name, df) {
  df <- iphra_blank_to_na(df)
  df <- iphra_drop_empty_rows(df)
  df <- df[!is.na(df$name), , drop = FALSE]
  if (anyDuplicated(df$name)) {
    return(paste0("List '", list_name, "' has duplicated names: ",
                  paste(unique(df$name[duplicated(df$name)]), collapse = ", ")))
  }
  ch <- iphra_tool_choices(tool)
  code <- NA
  if (is.data.frame(ch) && all(c("list_name", "indicator_code") %in% names(ch))) {
    prev <- ch$indicator_code[ch$list_name %in% list_name & !is.na(ch$indicator_code)]
    if (length(prev)) code <- prev[[1]]
  }
  if (is.na(code)) code <- 10000
  df$indicator_code <- code
  tool$update_choice_list(list_name = list_name, new_choices = df)
  NULL
}

iphra_survey_rows <- function(tool, qname) {
  sv <- iphra_tool_field(tool, "revised_survey")
  list(survey = sv, idx = which(sv$name %in% qname))
}

# Survey rows that use a choice list (select_one/select_multiple <list>), or
# that are named after it.
iphra_list_question_idx <- function(sv, list_name) {
  if (!is.data.frame(sv) || !all(c("name", "type") %in% names(sv))) return(integer(0))
  uses <- grepl(paste0("^select_(one|multiple)\\s+", list_name, "(\\s|$)"), sv$type)
  which(uses | sv$name %in% list_name)
}

iphra_core_question_df <- function(tool, list_name) {
  sv <- iphra_tool_field(tool, "revised_survey")
  idx <- iphra_list_question_idx(sv, list_name)
  cols <- intersect(c("name", "type", grep("^label::", names(sv), value = TRUE)), names(sv))
  out <- sv[idx, cols, drop = FALSE]
  out[] <- lapply(out, as.character)
  rownames(out) <- NULL
  out
}

# Adds the list's question to the survey when missing, removes it when the
# list is dropped. Returns a short description of what changed (or NULL).
iphra_sync_core_question <- function(tool, list_name, keep, after = NULL) {
  sv <- iphra_tool_field(tool, "revised_survey")
  idx <- iphra_list_question_idx(sv, list_name)
  priv <- tool$.__enclos_env__$private
  if (is.null(priv)) stop("Cannot access the tool's question helpers.")
  if (keep && !length(idx)) {
    new_row <- data.frame(name = list_name, type = paste("select_one", list_name), stringsAsFactors = FALSE)
    for (cl in grep("^label::", names(sv), value = TRUE)) new_row[[cl]] <- list_name
    if ("required" %in% names(sv)) new_row$required <- "yes"
    if (!is.null(after) && !after %in% sv$name) after <- NULL
    priv$.add_question(new_row, after = after)
    return(paste("added", list_name))
  }
  if (!keep && length(idx)) {
    for (nm in unique(sv$name[idx])) priv$.remove_question(nm)
    return(paste("removed", list_name))
  }
  NULL
}

iphra_hot <- function(df, readonly = character(0), height = 260, renderer = NULL,
                      dropdowns = list()) {
  if (!nrow(df)) {
    df[1, ] <- NA_character_
  }
  h <- rhandsontable::rhandsontable(
    df, stretchH = "all", rowHeaders = NULL, height = height, useTypes = FALSE
  )
  for (cl in names(df)) {
    ro <- cl %in% readonly
    if (cl %in% names(dropdowns)) {
      h <- rhandsontable::hot_col(h, cl, type = "dropdown", source = dropdowns[[cl]], strict = FALSE)
    } else if (ro || !is.null(renderer)) {
      h <- if (is.null(renderer)) {
        rhandsontable::hot_col(h, cl, readOnly = ro)
      } else {
        rhandsontable::hot_col(h, cl, readOnly = ro, renderer = renderer)
      }
    }
    if (ro && cl %in% names(dropdowns)) h <- rhandsontable::hot_col(h, cl, readOnly = TRUE)
  }
  h
}

iphra_tools_editors_server <- function(input, output, session, get_tool, active_role, label_of, touch,
                                       get_protocol = function() NULL,
                                       get_all_roles = function() character(0)) {
  ns <- session$ns
  notify <- function(msg, type = "message") shiny::showNotification(msg, type = type)

  edit_role <- shiny::reactiveVal(NULL)
  version <- shiny::reactiveVal(0L)
  tool_now <- function() {
    version()
    r <- edit_role()
    if (is.null(r)) NULL else get_tool(r)
  }

  core <- iphra_core_choice_lists()
  specs <- iphra_sectoral_specs()

  # ---- Core survey questions ---------------------------------------------------
  filter_lists <- c("admin1", "admin2", "admin3", "admin4", "cluster")
  core_df <- shiny::reactiveValues()

  list_extra <- function(l) if (l %in% filter_lists) "filter" else character(0)

  # Current table contents: the live widget if rendered, else the stored data.
  core_current <- function(l) {
    hot <- input[[paste0("core_", l)]]
    if (!is.null(hot)) {
      df <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.data.frame(df)) {
        df[] <- lapply(df, as.character)
        return(df)
      }
    }
    shiny::isolate(core_df[[l]])
  }

  list_tab <- function(l) {
    top <- if (identical(l, "cluster")) {
      shiny::div(
        style = "margin-bottom:8px;",
        shiny::actionButton(ns("core_cluster_full"), "Insert Full Sampling Frame", class = "btn-sm btn-default"),
        shiny::actionButton(ns("core_cluster_sample"), "Insert Sample from Frame", class = "btn-sm btn-default")
      )
    }
    shiny::tabPanel(
      l, shiny::br(), top,
      shiny::h5("Question"),
      shiny::uiOutput(ns(paste0("core_q_", l))),
      shiny::h5("Choices"),
      shiny::div(
        style = "margin-bottom:8px;",
        shiny::actionButton(ns(paste0("core_add_", l)), "+ 10 rows", class = "btn-xs btn-default"),
        shiny::actionButton(ns(paste0("core_rm_", l)), "- 10 rows", class = "btn-xs btn-default")
      ),
      rhandsontable::rHandsontableOutput(ns(paste0("core_", l)))
    )
  }

  list_tabs <- function(lists, selected) {
    lists <- intersect(lists, selected)
    if (!length(lists)) return(shiny::p(class = "text-muted", "No subtabs selected."))
    do.call(shiny::tabsetPanel, c(
      list(id = ns(paste0("core_sub_", lists[[1]]))),
      lapply(lists, list_tab)
    ))
  }

  picker <- function(id, choices) {
    shinyWidgets::pickerInput(
      ns(id), "Subtabs to include in the tool", choices = choices, selected = choices,
      multiple = TRUE, width = "100%",
      options = list(`actions-box` = TRUE, `selected-text-format` = "count > 3")
    )
  }

  output$core_admin_tabs <- shiny::renderUI(list_tabs(core$admin, input$core_pick_admin))
  output$core_team_tabs <- shiny::renderUI(list_tabs(core$team, input$core_pick_team))

  shiny::observeEvent(input$core_update, {
    r <- active_role()
    if (is.null(r)) return()
    edit_role(r)
    version(version() + 1L)
    tool <- get_tool(r)
    for (l in unlist(core)) {
      df <- if (is.null(tool)) NULL else iphra_choice_list_df(tool, l, list_extra(l))
      core_df[[l]] <- iphra_blank_rows(df, 10L)
    }
    shiny::showModal(shiny::modalDialog(
      title = paste("Update Core Survey Questions -", label_of(r)),
      size = "l", easyClose = FALSE,
      shiny::p(class = "text-muted", "Edit the cells directly; right-click a table to insert or remove rows. Empty rows are removed on save."),
      shiny::tabsetPanel(
        shiny::tabPanel("Admin and Strata", shiny::br(), picker("core_pick_admin", core$admin), shiny::uiOutput(ns("core_admin_tabs"))),
        shiny::tabPanel("Team and Enumerator", shiny::br(), picker("core_pick_team", core$team), shiny::uiOutput(ns("core_team_tabs")))
      ),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton(ns("core_save"), "Save", class = "btn-primary", icon = shiny::icon("save")),
        shiny::actionButton(ns("core_save_all"), "Save in All Tools", class = "btn-success", icon = shiny::icon("layer-group"))
      )
    ))
  })

  for (l in unlist(core)) {
    local({
      lname <- l
      output[[paste0("core_q_", lname)]] <- shiny::renderUI({
        tool <- tool_now()
        shiny::req(tool)
        q <- iphra_core_question_df(tool, lname)
        if (!nrow(q)) {
          return(shiny::p(class = "text-muted", "This question is not in the survey yet; it will be added on save."))
        }
        shiny::tags$table(
          class = "table table-condensed table-bordered", style = "font-size:12px;",
          shiny::tags$thead(shiny::tags$tr(lapply(names(q), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(q)), function(i) {
            shiny::tags$tr(lapply(q[i, ], function(v) shiny::tags$td(if (is.na(v)) "" else v)))
          }))
        )
      })
      output[[paste0("core_", lname)]] <- rhandsontable::renderRHandsontable({
        df <- core_df[[lname]]
        shiny::req(df)
        iphra_hot(df)
      })
      shiny::observeEvent(input[[paste0("core_add_", lname)]], {
        core_df[[lname]] <- iphra_blank_rows(core_current(lname), 10L)
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("core_rm_", lname)]], {
        df <- core_current(lname)
        core_df[[lname]] <- df[seq_len(max(nrow(df) - 10L, 1L)), , drop = FALSE]
      }, ignoreInit = TRUE)
    })
  }

  insert_psus <- function(member) {
    tool <- tool_now()
    if (is.null(tool)) return()
    sf <- tryCatch(get_protocol()$get(field = "sampling_frame", member = member), error = function(e) NULL)
    if (!is.data.frame(sf) || !nrow(sf) || !"psu" %in% names(sf)) {
      notify(
        paste0("No PSUs found in the sampling frame (", member, "). Draw or import a sample in the planning tab first."),
        "warning"
      )
      return()
    }
    psus <- unique(as.character(sf$psu[!is.na(sf$psu)]))
    df <- iphra_drop_empty_rows(core_current("cluster"))
    new <- setdiff(psus, df$name)
    if (length(new)) {
      add <- iphra_blank_rows(df, length(new))[nrow(df) + seq_along(new), , drop = FALSE]
      add$name <- new
      for (cl in grep("^label::", names(add), value = TRUE)) add[[cl]] <- new
      df <- rbind(df, add)
    }
    core_df$cluster <- iphra_blank_rows(df, 10L)
    notify(paste0("Inserted ", length(new), " PSU(s) into the cluster list."))
  }
  shiny::observeEvent(input$core_cluster_full, insert_psus("drawn_sample_full"), ignoreInit = TRUE)
  shiny::observeEvent(input$core_cluster_sample, insert_psus("drawn_sample"), ignoreInit = TRUE)

  save_core <- function(all_tools) {
    r <- edit_role()
    tool <- if (is.null(r)) NULL else get_tool(r)
    if (is.null(tool)) return()
    phrutils::phr_try({
      problems <- character(0)
      saved <- character(0)
      questions <- character(0)
      selected <- c(input$core_pick_admin, input$core_pick_team)
      roles <- if (all_tools) unique(c(r, get_all_roles())) else r
      tables <- list()
      for (l in intersect(unlist(core), selected)) {
        hot <- input[[paste0("core_", l)]]
        if (!is.null(hot)) tables[[l]] <- rhandsontable::hot_to_r(hot)
      }
      for (role in roles) {
        tl <- get_tool(role)
        if (is.null(tl)) next
        for (l in names(tables)) {
          msg <- iphra_save_choice_list(tl, l, tables[[l]])
          if (is.null(msg)) {
            saved <- c(saved, l)
          } else if (identical(role, r) || !msg %in% problems) {
            problems <- c(problems, msg)
          }
        }
        if (!length(problems)) {
          prev <- NULL
          for (l in unlist(core)) {
            if (!l %in% names(tables) && l %in% selected) {
              if (length(iphra_list_question_idx(iphra_tool_field(tl, "revised_survey"), l))) prev <- l
              next
            }
            has_rows <- FALSE
            if (l %in% names(tables)) {
              kept <- iphra_drop_empty_rows(tables[[l]])
              has_rows <- any(!is.na(kept$name))
            }
            ch <- iphra_sync_core_question(tl, l, keep = has_rows, after = prev)
            if (!is.null(ch)) questions <- c(questions, ch)
            if (has_rows) prev <- l
          }
        }
      }
      saved <- unique(saved)

      touch()
      if (length(problems)) {
        notify(paste(unique(problems), collapse = " "), "warning")
      } else {
        shiny::removeModal()
        suffix <- if (all_tools) paste0(" in ", length(roles), " tool(s)") else ""
        notify(if (length(saved)) paste0("Updated: ", paste(saved, collapse = ", "), suffix, ".",
                                         if (length(questions)) paste0(" Questions: ", paste(unique(questions), collapse = ", "), ".") else "") else "Nothing to update.")
      }
    },
    on_error = "warn",
    origin = "Tools Master: Update Core Survey Questions",
    hint = "Check the edited choice lists.")
  }
  shiny::observeEvent(input$core_save, save_core(FALSE))
  shiny::observeEvent(input$core_save_all, save_core(TRUE))

  # ---- Contextualize sectoral questions -----------------------------------------
  shiny::observeEvent(input$ctx_update, {
    r <- active_role()
    if (is.null(r)) return()
    edit_role(r)
    reset_ctx_state()
    version(version() + 1L)
    roles <- unique(c(r, get_all_roles()))
    shiny::showModal(shiny::modalDialog(
      title = "Contextualize Tool",
      size = "l", easyClose = FALSE,
      shiny::selectInput(
        ns("ctx_tool"), "Tool",
        choices = stats::setNames(roles, vapply(roles, label_of, character(1))),
        selected = r, width = "100%"
      ),
      shiny::p(class = "text-muted", "Edit question text and choices directly; right-click a choices table to insert or remove rows. Unsaved edits are discarded when switching tool."),
      shiny::uiOutput(ns("ctx_tabs_ui")),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton(ns("ctx_save"), "Save", class = "btn-primary", icon = shiny::icon("save"))
      )
    ))
  })

  shiny::observeEvent(input$ctx_tool, {
    if (is.null(input$ctx_tool) || identical(input$ctx_tool, edit_role())) return()
    edit_role(input$ctx_tool)
    reset_ctx_state()
    version(version() + 1L)
  }, ignoreInit = TRUE)

  ctx_prefixes <- c("ctx_generic", "ctx_hhdef", "ctx_vacc")
  bar_specs <- iphra_barrier_specs()
  vacc_specs <- iphra_vaccination_specs()
  bar_rows <- shiny::reactiveValues()
  bar_domain <- "Barrier Domain"

  # Clears widget values left over from a previously selected tool so that
  # they are not saved into the new one.
  reset_ctx_state <- function() {
    for (k in names(bar_specs)) bar_rows[[k]] <- NULL
    ids <- c(
      unlist(lapply(ctx_prefixes, function(p) paste0(p, c("_question", "_q", "_c")))),
      unlist(lapply(names(specs), function(k) {
        c(paste0("ctx_", k, "_q"), paste0("ctx_", k, "_c_", specs[[k]]$lists))
      })),
      paste0("ctx_bar_", names(bar_specs))
    )
    js <- paste0("Shiny.setInputValue('", ns(ids), "', null);", collapse = "")
    shiny::insertUI("body", "beforeEnd", shiny::tags$script(shiny::HTML(js)), immediate = TRUE, session = session)
  }

  question_editor_ui <- function(prefix, qchoices, selected = NULL) {
    shiny::tagList(
      shiny::selectizeInput(ns(paste0(prefix, "_question")), "Question (survey name)",
                            choices = qchoices, selected = selected, width = "100%"),
      shiny::h5("Question text by language"),
      rhandsontable::rHandsontableOutput(ns(paste0(prefix, "_q"))),
      shiny::h5("Choices"),
      shiny::uiOutput(ns(paste0(prefix, "_list_ui"))),
      rhandsontable::rHandsontableOutput(ns(paste0(prefix, "_c")))
    )
  }

  sector_tab <- function(key, note = NULL) {
    shiny::tabPanel(
      specs[[key]]$title, shiny::br(), note,
      shiny::h5("Questions"), rhandsontable::rHandsontableOutput(ns(paste0("ctx_", key, "_q"))),
      shiny::h5("Choices"),
      do.call(shiny::tabsetPanel, lapply(specs[[key]]$lists, function(l) {
        shiny::tabPanel(l, shiny::br(), rhandsontable::rHandsontableOutput(ns(paste0("ctx_", key, "_c_", l))))
      }))
    )
  }

  barrier_tab <- function(key) {
    sp <- bar_specs[[key]]
    shiny::tabPanel(
      sp$title, shiny::br(),
      shiny::div(
        class = "alert alert-info", style = "padding:8px;",
        "Try to select at least 2-3 choices per barrier domain."
      ),
      shiny::uiOutput(ns(paste0("ctx_bar_list_", key))),
      shiny::div(
        style = "margin-bottom:8px; display:flex; align-items:center; gap:6px;",
        shiny::tags$span(style = "color:#999; font-size:12px;", "Row No."),
        shiny::div(
          style = "width:70px; margin-bottom:-15px;",
          shiny::numericInput(ns(paste0("ctx_bar_row_", key)), NULL, value = NA, min = 1, step = 1)
        ),
        shiny::actionButton(ns(paste0("ctx_bar_add_", key)), "+", class = "btn-xs btn-default"),
        shiny::actionButton(ns(paste0("ctx_bar_rm_", key)), "-", class = "btn-xs btn-default")
      ),
      rhandsontable::rHandsontableOutput(ns(paste0("ctx_bar_", key)))
    )
  }

  vaccination_tab <- function(tool, codes, qnames) {
    meta <- iphra_ctx_meta(tool)$vaccination_ages
    present <- Filter(function(sp) sp$code %in% codes, vacc_specs)
    ages <- lapply(names(present), function(k) {
      sp <- present[[k]]
      cur <- meta[[k]] %||% list(min = sp$min, max = sp$max, unit = sp$unit)
      shiny::fluidRow(
        shiny::column(3, shiny::strong(sp$title), shiny::tags$small(paste0(" (", sp$code, ")"))),
        shiny::column(3, shiny::numericInput(ns(paste0("ctx_vacc_", k, "_min")), "Minimum age", cur$min, min = 0)),
        shiny::column(3, shiny::numericInput(ns(paste0("ctx_vacc_", k, "_max")), "Maximum age", cur$max, min = 0)),
        shiny::column(3, shiny::selectInput(ns(paste0("ctx_vacc_", k, "_unit")), "Unit", c("months", "years"), cur$unit))
      )
    })
    shiny::tabPanel(
      "Vaccination", shiny::br(),
      shiny::h5("Target age range"),
      if (length(ages)) ages else shiny::p(class = "text-muted", "No vaccination indicator with an age range is selected."),
      shiny::hr(),
      if (length(qnames)) {
        question_editor_ui("ctx_vacc", qnames)
      } else {
        shiny::p(class = "text-muted", "No vaccination questions found.")
      }
    )
  }

  output$ctx_tabs_ui <- shiny::renderUI({
    tool <- tool_now()
    shiny::req(tool)
    sv <- iphra_tool_field(tool, "revised_survey")
    qnames <- if (is.data.frame(sv) && "name" %in% names(sv)) {
      unique(sv$name[!is.na(sv$name) & !is.na(sv$type) & grepl("^(select_|text|integer|decimal|note)", sv$type)])
    } else character(0)
    codes <- iphra_tool_codes(tool)

    tabs <- list(shiny::tabPanel("Question", shiny::br(), question_editor_ui("ctx_generic", qnames)))
    if (iphra_is_household(tool)) {
      tabs <- c(tabs, list(shiny::tabPanel(
        "Household Definition", shiny::br(),
        shiny::p(class = "text-muted", "Edit the household definition note shown to enumerators."),
        question_editor_ui("ctx_hhdef", "note_household", "note_household")
      )))
      if ("12301" %in% codes) {
        tabs <- c(tabs, list(sector_tab("lcsi", shiny::div(
          class = "alert alert-warning", style = "padding:8px;",
          "For LCSI, define four stress-level, three crisis-level and three emergency-level coping behaviours.",
          shiny::tags$div(
            style = "margin-top:6px;",
            shiny::tags$span(style = "background:#fff3a8;padding:2px 6px;", "Stress"), " ",
            shiny::tags$span(style = "background:#f7b6b6;padding:2px 6px;", "Crisis"), " ",
            shiny::tags$span(style = "background:#8b0000;color:#fff;padding:2px 6px;", "Emergency")
          )
        ))))
      }
      for (k in names(bar_specs)) {
        if (bar_specs[[k]]$code %in% codes) tabs <- c(tabs, list(barrier_tab(k)))
      }
      vq <- iphra_indicator_questions(tool, vapply(vacc_specs, function(s) s$code, character(1)))
      if (any(vapply(vacc_specs, function(s) s$code, character(1)) %in% codes)) {
        tabs <- c(tabs, list(vaccination_tab(tool, codes, vq)))
      }
      mort <- if ("10501" %in% codes) {
        list(shiny::tabPanel("Mortality", shiny::br(), shiny::p(class = "text-muted", "No options available yet.")))
      } else list()
      tabs <- c(tabs, mort)
    }
    do.call(shiny::tabsetPanel, c(list(id = ns("ctx_tabs")), tabs))
  })

  ctx_lists <- list()
  # Question editors: one question, rows = languages.
  for (p in ctx_prefixes) {
    local({
      prefix <- p
      qin <- function() input[[paste0(prefix, "_question")]]
      qdf <- shiny::reactive({
        tool <- tool_now()
        q <- qin()
        shiny::req(tool, q, nzchar(q))
        rows <- iphra_survey_rows(tool, q)
        sv <- rows$survey
        langs <- iphra_tool_languages(tool)
        i <- rows$idx[1]
        get <- function(col) if (col %in% names(sv) && !is.na(i)) as.character(sv[[col]][i]) else NA_character_
        data.frame(
          Language = langs,
          Label = vapply(langs, function(l) get(paste0("label::", l)), character(1)),
          Hint = vapply(langs, function(l) get(paste0("hint::", l)), character(1)),
          stringsAsFactors = FALSE, row.names = NULL
        )
      })
      qlist <- shiny::reactive({
        tool <- tool_now()
        q <- qin()
        shiny::req(tool, q, nzchar(q))
        rows <- iphra_survey_rows(tool, q)
        ty <- if (length(rows$idx)) as.character(rows$survey$type[rows$idx[1]]) else NA_character_
        if (is.na(ty) || !grepl("^select_(one|multiple)\\s+", ty)) return(NA_character_)
        strsplit(trimws(sub("^select_(one|multiple)\\s+", "", ty)), "\\s+")[[1]][1]
      })
      ctx_lists[[prefix]] <<- qlist
      output[[paste0(prefix, "_q")]] <- rhandsontable::renderRHandsontable({
        iphra_hot(qdf(), readonly = "Language", height = 150)
      })
      output[[paste0(prefix, "_list_ui")]] <- shiny::renderUI({
        l <- qlist()
        if (is.na(l)) shiny::p(class = "text-muted", "This question has no choice list.") else shiny::p(class = "text-muted", paste("Choice list:", l))
      })
      output[[paste0(prefix, "_c")]] <- rhandsontable::renderRHandsontable({
        tool <- tool_now()
        l <- qlist()
        shiny::req(tool, !is.na(l))
        iphra_hot(iphra_choice_list_df(tool, l))
      })
    })
  }

  # Sector tabs: rows = questions, columns = label per language.
  sector_q_df <- function(tool, spec) {
    sv <- iphra_tool_field(tool, "revised_survey")
    nm <- unique(sv$name[!is.na(sv$name)])
    keep <- if (!is.null(spec$pattern)) nm[grepl(spec$pattern, nm)] else intersect(spec$names, nm)
    cols <- paste0("label::", iphra_tool_languages(tool))
    cols <- intersect(cols, names(sv))
    df <- sv[match(keep, sv$name), c("name", cols), drop = FALSE]
    df[] <- lapply(df, as.character)
    rownames(df) <- NULL
    df
  }

  for (k in names(specs)) {
    local({
      key <- k
      spec <- specs[[key]]
      output[[paste0("ctx_", key, "_q")]] <- rhandsontable::renderRHandsontable({
        tool <- tool_now()
        shiny::req(tool)
        iphra_hot(sector_q_df(tool, spec), readonly = "name", height = 220,
                  renderer = if (identical(key, "lcsi")) iphra_lcsi_renderer() else NULL)
      })
      for (l in spec$lists) {
        local({
          lname <- l
          output[[paste0("ctx_", key, "_c_", lname)]] <- rhandsontable::renderRHandsontable({
            tool <- tool_now()
            shiny::req(tool)
            iphra_hot(iphra_choice_list_df(tool, lname))
          })
        })
      }
    })
  }

  # Barrier tabs: choice list + a display-only index and a stored barrier domain.
  bar_base <- function(tool, key) {
    l <- iphra_indicator_list(tool, bar_specs[[key]]$code)
    if (is.na(l)) return(NULL)
    df <- iphra_choice_list_df(tool, l)
    dom <- iphra_ctx_meta(tool)$barrier_domains[[key]]
    df[[bar_domain]] <- if (length(dom) && nrow(df)) unname(dom[df$name]) else rep(NA_character_, nrow(df))
    df
  }

  bar_with_index <- function(df) {
    df <- df[, setdiff(names(df), "Index"), drop = FALSE]
    df <- df[, c(bar_domain, setdiff(names(df), bar_domain)), drop = FALSE]
    cbind(Index = as.character(seq_len(nrow(df))), df, stringsAsFactors = FALSE)
  }

  bar_current <- function(key) {
    hot <- input[[paste0("ctx_bar_", key)]]
    if (!is.null(hot)) {
      df <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.data.frame(df)) {
        df[] <- lapply(df, as.character)
        return(df[, setdiff(names(df), "Index"), drop = FALSE])
      }
    }
    shiny::isolate(bar_rows[[key]])
  }

  for (k in names(bar_specs)) {
    local({
      key <- k
      sp <- bar_specs[[key]]
      output[[paste0("ctx_bar_list_", key)]] <- shiny::renderUI({
        tool <- tool_now()
        shiny::req(tool)
        l <- iphra_indicator_list(tool, sp$code)
        if (is.na(l)) {
          shiny::p(class = "text-muted", paste0("No choice list found for indicator ", sp$code, "."))
        } else {
          shiny::p(class = "text-muted", paste0("Choice list: ", l, " (indicator ", sp$code, ")"))
        }
      })
      output[[paste0("ctx_bar_", key)]] <- rhandsontable::renderRHandsontable({
        tool <- tool_now()
        shiny::req(tool)
        df <- bar_rows[[key]] %||% bar_base(tool, key)
        shiny::req(df)
        iphra_hot(
          bar_with_index(df), readonly = "Index",
          dropdowns = stats::setNames(list(sp$domains), bar_domain)
        )
      })
      shiny::observeEvent(input[[paste0("ctx_bar_add_", key)]], {
        tool <- tool_now()
        df <- bar_current(key) %||% (if (is.null(tool)) NULL else bar_base(tool, key))
        if (is.null(df)) return()
        n <- input[[paste0("ctx_bar_row_", key)]]
        # Insert a blank row after row n (at the end when no valid row is given)
        n <- if (is.null(n) || is.na(n)) nrow(df) else min(max(as.integer(n), 0L), nrow(df))
        blank <- iphra_blank_rows(df, 1L)[nrow(df) + 1L, , drop = FALSE]
        bar_rows[[key]] <- rbind(df[seq_len(n), , drop = FALSE], blank, df[seq_len(nrow(df))[seq_len(nrow(df)) > n], , drop = FALSE])
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("ctx_bar_rm_", key)]], {
        tool <- tool_now()
        df <- bar_current(key) %||% (if (is.null(tool)) NULL else bar_base(tool, key))
        if (is.null(df) || !nrow(df)) return()
        n <- input[[paste0("ctx_bar_row_", key)]]
        n <- if (is.null(n) || is.na(n)) nrow(df) else as.integer(n)
        if (n < 1L || n > nrow(df)) {
          notify(paste0("Row No. must be between 1 and ", nrow(df), "."), "warning")
          return()
        }
        bar_rows[[key]] <- df[-n, , drop = FALSE]
      }, ignoreInit = TRUE)
    })
  }

  write_survey_text <- function(tool, qname, values) {
    rows <- iphra_survey_rows(tool, qname)
    sv <- rows$survey
    if (!length(rows$idx)) return(invisible(NULL))
    for (col in intersect(names(values), names(sv))) {
      sv[[col]][rows$idx] <- values[[col]]
    }
    tool$set(field = "..revised_survey", value = sv)
  }

  shiny::observeEvent(input$ctx_save, {
    r <- edit_role()
    tool <- if (is.null(r)) NULL else get_tool(r)
    if (is.null(tool)) return()
    phrutils::phr_try({
      problems <- character(0)
      saved <- character(0)

      for (prefix in ctx_prefixes) {
        gq <- input[[paste0(prefix, "_q")]]
        q <- input[[paste0(prefix, "_question")]]
        if (!is.null(gq) && !is.null(q) && nzchar(q)) {
          df <- rhandsontable::hot_to_r(gq)
          vals <- list()
          for (i in seq_len(nrow(df))) {
            vals[[paste0("label::", df$Language[i])]] <- df$Label[i]
            vals[[paste0("hint::", df$Language[i])]] <- df$Hint[i]
          }
          write_survey_text(tool, q, vals)
          saved <- c(saved, q)
        }
        gc <- input[[paste0(prefix, "_c")]]
        gl <- tryCatch(ctx_lists[[prefix]](), error = function(e) NA_character_)
        if (!is.null(gc) && !is.na(gl)) {
          msg <- iphra_save_choice_list(tool, gl, rhandsontable::hot_to_r(gc))
          if (is.null(msg)) saved <- c(saved, gl) else problems <- c(problems, msg)
        }
      }

      for (key in names(bar_specs)) {
        hot <- input[[paste0("ctx_bar_", key)]]
        l <- iphra_indicator_list(tool, bar_specs[[key]]$code)
        if (is.null(hot) || is.na(l)) next
        df <- rhandsontable::hot_to_r(hot)
        df[] <- lapply(df, as.character)
        choices <- df[, setdiff(names(df), c("Index", bar_domain)), drop = FALSE]
        msg <- iphra_save_choice_list(tool, l, choices)
        if (is.null(msg)) {
          dom <- stats::setNames(df[[bar_domain]], df$name)
          dom <- dom[!is.na(df$name) & nzchar(df$name)]
          iphra_ctx_meta_set(tool, "barrier_domains", c(
            iphra_ctx_meta(tool)$barrier_domains[setdiff(names(iphra_ctx_meta(tool)$barrier_domains), key)],
            stats::setNames(list(dom), key)
          ))
          saved <- c(saved, bar_specs[[key]]$title)
        } else {
          problems <- c(problems, msg)
        }
      }

      ages <- list()
      for (key in names(vacc_specs)) {
        mn <- input[[paste0("ctx_vacc_", key, "_min")]]
        mx <- input[[paste0("ctx_vacc_", key, "_max")]]
        un <- input[[paste0("ctx_vacc_", key, "_unit")]]
        if (is.null(mn) || is.null(mx) || is.null(un)) next
        if (is.na(mn) || is.na(mx) || mn > mx) {
          problems <- c(problems, paste0(vacc_specs[[key]]$title, ": minimum age must be a number not above the maximum age."))
          next
        }
        ages[[key]] <- list(min = mn, max = mx, unit = un)
      }
      if (length(ages)) {
        iphra_ctx_meta_set(tool, "vaccination_ages", utils::modifyList(iphra_ctx_meta(tool)$vaccination_ages %||% list(), ages))
        saved <- c(saved, "Vaccination ages")
      }

      for (key in names(specs)) {
        sq <- input[[paste0("ctx_", key, "_q")]]
        if (!is.null(sq)) {
          df <- rhandsontable::hot_to_r(sq)
          for (i in seq_len(nrow(df))) {
            vals <- as.list(df[i, setdiff(names(df), "name"), drop = FALSE])
            write_survey_text(tool, df$name[i], lapply(vals, as.character))
          }
          saved <- c(saved, specs[[key]]$title)
        }
        for (l in specs[[key]]$lists) {
          sc <- input[[paste0("ctx_", key, "_c_", l)]]
          if (is.null(sc)) next
          msg <- iphra_save_choice_list(tool, l, rhandsontable::hot_to_r(sc))
          if (is.null(msg)) saved <- c(saved, l) else problems <- c(problems, msg)
        }
      }

      touch()
      if (length(problems)) {
        notify(paste(problems, collapse = " "), "warning")
      } else {
        shiny::removeModal()
        notify(if (length(saved)) paste0("Updated: ", paste(unique(saved), collapse = ", "), ".") else "Nothing to update.")
      }
    },
    on_error = "warn",
    origin = "Tools Master: Contextualize Tool",
    hint = "Check the edited questions and choice lists.")
  })
}
