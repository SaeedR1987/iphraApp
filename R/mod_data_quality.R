#' Data monitoring and quality module
#'
#' Two high-level tabs:
#' * Monitoring: a leaflet map of household GPS points plus Overall,
#'   Enumerator and Cluster/Site monitoring tables produced by
#'   `DataAnalytics$generate_monitoring_report()` (stored under
#'   `tables$monitoring`).
#' * Quality Checks: browse the `phr::DataAnalytics` objects (generated in the
#'   Data Standardization step), their visualizations and plausibility tables.
#'
#' Analytics objects are stored in the `"analytics"` session module as a named
#' list keyed `"<dataset> / <type>"`.
#'
#' @param id Module id.
#' @param lang_r Reactive returning the active UI language.
#' @noRd
mod_data_quality_ui <- function(id) {
  ns <- shiny::NS(id)
  summary_tab <- function(key, title) {
    shiny::tabPanel(
      title, value = key,
      shiny::div(
        style = "margin-top:10px;",
        shiny::uiOutput(ns(paste0(key, "_select"))),
        shiny::uiOutput(ns(paste0(key, "_view")))
      )
    )
  }
  shiny::tagList(
    shiny::tags$head(shiny::tags$script(shiny::HTML(iphra_table_sort_js)), shiny::tags$style(shiny::HTML(
      ".phr-sortable th{cursor:pointer; user-select:none;}
       .phr-sortable th.phr-asc::after{content:' \\25B2'; font-size:.7em;}
       .phr-sortable th.phr-desc::after{content:' \\25BC'; font-size:.7em;}"
    ))),
    shiny::uiOutput(ns("toolbar")),
    shiny::tabsetPanel(
    id = ns("main_tabs"),
    shiny::tabPanel(
      shiny::textOutput(ns("lbl_monitoring"), inline = TRUE), value = "monitoring",
      shiny::div(
        style = "margin-top:12px;",
        shiny::fluidRow(
          shiny::column(
            5,
            shiny::uiOutput(ns("map_note")),
            leaflet::leafletOutput(ns("map"), height = 520)
          ),
          shiny::column(
            7,
            shiny::uiOutput(ns("monitor_empty")),
            shiny::tabsetPanel(
              id = ns("summary_tabs"),
              summary_tab("overall", "Overall"),
              summary_tab("enumerator", "Enumerator"),
              summary_tab("cluster", "Cluster/Site")
            )
          )
        )
      )
    ),
    shiny::tabPanel(
      shiny::textOutput(ns("lbl_quality"), inline = TRUE), value = "quality_checks",
      shiny::div(
        style = "margin-top:12px;",
        shiny::uiOutput(ns("qc_empty")),
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::uiOutput(ns("viz_select")),
            shiny::plotOutput(ns("viz_plot"), height = 480)
          ),
          shiny::column(
            6,
            shiny::uiOutput(ns("tbl_select")),
            shiny::uiOutput(ns("tbl_view"))
          )
        )
      )
    )
    )
  )
}

# Recursively list the leaf items (non-plain-list objects) of a nested list
iphra_flatten_items <- function(x, path = character()) {
  if (is.null(x)) return(list())
  is_container <- is.list(x) && !is.data.frame(x) && is.null(attr(x, "class"))
  if (!is_container) return(stats::setNames(list(x), paste(path, collapse = "/")))
  out <- list()
  nms <- names(x) %||% as.character(seq_along(x))
  for (i in seq_along(x)) out <- c(out, iphra_flatten_items(x[[i]], c(path, nms[i])))
  out
}

# Underlying data frame of a flextable (or the data frame itself)
iphra_flextable_df <- function(x) {
  if (inherits(x, "flextable")) as.data.frame(x$body$dataset, check.names = FALSE) else x
}

# Client-side column sorting for tables rendered inside `.phr-sortable`
# (click a header cell to sort, click again to reverse).
iphra_table_sort_js <- "
(function() {
  if (window.phrSortInit) return; window.phrSortInit = true;
  var num = function(s) {
    var v = parseFloat(String(s).replace(/[,%\\s]/g, ''));
    return isNaN(v) ? null : v;
  };
  document.addEventListener('click', function(e) {
    var th = e.target.closest ? e.target.closest('.phr-sortable thead th') : null;
    if (!th) return;
    var table = th.closest('table'), row = th.parentNode;
    var heads = table.querySelectorAll('thead tr');
    if (row !== heads[heads.length - 1]) return;
    var idx = Array.prototype.indexOf.call(row.children, th);
    var dir = th.classList.contains('phr-asc') ? -1 : 1;
    Array.prototype.forEach.call(row.children, function(c) { c.classList.remove('phr-asc', 'phr-desc'); });
    th.classList.add(dir === 1 ? 'phr-asc' : 'phr-desc');
    var body = table.querySelector('tbody');
    var rows = Array.prototype.slice.call(body.querySelectorAll('tr'));
    rows.sort(function(a, b) {
      var x = (a.children[idx] || {}).textContent || '', y = (b.children[idx] || {}).textContent || '';
      var nx = num(x), ny = num(y);
      if (nx !== null && ny !== null) return (nx - ny) * dir;
      if (nx !== null) return -1;
      if (ny !== null) return 1;
      return x.localeCompare(y, undefined, {numeric: true}) * dir;
    });
    rows.forEach(function(r) { body.appendChild(r); });
  });
})();
"

# Render a data frame or flextable as scrollable, column-sortable read-only HTML
iphra_table_html <- function(x) {
  if (is.data.frame(x)) x <- flextable::flextable(utils::head(iphra_display_frame(as.data.frame(x)), 2000L))
  if (inherits(x, "flextable")) {
    shiny::div(class = "phr-sortable", style = "overflow:auto; max-height:520px;", flextable::htmltools_value(x))
  } else {
    shiny::div(class = "text-muted", "This item cannot be displayed as a table.")
  }
}

mod_data_quality_server <- function(id, lang_r = function() "en") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    iphra_session <- get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))

    output$lbl_monitoring <- shiny::renderText(tx("Monitoring"))
    output$lbl_quality <- shiny::renderText(tx("Quality Checks"))
    shiny::outputOptions(output, "lbl_monitoring", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "lbl_quality", suspendWhenHidden = FALSE)

    datasets_r <- iphra_session$get_module_reactive("datasets")
    datasets <- shiny::reactive(datasets_r() %||% list())
    analytics_r <- iphra_session$get_module_reactive("analytics")
    analytics <- shiny::reactive(analytics_r() %||% list())

    completed <- iphra_quality_complete_rv(session)
    output$toolbar <- shiny::renderUI({
      an_names <- names(analytics())
      btn <- function(x, color) shiny::tagAppendAttributes(x, class = paste("phr-act", paste0("phr-act--", color)))
      phrshiny::phr_actions_panel(
        shiny::tags$style(shiny::HTML(
          ".phr-cl-left .form-group{margin-bottom:4px;}
           .phr-act{width:100%; height:100%; min-height:34px; font-size:11px; padding:4px 5px;
             line-height:1.2; white-space:normal; color:#333; border:1px solid rgba(0,0,0,.15);}
           .phr-act--blue{background:#d6e8fa;} .phr-act--teal{background:#d3f0ec;}
           .phr-act--purple{background:#e6dcf5;} .phr-act--yellow{background:#fbf0c4;}
           .phr-act--orange{background:#fde0c8;} .phr-act--green{background:#d4efd6;}
           .phr-act--red{background:#f8d0d0;} .phr-act--grey{background:#e4e7ea;}
           .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}"
        )),
        shiny::div(
          style = "display:flex; gap:16px; align-items:flex-start; flex-wrap:wrap;",
          shiny::div(
            class = "phr-cl-left", style = "min-width:300px;",
            shiny::selectInput(
              ns("analytics_obj"), label = NULL,
              choices = if (length(an_names)) an_names else stats::setNames("", tx("No analytics objects yet")),
              selected = shiny::isolate(input$analytics_obj), width = "100%"
            )
          ),
          shiny::div(
            style = "display:grid; grid-template-columns:repeat(6, minmax(100px, 1fr)); gap:6px; flex:1;",
            btn(shiny::actionButton(ns("load_features"), tx("Load Map Features"), icon = shiny::icon("map-location-dot")), "blue"),
            shiny::uiOutput(ns("complete_one_ui"), style = "display:contents;"),
            shiny::uiOutput(ns("complete_all_ui"), style = "display:contents;"),
            btn(shiny::downloadButton(ns("export_map"), tx("Export Map")), "orange"),
            btn(shiny::downloadButton(ns("export_image"), tx("Export Image")), "orange"),
            btn(shiny::downloadButton(ns("export_table"), tx("Export Table")), "orange")
          )
        )
      )
    })

    complete_btn <- function(id, all) {
      an_names <- names(analytics())
      nms <- if (all) an_names else input$analytics_obj
      done <- length(nms) > 0 && nzchar(nms[1]) && all(nms %in% completed())
      lab <- if (all) {
        if (done) tx("Mark All Incomplete") else tx("Mark All Complete")
      } else {
        if (done) tx("Mark Incomplete") else tx("Mark Complete")
      }
      shiny::actionButton(ns(id), lab, icon = shiny::icon(if (done) "rotate-left" else "flag-checkered"),
                          class = paste("phr-act", if (done) "phr-act--red" else "phr-act--green"))
    }
    output$complete_one_ui <- shiny::renderUI(complete_btn("mark_complete", FALSE))
    output$complete_all_ui <- shiny::renderUI(complete_btn("mark_all_complete", TRUE))
    toggle_complete <- function(nms) {
      nms <- nms[!is.na(nms) & nzchar(nms)]
      shiny::req(length(nms) > 0)
      cur <- completed()
      completed(if (all(nms %in% cur)) setdiff(cur, nms) else union(cur, nms))
    }
    shiny::observeEvent(input$mark_complete, toggle_complete(input$analytics_obj))
    shiny::observeEvent(input$mark_all_complete, toggle_complete(names(analytics())))
    refresh <- shiny::reactiveVal(0L)

    current_an <- shiny::reactive({
      refresh()
      an <- analytics()
      nm <- input$analytics_obj
      if (is.null(nm) || !nzchar(nm) || is.null(an[[nm]])) NULL else an[[nm]]
    })

    # ---- Monitoring -------------------------------------------------------
    hh_obj <- shiny::reactive({
      refresh()
      ds <- datasets()
      hh <- Filter(function(o) inherits(o, "HouseholdData"), ds)
      sel <- sub(" / .*$", "", input$analytics_obj %||% "")
      if (sel %in% names(hh)) hh[[sel]] else if (length(hh)) hh[[1]] else NULL
    })

    hh_info <- shiny::reactive({
      obj <- hh_obj()
      if (is.null(obj)) return(NULL)
      df <- tryCatch(obj$get_data("standardized"), error = function(e) NULL)
      if (is.null(df)) df <- tryCatch(obj$get_data("raw"), error = function(e) NULL)
      if (!is.data.frame(df)) return(NULL)
      vm <- tryCatch(obj$get(field = "..variable_map"), error = function(e) list())
      col <- function(role) {
        v <- vm[[role]]
        v <- if (is.null(v)) NA_character_ else as.character(unlist(v))[1]
        if (!is.na(v) && v %in% names(df)) v else NA_character_
      }
      list(
        df = as.data.frame(df),
        lat = col("gps_lat"), lon = col("gps_lon"), enum = col("enum_id"),
        cluster = col("cluster_id"), stratum = col("stratum"), date = col("date_survey")
      )
    })

    output$monitor_empty <- shiny::renderUI({
      if (!is.null(hh_info())) return(NULL)
      phrshiny::phr_info_panel(
        tx("Import a Household dataset in the Data Import step to see monitoring summaries."),
        title = tx("No household data available")
      )
    })

    output$map_note <- shiny::renderUI({
      info <- hh_info()
      if (is.null(info) || (!is.na(info$lat) && !is.na(info$lon))) return(NULL)
      shiny::div(class = "text-muted", style = "margin-bottom:6px;",
                 tx("No household GPS variables (gps_lat, gps_lon) are mapped in the variable map."))
    })

    extra_layers <- shiny::reactiveVal(list())

    map_widget <- shiny::reactive({
      info <- hh_info()
      m <- leaflet::addTiles(leaflet::leaflet())
      lyr <- extra_layers()
      hh_ok <- FALSE
      if (!is.null(info) && !is.na(info$lat) && !is.na(info$lon)) {
        df <- info$df
        lat <- suppressWarnings(as.numeric(df[[info$lat]]))
        lon <- suppressWarnings(as.numeric(df[[info$lon]]))
        ok <- is.finite(lat) & is.finite(lon) & abs(lat) <= 90 & abs(lon) <= 180 & !(lat == 0 & lon == 0)
        if (any(ok)) {
          hh_ok <- TRUE
          popup <- vapply(which(ok), function(i) {
            parts <- c(
              if (!is.na(info$enum)) paste0(tx("Enumerator"), ": ", df[[info$enum]][i]),
              if (!is.na(info$cluster)) paste0(tx("Cluster"), ": ", df[[info$cluster]][i]),
              if (!is.na(info$stratum)) paste0(tx("Stratum"), ": ", df[[info$stratum]][i])
            )
            paste(htmltools::htmlEscape(parts), collapse = "<br>")
          }, character(1))
          m <- leaflet::addCircleMarkers(
            m, lng = lon[ok], lat = lat[ok], radius = 4, stroke = FALSE,
            fillColor = "#EE5859", fillOpacity = 0.7, popup = popup, group = tx("Household points"),
            clusterOptions = leaflet::markerClusterOptions()
          )
        }
      }
      for (ly in lyr) m <- iphra_add_map_layer(m, ly)
      if (length(lyr)) {
        groups <- c(if (hh_ok) tx("Household points"), vapply(lyr, function(l) l$name, character(1)))
        m <- leaflet::addLayersControl(m, overlayGroups = groups, options = leaflet::layersControlOptions(collapsed = FALSE))
      }
      if (!hh_ok && !length(lyr)) m <- leaflet::setView(m, lng = 0, lat = 10, zoom = 2)
      m
    })
    output$map <- leaflet::renderLeaflet(map_widget())

    # ---- Load supplemental map features ------------------------------------
    lf_parsed <- shiny::reactive({
      fi <- input$lf_file
      shiny::req(fi)
      tryCatch(iphra_read_map_features(fi), error = function(e) {
        shiny::showNotification(paste(tx("Could not read the file(s):"), conditionMessage(e)), type = "error")
        NULL
      })
    })

    shiny::observeEvent(input$load_features, {
      shiny::showModal(shiny::modalDialog(
        title = tx("Load Map Features"), easyClose = TRUE, size = "m",
        shiny::p(class = "text-muted",
                 tx("Select a CSV of GPS points, a GeoJSON/GeoPackage file, a zipped shapefile, or the .shp/.dbf/.shx/.prj files of a shapefile together.")),
        shiny::fileInput(ns("lf_file"), NULL, multiple = TRUE, width = "100%",
                         accept = c(".csv", ".zip", ".shp", ".shx", ".dbf", ".prj", ".cpg", ".geojson", ".json", ".gpkg")),
        shiny::uiOutput(ns("lf_options")),
        footer = shiny::tagList(
          shiny::actionButton(ns("lf_clear"), tx("Clear loaded layers"), icon = shiny::icon("trash")),
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("lf_add"), tx("Add to Map"), class = "btn-primary")
        )
      ))
    })

    output$lf_options <- shiny::renderUI({
      p <- lf_parsed()
      if (is.null(p)) return(NULL)
      cols <- setdiff(names(p$data), if (p$kind == "sf") attr(p$data, "sf_column") else character(0))
      guess <- function(pat) {
        hit <- cols[grepl(pat, cols, ignore.case = TRUE)]
        if (length(hit)) hit[1] else cols[1]
      }
      shiny::tagList(
        shiny::textInput(ns("lf_name"), tx("Layer name"), value = p$name),
        if (p$kind == "csv") shiny::fluidRow(
          shiny::column(6, shiny::selectInput(ns("lf_lat"), tx("Latitude column"), cols, selected = guess("^lat|latitude|gps_lat|_y$|^y$"))),
          shiny::column(6, shiny::selectInput(ns("lf_lon"), tx("Longitude column"), cols, selected = guess("^lon|lng|longitude|gps_lon|_x$|^x$")))
        ),
        shiny::fluidRow(
          shiny::column(6, shiny::selectInput(ns("lf_label"), tx("Label (popup) column"),
                                              c(stats::setNames("", tx("None")), cols))),
          shiny::column(6, shiny::selectInput(ns("lf_color"), tx("Colour"),
                                              c(Blue = "#1f78b4", Green = "#33a02c", Orange = "#ff7f00",
                                                Purple = "#6a3d9a", Black = "#000000", Red = "#e31a1c")))
        )
      )
    })

    shiny::observeEvent(input$lf_add, {
      p <- lf_parsed()
      shiny::req(p)
      ly <- list(
        name = if (nzchar(input$lf_name %||% "")) input$lf_name else p$name,
        kind = p$kind, data = p$data,
        lat = input$lf_lat, lon = input$lf_lon,
        label = input$lf_label %||% "", color = input$lf_color %||% "#1f78b4"
      )
      if (p$kind == "csv") {
        la <- suppressWarnings(as.numeric(p$data[[ly$lat]]))
        lo <- suppressWarnings(as.numeric(p$data[[ly$lon]]))
        if (!any(is.finite(la) & is.finite(lo))) {
          shiny::showNotification(tx("The selected latitude/longitude columns contain no valid coordinates."), type = "error")
          return()
        }
      }
      extra_layers(c(extra_layers(), list(ly)))
      shiny::removeModal()
    })
    shiny::observeEvent(input$lf_clear, {
      extra_layers(list())
      shiny::removeModal()
    })

    # Monitoring tables are produced by DataAnalytics$generate_monitoring_report()
    # and stored under tables$monitoring$<overall|enum_id|cluster>.
    monitor_tables <- shiny::reactive({
      an <- current_an()
      shiny::req(an)
      an$tables[["monitoring"]]
    })
    monitor_roles <- c(overall = "overall", enumerator = "enum_id", cluster = "cluster")
    scope_navs <- list()

    for (scope in names(monitor_roles)) {
      local({
        scope <- scope
        role <- monitor_roles[[scope]]
        nav <- shiny::reactive({
          mon <- monitor_tables()
          if (is.null(mon[[role]])) return(NULL)
          iphra_nested_nav(ns, paste0("mon_", scope), mon[[role]], input)
        })
        scope_navs[[scope]] <<- nav
        output[[paste0(scope, "_select")]] <- shiny::renderUI({
          nv <- nav()
          if (is.null(nv)) return(NULL)
          nv$ui
        })
        output[[paste0(scope, "_view")]] <- shiny::renderUI({
          nv <- nav()
          if (is.null(nv)) {
            return(shiny::div(
              class = "text-muted",
              tx("No monitoring tables available. Run Generate Analytics in the Data Standardization step, and make sure the needed variables are mapped.")
            ))
          }
          if (identical(input[[paste0("mon_", scope, "_1")]], "flags") && is.data.frame(iphra_flextable_df(nv$leaf))) {
            return(DT::DTOutput(ns(paste0(scope, "_flags"))))
          }
          leaf <- nv$leaf
          if (is.data.frame(leaf) || inherits(leaf, "flextable")) iphra_table_html(leaf)
          else iphra_print_leaf(leaf)
        })
        output[[paste0(scope, "_flags")]] <- DT::renderDT({
          nv <- nav()
          shiny::req(nv)
          df <- iphra_flextable_df(nv$leaf)
          shiny::req(is.data.frame(df))
          chr <- names(df)[vapply(df, function(v) is.character(v) || is.factor(v), logical(1))]
          for (cn in chr) df[[cn]] <- factor(df[[cn]])
          DT::datatable(df, rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
        })
      })
    }

    # ---- Quality checks -----------------------------------------------------
    output$qc_empty <- shiny::renderUI({
      if (length(datasets())) return(NULL)
      phrshiny::phr_info_panel(
        tx("Import and standardize a dataset first, then use Generate Analytics in the Data Standardization step."),
        title = tx("No datasets available")
      )
    })

    viz_nav <- shiny::reactive({
      an <- current_an(); shiny::req(an)
      iphra_nested_nav(ns, "qc_viz", an$visualizations, input)
    })
    tbl_nav <- shiny::reactive({
      an <- current_an(); shiny::req(an)
      tbls <- an$tables
      if (is.list(tbls) && !is.null(names(tbls))) {
        plaus <- tbls[grepl("plausibility", names(tbls), fixed = TRUE)]
        if (length(plaus)) tbls <- plaus
      }
      iphra_nested_nav(ns, "qc_tbl", tbls, input)
    })
    is_empty <- function(x) is.null(x) || (is.list(x) && !is.data.frame(x) && !length(x))
    plot_classes <- c("ggplot", "gg", "gtable", "grob", "recordedplot")

    output$viz_select <- shiny::renderUI({
      nv <- viz_nav()
      if (is_empty(nv$leaf)) {
        return(shiny::div(class = "text-muted", tx("No visualizations available.")))
      }
      nv$ui
    })
    output$viz_plot <- shiny::renderPlot({
      leaf <- viz_nav()$leaf
      shiny::req(inherits(leaf, plot_classes))
      print(leaf)
    })

    output$tbl_select <- shiny::renderUI({
      nv <- tbl_nav()
      if (is_empty(nv$leaf)) {
        return(shiny::div(class = "text-muted", tx("No tables available.")))
      }
      nv$ui
    })
    output$tbl_view <- shiny::renderUI({
      leaf <- tbl_nav()$leaf
      if (is_empty(leaf)) return(NULL)
      if (is.data.frame(leaf) || inherits(leaf, "flextable")) iphra_table_html(leaf)
      else iphra_print_leaf(leaf)
    })

    # ---- Exports -------------------------------------------------------------
    stamp <- function(prefix) {
      paste0(prefix, "_", gsub("[^A-Za-z0-9_-]", "_", input$analytics_obj %||% "analytics"),
             "_", format(Sys.Date(), "%Y%m%d"))
    }
    output$export_map <- shiny::downloadHandler(
      filename = function() paste0(stamp("monitoring_map"), ".html"),
      content = function(file) htmlwidgets::saveWidget(map_widget(), file, selfcontained = TRUE)
    )
    output$export_image <- shiny::downloadHandler(
      filename = function() paste0(stamp("quality_plot"), ".png"),
      content = function(file) {
        leaf <- viz_nav()$leaf
        shiny::req(inherits(leaf, plot_classes))
        grDevices::png(file, width = 1800, height = 1100, res = 150)
        on.exit(grDevices::dev.off(), add = TRUE)
        print(leaf)
      }
    )
    output$export_table <- shiny::downloadHandler(
      filename = function() paste0(stamp("quality_table"), ".xlsx"),
      content = function(file) {
        leaf <- if (identical(input$main_tabs, "quality_checks")) {
          tbl_nav()$leaf
        } else {
          nv <- scope_navs[[input$summary_tabs %||% "overall"]]()
          shiny::req(nv)
          nv$leaf
        }
        df <- iphra_flextable_df(leaf)
        shiny::req(is.data.frame(df))
        writexl::write_xlsx(list(Table = df), path = file)
      }
    )
  })
}

# Add one user-loaded layer (see iphra_read_map_features) to a leaflet map
iphra_add_map_layer <- function(m, ly) {
  popup <- NULL
  if (nzchar(ly$label)) popup <- htmltools::htmlEscape(as.character(ly$data[[ly$label]]))
  if (ly$kind == "csv") {
    la <- suppressWarnings(as.numeric(ly$data[[ly$lat]]))
    lo <- suppressWarnings(as.numeric(ly$data[[ly$lon]]))
    ok <- is.finite(la) & is.finite(lo)
    return(leaflet::addCircleMarkers(
      m, lng = lo[ok], lat = la[ok], radius = 5, color = ly$color, fillColor = ly$color,
      fillOpacity = 0.8, weight = 1, popup = if (!is.null(popup)) popup[ok], group = ly$name
    ))
  }
  gt <- as.character(unique(sf::st_geometry_type(ly$data)))[1]
  if (grepl("POINT", gt)) {
    leaflet::addCircleMarkers(m, data = ly$data, radius = 5, color = ly$color, fillColor = ly$color,
                              fillOpacity = 0.8, weight = 1, popup = popup, group = ly$name)
  } else if (grepl("LINE", gt)) {
    leaflet::addPolylines(m, data = ly$data, color = ly$color, weight = 2, popup = popup, group = ly$name)
  } else {
    leaflet::addPolygons(m, data = ly$data, color = ly$color, weight = 1.5, fillOpacity = 0.15,
                         popup = popup, group = ly$name)
  }
}

# Read an uploaded CSV, GeoJSON, GeoPackage or shapefile (loose files or zip).
# `fi` is the data frame returned by shiny::fileInput(multiple = TRUE).
iphra_read_map_features <- function(fi) {
  dir <- tempfile("mapfeat"); dir.create(dir)
  file.copy(fi$datapath, file.path(dir, fi$name))
  zips <- fi$name[tolower(tools::file_ext(fi$name)) == "zip"]
  for (z in zips) utils::unzip(file.path(dir, z), exdir = dir)
  files <- list.files(dir, recursive = TRUE, full.names = TRUE)
  ext <- tolower(tools::file_ext(files))
  base <- function(f) tools::file_path_sans_ext(basename(f))
  if (any(ext == "csv")) {
    f <- files[ext == "csv"][1]
    return(list(kind = "csv", name = base(f),
                data = utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)))
  }
  f <- files[ext %in% c("shp", "geojson", "json", "gpkg")][1]
  if (is.na(f)) stop("no supported file found (csv, shp, geojson, gpkg)")
  x <- sf::st_read(f, quiet = TRUE)
  x <- sf::st_zm(x)
  if (is.na(sf::st_crs(x))) sf::st_crs(x) <- 4326
  list(kind = "sf", name = base(f), data = sf::st_transform(x, 4326))
}
