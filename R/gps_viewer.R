#' Interactive viewer for the GPS collar data
#'
#' Opens a Shiny app for browsing the GPS collar fixes in \code{tblGPSData} and the deployments in
#' \code{tblGPSDeployments} (hyenadata package):
#' \itemize{
#'   \item filters by clan, data set, deployment and dates
#'   \item a map of valid fixes (optionally also QC-flagged fixes, by flag type) on satellite imagery, with tracks
#'   \item a timeline of coverage per deployment; click a bar to add it to or remove it from the selection
#'   \item tables of the selected deployments and of a fix clicked on the map
#' }
#' The app only reads the data; nothing is written. Above \code{max points on map} fixes, each deployment is
#' thinned evenly for display.
#'
#' Needs the packages shiny, bslib, leaflet, data.table and ggplot2, and an internet connection for the map tiles.
#'
#' @param fixes Optional. tblGPSData, or a subset of its rows. Default: loaded from hyenadata.
#' @param deployments Optional. tblGPSDeployments, or a subset. Default: loaded from hyenadata.
#' @param ... Passed to \code{shiny::runApp()}, e.g. \code{launch.browser = TRUE} or \code{port}.
#'
#' @return Runs the app until it is closed.
#'
#' @examples
#' \dontrun{
#' gps_viewer()
#'
#' # only the 2026 Savanna Tracking deployments
#' data(tblGPSData, tblGPSDeployments, package = 'hyenadata')
#' gps_viewer(deployments = subset(tblGPSDeployments, tag_manufacturer_name == 'Savanna Tracking'))
#' }
#'
#' @export
gps_viewer <- function(fixes = NULL, deployments = NULL, ...) {
  gps_viewer_check_packages()
  shiny::runApp(gps_viewer_app(fixes, deployments), ...)
}

# ---- internals ----------------------------------------------------------------------------------

.datatable.aware <- TRUE

utils::globalVariables(c(
  ':=', '.SD', '.N', 'J','qc_flags', 'timestamp_local', 'timestamp_utc', 'clan', 'deployment_id', 'dataset', 'qc_ok',
  'lat', 'lon', 'first_ok_local', 'last_ok_local', 'start', 'end', 'clan_lab', 'sel', 'y', 'id',
  'tag_manufacturer_name', 'tag_id', 'deploy_on_date', 'deploy_off_date', 'n_ok', 'i.clan', 'i.dataset'))

gps_viewer_check_packages <- function() {
  pk <- c('shiny', 'bslib', 'leaflet', 'data.table', 'ggplot2')
  miss <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss))
    stop('gps_viewer() needs these packages: install.packages(c(', paste0("'", miss, "'", collapse = ', '), '))', call. = FALSE)
  invisible(TRUE)
}

# Fixes and deployments as keyed data.tables, plus a label saying where they came from
gps_viewer_data <- function(fixes = NULL, deployments = NULL) {
  src <- 'supplied tables'
  if (is.null(fixes) || is.null(deployments)) {
    if (!requireNamespace('hyenadata', quietly = TRUE) ||
        !all(c('tblGPSData', 'tblGPSDeployments') %in% utils::data(package = 'hyenadata')$results[, 'Item']))
      stop('tblGPSData and tblGPSDeployments are not in the installed hyenadata package; update it, or pass the tables.', call. = FALSE)
    e <- new.env()
    utils::data(list = c('tblGPSData', 'tblGPSDeployments'), package = 'hyenadata', envir = e)
    if (is.null(fixes)) fixes <- e$tblGPSData
    if (is.null(deployments)) deployments <- e$tblGPSDeployments
    src <- paste('hyenadata', as.character(utils::packageVersion('hyenadata')))
  }
  fx <- data.table::as.data.table(fixes); dep <- data.table::as.data.table(deployments)
  need_fx <- c('deployment_id', 'id', 'collar_id', 'timestamp_utc', 'lat', 'lon', 'utm_e', 'utm_n', 'altitude_m', 'dop',
               'n_sats', 'qc_ok', 'qc_flags')
  need_dep <- c('deployment_id', 'id', 'tag_id', 'tag_manufacturer_name', 'deploy_on_date', 'deploy_off_date', 'clan',
                'dataset', 'n_ok', 'first_ok_local', 'last_ok_local')
  miss <- c(setdiff(need_fx, names(fx)), setdiff(need_dep, names(dep)))
  if (length(miss)) stop('Missing columns: ', paste(unique(miss), collapse = ', '), call. = FALSE)
  fx <- fx[deployment_id %in% dep$deployment_id]
  fx[is.na(qc_flags), qc_flags := '']
  fx[, timestamp_local := timestamp_utc + 3 * 3600]   # EAT (UTC+3, no daylight saving); display only
  fx[, date := as.Date(format(timestamp_local, '%Y-%m-%d', tz = 'UTC'))]
  dep[, clan := data.table::fifelse(is.na(clan), 'unknown', clan)]
  fx[dep, `:=`(clan = i.clan, dataset = i.dataset), on = 'deployment_id']
  data.table::setkey(fx, deployment_id, timestamp_utc)
  list(fx = fx, dep = dep, source = src)
}

gps_clan_names <- c(talek = 'Talek', serena.n = 'Serena N', serena.s = 'Serena S', pond = 'Pond', kcm = 'KCM',
                    cool.beans = 'Cool Beans', happy.zebra = 'Happy Zebra', fig.tree = 'Fig Tree', mara.river = 'Mara River')
gps_lab_clan <- function(x) ifelse(x %in% names(gps_clan_names), gps_clan_names[x], x)
gps_day <- function(x) as.Date(substr(format(x), 1, 10))

# The Shiny app object
gps_viewer_app <- function(fixes = NULL, deployments = NULL) {
  gps_viewer_check_packages()
  D <- gps_viewer_data(fixes, deployments)
  if (!nrow(D$fx)) stop('No fixes to show.', call. = FALSE)
  lab_clan <- gps_lab_clan
  dep_data <- D$dep[deployment_id %in% unique(D$fx$deployment_id)]
  dep_choices <- split(dep_data$deployment_id, lab_clan(dep_data$clan))
  flag_types <- c('outside_deployment', 'camp_point', 'stationary_run', 'off_animal', 'low_quality', 'speed',
                  'conflict', 'out_of_region', 'missing_coords')
  date_lim <- range(D$fx[qc_ok == TRUE, date])
  if (any(!is.finite(date_lim))) date_lim <- range(D$fx$date)
  pal_n <- c('#1b9e77', '#d95f02', '#7570b3', '#e7298a', '#66a61e', '#e6ab02', '#a6761d', '#1f78b4',
             '#e31a1c', '#6a3d9a', '#b15928', '#33a02c', '#fb9a99', '#cab2d6', '#ff7f00', '#666666')

  # ---- UI ----
  ui <- bslib::page_sidebar(
    title = 'Mara hyena GPS viewer',
    theme = bslib::bs_theme(version = 5, bootswatch = 'flatly'),
    sidebar = bslib::sidebar(width = 330,
      shiny::selectizeInput('clan', 'Clans', choices = sort(unique(lab_clan(dep_data$clan))), multiple = TRUE,
                            options = list(placeholder = 'all clans')),
      shiny::selectizeInput('dataset', 'Data sets', choices = sort(unique(dep_data$dataset)), multiple = TRUE,
                            options = list(placeholder = 'all data sets')),
      shiny::selectizeInput('deps', 'Deployments (animal_collar)', choices = dep_choices, multiple = TRUE,
                            options = list(placeholder = 'pick, or click bars in the timeline')),
      shiny::dateRangeInput('dates', 'Dates (local)', start = date_lim[1], end = date_lim[2], min = date_lim[1], max = date_lim[2]),
      shiny::checkboxInput('tracks', 'Connect fixes as tracks', TRUE),
      shiny::checkboxInput('flagged', 'Also show flagged fixes', FALSE),
      shiny::conditionalPanel('input.flagged', shiny::checkboxGroupInput('flag_types', NULL, choices = flag_types, selected = flag_types)),
      shiny::sliderInput('max_pts', 'Max points on map', min = 5000, max = 100000, value = 30000, step = 5000),
      shiny::helpText(shiny::textOutput('n_shown')),
      shiny::actionButton('clear', 'Clear selection', class = 'btn-sm btn-outline-secondary'),
      shiny::tags$small(class = 'text-muted', paste('Data:', D$source))
    ),
    bslib::layout_columns(col_widths = c(12, 12), row_heights = c('62vh', 'auto'),
      bslib::card(full_screen = TRUE, bslib::card_body(padding = 0, leaflet::leafletOutput('map', height = '100%'))),
      bslib::navset_card_tab(
        bslib::nav_panel('Timeline', shiny::plotOutput('timeline', height = 'auto', click = 'tl_click')),
        bslib::nav_panel('Deployments', shiny::tableOutput('dep_table')),
        bslib::nav_panel('Clicked fix', shiny::tableOutput('fix_table'))
      )
    )
  )

  # ---- server ----
  server <- function(input, output, session) {
    # deployments matching the clan / data set filters
    dep_filtered <- shiny::reactive({
      x <- dep_data
      if (length(input$clan)) x <- x[lab_clan(clan) %in% input$clan]
      if (length(input$dataset)) x <- x[dataset %in% input$dataset]
      x
    })
    selected <- shiny::reactive(if (length(input$deps)) input$deps else dep_filtered()$deployment_id)

    shiny::observeEvent(input$clear, shiny::updateSelectizeInput(session, 'deps', selected = character(0)))

    fixes_sel <- shiny::reactive({
      x <- D$fx[J(selected())][date >= input$dates[1] & date <= input$dates[2]]
      if (!input$flagged) x <- x[qc_ok == TRUE]
      else {
        pat <- paste(input$flag_types, collapse = '|')
        x <- x[qc_ok == TRUE | (nzchar(pat) & grepl(pat, qc_flags))]
      }
      x[!is.na(lat)]
    })
    shown <- shiny::reactive({
      x <- fixes_sel(); n <- nrow(x)
      if (n > input$max_pts) {   # thin evenly within each deployment, keeping time order
        k <- ceiling(n / input$max_pts)
        x <- x[, .SD[seq(1, .N, by = k)], by = deployment_id]
      }
      x
    })
    output$n_shown <- shiny::renderText({
      sprintf('%s of %s fixes shown (%d deployments)%s', format(nrow(shown()), big.mark = ','),
              format(nrow(fixes_sel()), big.mark = ','), data.table::uniqueN(fixes_sel()$deployment_id),
              if (nrow(shown()) < nrow(fixes_sel())) ' - thinned; narrow the selection for every fix' else '')
    })

    output$map <- leaflet::renderLeaflet({
      m <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE))
      m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldImagery, group = 'Satellite')
      m <- leaflet::addProviderTiles(m, leaflet::providers$OpenStreetMap, group = 'Map')
      m <- leaflet::addLayersControl(m, baseGroups = c('Satellite', 'Map'), options = leaflet::layersControlOptions(collapsed = TRUE))
      m <- leaflet::addScaleBar(m, position = 'bottomleft')
      leaflet::fitBounds(m, 34.9, -1.6, 35.4, -1.3)
    })

    shiny::observe({
      x <- shown()
      ids <- sort(unique(x$deployment_id))
      cols <- stats::setNames(rep(pal_n, length.out = length(ids)), ids)
      m <- leaflet::leafletProxy('map')
      m <- leaflet::clearControls(leaflet::clearShapes(leaflet::clearMarkers(m)))
      if (!nrow(x)) return()
      if (input$tracks && length(ids) <= 40) {
        for (d in ids) {
          t <- x[deployment_id == d & qc_ok == TRUE]
          if (nrow(t) > 1) m <- leaflet::addPolylines(m, lng = t$lon, lat = t$lat, color = cols[[d]], weight = 1, opacity = 0.5)
        }
      }
      m <- leaflet::addCircleMarkers(m, data = x, lng = ~lon, lat = ~lat, radius = ~ifelse(qc_ok, 2.5, 4),
                                     stroke = ~!qc_ok, color = 'black', weight = 1,
                                     fillColor = ~unname(cols[deployment_id]), fillOpacity = ~ifelse(qc_ok, 0.8, 0.4),
                                     layerId = ~paste(deployment_id, as.numeric(timestamp_utc)),
                                     label = ~paste0(deployment_id, '  ', format(timestamp_local, '%Y-%m-%d %H:%M', tz = 'UTC'),
                                                     ifelse(qc_ok, '', paste0('  [', qc_flags, ']'))))
      if (length(ids) <= 16)
        m <- leaflet::addLegend(m, 'topright', colors = unname(cols), labels = ids, opacity = 0.9, title = 'Deployment')
      m
    })

    # zoom to the selection when it changes
    shiny::observeEvent(list(selected(), input$dates), {
      x <- fixes_sel()[qc_ok == TRUE]
      if (nrow(x)) leaflet::fitBounds(leaflet::leafletProxy('map'), min(x$lon), min(x$lat), max(x$lon), max(x$lat))
    }, ignoreInit = TRUE)

    clicked <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$map_marker_click, {
      p <- strsplit(input$map_marker_click$id, ' ')[[1]]
      clicked(D$fx[J(p[1], as.POSIXct(as.numeric(p[2]), origin = '1970-01-01', tz = 'UTC'))])
    })
    output$fix_table <- shiny::renderTable({
      f <- clicked(); shiny::validate(shiny::need(!is.null(f) && nrow(f), 'Click a point on the map.'))
      data.frame(field = c('deployment', 'hyena', 'collar', 'time (local EAT)', 'time (UTC)', 'lat, lon', 'UTM 36S',
                           'altitude (m)', 'DOP', 'satellites', 'valid', 'QC flags'),
                 value = c(f$deployment_id, f$id, f$collar_id, format(f$timestamp_local, '%Y-%m-%d %H:%M:%S', tz = 'UTC'),
                           format(f$timestamp_utc, '%Y-%m-%d %H:%M:%S', tz = 'UTC'), sprintf('%.6f, %.6f', f$lat, f$lon),
                           sprintf('%.0f E, %.0f N', f$utm_e, f$utm_n), f$altitude_m, f$dop, f$n_sats,
                           ifelse(f$qc_ok, 'yes', 'no'), ifelse(nzchar(f$qc_flags), f$qc_flags, '-')))
    })

    # timeline (coverage per deployment); click a bar to add/remove it from the selection
    tl_data <- shiny::reactive({
      x <- dep_filtered()[!is.na(first_ok_local)]
      x[, `:=`(start = gps_day(first_ok_local), end = gps_day(last_ok_local),
               clan_lab = lab_clan(clan), sel = deployment_id %in% selected())]
      data.table::setorder(x, clan_lab, start)
      x[, y := factor(deployment_id, levels = rev(deployment_id))]
      x
    })
    output$timeline <- shiny::renderPlot({
      x <- tl_data()
      ggplot2::ggplot(x, ggplot2::aes(y = y)) +
        ggplot2::annotate('rect', xmin = input$dates[1], xmax = input$dates[2], ymin = -Inf, ymax = Inf, fill = '#fff3cd', alpha = 0.6) +
        ggplot2::geom_segment(ggplot2::aes(x = start, xend = end, yend = y, colour = sel), linewidth = 2.2) +
        ggplot2::scale_colour_manual(values = c(`TRUE` = '#18bc9c', `FALSE` = 'grey55'), guide = 'none') +
        ggplot2::facet_grid(clan_lab ~ ., scales = 'free_y', space = 'free_y', switch = 'y') +
        ggplot2::scale_x_date(date_breaks = '1 year', date_labels = '%Y') +
        ggplot2::labs(x = NULL, y = NULL) + ggplot2::theme_minimal(base_size = 11) +
        ggplot2::theme(strip.placement = 'outside', strip.text.y.left = ggplot2::element_text(angle = 0, face = 'bold'),
                       axis.text.y = ggplot2::element_text(size = 7), panel.grid.minor = ggplot2::element_blank())
    }, height = function() max(250, 12 * nrow(tl_data()) + 60))

    shiny::observeEvent(input$tl_click, {
      x <- tl_data(); cl <- input$tl_click
      row <- x[clan_lab == cl$panelvar1]
      if (!nrow(row) || is.null(cl$y)) return()
      pick <- levels(droplevels(row$y))[round(cl$y)]
      if (is.na(pick)) return()
      cur <- input$deps
      shiny::updateSelectizeInput(session, 'deps', selected = if (pick %in% cur) setdiff(cur, pick) else c(cur, pick))
    })

    output$dep_table <- shiny::renderTable({
      x <- D$dep[deployment_id %in% selected()]
      x[, list(deployment = deployment_id, hyena = id, clan = lab_clan(clan), collar = paste(tag_manufacturer_name, tag_id),
               `deploy on (UTC)` = format(deploy_on_date, '%Y-%m-%d'), `deploy off (UTC)` = format(deploy_off_date, '%Y-%m-%d'),
               `valid fixes` = format(n_ok, big.mark = ','), `data set` = dataset)]
    })
  }

  shiny::shinyApp(ui, server)
}
