# Puget Sound tracker - observer interface
#
# From the repository root:
#
#   devtools::load_all(".")
#   use_sample_data()          # if you have no live store yet
#   shiny::runApp("app")
#
# Reads from the local Parquet store only; never calls an API itself.

library(shiny)
library(bslib)
library(leaflet)
library(dplyr)

if (requireNamespace("pugetsoundtracker", quietly = TRUE)) {
  library(pugetsoundtracker)
} else if (requireNamespace("devtools", quietly = TRUE)) {
  message("pugetsoundtracker not installed; loading from source via devtools::load_all().")
  suppressMessages(devtools::load_all(".."))
} else {
  stop("pugetsoundtracker is not available. Run devtools::load_all(\".\") first.",
       call. = FALSE)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- palette -----------------------------------------------------------------
#
# Four categorical hues plus a neutral, validated with the data-viz palette
# checker on the ALL-PAIRS gate (any two categories can end up adjacent on a
# map, so the adjacent-pairs gate is not enough):
#
#   worst all-pairs CVD    dE 9.2  (aqua vs orange, deutan)   -- target >= 8
#   worst all-pairs normal dE 16.3 (violet vs blue)            -- floor  >= 15
#
# Light mode only, deliberately. No four-hue set clears the all-pairs gates
# against the dark surface - violet and blue collapse to dE 1.9 under protanopia
# - and the honest options were to ship light only or to drop a category. The
# basemap is light, so light only.
#
# "Other" is neutral grey by design: it is the absence of a category, not a
# fifth series, and a hue there would imply a distinction that is not being made.
CATEGORY <- list(
  passenger = list(label = "Passenger / ferry", colour = "#2a78d6"),
  cargo     = list(label = "Cargo",             colour = "#eb6834"),
  tanker    = list(label = "Tanker",            colour = "#1baf7a"),
  working   = list(label = "Tug / fishing / service", colour = "#4a3aa7"),
  other     = list(label = "Other / unknown",   colour = "#898781")
)

CAT_COLOUR <- vapply(CATEGORY, function(x) x$colour, character(1))
CAT_LABEL  <- vapply(CATEGORY, function(x) x$label, character(1))

INK      <- "#0b0b0b"
INK_2    <- "#52514e"
INK_MUTE <- "#898781"
SURFACE  <- "#fcfcfb"
GRID     <- "#e1e0d9"
AXIS     <- "#c3c2b7"
CONE     <- "#eda100"

# ITU-R M.1371 ship type codes, collapsed to the five classes above.
vessel_category <- function(type) {
  dplyr::case_when(
    is.na(type)                ~ "other",
    type >= 60 & type <= 69    ~ "passenger",
    type >= 70 & type <= 79    ~ "cargo",
    type >= 80 & type <= 89    ~ "tanker",
    type >= 30 & type <= 39    ~ "working",
    type >= 50 & type <= 59    ~ "working",
    TRUE                       ~ "other"
  )
}

# ---- data --------------------------------------------------------------------

load_positions <- function(days = 2) {
  tryCatch(
    store_read("ais_positions", from = Sys.Date() - days) |>
      filter_ais_quality(quiet = TRUE),
    error = function(e) NULL
  )
}

load_static <- function() {
  tryCatch(
    store_read("vessel_static") |>
      arrange(mmsi, desc(time_utc)) |>
      distinct(mmsi, .keep_all = TRUE),
    error = function(e) NULL
  )
}

load_aircraft <- function(days = 1) {
  tryCatch(
    store_read("aircraft_states", from = Sys.Date() - days) |>
      arrange(icao24, desc(time_utc)) |>
      distinct(icao24, .keep_all = TRUE),
    error = function(e) NULL
  )
}

load_coops <- function(days = 4) {
  tryCatch(store_read("coops_obs", from = Sys.Date() - days),
           error = function(e) NULL)
}

# ---- ui ----------------------------------------------------------------------

css <- sprintf('
  .navbar { border-bottom: 1px solid %s; }
  .card { border: 1px solid rgba(11,11,11,0.10); box-shadow: none; }
  .card-header {
    background: %s; border-bottom: 1px solid %s;
    font-weight: 600; color: %s; letter-spacing: 0.01em;
  }
  .status-bar {
    display: flex; align-items: baseline; gap: 18px;
    padding: 6px 14px; background: %s;
    border-bottom: 1px solid %s; font-size: 0.86em; color: %s;
  }
  .status-bar .view-name { font-weight: 600; color: %s; font-size: 1.08em; }
  .status-bar .updated { margin-left: auto; font-variant-numeric: tabular-nums; }
  .key-row { display: flex; flex-wrap: wrap; gap: 16px; padding: 10px 14px; }
  .key-item { display: flex; align-items: center; gap: 7px; font-size: 0.86em; color: %s; }
  .key-dot { width: 11px; height: 11px; border-radius: 50%%; display: inline-block;
             border: 2px solid %s; box-sizing: content-box; }
  .key-glyph { font-size: 13px; line-height: 1; color: %s; }
  table.spot { width: 100%%; font-size: 0.87em; border-collapse: collapse; }
  table.spot th {
    text-align: left; font-weight: 600; color: %s; font-size: 0.92em;
    border-bottom: 1px solid %s; padding: 5px 8px; position: sticky; top: 0;
    background: %s;
  }
  table.spot td { padding: 5px 8px; border-bottom: 1px solid %s; color: %s; }
  table.spot td.num { text-align: right; font-variant-numeric: tabular-nums; }
  table.spot td.side { font-variant-numeric: tabular-nums; color: %s; white-space: nowrap; }
  .swatch { width: 9px; height: 9px; border-radius: 50%%; display: inline-block;
            margin-right: 6px; vertical-align: middle; }
  .metric { padding: 2px 0 10px; }
  .metric .value { font-size: 2.0em; font-weight: 600; color: %s; line-height: 1.1; }
  .metric .unit  { font-size: 0.5em; font-weight: 400; color: %s; margin-left: 3px; }
  .metric .label { font-size: 0.82em; color: %s; text-transform: uppercase;
                   letter-spacing: 0.04em; }
  .metric .meta  { font-size: 0.78em; color: %s; margin-top: 2px; }
  .phase-tag { display: inline-block; padding: 2px 9px; border-radius: 10px;
               font-size: 0.78em; font-weight: 600; letter-spacing: 0.02em; }
  .caveat { font-size: 0.76em; color: %s; line-height: 1.45; padding: 8px 14px; }
',
  GRID, SURFACE, GRID, INK, SURFACE, GRID, INK_2, INK, INK_2, SURFACE,
  INK_2, INK_2, GRID, SURFACE, GRID, INK, INK_MUTE, INK, INK_MUTE,
  INK_MUTE, INK_MUTE, INK_MUTE
)

status_bar <- function() {
  div(
    class = "status-bar",
    span(class = "view-name", textOutput("view_name", inline = TRUE)),
    span(textOutput("view_detail", inline = TRUE)),
    span(class = "updated", textOutput("last_updated", inline = TRUE))
  )
}

ui <- page_navbar(
  title = "Puget Sound tracker",
  theme = bs_theme(
    version = 5,
    bg = SURFACE, fg = INK,
    primary = "#2a78d6",
    base_font = font_manual("system-ui", "system-ui, -apple-system, sans-serif")
  ),
  header = tagList(tags$style(HTML(css)), status_bar()),

  # ---- map ---------------------------------------------------------------
  nav_panel(
    "Map",
    layout_columns(
      col_widths = c(8, 4),
      row_heights = c(1),

      card(
        full_screen = TRUE,
        card_body(padding = 0, leafletOutput("map", height = "560px"))
      ),

      card(
        card_header(textOutput("spot_header", inline = TRUE)),
        card_body(
          padding = 0,
          div(style = "overflow-y: auto; max-height: 520px;",
              uiOutput("spot_table"))
        )
      )
    ),

    card(
      card_header("Vessel categories"),
      card_body(padding = 0, uiOutput("category_key")),
      div(class = "caveat", textOutput("coverage_caveat"))
    )
  ),

  # ---- tide --------------------------------------------------------------
  nav_panel(
    "Tide",
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Now"),
        card_body(uiOutput("tide_now"))
      ),
      card(
        card_header("Water level"),
        card_body(
          div(
            style = "display:flex; gap:20px; align-items:center; margin-bottom:6px;",
            radioButtons(
              "tide_mode", NULL,
              choices = c("Observed" = "obs", "Forecast" = "fcst",
                          "Both" = "both"),
              selected = "both", inline = TRUE
            ),
            checkboxInput("tide_phase", "Colour by phase", value = TRUE)
          ),
          plotOutput("tide_plot", height = "330px")
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    selectInput("view", NULL,
                choices = stats::setNames(observer_views()$name,
                                          observer_views()$label),
                selected = observer_views()$name[1], width = "200px")
  )
)

# ---- server ------------------------------------------------------------------

server <- function(input, output, session) {

  positions_all <- load_positions()
  static <- load_static()
  aircraft_all <- load_aircraft()
  coops_all <- load_coops()

  observe({
    if (is.null(positions_all) || nrow(positions_all) == 0) {
      showModal(modalDialog(
        title = "No data in the local store",
        tags$p("This app reads the local store and never calls an API itself."),
        tags$p(tags$b("To try it with no API key:")),
        tags$pre("use_sample_data()\nshiny::runApp(\"app\")"),
        tags$p(tags$em("Sample data is synthetic - generated, not observed.")),
        easyClose = TRUE
      ))
    }
  })

  obs <- reactive(observer(view = input$view))

  # Everything shown is "as of" the newest observation in the store, not the
  # wall clock. Showing the current time next to hours-old data would imply a
  # freshness the data does not have.
  data_time <- reactive({
    times <- c(
      if (!is.null(positions_all)) max(positions_all$time_utc, na.rm = TRUE),
      if (!is.null(aircraft_all)) max(aircraft_all$time_utc, na.rm = TRUE)
    )
    if (length(times) == 0) return(NA)
    max(times)
  })

  output$view_name <- renderText(obs()$view_label %||% "View")

  output$view_detail <- renderText({
    o <- obs()
    sprintf("bearing %.2f° · %.0f° wide · horizon %.1f km",
            o$bearing_deg, o$fov_deg, horizon_km(o$elev_m))
  })

  output$last_updated <- renderText({
    t <- data_time()
    if (is.na(t)) return("no data")
    paste0("Last updated  ",
           format(lubridate::with_tz(t, "America/Los_Angeles"),
                  "%d %b %Y  %H:%M"), " local")
  })

  # ---- map ----------------------------------------------------------------

  latest_fix <- reactive({
    req(positions_all)
    v <- positions_all |>
      arrange(mmsi, desc(time_utc)) |>
      distinct(mmsi, .keep_all = TRUE)

    if (!is.null(static)) {
      v <- left_join(v, select(static, mmsi, ship_name, ship_type, length_m),
                     by = "mmsi")
    } else {
      v$ship_name <- NA_character_; v$ship_type <- NA_integer_
    }
    v$category <- vessel_category(v$ship_type)
    v
  })

  targets <- reactive({
    spot_targets(vessels = latest_fix(), aircraft = aircraft_all,
                 obs = obs(), all = TRUE)
  })

  in_view <- reactive(dplyr::filter(targets(), .data$in_view))

  output$map <- renderLeaflet({
    o <- observer()
    cone <- fov_polygon(o)
    leaflet(options = leafletOptions(zoomControl = TRUE, attributionControl = TRUE)) |>
      addProviderTiles("CartoDB.VoyagerNoLabels", group = "base") |>
      addProviderTiles("CartoDB.VoyagerOnlyLabels", group = "labels") |>
      fitBounds(min(cone$lon), min(cone$lat), max(cone$lon), max(cone$lat))
  })

  # Observer, cone, sight line.
  observe({
    o <- obs()
    cone <- fov_polygon(o)
    centre <- destination_point(o$lat, o$lon, o$bearing_deg, o$range_km)

    leafletProxy("map") |>
      clearGroup("observer") |>
      addPolygons(
        lng = cone$lon, lat = cone$lat, group = "observer",
        fillColor = CONE, fillOpacity = 0.13, color = CONE,
        weight = 1, opacity = 0.55
      ) |>
      addPolylines(
        lng = c(o$lon, centre$lon), lat = c(o$lat, centre$lat),
        group = "observer", color = CONE, weight = 1.5,
        dashArray = "3,7", opacity = 0.8
      ) |>
      addCircleMarkers(
        lng = o$lon, lat = o$lat, group = "observer",
        radius = 5, color = SURFACE, weight = 2.5,
        fillColor = INK, fillOpacity = 1,
        label = sprintf("%s · %.1f m", o$label, o$elev_m)
      )
  })

  # Vessels as filled dots with a surface ring; aircraft as a glyph, so kind is
  # carried by shape and category by hue - never hue alone.
  observe({
    t <- targets()
    proxy <- leafletProxy("map") |>
      clearGroup("vessels") |> clearGroup("aircraft")

    v <- dplyr::filter(t, .data$kind == "vessel")
    if (nrow(v) > 0) {
      cat_of <- latest_fix()$category[match(v$id, latest_fix()$mmsi)]
      proxy <- proxy |> addCircleMarkers(
        lng = v$lon, lat = v$lat, group = "vessels",
        radius = ifelse(v$in_view, 6, 4),
        stroke = TRUE, color = SURFACE, weight = 2,
        fillColor = unname(CAT_COLOUR[cat_of]),
        fillOpacity = ifelse(v$in_view, 0.95, 0.35),
        label = lapply(sprintf(
          "<b>%s</b><br>%s<br>%.1f km, %s<br>%s kn",
          v$label, unname(CAT_LABEL[cat_of]), v$range_km,
          ifelse(abs(v$rel_bearing) < 3, "dead ahead",
                 sprintf("%.0f° %s", abs(v$rel_bearing),
                         ifelse(v$rel_bearing < 0, "left", "right"))),
          ifelse(is.na(v$speed_kn), "–", round(v$speed_kn, 1))
        ), htmltools::HTML)
      )
    }

    a <- dplyr::filter(t, .data$kind == "aircraft")
    if (nrow(a) > 0) {
      proxy <- proxy |> addLabelOnlyMarkers(
        lng = a$lon, lat = a$lat, group = "aircraft",
        label = lapply(sprintf(
          "<b>%s</b><br>aircraft<br>%.1f km, %.0f° up<br>%.0f m",
          a$label, a$range_km, a$elevation_deg, a$alt_m
        ), htmltools::HTML),
        labelOptions = labelOptions(
          noHide = TRUE, textOnly = TRUE, direction = "center",
          style = list(
            "color" = INK, "font-size" = "15px",
            "text-shadow" = paste0("0 0 3px ", SURFACE, ", 0 0 3px ", SURFACE)
          )
        ),
        icon = NULL
      )
    }
    proxy
  })

  # ---- the in-view list ---------------------------------------------------

  output$spot_header <- renderText(sprintf("In view (%d)", nrow(in_view())))

  output$spot_table <- renderUI({
    t <- in_view()
    if (nrow(t) == 0) {
      return(div(class = "caveat", "Nothing in view."))
    }
    cats <- latest_fix()
    rows <- lapply(seq_len(nrow(t)), function(i) {
      is_air <- t$kind[i] == "aircraft"
      col <- if (is_air) INK_2 else
        unname(CAT_COLOUR[cats$category[match(t$id[i], cats$mmsi)]])
      tags$tr(
        tags$td(class = "side",
                if (abs(t$rel_bearing[i]) < 3) "ahead" else
                  sprintf("%.0f° %s", abs(t$rel_bearing[i]),
                          if (t$rel_bearing[i] < 0) "L" else "R")),
        tags$td(
          if (is_air) span(class = "key-glyph", "✈ ")
          else span(class = "swatch", style = paste0("background:", col, ";")),
          t$label[i]
        ),
        tags$td(class = "num", sprintf("%.1f", t$range_km[i])),
        tags$td(class = "num",
                if (is.na(t$speed_kn[i])) "–" else sprintf("%.0f", t$speed_kn[i]))
      )
    })
    tags$table(
      class = "spot",
      tags$thead(tags$tr(
        tags$th("Where"), tags$th("Target"),
        tags$th("km", style = "text-align:right"),
        tags$th("kn", style = "text-align:right")
      )),
      tags$tbody(rows)
    )
  })

  output$category_key <- renderUI({
    div(
      class = "key-row",
      lapply(names(CATEGORY), function(k) {
        div(class = "key-item",
            span(class = "key-dot",
                 style = paste0("background:", CATEGORY[[k]]$colour,
                                "; border-color:", SURFACE, ";")),
            CATEGORY[[k]]$label)
      }),
      div(class = "key-item", span(class = "key-glyph", "✈"), "Aircraft"),
      div(class = "key-item",
          span(class = "key-dot",
               style = paste0("background:", CONE, "; border-color:", SURFACE, ";")),
          "Field of view")
    )
  })

  output$coverage_caveat <- renderText(ais_coverage_note())

  # ---- tide ---------------------------------------------------------------

  tide_series <- reactive({
    req(coops_all)
    d <- dplyr::filter(coops_all,
                       .data$variable %in% c("water_level", "prediction"))
    validate(need(nrow(d) > 0, "No water level in the store."))
    d
  })

  tide_phases <- reactive({
    d <- tide_series()
    st <- d$station[1]
    tidal_phase(dplyr::filter(d, .data$station == st))
  })

  output$tide_now <- renderUI({
    ph <- tide_phases()
    now <- data_time()
    if (is.na(now)) now <- max(ph$time_utc)
    i <- which.min(abs(as.numeric(ph$time_utc) - as.numeric(now)))

    phase <- ph$phase[i]
    pc <- c(flood = "#2a78d6", ebb = "#eb6834", slack = INK_MUTE)[phase]

    nxt <- ph[ph$time_utc > ph$time_utc[i] & !is.na(ph$phase) &
                ph$phase != phase, ]

    tagList(
      div(class = "metric",
          div(class = "label", "Water level"),
          div(class = "value", sprintf("%.2f", ph$level_m[i]),
              span(class = "unit", "m MLLW")),
          div(class = "meta",
              format(lubridate::with_tz(ph$time_utc[i], "America/Los_Angeles"),
                     "%H:%M local"))),
      div(style = "margin: 4px 0 14px;",
          span(class = "phase-tag",
               style = paste0("background:", pc, "22; color:", pc, ";"),
               toupper(phase %||% "–"))),
      div(class = "metric",
          div(class = "label", "Rate"),
          div(class = "value", sprintf("%+.2f", ph$rate_m_per_hr[i]),
              span(class = "unit", "m/hr"))),
      if (nrow(nxt) > 0) div(class = "metric",
          div(class = "label", "Turns to"),
          div(class = "value", style = "font-size:1.2em;",
              sprintf("%s at %s", nxt$phase[1],
                      format(lubridate::with_tz(nxt$time_utc[1],
                                                "America/Los_Angeles"), "%H:%M"))))
    )
  })

  output$tide_plot <- renderPlot({
    d <- tide_series()
    ph <- tide_phases()
    now <- data_time()
    if (is.na(now)) now <- max(ph$time_utc)

    keep <- switch(input$tide_mode,
      obs  = d$variable == "water_level",
      fcst = d$variable == "prediction",
      rep(TRUE, nrow(d))
    )
    d <- d[keep, ]
    validate(need(nrow(d) > 0, "Nothing to plot for that selection."))

    d$local <- lubridate::with_tz(d$time_utc, "America/Los_Angeles")
    ph$local <- lubridate::with_tz(ph$time_utc, "America/Los_Angeles")
    now_l <- lubridate::with_tz(now, "America/Los_Angeles")

    op <- par(mar = c(3.2, 4.2, 0.8, 0.8), col.axis = INK_MUTE, col.lab = INK_2,
              fg = AXIS, family = "sans", cex.axis = 0.9)
    on.exit(par(op))

    plot(d$local, d$value, type = "n", xlab = "", ylab = "Water level (m, MLLW)",
         bty = "n", las = 1)
    grid(nx = NA, ny = NULL, col = GRID, lty = 1, lwd = 1)
    abline(h = 0, col = AXIS, lwd = 1)

    if (isTRUE(input$tide_phase)) {
      pc <- c(flood = "#2a78d6", ebb = "#eb6834", slack = INK_MUTE)
      pts <- ph[!is.na(ph$phase), ]
      points(pts$local, pts$level_m, pch = 19, cex = 0.5,
             col = pc[pts$phase])
    }

    for (v in unique(d$variable)) {
      s <- d[d$variable == v, ]
      s <- s[order(s$local), ]
      lines(s$local, s$value, lwd = 2,
            col = if (v == "prediction") INK_MUTE else INK,
            lty = if (v == "prediction") 2 else 1)
    }

    abline(v = now_l, col = INK, lwd = 1, lty = 3)

    legend("topleft", bty = "n", cex = 0.85, text.col = INK_2,
           legend = c(if (any(d$variable == "water_level")) "Observed",
                      if (any(d$variable == "prediction")) "Forecast",
                      "flood", "ebb", "slack"),
           col = c(if (any(d$variable == "water_level")) INK,
                   if (any(d$variable == "prediction")) INK_MUTE,
                   "#2a78d6", "#eb6834", INK_MUTE),
           lty = c(if (any(d$variable == "water_level")) 1,
                   if (any(d$variable == "prediction")) 2, NA, NA, NA),
           pch = c(if (any(d$variable == "water_level")) NA,
                   if (any(d$variable == "prediction")) NA, 19, 19, 19),
           lwd = 2, horiz = TRUE)
  })

}

shinyApp(ui, server)
