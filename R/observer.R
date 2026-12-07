#' The observer: a fixed viewpoint looking out over the water
#'
#' The tracker's spotter mode answers a different question from the map: not
#' "what is in Puget Sound" but "what is in front of me right now, and where
#' should I look". That needs a position, a direction, a field of view, and an
#' eye height — the last of which matters more than it sounds, because it sets
#' the horizon and therefore what is visible at all.
#'
#' All geometry here is plain trigonometry on a spherical Earth. At the scales
#' involved (tens of kilometres) the error against a proper geodesic is well
#' under a metre, far below the positional accuracy of AIS or ADS-B.
#'
#' @name observer
NULL

EARTH_R_KM <- 6371.0088

# ---- configuration -----------------------------------------------------------


observer_config <- function() {
  path <- system.file("extdata", "observer.json", package = "pugetsoundtracker")
  if (!nzchar(path)) return(list())
  jsonlite::fromJSON(path, simplifyDataFrame = FALSE)
}

observer_view <- function(view, cfg) {
  views <- cfg$views
  if (is.null(views) || length(views) == 0L) {
    return(list(name = NA_character_, label = NA_character_,
                bearing_deg = cfg$bearing_deg, note = NA_character_))
  }

  names_avail <- vapply(views, function(v) v$name, character(1))
  want <- view %||% cfg$default_view %||% names_avail[1]

  i <- match(want, names_avail)
  if (is.na(i)) {
    cli::cli_abort(c(
      "Unknown view {.val {want}}.",
      "i" = "Configured views: {.val {names_avail}}.",
      "i" = "Add one in {.file inst/extdata/observer.json}."
    ))
  }
  views[[i]]
}

#' The configured views
#'
#' Named directions the observer can face, from
#' `inst/extdata/observer.json`. The position is fixed; the heading is not.
#'
#' @return A tibble: `name`, `label`, `bearing_deg`, `note`.
#' @export
#' @examples
#' observer_views()
observer_views <- function() {
  cfg <- observer_config()
  views <- cfg$views
  if (is.null(views) || length(views) == 0L) {
    return(tibble::tibble(name = character(), label = character(),
                          bearing_deg = numeric(), note = character()))
  }
  tibble::tibble(
    name = vapply(views, function(v) v$name %||% NA_character_, character(1)),
    label = vapply(views, function(v) v$label %||% NA_character_, character(1)),
    bearing_deg = vapply(views, function(v) v$bearing_deg %||% NA_real_, numeric(1)),
    note = vapply(views, function(v) v$note %||% NA_character_, character(1))
  )
}

#' The configured observer
#'
#' Reads `inst/extdata/observer.json`, which is the single place the viewpoint
#' is defined. Override any field with an argument for a one-off.
#'
#' @param view Character. Name of a configured view from [observer_views()],
#'   e.g. `"downtown"` or `"west_seattle"`. Defaults to the configured default.
#' @param lat,lon Numeric. Decimal degrees, WGS84.
#' @param elev_m Numeric. Eye height above sea level, metres.
#' @param bearing_deg Numeric. Compass bearing of the centre of view, degrees
#'   true, 0 = north.
#' @param fov_deg Numeric. Total width of the field of view, degrees.
#' @param range_km Numeric. How far out to consider targets. Defaults to the
#'   horizon for `elev_m`.
#'
#' @return A list with `lat`, `lon`, `elev_m`, `bearing_deg`, `fov_deg`,
#'   `range_km`, and `label`.
#' @export
#' @examples
#' observer()
#' observer("west_seattle")
#' observer("downtown", fov_deg = 60)
observer <- function(view = NULL, lat = NULL, lon = NULL, elev_m = NULL,
                     bearing_deg = NULL, fov_deg = NULL, range_km = NULL) {
  cfg <- observer_config()

  # The position and eye height are fixed - you only own one window. The
  # direction you face is not, so views are named presets rather than a single
  # configured bearing.
  v <- observer_view(view, cfg)

  out <- list(
    lat = lat %||% cfg$lat,
    lon = lon %||% cfg$lon,
    elev_m = elev_m %||% cfg$elev_m,
    bearing_deg = bearing_deg %||% v$bearing_deg,
    fov_deg = fov_deg %||% cfg$fov_deg,
    label = cfg$label %||% "Observer",
    view = v$name,
    view_label = v$label,
    view_note = v$note
  )

  # Default range is the horizon: there is no point tracking a vessel you
  # physically cannot see.
  out$range_km <- range_km %||% cfg$range_km %||% horizon_km(out$elev_m)

  if (is.null(out$lat) || is.null(out$lon)) {
    cli::cli_abort(c(
      "No observer position configured.",
      "i" = "Set it in {.file inst/extdata/observer.json}, or pass \\
             {.arg lat} and {.arg lon}."
    ))
  }
  out
}

# ---- distance and direction --------------------------------------------------

#' Great-circle distance between points
#'
#' @param lat1,lon1 Numeric. Origin, decimal degrees. Length 1.
#' @param lat2,lon2 Numeric. Destination(s), decimal degrees. Vectorised.
#' @return Numeric vector of distances in kilometres.
#' @export
#' @examples
#' # Observer to downtown Seattle
#' geo_distance_km(47.63092, -122.49233, 47.6062, -122.3321)
geo_distance_km <- function(lat1, lon1, lat2, lon2) {
  p1 <- lat1 * pi / 180
  p2 <- lat2 * pi / 180
  dp <- (lat2 - lat1) * pi / 180
  dl <- (lon2 - lon1) * pi / 180

  a <- sin(dp / 2)^2 + cos(p1) * cos(p2) * sin(dl / 2)^2
  2 * EARTH_R_KM * asin(pmin(1, sqrt(a)))
}

#' Initial great-circle bearing from one point to others
#'
#' @inheritParams geo_distance_km
#' @return Numeric vector of bearings in degrees true, 0–360, 0 = north.
#' @export
#' @examples
#' # Should be close to 103 degrees: the observer looks ESE at Seattle
#' geo_bearing_deg(47.63092, -122.49233, 47.6062, -122.3321)
geo_bearing_deg <- function(lat1, lon1, lat2, lon2) {
  p1 <- lat1 * pi / 180
  p2 <- lat2 * pi / 180
  dl <- (lon2 - lon1) * pi / 180

  y <- sin(dl) * cos(p2)
  x <- cos(p1) * sin(p2) - sin(p1) * cos(p2) * cos(dl)
  (atan2(y, x) * 180 / pi) %% 360
}

#' Bearing relative to where the observer is facing
#'
#' Negative is to the left of centre, positive to the right — which is how you
#' actually use it standing at a window.
#'
#' @param bearing_deg Numeric vector. Absolute bearings, degrees true.
#' @param facing_deg Numeric. The direction the observer faces.
#' @return Numeric vector in (-180, 180].
#' @export
#' @examples
#' # Facing 102.74: something due east (90) is 12.7 degrees to the left
#' rel_bearing_deg(90, 102.74)
rel_bearing_deg <- function(bearing_deg, facing_deg) {
  ((bearing_deg - facing_deg + 180) %% 360) - 180
}

# ---- visibility --------------------------------------------------------------

#' Distance to the horizon
#'
#' @param elev_m Numeric. Eye height above sea level, metres.
#' @param refraction Logical. Include standard atmospheric refraction, which
#'   extends the horizon by roughly 8%. Default `TRUE`.
#' @return Distance in kilometres.
#' @references
#' Standard refraction is modelled as an effective Earth radius of 7/6 R, the
#' usual approximation for optical and radio line-of-sight at low elevation.
#' @export
#' @examples
#' horizon_km(1.7)    # standing at sea level
#' horizon_km(29.1)   # on a 29 m bluff
horizon_km <- function(elev_m, refraction = TRUE) {
  r <- if (refraction) EARTH_R_KM * 7 / 6 else EARTH_R_KM
  h <- elev_m / 1000
  sqrt(2 * r * h + h^2)
}

#' How far the Earth's curvature drops a target below the line of sight
#'
#' @param dist_km Numeric vector. Distance to the target.
#' @param refraction Logical. Include standard refraction. Default `TRUE`.
#' @return Drop in metres.
#' @export
#' @examples
#' curvature_drop_m(c(5, 10, 20))
curvature_drop_m <- function(dist_km, refraction = TRUE) {
  r <- if (refraction) EARTH_R_KM * 7 / 6 else EARTH_R_KM
  (dist_km^2 / (2 * r)) * 1000
}

#' Apparent elevation angle of a target
#'
#' How far above (or below) the horizontal you must look. Aircraft directly
#' overhead approach +90; a vessel on the water is slightly negative from a
#' bluff, and goes more negative with distance until it drops below the horizon.
#'
#' @param dist_km Numeric vector. Distance to target.
#' @param target_alt_m Numeric vector. Target altitude above sea level. Use 0
#'   for vessels.
#' @param observer_elev_m Numeric. Observer eye height.
#' @param refraction Logical. Include standard refraction.
#' @return Elevation angle in degrees.
#' @export
#' @examples
#' # A vessel 12 km away, seen from a 29 m bluff
#' elevation_angle_deg(12, 0, 29.1)
#' # An airliner at 3000 m, 20 km away
#' elevation_angle_deg(20, 3000, 29.1)
elevation_angle_deg <- function(dist_km, target_alt_m, observer_elev_m,
                                refraction = TRUE) {
  dh <- target_alt_m - observer_elev_m - curvature_drop_m(dist_km, refraction)
  atan2(dh, dist_km * 1000) * 180 / pi
}

#' Is a target above the observer's horizon?
#'
#' @inheritParams elevation_angle_deg
#' @return Logical vector.
#' @export
#' @examples
#' # A tug at 12 km from a 29 m bluff: visible
#' above_horizon(12, 0, 29.1)
#' # The same tug at 40 km: not
#' above_horizon(40, 0, 29.1)
above_horizon <- function(dist_km, target_alt_m, observer_elev_m,
                          refraction = TRUE) {
  # Visible if the observer's horizon plus the target's own horizon (from its
  # height) reaches the target. This is the standard two-horizon construction,
  # and is what lets you see a tall ship, or an aircraft, well beyond your own
  # horizon distance.
  reach <- horizon_km(observer_elev_m, refraction) +
    horizon_km(pmax(target_alt_m, 0), refraction)
  dist_km <= reach
}

# ---- field of view -----------------------------------------------------------

#' Is a target inside the field of view?
#'
#' @param rel_bearing Numeric vector, from [rel_bearing_deg()].
#' @param fov_deg Numeric. Total field width.
#' @return Logical vector.
#' @export
#' @examples
#' in_fov(c(-50, 0, 50, 80), fov_deg = 100)
in_fov <- function(rel_bearing, fov_deg) {
  abs(rel_bearing) <= fov_deg / 2
}

#' Polygon describing the field-of-view cone
#'
#' For drawing on a leaflet map: observer at the apex, an arc at `range_km`.
#'
#' @param obs An observer, from [observer()].
#' @param n Integer. Points along the arc.
#' @return A data frame of `lat` and `lon`, closed back to the observer.
#' @export
#' @examples
#' head(fov_polygon(observer()))
fov_polygon <- function(obs, n = 60L) {
  half <- obs$fov_deg / 2
  bearings <- seq(obs$bearing_deg - half, obs$bearing_deg + half,
                  length.out = n)

  arc <- destination_point(obs$lat, obs$lon, bearings, obs$range_km)

  data.frame(
    lat = c(obs$lat, arc$lat, obs$lat),
    lon = c(obs$lon, arc$lon, obs$lon)
  )
}

#' Point at a given bearing and distance
#'
#' @param lat,lon Numeric. Origin, decimal degrees.
#' @param bearing_deg Numeric vector. Degrees true.
#' @param dist_km Numeric vector. Distance.
#' @return A data frame of `lat` and `lon`.
#' @export
#' @examples
#' destination_point(47.63092, -122.49233, 102.74, 12.3)
destination_point <- function(lat, lon, bearing_deg, dist_km) {
  p1 <- lat * pi / 180
  l1 <- lon * pi / 180
  th <- bearing_deg * pi / 180
  d <- dist_km / EARTH_R_KM

  p2 <- asin(sin(p1) * cos(d) + cos(p1) * sin(d) * cos(th))
  l2 <- l1 + atan2(sin(th) * sin(d) * cos(p1), cos(d) - sin(p1) * sin(p2))

  data.frame(
    lat = p2 * 180 / pi,
    lon = ((l2 * 180 / pi) + 540) %% 360 - 180
  )
}

# ---- the spotter list --------------------------------------------------------

#' What is in view, ordered left to right
#'
#' Takes vessel and aircraft positions, computes where each one is relative to
#' the observer, and returns those inside the field of view sorted by relative
#' bearing — so the order of the list matches the order you see them, left to
#' right, through the window.
#'
#' @param vessels A tibble in the `ais_positions` schema, or `NULL`. One row per
#'   vessel: pass the most recent fix per MMSI, not the full history.
#' @param aircraft A tibble in the `aircraft_states` schema, or `NULL`.
#' @param obs An observer, from [observer()].
#' @param all Logical. If `TRUE`, return everything with geometry attached
#'   rather than only what is in view. Useful for the map.
#'
#' @return A tibble: `kind` (`"vessel"`/`"aircraft"`), `id`, `label`,
#'   `lat`, `lon`, `alt_m`, `speed_kn`, `course_deg`, `range_km`,
#'   `bearing_deg`, `rel_bearing`, `elevation_deg`, `visible`, `in_view`,
#'   ordered left to right.
#' @export
#' @examples
#' \dontrun{
#' latest <- store_read("ais_positions", from = Sys.Date()) |>
#'   dplyr::arrange(mmsi, dplyr::desc(time_utc)) |>
#'   dplyr::distinct(mmsi, .keep_all = TRUE)
#'
#' spot_targets(vessels = latest)
#' }
spot_targets <- function(vessels = NULL, aircraft = NULL, obs = observer(),
                         all = FALSE) {
  pieces <- list()

  if (!is.null(vessels) && nrow(vessels) > 0) {
    pieces[[length(pieces) + 1L]] <- tibble::tibble(
      kind = "vessel",
      id = vessels$mmsi,
      label = if ("ship_name" %in% names(vessels)) {
        ifelse(is.na(vessels$ship_name), vessels$mmsi, vessels$ship_name)
      } else {
        vessels$mmsi
      },
      lat = vessels$lat,
      lon = vessels$lon,
      alt_m = 0,
      speed_kn = vessels$sog_kn,
      course_deg = vessels$cog_deg,
      time_utc = vessels$time_utc
    )
  }

  if (!is.null(aircraft) && nrow(aircraft) > 0) {
    pieces[[length(pieces) + 1L]] <- tibble::tibble(
      kind = "aircraft",
      id = aircraft$icao24,
      label = ifelse(is.na(aircraft$callsign), aircraft$icao24, aircraft$callsign),
      lat = aircraft$lat,
      lon = aircraft$lon,
      alt_m = aircraft$alt_m,
      # OpenSky velocity is m/s; knots is what you want next to a vessel.
      speed_kn = aircraft$velocity_ms * 1.943844,
      course_deg = aircraft$track_deg,
      time_utc = aircraft$time_utc
    )
  }

  if (length(pieces) == 0L) return(spot_empty())

  t <- do.call(rbind, pieces)
  t <- t[!is.na(t$lat) & !is.na(t$lon), , drop = FALSE]
  if (nrow(t) == 0L) return(spot_empty())

  t$range_km <- geo_distance_km(obs$lat, obs$lon, t$lat, t$lon)
  t$bearing_deg <- geo_bearing_deg(obs$lat, obs$lon, t$lat, t$lon)
  t$rel_bearing <- rel_bearing_deg(t$bearing_deg, obs$bearing_deg)
  t$elevation_deg <- elevation_angle_deg(t$range_km, t$alt_m, obs$elev_m)
  t$visible <- above_horizon(t$range_km, t$alt_m, obs$elev_m)
  t$in_view <- in_fov(t$rel_bearing, obs$fov_deg) &
    t$range_km <= obs$range_km &
    t$visible

  out <- if (all) t else t[t$in_view, , drop = FALSE]
  out <- out[order(out$rel_bearing), , drop = FALSE]
  tibble::as_tibble(out)
}

spot_empty <- function() {
  tibble::tibble(
    kind = character(), id = character(), label = character(),
    lat = numeric(), lon = numeric(), alt_m = numeric(),
    speed_kn = numeric(), course_deg = numeric(),
    time_utc = as.POSIXct(character(), tz = "UTC"),
    range_km = numeric(), bearing_deg = numeric(), rel_bearing = numeric(),
    elevation_deg = numeric(), visible = logical(), in_view = logical()
  )
}

#' Describe where to look, in words
#'
#' Turns the geometry into the sentence you would say to someone standing next
#' to you.
#'
#' @param targets Output of [spot_targets()].
#' @return A character vector, one entry per target.
#' @export
#' @examples
#' \dontrun{
#' cat(describe_targets(spot_targets(vessels = latest)), sep = "\n")
#' }
describe_targets <- function(targets) {
  if (nrow(targets) == 0L) return(character())

  side <- ifelse(
    abs(targets$rel_bearing) < 3, "dead ahead",
    paste0(round(abs(targets$rel_bearing)), "° ",
           ifelse(targets$rel_bearing < 0, "left", "right"))
  )

  vert <- ifelse(
    targets$kind == "aircraft",
    paste0(", ", round(targets$elevation_deg), "° up"),
    ""
  )

  sprintf(
    "%s (%s) - %s, %.1f km%s%s",
    targets$label, targets$kind, side, targets$range_km, vert,
    ifelse(is.na(targets$speed_kn), "",
           sprintf(", %.0f kn", targets$speed_kn))
  )
}
