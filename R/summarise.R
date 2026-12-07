#' Turning position pings into something analysable
#'
#' Raw AIS is a pile of independent point reports. Everything downstream —
#' density, transit counts, exposure — depends on three things happening first,
#' in this order: filter implausible fixes, split each vessel's pings into
#' trajectories, then aggregate.
#'
#' Every product from this file carries a coverage caveat (see
#' [ais_coverage_note()]). AIS undercounts vessel traffic, and the undercount is
#' structured rather than random, so a density surface labelled only "vessel
#' density" is a claim the data does not support.
#'
#' @name summarise
NULL

# ---- quality filters ---------------------------------------------------------

#' Drop implausible AIS fixes
#'
#' Removes exact duplicates, positions outside the working extent, and speeds
#' that no vessel in Puget Sound achieves. Reports what it dropped and why —
#' silent filtering is how sample sizes quietly change between analyses.
#'
#' @param positions A tibble in the `ais_positions` schema.
#' @param bbox Numeric bounding box. Defaults to [psound_bbox()].
#' @param max_sog_kn Numeric. Speeds above this are treated as errors. Default
#'   60 knots — well above any commercial traffic here, low enough to catch
#'   decoding faults.
#' @param quiet Logical. Suppress the drop report.
#'
#' @return `positions`, filtered, with a `dropped` attribute recording counts by
#'   reason.
#' @export
#' @examples
#' \dontrun{
#' clean <- store_read("ais_positions", from = "2026-08-01") |>
#'   filter_ais_quality()
#'
#' attr(clean, "dropped")
#' }
filter_ais_quality <- function(positions,
                               bbox = psound_bbox(),
                               max_sog_kn = 60,
                               quiet = FALSE) {
  n0 <- nrow(positions)

  out <- dplyr::distinct(positions, .data$mmsi, .data$time_utc, .keep_all = TRUE)
  n_dup <- n0 - nrow(out)

  out <- dplyr::filter(out, !is.na(.data$lat), !is.na(.data$lon),
                       !is.na(.data$time_utc), !is.na(.data$mmsi))
  n_na <- n0 - n_dup - nrow(out)

  before_box <- nrow(out)
  out <- dplyr::filter(
    out,
    .data$lat >= bbox[["lat_min"]], .data$lat <= bbox[["lat_max"]],
    .data$lon >= bbox[["lon_min"]], .data$lon <= bbox[["lon_max"]]
  )
  n_box <- before_box - nrow(out)

  before_speed <- nrow(out)
  out <- dplyr::filter(out, is.na(.data$sog_kn) | .data$sog_kn <= max_sog_kn)
  n_speed <- before_speed - nrow(out)

  dropped <- c(
    duplicate = n_dup, missing_position = n_na,
    outside_bbox = n_box, implausible_speed = n_speed
  )
  attr(out, "dropped") <- dropped

  if (!quiet && sum(dropped) > 0) {
    cli::cli_inform(c(
      "Dropped {sum(dropped)} of {n0} fixes ({round(100 * sum(dropped) / n0, 1)}%):",
      stats::setNames(
        sprintf("%s: %d", names(dropped), dropped),
        rep("*", length(dropped))
      )
    ))
  }
  out
}

# ---- trajectories ------------------------------------------------------------

#' Split each vessel's pings into trajectories
#'
#' A vessel that leaves the bounding box and returns three hours later has two
#' tracks, not one. Joining across that gap invents a straight line through
#' water the vessel never crossed — the classic way to manufacture a transit
#' that never happened.
#'
#' @param positions A tibble in the `ais_positions` schema, ideally already
#'   passed through [filter_ais_quality()].
#' @param gap_minutes Numeric. A gap longer than this starts a new trajectory.
#'   Default 30 minutes: comfortably longer than any normal reporting interval,
#'   short enough that a vessel cannot cross the basin unobserved.
#'
#' @return `positions` with added columns `track_id` (character,
#'   `mmsi`-sequence) and `gap_min` (minutes since the previous fix, `NA` at the
#'   start of each track).
#' @export
#' @examples
#' \dontrun{
#' tracks <- store_read("ais_positions", from = "2026-08-01") |>
#'   filter_ais_quality() |>
#'   build_trajectories()
#'
#' dplyr::n_distinct(tracks$track_id)
#' }
build_trajectories <- function(positions, gap_minutes = 30) {
  positions |>
    dplyr::arrange(.data$mmsi, .data$time_utc) |>
    dplyr::group_by(.data$mmsi) |>
    dplyr::mutate(
      gap_min = as.numeric(
        difftime(.data$time_utc, dplyr::lag(.data$time_utc), units = "mins")
      ),
      .new_track = is.na(.data$gap_min) | .data$gap_min > gap_minutes,
      track_id = paste0(.data$mmsi, "-", cumsum(.data$.new_track))
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-".new_track")
}

#' Summarise trajectories one row per track
#'
#' @param tracks Output of [build_trajectories()].
#' @param min_fixes Integer. Tracks with fewer fixes than this are dropped; a
#'   two-point track has no reliable direction or duration.
#' @return A tibble: `track_id`, `mmsi`, `start_utc`, `end_utc`,
#'   `duration_min`, `n_fixes`, `mean_sog_kn`, `max_sog_kn`, and start/end
#'   coordinates.
#' @export
#' @examples
#' \dontrun{
#' summarise_tracks(tracks)
#' }
summarise_tracks <- function(tracks, min_fixes = 3L) {
  tracks |>
    dplyr::arrange(.data$track_id, .data$time_utc) |>
    dplyr::group_by(.data$track_id, .data$mmsi) |>
    dplyr::summarise(
      start_utc = min(.data$time_utc),
      end_utc = max(.data$time_utc),
      duration_min = as.numeric(
        difftime(max(.data$time_utc), min(.data$time_utc), units = "mins")
      ),
      n_fixes = dplyr::n(),
      mean_sog_kn = mean(.data$sog_kn, na.rm = TRUE),
      # max() of an all-NA vector is -Inf, not NA. A track whose speeds were
      # all AIS sentinels would otherwise report a maximum speed of -Inf.
      max_sog_kn = if (all(is.na(.data$sog_kn))) {
        NA_real_
      } else {
        max(.data$sog_kn, na.rm = TRUE)
      },
      start_lat = dplyr::first(.data$lat), start_lon = dplyr::first(.data$lon),
      end_lat = dplyr::last(.data$lat), end_lon = dplyr::last(.data$lon),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$n_fixes >= min_fixes)
}

# ---- tidal phase -------------------------------------------------------------

#' Classify times by tidal phase
#'
#' Assigns each time to `"flood"`, `"ebb"`, or `"slack"` using observed or
#' predicted water level: the sign of the local rate of change, with a slack
#' band around the turn.
#'
#' This is the join that makes the tracker a research tool rather than a map.
#' Transit timing through the constrained passages of Puget Sound is not
#' independent of the tide, and traffic exposure that ignores tidal state
#' averages over a real source of structure.
#'
#' @param water_level A tibble from [get_coops()] with `variable` in
#'   `c("water_level", "prediction")`, one station, sorted or not.
#' @param slack_band Numeric. Rate of change, in metres per hour, below which
#'   the tide is called slack. Default 0.05.
#'
#' @return A tibble: `time_utc`, `level_m`, `rate_m_per_hr`, `phase`.
#' @export
#' @examples
#' \dontrun{
#' get_coops("9447130", "predictions", range = 48) |>
#'   tidal_phase()
#' }
tidal_phase <- function(water_level, slack_band = 0.05) {
  wl <- water_level |>
    dplyr::filter(.data$variable %in% c("water_level", "prediction")) |>
    dplyr::arrange(.data$time_utc)

  if (nrow(wl) < 3L) {
    cli::cli_abort(c(
      "Need at least 3 water-level observations to estimate a rate of change.",
      "x" = "Got {nrow(wl)}."
    ))
  }
  if (dplyr::n_distinct(wl$station) > 1L) {
    cli::cli_abort(c(
      "{.arg water_level} contains more than one station.",
      "i" = "Tidal phase is local; classify one station at a time.",
      "i" = "Try {.code dplyr::group_split(water_level, station)}."
    ))
  }

  dt_hr <- as.numeric(
    difftime(wl$time_utc, dplyr::lag(wl$time_utc), units = "hours")
  )
  rate <- c(NA, diff(wl$value)) / dt_hr

  tibble::tibble(
    time_utc = wl$time_utc,
    level_m = wl$value,
    rate_m_per_hr = rate,
    phase = dplyr::case_when(
      is.na(rate) ~ NA_character_,
      abs(rate) < slack_band ~ "slack",
      rate > 0 ~ "flood",
      TRUE ~ "ebb"
    )
  )
}

#' Attach tidal phase to vessel positions
#'
#' Matches each fix to the nearest-in-time tidal classification. A rolling join
#' rather than an exact one, because six-minute tide data and irregular AIS
#' pings never line up.
#'
#' @param positions A tibble in the `ais_positions` schema.
#' @param phases Output of [tidal_phase()].
#' @param max_diff_min Numeric. Fixes further than this from any tidal
#'   observation get `NA` phase rather than a fabricated match. Default 30.
#'
#' @return `positions` with added `phase`, `level_m`, and `tide_diff_min`.
#' @export
#' @examples
#' \dontrun{
#' phases <- get_coops("9447130", "predictions", range = 48) |> tidal_phase()
#'
#' store_read("ais_positions", from = "2026-08-01") |>
#'   filter_ais_quality() |>
#'   join_tidal_phase(phases)
#' }
join_tidal_phase <- function(positions, phases, max_diff_min = 30) {
  if (nrow(positions) == 0L) return(positions)

  idx <- findInterval(
    as.numeric(positions$time_utc),
    as.numeric(phases$time_utc),
    all.inside = TRUE
  )
  idx <- pmax(idx, 1L)

  # findInterval gives the observation at or before each fix; check whether the
  # next one is actually closer.
  nxt <- pmin(idx + 1L, nrow(phases))
  d_lo <- abs(as.numeric(positions$time_utc) - as.numeric(phases$time_utc[idx]))
  d_hi <- abs(as.numeric(positions$time_utc) - as.numeric(phases$time_utc[nxt]))
  best <- ifelse(d_hi < d_lo, nxt, idx)
  diff_min <- pmin(d_lo, d_hi) / 60

  too_far <- diff_min > max_diff_min

  out <- positions
  out$phase <- ifelse(too_far, NA_character_, phases$phase[best])
  out$level_m <- ifelse(too_far, NA_real_, phases$level_m[best])
  out$tide_diff_min <- diff_min

  if (any(too_far)) {
    cli::cli_warn(
      "{sum(too_far)} fix{?es} had no tidal observation within {max_diff_min} minutes; phase set to NA."
    )
  }
  out
}

# ---- density -----------------------------------------------------------------

#' Grid vessel traffic onto a projected raster
#'
#' Counts fixes and distinct vessels per cell. Reprojects to UTM zone 10N
#' (EPSG:32610) before gridding: at 47°N, a cell defined in degrees is about a
#' third narrower in longitude than in latitude, so density on unprojected
#' coordinates is distorted by construction.
#'
#' @param positions A tibble in the `ais_positions` schema.
#' @param cell_m Numeric. Cell size in metres. Default 500.
#' @param by Optional character vector of extra grouping columns, e.g.
#'   `"phase"` after [join_tidal_phase()].
#'
#' @return An `sf` tibble of polygon cells with `n_fixes`, `n_vessels`, plus any
#'   `by` columns, and a `coverage_note` attribute.
#' @export
#' @examples
#' \dontrun{
#' grid <- store_read("ais_positions", from = "2026-08-01") |>
#'   filter_ais_quality() |>
#'   grid_traffic(cell_m = 500)
#'
#' attr(grid, "coverage_note")
#' }
grid_traffic <- function(positions, cell_m = 500, by = NULL) {
  rlang::check_installed("sf", "to grid traffic.")

  if (nrow(positions) == 0L) {
    cli::cli_abort("No positions to grid.")
  }

  pts <- sf::st_as_sf(
    positions, coords = c("lon", "lat"), crs = 4326, remove = FALSE
  )
  pts <- sf::st_transform(pts, 32610)

  xy <- sf::st_coordinates(pts)
  pts$cell_x <- floor(xy[, 1] / cell_m) * cell_m
  pts$cell_y <- floor(xy[, 2] / cell_m) * cell_m

  group_cols <- c("cell_x", "cell_y", by)

  counts <- pts |>
    sf::st_drop_geometry() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::summarise(
      n_fixes = dplyr::n(),
      n_vessels = dplyr::n_distinct(.data$mmsi),
      .groups = "drop"
    )

  cells <- lapply(seq_len(nrow(counts)), function(i) {
    x <- counts$cell_x[i]
    y <- counts$cell_y[i]
    sf::st_polygon(list(matrix(
      c(x, y, x + cell_m, y, x + cell_m, y + cell_m, x, y + cell_m, x, y),
      ncol = 2, byrow = TRUE
    )))
  })

  out <- sf::st_sf(
    as.data.frame(counts),
    geometry = sf::st_sfc(cells, crs = 32610)
  )
  attr(out, "coverage_note") <- ais_coverage_note()
  attr(out, "cell_m") <- cell_m
  out
}

# ---- the caveat --------------------------------------------------------------

#' The AIS coverage caveat
#'
#' Returned as an attribute on every derived product, and displayed in the Shiny
#' interface. It is a function rather than a constant so that a single edit
#' updates the text everywhere it appears.
#'
#' @return A single string.
#' @references
#' O'Hara, P.D., Serra-Sogas, N., Pearce, K., Smallshaw, L., Canessa, R., &
#' Rosenberger, D. (2022). Automated identification system for ships data as a
#' proxy for marine vessel related stressors. *Science of the Total
#' Environment*, 865, 160987. \doi{10.1016/j.scitotenv.2022.160987}
#'
#' Serra-Sogas, N., O'Hara, P.D., Pearce, K., Smallshaw, L., & Canessa, R.
#' (2021). Using aerial surveys to fill gaps in AIS vessel traffic data to
#' inform threat assessments, vessel management and planning. *Marine Policy*,
#' 133, 104765. \doi{10.1016/j.marpol.2021.104765}
#' @export
#' @examples
#' cat(ais_coverage_note())
ais_coverage_note <- function() {
  paste0(
    "AIS-derived. AIS is a biased sample of vessel traffic, not a census: ",
    "carriage requirements exempt most recreational and many small commercial ",
    "vessels. Shore-based monitoring in the adjacent Canadian Salish Sea found ",
    "up to 72% of vessel passages at Boundary Pass were not broadcasting AIS ",
    "(96% in some categories), concentrated in summer and on weekends ",
    "(O'Hara et al. 2022, doi:10.1016/j.scitotenv.2022.160987). Aerial surveys ",
    "on the Canadian Pacific coast put non-AIS traffic near 70%, of which 53% ",
    "was recreational (Serra-Sogas et al. 2021, doi:10.1016/j.marpol.2021.104765). ",
    "Counts here are lower bounds, and the shortfall is structured, not random."
  )
}
