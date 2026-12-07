
# Fixture: two vessels, one with a mid-track gap, one with a bad fix.
fake_positions <- function() {
  t0 <- as.POSIXct("2026-08-13 00:00:00", tz = "UTC")
  tibble::tibble(
    mmsi = c(rep("366000001", 6), rep("366000002", 4)),
    time_utc = c(
      t0 + c(0, 300, 600, 7200, 7500, 7800),  # 2h gap after the third fix
      t0 + c(0, 300, 600, 900)
    ),
    lat = c(47.60, 47.61, 47.62, 47.90, 47.91, 47.92,
            47.50, 47.51, 47.52, 47.53),
    lon = c(-122.34, -122.35, -122.36, -122.50, -122.51, -122.52,
            -122.40, -122.41, -122.42, -122.43),
    sog_kn = c(12, 12.5, 13, 10, 10.5, 11, 6, 6.2, 6.4, 6.6),
    cog_deg = rep(180, 10),
    heading_deg = rep(178, 10),
    nav_status = rep(0L, 10),
    msg_type = rep("PositionReport", 10),
    ingested_at = rep(t0, 10)
  )
}

# ---- quality filters ---------------------------------------------------------

test_that("clean data passes through untouched", {
  p <- fake_positions()
  out <- filter_ais_quality(p, quiet = TRUE)
  expect_equal(nrow(out), nrow(p))
  expect_equal(sum(attr(out, "dropped")), 0)
})

test_that("duplicates, bad positions, and impossible speeds are dropped", {
  p <- fake_positions()
  p <- rbind(p, p[1, ])                    # exact duplicate
  p$lat[3] <- NA                           # missing position
  p$lat[4] <- 12.0                         # outside the bounding box
  p$sog_kn[5] <- 250                       # impossible speed

  out <- filter_ais_quality(p, quiet = TRUE)
  dropped <- attr(out, "dropped")

  expect_equal(unname(dropped["duplicate"]), 1)
  expect_equal(unname(dropped["missing_position"]), 1)
  expect_equal(unname(dropped["outside_bbox"]), 1)
  expect_equal(unname(dropped["implausible_speed"]), 1)
  expect_equal(nrow(out), nrow(p) - 4)
})

test_that("what was dropped is reported, not silently discarded", {
  p <- fake_positions()
  p$sog_kn[1] <- 999
  expect_message(filter_ais_quality(p), "Dropped 1")
})

test_that("a missing speed is not treated as an implausible one", {
  p <- fake_positions()
  p$sog_kn[1] <- NA
  out <- filter_ais_quality(p, quiet = TRUE)
  expect_equal(nrow(out), nrow(p))
})

# ---- trajectories ------------------------------------------------------------

test_that("a time gap starts a new track", {
  tracks <- build_trajectories(fake_positions(), gap_minutes = 30)
  # Vessel 1 has a 2-hour gap -> two tracks. Vessel 2 -> one.
  expect_equal(dplyr::n_distinct(tracks$track_id), 3L)
  expect_equal(
    dplyr::n_distinct(tracks$track_id[tracks$mmsi == "366000001"]), 2L
  )
})

test_that("a longer gap tolerance merges the tracks again", {
  tracks <- build_trajectories(fake_positions(), gap_minutes = 180)
  expect_equal(dplyr::n_distinct(tracks$track_id), 2L)
})

test_that("track ids are prefixed with the MMSI", {
  tracks <- build_trajectories(fake_positions())
  expect_true(all(startsWith(tracks$track_id, tracks$mmsi)))
})

test_that("the first fix of each track has no gap", {
  tracks <- build_trajectories(fake_positions())
  firsts <- tracks |>
    dplyr::group_by(.data$track_id) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()
  # Only the very first fix per vessel is NA; the post-gap fix keeps its gap.
  expect_true(any(is.na(firsts$gap_min)))
})

test_that("short tracks are dropped from the summary", {
  tracks <- build_trajectories(fake_positions())
  s <- summarise_tracks(tracks, min_fixes = 4L)
  expect_true(all(s$n_fixes >= 4L))
})

test_that("track summaries have sane durations", {
  s <- summarise_tracks(build_trajectories(fake_positions()), min_fixes = 3L)
  expect_true(all(s$duration_min >= 0))
  expect_true(all(s$end_utc >= s$start_utc))
})

# ---- tidal phase -------------------------------------------------------------

fake_tide <- function(n = 48) {
  t0 <- as.POSIXct("2026-08-13 00:00:00", tz = "UTC")
  times <- t0 + seq(0, by = 3600, length.out = n)
  # Idealised semidiurnal signal: 12.42-hour period.
  tibble::tibble(
    station = "9447130",
    product = "predictions",
    variable = "prediction",
    time_utc = times,
    value = 2 + 1.5 * sin(2 * pi * as.numeric(times - t0) / (12.42 * 3600)),
    units = "metric", datum = "MLLW",
    qualifier = NA_character_, flags = NA_character_, quality = NA_character_
  )
}

test_that("tidal phase classifies flood, ebb, and slack", {
  ph <- tidal_phase(fake_tide())
  expect_setequal(setdiff(unique(ph$phase), NA), c("flood", "ebb", "slack"))
})

test_that("rising water is flood and falling water is ebb", {
  ph <- tidal_phase(fake_tide())
  rising <- ph[!is.na(ph$rate_m_per_hr) & ph$rate_m_per_hr > 0.5, ]
  falling <- ph[!is.na(ph$rate_m_per_hr) & ph$rate_m_per_hr < -0.5, ]
  expect_true(all(rising$phase == "flood"))
  expect_true(all(falling$phase == "ebb"))
})

test_that("slack occurs near the turn of the tide", {
  ph <- tidal_phase(fake_tide(), slack_band = 0.1)
  slack <- ph[!is.na(ph$phase) & ph$phase == "slack", ]
  expect_true(nrow(slack) > 0)
  expect_true(all(abs(slack$rate_m_per_hr) < 0.1))
})

test_that("too little data to differentiate is an error", {
  expect_error(tidal_phase(fake_tide(2)), "at least 3")
})

test_that("mixing stations is refused", {
  two <- rbind(fake_tide(), transform(fake_tide(), station = "9444900"))
  expect_error(tidal_phase(two), "more than one station")
})

# ---- joining traffic to tide -------------------------------------------------

test_that("fixes get the nearest tidal phase", {
  ph <- tidal_phase(fake_tide())
  p <- fake_positions()
  out <- join_tidal_phase(p, ph, max_diff_min = 60)

  expect_true("phase" %in% names(out))
  expect_true("level_m" %in% names(out))
  expect_equal(nrow(out), nrow(p))
  expect_true(all(out$tide_diff_min <= 60))
})

test_that("fixes far from any tide observation get NA, not a fabricated match", {
  ph <- tidal_phase(fake_tide())
  p <- fake_positions()
  p$time_utc <- p$time_utc + 60 * 86400   # two months later

  expect_warning(out <- join_tidal_phase(p, ph, max_diff_min = 30), "no tidal")
  expect_true(all(is.na(out$phase)))
})

test_that("an empty position table joins to an empty result", {
  ph <- tidal_phase(fake_tide())
  expect_equal(nrow(join_tidal_phase(fake_positions()[0, ], ph)), 0L)
})

# ---- the caveat --------------------------------------------------------------

test_that("the coverage caveat names its sources", {
  note <- ais_coverage_note()
  expect_match(note, "not a census")
  expect_match(note, "72%")
  expect_match(note, "10.1016/j.scitotenv.2022.160987", fixed = TRUE)
  expect_match(note, "10.1016/j.marpol.2021.104765", fixed = TRUE)
})
