
# The bundled sample data must satisfy every invariant the pipeline assumes.
# If it does not, tutorials teach the wrong lesson and tests pass for the wrong
# reason.

test_that("sample data matches the declared schemas", {
  expect_named(
    suppressWarnings(sample_ais_positions()),
    names(store_datasets()$ais_positions$types)
  )
  expect_named(
    suppressWarnings(sample_vessel_static()),
    names(store_datasets()$vessel_static$types)
  )
  expect_named(
    suppressWarnings(sample_coops_obs()),
    names(store_datasets()$coops_obs$types)
  )
})

test_that("sample data passes store validation", {
  # store_validate() is what store_append() calls. If the sample data cannot be
  # stored, use_sample_data() is broken.
  expect_no_error(
    store_validate(suppressWarnings(sample_ais_positions()), "ais_positions")
  )
  expect_no_error(
    store_validate(suppressWarnings(sample_vessel_static()), "vessel_static")
  )
  expect_no_error(
    store_validate(suppressWarnings(sample_coops_obs()), "coops_obs")
  )
})

test_that("sample data contains no AIS sentinel values", {
  # Sentinels are recoded to NA at parse time, so their presence in stored data
  # would be a state the pipeline cannot produce - and would quietly teach
  # students that 511 is a real heading.
  p <- suppressWarnings(sample_ais_positions())
  expect_false(any(p$heading_deg == 511, na.rm = TRUE))
  expect_false(any(p$cog_deg == 360, na.rm = TRUE))
  expect_false(any(p$sog_kn == 102.3, na.rm = TRUE))
  expect_false(any(p$lat == 91, na.rm = TRUE))
  expect_false(any(p$lon == 181, na.rm = TRUE))

  expect_true(all(p$cog_deg >= 0 & p$cog_deg < 360, na.rm = TRUE))
  expect_true(all(p$heading_deg >= 0 & p$heading_deg < 360, na.rm = TRUE))
})

test_that("MMSI is character with no lost leading zeros", {
  p <- suppressWarnings(sample_ais_positions())
  expect_type(p$mmsi, "character")
  expect_true(all(nchar(p$mmsi) == 9L))
})

test_that("times are UTC", {
  p <- suppressWarnings(sample_ais_positions())
  expect_s3_class(p$time_utc, "POSIXct")
  expect_equal(attr(p$time_utc, "tzone"), "UTC")
})

test_that("sample data carries deliberate defects for the filters to find", {
  # A clean sample would let filter_ais_quality() look like a no-op.
  p <- suppressWarnings(sample_ais_positions())
  clean <- filter_ais_quality(p, quiet = TRUE)
  dropped <- attr(clean, "dropped")

  expect_gt(dropped[["duplicate"]], 0)
  expect_gt(dropped[["outside_bbox"]], 0)
  expect_gt(dropped[["implausible_speed"]], 0)

  # But the defects must be a small minority, or the sample is not realistic.
  expect_lt(sum(dropped) / nrow(p), 0.01)
})

test_that("the bulk of sample positions are inside the working extent", {
  p <- suppressWarnings(sample_ais_positions())
  b <- psound_bbox()
  inside <- p$lat >= b[["lat_min"]] & p$lat <= b[["lat_max"]] &
    p$lon >= b[["lon_min"]] & p$lon <= b[["lon_max"]]
  expect_gt(mean(inside), 0.99)
})

test_that("sample tides show a mixed semidiurnal pattern", {
  ph <- tidal_phase(suppressWarnings(sample_coops_obs()))

  expect_setequal(setdiff(unique(ph$phase), NA), c("flood", "ebb", "slack"))
  # Puget Sound tidal range: a few metres, and low tides go below MLLW zero.
  expect_lt(min(ph$level_m), 0.5)
  expect_gt(max(ph$level_m), 3)
})

test_that("the sample runs the whole analysis pipeline", {
  p <- suppressWarnings(sample_ais_positions())
  ph <- tidal_phase(suppressWarnings(sample_coops_obs()))

  tracks <- p |>
    filter_ais_quality(quiet = TRUE) |>
    build_trajectories()

  expect_gt(dplyr::n_distinct(tracks$track_id), dplyr::n_distinct(tracks$mmsi))

  joined <- join_tidal_phase(tracks, ph, max_diff_min = 30)
  expect_true(all(c("phase", "level_m") %in% names(joined)))
  # The sample tides and the sample positions must actually overlap in time.
  expect_gt(mean(!is.na(joined$phase)), 0.5)

  s <- summarise_tracks(tracks)
  expect_gt(nrow(s), 0)
  expect_true(all(s$duration_min >= 0))
})

test_that("every vessel in the positions has a static record", {
  p <- suppressWarnings(sample_ais_positions())
  s <- suppressWarnings(sample_vessel_static())
  expect_setequal(unique(p$mmsi), s$mmsi)
})

test_that("the synthetic attribute survives loading", {
  expect_true(attr(suppressWarnings(sample_ais_positions()), "synthetic"))
  expect_true(attr(suppressWarnings(sample_coops_obs()), "synthetic"))
})

test_that("loading sample data warns that it is synthetic", {
  # The warning fires once per session, so reset the flag to test it.
  the$warned_synthetic <- NULL
  expect_warning(sample_ais_positions(), "SYNTHETIC")
  # ... and does not nag afterwards.
  expect_no_warning(sample_ais_positions())
})

test_that("use_sample_data populates a readable store", {
  skip_if_not_installed("arrow")

  root <- withr::local_tempdir()
  old <- Sys.getenv("PST_STORE_ROOT", unset = NA)
  withr::defer({
    if (is.na(old)) Sys.unsetenv("PST_STORE_ROOT") else Sys.setenv(PST_STORE_ROOT = old)
  })

  suppressWarnings(use_sample_data(root = root, quiet = TRUE))

  expect_equal(Sys.getenv("PST_STORE_ROOT"), root)

  s <- store_summary(root = root)
  expect_setequal(s$dataset, c("ais_positions", "vessel_static", "coops_obs"))
  expect_true(all(s$rows > 0))

  expect_gt(nrow(store_read("ais_positions", root = root)), 1000)
})
