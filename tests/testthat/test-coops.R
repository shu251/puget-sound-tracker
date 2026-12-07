
# Fixtures were captured from live CO-OPS responses on 2026-08-13 and are
# committed so the suite runs offline. No test in this file touches the
# network. If CO-OPS changes its response shape, re-capture the fixture and
# let these tests fail loudly rather than silently adapting the parser.

fixture <- function(name) {
  jsonlite::fromJSON(
    testthat::test_path("fixtures", name),
    simplifyVector = TRUE
  )
}

# ---- date normalisation ------------------------------------------------------

test_that("dates are normalised to the CO-OPS format", {
  expect_equal(coops_format_datetime(as.Date("2026-08-13")), "20260813")
  expect_equal(coops_format_datetime("2026-08-13"), "20260813")
  expect_equal(coops_format_datetime("20260813"), "20260813")
  expect_equal(coops_format_datetime("20260813 06:30"), "20260813 06:30")
  expect_equal(coops_format_datetime("2026-08-13 06:30"), "20260813 06:30")
  expect_equal(
    coops_format_datetime(as.POSIXct("2026-08-13 06:30", tz = "UTC")),
    "20260813 06:30"
  )
})

test_that("unparseable dates fail with a useful message", {
  expect_error(coops_format_datetime("last tuesday"), "Could not interpret")
  expect_error(coops_format_datetime(c("2026-08-13", "2026-08-14")), "length-1")
})

# ---- request-span limits -----------------------------------------------------

test_that("span limits match the published CO-OPS table", {
  expect_equal(coops_max_span_days("one_minute_water_level"), 4)
  expect_equal(coops_max_span_days("water_level"), 31)
  expect_equal(coops_max_span_days("predictions", "h"), 365)
  expect_equal(coops_max_span_days("daily_mean"), 3650)
  expect_equal(coops_max_span_days("monthly_mean"), 73000)
})

# ---- chunking ----------------------------------------------------------------

test_that("short ranges are not chunked", {
  chunks <- coops_chunk_dates("20260801", "20260810", max_days = 31)
  expect_equal(nrow(chunks), 1L)
  expect_equal(chunks$begin_date, "20260801")
  expect_equal(chunks$end_date, "20260810")
})

test_that("long ranges are split and cover the full window", {
  chunks <- coops_chunk_dates("20260101", "20260401", max_days = 31)
  expect_gt(nrow(chunks), 1L)
  expect_equal(chunks$begin_date[1], "20260101")
  expect_equal(chunks$end_date[nrow(chunks)], "20260401")
})

test_that("chunks do not overlap", {
  chunks <- coops_chunk_dates("20260101 00:00", "20260401 00:00", max_days = 31)
  starts <- coops_parse_datetime_vec(chunks$begin_date)
  ends <- coops_parse_datetime_vec(chunks$end_date)
  # Each chunk ends strictly before the next one begins.
  expect_true(all(ends[-length(ends)] < starts[-1]))
})

test_that("a reversed range is an error, not silently empty", {
  expect_error(
    coops_chunk_dates("20260401", "20260101", max_days = 31),
    "before"
  )
})

# ---- response parsing --------------------------------------------------------

test_that("a water level response parses to the coops_obs schema", {
  obs <- coops_parse_body(
    fixture("water_level_latest.json"),
    station = "9447130", product = "water_level",
    datum = "MLLW", units = "metric"
  )

  expect_s3_class(obs, "data.frame")
  expect_named(
    obs,
    c("station", "product", "variable", "time_utc", "value", "units",
      "datum", "qualifier", "flags", "quality")
  )
  # water_level returns both the level and its sigma
  expect_setequal(obs$variable, c("water_level", "sigma"))

  level <- obs[obs$variable == "water_level", ]
  expect_equal(level$value, 1.114)
  expect_equal(level$datum, "MLLW")
  expect_equal(level$quality, "p")
  expect_equal(level$flags, "0,0,0,0")
})

test_that("times come back as UTC POSIXct", {
  obs <- coops_parse_body(
    fixture("water_level_latest.json"), "9447130", "water_level",
    "MLLW", "metric"
  )
  expect_s3_class(obs$time_utc, "POSIXct")
  expect_equal(attr(obs$time_utc, "tzone"), "UTC")
  expect_equal(
    format(obs$time_utc[1], "%Y-%m-%d %H:%M", tz = "UTC"),
    "2026-08-13 16:12"
  )
})

test_that("hourly predictions parse and carry no qualifier", {
  obs <- coops_parse_body(
    fixture("predictions_hourly.json"), "9447130", "predictions",
    "MLLW", "metric"
  )
  expect_equal(nrow(obs), 4L)
  expect_true(all(obs$variable == "prediction"))
  expect_true(all(is.na(obs$qualifier)))
  expect_equal(obs$value[1], 3.285)
})

test_that("high-low predictions keep the H/L qualifier", {
  obs <- coops_parse_body(
    fixture("predictions_hilo.json"), "9447130", "predictions",
    "MLLW", "metric"
  )
  expect_equal(nrow(obs), 7L)
  expect_setequal(unique(obs$qualifier), c("H", "L"))
  # Negative low tides are real in Puget Sound; make sure the sign survives.
  expect_true(any(obs$value < 0))
})

test_that("wind returns one row per variable per timestamp", {
  obs <- coops_parse_body(
    fixture("wind.json"), "9447130", "wind", NULL, "metric"
  )
  expect_setequal(
    unique(obs$variable),
    c("wind_speed", "wind_direction", "wind_gust")
  )
  expect_equal(nrow(obs), 6L)          # 2 timestamps x 3 variables
  expect_true(all(obs$qualifier == "SSW"))
  expect_true(all(is.na(obs$datum)))
})

test_that("a CO-OPS error becomes an R error carrying NOAA's message", {
  expect_error(
    coops_parse_body(
      fixture("error_no_data.json"), "9999999", "water_level",
      "MLLW", "metric"
    ),
    "No data was found"
  )
})

test_that("an empty response returns a zero-row tibble with the full schema", {
  obs <- coops_parse_body(list(), "9447130", "water_level", "MLLW", "metric")
  expect_equal(nrow(obs), 0L)
  expect_named(
    obs,
    c("station", "product", "variable", "time_utc", "value", "units",
      "datum", "qualifier", "flags", "quality")
  )
})

test_that("an unrecognised response shape fails loudly", {
  bogus <- list(data = list(list(t = "2026-08-13 16:12", zzz = "1.0")))
  expect_error(
    coops_parse_body(bogus, "9447130", "water_level", "MLLW", "metric"),
    "No recognised value columns"
  )
})

# ---- station metadata --------------------------------------------------------

test_that("the station registry parses", {
  st <- coops_parse_stations(fixture("stations_wa.json"))
  expect_named(
    st,
    c("station", "name", "state", "lat", "lon", "timezone", "tidal",
      "affiliations")
  )
  expect_type(st$station, "character")
  expect_equal(st$station[1], "9447130")
  expect_equal(st$name[1], "Seattle")
  expect_type(st$lat, "double")
})

test_that("bbox filtering keeps Puget Sound stations", {
  st <- coops_parse_stations(fixture("stations_wa.json"))
  bbox <- c(46.90, 48.60, -123.30, -122.20)
  kept <- filter_bbox(st, bbox)
  expect_equal(nrow(kept), 2L)

  # A station well outside the box is dropped.
  st$lat[1] <- 21.3
  st$lon[1] <- -157.8
  expect_equal(nrow(filter_bbox(st, bbox)), 1L)
})

# ---- argument validation -----------------------------------------------------

test_that("get_coops rejects bad arguments before making a request", {
  expect_error(get_coops(9447130, date = "latest"), "single station ID")
  expect_error(get_coops("9447130", "not_a_product"), "'arg'")
  expect_error(get_coops("9447130"), "No time window")
  expect_error(
    get_coops("9447130", date = "latest", range = 24),
    "cannot be combined"
  )
})

test_that("a server message containing braces does not crash the error handler", {
  # cli glue-interpolates bullet text. A NOAA message containing { or } - or
  # any other server-supplied string anywhere in this package - must not be
  # passed as a cli template. This is a regression test for that whole class.
  braced <- list(error = list(message = "Bad request: {station} is not valid"))
  expect_error(
    coops_parse_body(braced, "9999999", "water_level", "MLLW", "metric"),
    "Bad request"
  )
})
