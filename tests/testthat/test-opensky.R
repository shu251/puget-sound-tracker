
# OpenSky state vectors are positional arrays with no field names on the wire,
# so the parser's index contract is the entire API. These fixtures come from
# the documented example structure.

fake_states <- function(n_fields = 18, ...) {
  base <- list(
    "4b1814",                    # 1 icao24
    "SWR2JH  ",                  # 2 callsign, space padded
    "Switzerland",               # 3 origin country
    1786655000,                  # 4 time_position
    1786655005,                  # 5 last_contact
    -122.3321,                   # 6 longitude
    47.6062,                     # 7 latitude
    3000.0,                      # 8 baro_altitude
    FALSE,                       # 9 on_ground
    200.0,                       # 10 velocity m/s
    180.5,                       # 11 true_track
    -5.2,                        # 12 vertical_rate
    NULL,                        # 13 sensors
    3050.0,                      # 14 geo_altitude
    "1200",                      # 15 squawk
    FALSE,                       # 16 spi
    0L,                          # 17 position_source
    3L                           # 18 category
  )[seq_len(n_fields)]

  mods <- list(...)
  for (nm in names(mods)) base[[as.integer(nm)]] <- mods[[nm]]
  list(time = 1786655005, states = list(base))
}

test_that("a state vector parses to the aircraft_states schema", {
  out <- opensky_parse(fake_states())

  expect_equal(nrow(out), 1L)
  expect_named(out, c("icao24", "callsign", "time_utc", "lat", "lon", "alt_m",
                      "on_ground", "velocity_ms", "track_deg",
                      "vertical_rate_ms", "squawk", "category", "ingested_at"))
  expect_equal(out$icao24, "4b1814")
  expect_equal(out$lat, 47.6062)
  expect_equal(out$lon, -122.3321)
  expect_false(out$on_ground)
})

test_that("latitude and longitude are not transposed", {
  # Index 6 is longitude and 7 is latitude - the reverse of every other API in
  # this project. Getting it wrong puts Seattle aircraft in Kazakhstan.
  out <- opensky_parse(fake_states())
  expect_gt(out$lat, 40)
  expect_lt(out$lon, -100)
})

test_that("callsign padding is stripped and blanks become NA", {
  expect_equal(opensky_parse(fake_states())$callsign, "SWR2JH")
  expect_true(is.na(opensky_parse(fake_states(`2` = "        "))$callsign))
})

test_that("geometric altitude is preferred over barometric", {
  expect_equal(opensky_parse(fake_states())$alt_m, 3050)
  # Falls back when geometric is absent.
  expect_equal(opensky_parse(fake_states(`14` = NULL))$alt_m, 3000)
})

test_that("time is UTC POSIXct from the unix timestamp", {
  out <- opensky_parse(fake_states())
  expect_s3_class(out$time_utc, "POSIXct")
  expect_equal(attr(out$time_utc, "tzone"), "UTC")
})

test_that("an empty sky returns zero rows, not an error", {
  expect_equal(nrow(opensky_parse(list(time = 1, states = NULL))), 0L)
  expect_equal(nrow(opensky_parse(list(time = 1, states = list()))), 0L)
  expect_named(opensky_parse(list(states = NULL)), names(opensky_empty()))
})

test_that("a shortened state vector fails loudly", {
  # If OpenSky ever drops a field, every column after it shifts. Better to stop.
  expect_error(opensky_parse(fake_states(n_fields = 12)), "expected at least 17")
})

test_that("a 17-field vector parses with category NA", {
  out <- opensky_parse(fake_states(n_fields = 17))
  expect_equal(nrow(out), 1L)
  expect_true(is.na(out$category))
})

test_that("missing credentials fail with instructions", {
  expect_error(
    opensky_token(client_id = "", client_secret = ""),
    "OPENSKY_CLIENT_ID"
  )
})
