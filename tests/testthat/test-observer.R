
# Geometry is checked against real landmarks with known positions. If these
# fail, the spotter list is pointing people at the wrong part of the sky.

OBS <- list(
  lat = 47.63091543762832, lon = -122.49233397116367,
  elev_m = 29.1, bearing_deg = 102.74, fov_deg = 100, range_km = 20.8
)

# Known positions, independently sourced.
SEATTLE_DOWNTOWN <- c(47.6062, -122.3321)
SPACE_NEEDLE     <- c(47.62050, -122.34930)
ALKI_POINT       <- c(47.57630, -122.41020)
WEST_POINT_LIGHT <- c(47.66190, -122.43550)

test_that("the configured bearing points at downtown Seattle", {
  b <- geo_bearing_deg(OBS$lat, OBS$lon, SEATTLE_DOWNTOWN[1], SEATTLE_DOWNTOWN[2])
  expect_lt(abs(rel_bearing_deg(b, OBS$bearing_deg)), 1.5)
})

test_that("distances to landmarks are right", {
  d <- geo_distance_km(OBS$lat, OBS$lon, SEATTLE_DOWNTOWN[1], SEATTLE_DOWNTOWN[2])
  expect_gt(d, 12); expect_lt(d, 13)          # ~12.3 km across the Sound

  d_alki <- geo_distance_km(OBS$lat, OBS$lon, ALKI_POINT[1], ALKI_POINT[2])
  expect_gt(d_alki, 8); expect_lt(d_alki, 9.5)
})

test_that("landmarks fall on the correct side of centre", {
  rel <- function(p) {
    rel_bearing_deg(geo_bearing_deg(OBS$lat, OBS$lon, p[1], p[2]), OBS$bearing_deg)
  }
  expect_lt(rel(SPACE_NEEDLE), 0)        # north of centre -> left
  expect_gt(rel(ALKI_POINT), 0)          # south of centre -> right
  expect_lt(rel(WEST_POINT_LIGHT), -40)  # well off to the left
})

test_that("distance and bearing are self-consistent", {
  d <- geo_distance_km(OBS$lat, OBS$lon, SEATTLE_DOWNTOWN[1], SEATTLE_DOWNTOWN[2])
  b <- geo_bearing_deg(OBS$lat, OBS$lon, SEATTLE_DOWNTOWN[1], SEATTLE_DOWNTOWN[2])
  p <- destination_point(OBS$lat, OBS$lon, b, d)
  expect_lt(geo_distance_km(p$lat, p$lon, SEATTLE_DOWNTOWN[1], SEATTLE_DOWNTOWN[2]), 0.05)
})

test_that("distance is symmetric and zero to self", {
  expect_equal(
    geo_distance_km(47.6, -122.4, 47.7, -122.3),
    geo_distance_km(47.7, -122.3, 47.6, -122.4)
  )
  expect_equal(geo_distance_km(OBS$lat, OBS$lon, OBS$lat, OBS$lon), 0)
})

test_that("relative bearing wraps correctly across north", {
  expect_equal(rel_bearing_deg(350, 10), -20)
  expect_equal(rel_bearing_deg(10, 350), 20)
  expect_equal(rel_bearing_deg(102.74, 102.74), 0)
  expect_true(all(abs(rel_bearing_deg(seq(0, 359), 102.74)) <= 180))
})

test_that("horizon distance matches the standard approximation", {
  # ~5 km at eye level, ~21 km from a 29 m bluff, both with refraction.
  expect_lt(abs(horizon_km(1.7) - 5.0), 0.5)
  expect_gt(horizon_km(29.1), 19)
  expect_lt(horizon_km(29.1), 22)
  # Refraction extends the horizon.
  expect_gt(horizon_km(29.1, TRUE), horizon_km(29.1, FALSE))
})

test_that("curvature drop grows with the square of distance", {
  expect_lt(abs(curvature_drop_m(12) - 9.7), 1.5)
  expect_gt(curvature_drop_m(20) / curvature_drop_m(10), 3.9)
})

test_that("elevation angles are physically sensible", {
  # A vessel seen from a bluff is below the horizontal, slightly.
  expect_lt(elevation_angle_deg(12, 0, 29.1), 0)
  expect_gt(elevation_angle_deg(12, 0, 29.1), -1)
  # An airliner is well above it, and more so when closer.
  expect_gt(elevation_angle_deg(20, 3000, 29.1), 5)
  expect_gt(elevation_angle_deg(2, 1500, 29.1), elevation_angle_deg(20, 1500, 29.1))
})

test_that("the horizon actually hides things", {
  expect_true(above_horizon(12, 0, 29.1))     # tug across the Sound
  expect_false(above_horizon(40, 0, 29.1))    # same tug, far away
  # Altitude buys visibility far beyond the observer's own horizon.
  expect_true(above_horizon(200, 10000, 29.1))
})

test_that("the field of view includes and excludes correctly", {
  expect_true(all(in_fov(c(-50, -1, 0, 1, 50), 100)))
  expect_false(in_fov(51, 100))
  expect_false(in_fov(-51, 100))
  # A narrower view excludes more.
  expect_false(in_fov(40, 60))
})

test_that("the fov polygon is closed and spans the right arc", {
  poly <- fov_polygon(OBS, n = 30)
  expect_equal(poly$lat[1], OBS$lat)
  expect_equal(poly$lat[nrow(poly)], OBS$lat)   # closed back to the apex
  expect_equal(nrow(poly), 32L)

  arc <- poly[2:31, ]
  d <- geo_distance_km(OBS$lat, OBS$lon, arc$lat, arc$lon)
  expect_true(all(abs(d - OBS$range_km) < 0.01))   # arc is at constant range
})

test_that("spot_targets orders left to right and computes geometry", {
  vessels <- tibble::tibble(
    mmsi = c("366000001", "366000002", "366000003"),
    time_utc = rep(as.POSIXct("2026-08-13 12:00:00", tz = "UTC"), 3),
    lat = c(SPACE_NEEDLE[1], SEATTLE_DOWNTOWN[1], ALKI_POINT[1]),
    lon = c(SPACE_NEEDLE[2], SEATTLE_DOWNTOWN[2], ALKI_POINT[2]),
    sog_kn = c(10, 12, 8), cog_deg = c(90, 180, 270),
    heading_deg = c(90, 180, 270), nav_status = rep(0L, 3),
    msg_type = rep("PositionReport", 3),
    ingested_at = rep(as.POSIXct("2026-08-13 12:00:00", tz = "UTC"), 3)
  )

  out <- spot_targets(vessels = vessels, obs = OBS)

  expect_equal(nrow(out), 3L)
  expect_true(all(diff(out$rel_bearing) >= 0))     # sorted left to right
  expect_equal(out$id[1], "366000001")             # Space Needle is leftmost
  expect_equal(out$id[3], "366000003")             # Alki is rightmost
  expect_true(all(out$kind == "vessel"))
  expect_true(all(out$alt_m == 0))
  expect_true(all(out$visible))
})

test_that("targets outside the cone are excluded but retrievable", {
  vessels <- tibble::tibble(
    mmsi = "366000009",
    time_utc = as.POSIXct("2026-08-13 12:00:00", tz = "UTC"),
    lat = 47.9, lon = -122.6,      # well behind and north
    sog_kn = 10, cog_deg = 0, heading_deg = 0, nav_status = 0L,
    msg_type = "PositionReport",
    ingested_at = as.POSIXct("2026-08-13 12:00:00", tz = "UTC")
  )

  expect_equal(nrow(spot_targets(vessels = vessels, obs = OBS)), 0L)

  everything <- spot_targets(vessels = vessels, obs = OBS, all = TRUE)
  expect_equal(nrow(everything), 1L)
  expect_false(everything$in_view)
})

test_that("aircraft speed is converted from m/s to knots", {
  aircraft <- tibble::tibble(
    icao24 = "a1b2c3", callsign = "ASA123",
    time_utc = as.POSIXct("2026-08-13 12:00:00", tz = "UTC"),
    lat = SEATTLE_DOWNTOWN[1], lon = SEATTLE_DOWNTOWN[2],
    alt_m = 3000, on_ground = FALSE, velocity_ms = 200, track_deg = 180,
    vertical_rate_ms = -5, squawk = "1200", category = 3L,
    ingested_at = as.POSIXct("2026-08-13 12:00:00", tz = "UTC")
  )

  out <- spot_targets(aircraft = aircraft, obs = OBS)
  expect_equal(out$speed_kn, 200 * 1.943844)
  expect_gt(out$elevation_deg, 5)    # 3000 m at ~12 km is well up
  expect_equal(out$kind, "aircraft")
})

test_that("no targets gives an empty tibble with the full schema", {
  out <- spot_targets(obs = OBS)
  expect_equal(nrow(out), 0L)
  expect_true(all(c("range_km", "rel_bearing", "elevation_deg", "in_view") %in% names(out)))
})

test_that("descriptions read like directions", {
  vessels <- tibble::tibble(
    mmsi = "366000001",
    time_utc = as.POSIXct("2026-08-13 12:00:00", tz = "UTC"),
    lat = SPACE_NEEDLE[1], lon = SPACE_NEEDLE[2],
    sog_kn = 12, cog_deg = 90, heading_deg = 90, nav_status = 0L,
    msg_type = "PositionReport",
    ingested_at = as.POSIXct("2026-08-13 12:00:00", tz = "UTC")
  )
  d <- describe_targets(spot_targets(vessels = vessels, obs = OBS))
  expect_match(d, "left")
  expect_match(d, "km")
})
