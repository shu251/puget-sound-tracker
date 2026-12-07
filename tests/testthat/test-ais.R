
# AIS parsers, tested against message structures taken from the AISStream
# documentation. No network, no key.

pos_msg <- function(...) {
  base <- list(
    MessageType = "PositionReport",
    MetaData = list(
      MMSI = 366123456,
      ShipName = "WENATCHEE",
      time_utc = "2026-08-13 16:12:32.318353 +0000 UTC"
    ),
    Message = list(PositionReport = list(
      Cog = 180.4, Latitude = 47.6026, Longitude = -122.3393,
      MessageID = 1, NavigationalStatus = 0, Sog = 12.1,
      TrueHeading = 178, UserID = 366123456, Valid = TRUE
    ))
  )
  mods <- list(...)
  for (nm in names(mods)) base$Message$PositionReport[[nm]] <- mods[[nm]]
  base
}

static_msg <- function(...) {
  base <- list(
    MessageType = "ShipStaticData",
    MetaData = list(MMSI = 366123456, time_utc = "2026-08-13 16:12:32.3 +0000 UTC"),
    Message = list(ShipStaticData = list(
      AisVersion = 2, CallSign = "WDD1234@", Destination = "SEATTLE@@@@@@@@@@@@",
      Dimension = list(A = 60, B = 60, C = 12, D = 12),
      ImoNumber = 9086801, MaximumStaticDraught = 5.2,
      MessageID = 5, Name = "WENATCHEE@@@@@@@@@@@", Type = 60,
      UserID = 366123456, Valid = TRUE
    ))
  )
  mods <- list(...)
  for (nm in names(mods)) base$Message$ShipStaticData[[nm]] <- mods[[nm]]
  base
}

# ---- sentinels ---------------------------------------------------------------

test_that("AIS not-available sentinels become NA", {
  expect_equal(ais_na_sentinel(c(17, 511, 200), "heading"), c(17, NA, 200))
  expect_equal(ais_na_sentinel(c(0, 360, 180), "cog"), c(0, NA, 180))
  expect_equal(ais_na_sentinel(c(0, 102.3, 12.4), "sog"), c(0, NA, 12.4))
  expect_equal(ais_na_sentinel(c(47.6, 91), "lat"), c(47.6, NA))
  expect_equal(ais_na_sentinel(c(-122.3, 181), "lon"), c(-122.3, NA))
})

test_that("timestamp sentinels (>= 60) become NA", {
  expect_equal(ais_na_sentinel(c(12, 60, 61, 62, 63), "timestamp"),
               c(12, NA, NA, NA, NA))
})

test_that("an unknown field is an error, not a silent passthrough", {
  expect_error(ais_na_sentinel(1, "nonsense"), "Unknown AIS field")
})

# ---- position reports --------------------------------------------------------

test_that("a position report parses to the ais_positions schema", {
  p <- parse_position_report(pos_msg(),
                             ingested_at = as.POSIXct("2026-08-13 16:12:35", tz = "UTC"))

  expect_equal(nrow(p), 1L)
  expect_named(
    p,
    c("mmsi", "time_utc", "lat", "lon", "sog_kn", "cog_deg", "heading_deg",
      "nav_status", "msg_type", "ingested_at")
  )
  expect_equal(p$lat, 47.6026)
  expect_equal(p$sog_kn, 12.1)
  expect_equal(p$nav_status, 0L)
  expect_equal(p$msg_type, "PositionReport")
})

test_that("MMSI stays a 9-character string", {
  p <- parse_position_report(pos_msg())
  expect_type(p$mmsi, "character")
  expect_equal(nchar(p$mmsi), 9L)
  expect_equal(p$mmsi, "366123456")
})

test_that("the AISStream timestamp format parses to UTC", {
  p <- parse_position_report(pos_msg())
  expect_s3_class(p$time_utc, "POSIXct")
  expect_equal(attr(p$time_utc, "tzone"), "UTC")
  expect_equal(format(p$time_utc, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
               "2026-08-13 16:12:32")
})

test_that("sentinel values are recoded during parsing, not left in", {
  p <- parse_position_report(pos_msg(TrueHeading = 511, Sog = 102.3, Cog = 360))
  expect_true(is.na(p$heading_deg))
  expect_true(is.na(p$sog_kn))
  expect_true(is.na(p$cog_deg))
  # The position itself is still good.
  expect_false(is.na(p$lat))
})

test_that("a non-position message returns zero rows, not an error", {
  expect_equal(nrow(parse_position_report(static_msg())), 0L)
  expect_named(parse_position_report(static_msg()), names(ais_empty_positions()))
})

# ---- static data -------------------------------------------------------------

test_that("static data parses and AIS @-padding is stripped", {
  s <- parse_ship_static(static_msg())
  expect_equal(s$ship_name, "WENATCHEE")
  expect_equal(s$call_sign, "WDD1234")
  expect_equal(s$destination, "SEATTLE")
})

test_that("dimensions become length and beam", {
  s <- parse_ship_static(static_msg())
  expect_equal(s$length_m, 120)   # A + B
  expect_equal(s$beam_m, 24)      # C + D
})

test_that("zeroed fields become NA rather than a zero-metre ship", {
  s <- parse_ship_static(static_msg(
    Dimension = list(A = 0, B = 0, C = 0, D = 0),
    MaximumStaticDraught = 0,
    ImoNumber = 0
  ))
  expect_true(is.na(s$length_m))
  expect_true(is.na(s$beam_m))
  expect_true(is.na(s$draught_m))
  expect_true(is.na(s$imo))
})

test_that("an empty name becomes NA, not an empty string", {
  s <- parse_ship_static(static_msg(Name = "@@@@@@@@@@@@@@@@@@@@"))
  expect_true(is.na(s$ship_name))
})

# ---- subscription ------------------------------------------------------------

test_that("the subscription message has the shape AISStream requires", {
  sub <- jsonlite::fromJSON(ais_subscription("TEST-KEY"), simplifyVector = FALSE)

  expect_equal(sub$APIKey, "TEST-KEY")
  expect_length(sub$BoundingBoxes, 1L)
  expect_length(sub$BoundingBoxes[[1]], 2L)      # two corner pairs
  expect_length(sub$BoundingBoxes[[1]][[1]], 2L) # each is [lat, lon]
  expect_setequal(
    unlist(sub$FilterMessageTypes),
    c("PositionReport", "ShipStaticData")
  )
})

test_that("the bounding box corners are ordered [lat, lon]", {
  sub <- jsonlite::fromJSON(ais_subscription("TEST-KEY"), simplifyVector = FALSE)
  corner <- unlist(sub$BoundingBoxes[[1]][[1]])
  # Puget Sound: latitude near 47, longitude near -123. Getting these the wrong
  # way round yields a valid-looking box in the wrong hemisphere.
  expect_gt(corner[1], 40)
  expect_lt(corner[2], -100)
})

test_that("a missing key fails with instructions, not a socket error", {
  expect_error(ais_subscription(""), "non-empty string")
  expect_error(ais_subscription(""), "AISSTREAM_API_KEY")
})

test_that("more than 50 MMSI filters is rejected up front", {
  expect_error(
    ais_subscription("K", mmsi = as.character(1:51)),
    "at most 50"
  )
})

test_that("message_types = NULL omits the filter rather than sending an empty one", {
  sub <- jsonlite::fromJSON(
    ais_subscription("TEST-KEY", message_types = NULL),
    simplifyVector = FALSE
  )
  # Omitted, not present-and-empty. An empty array would mean "send nothing".
  expect_false("FilterMessageTypes" %in% names(sub))
  expect_true("BoundingBoxes" %in% names(sub))
})

test_that("the world bbox covers the world", {
  b <- ais_bbox_world()
  expect_equal(unname(b[["lat_min"]]), -90)
  expect_equal(unname(b[["lon_max"]]), 180)

  sub <- jsonlite::fromJSON(
    ais_subscription("TEST-KEY", bbox = ais_bbox_world()),
    simplifyVector = FALSE
  )
  expect_equal(unlist(sub$BoundingBoxes[[1]][[1]]), c(-90, -180))
})
