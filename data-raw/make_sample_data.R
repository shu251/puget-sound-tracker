#!/usr/bin/env Rscript
# Generates the bundled sample dataset.
#
#   Rscript data-raw/make_sample_data.R
#
# The output is SYNTHETIC. It exists so that the Shiny app, the tutorials, and
# the test suite run for someone with no AISStream key and no network — not as
# a substitute for real observations. Every loader in R/sample_data.R warns
# about this, and the objects carry a `synthetic` attribute.
#
# Written in base R on purpose: it must run before the package can be loaded,
# and it should not depend on anything that might not be installed.
#
# Reproducible via set.seed(). Regenerating with the same seed gives the same
# data, so the tests that use it are stable.

set.seed(20260813)

DAY_START <- as.POSIXct("2026-08-10 00:00:00", tz = "UTC")
N_DAYS    <- 3
PING_SEC  <- 60

# ---- geography ---------------------------------------------------------------
#
# Waypoints are approximate real routes, digitised coarsely. Good enough for a
# map that teaches the pipeline; not survey data.

routes <- list(
  # Seattle <-> Bainbridge Island ferry
  bainbridge = list(
    waypoints = rbind(c(47.6020, -122.3390), c(47.6100, -122.4200), c(47.6230, -122.5110)),
    minutes   = 35, ship_type = 60L, sog = 16
  ),
  # Edmonds <-> Kingston ferry
  kingston = list(
    waypoints = rbind(c(47.8110, -122.3820), c(47.8000, -122.4600), c(47.7960, -122.4980)),
    minutes   = 30, ship_type = 60L, sog = 15
  ),
  # Mukilteo <-> Clinton ferry
  clinton = list(
    waypoints = rbind(c(47.9490, -122.3040), c(47.9720, -122.3300), c(47.9750, -122.3520)),
    minutes   = 20, ship_type = 60L, sog = 14
  ),
  # Cargo inbound: Admiralty Inlet -> Elliott Bay
  cargo_in = list(
    waypoints = rbind(c(48.1600, -122.7000), c(48.0000, -122.5500), c(47.8500, -122.4600),
                      c(47.7000, -122.4200), c(47.6100, -122.3600)),
    minutes   = 300, ship_type = 70L, sog = 12
  ),
  # Tanker outbound: refinery run north
  tanker_out = list(
    waypoints = rbind(c(47.5800, -122.3600), c(47.7500, -122.4300), c(47.9500, -122.5000),
                      c(48.1200, -122.6800)),
    minutes   = 330, ship_type = 80L, sog = 11
  ),
  # Tug and tow, Tacoma
  tug = list(
    waypoints = rbind(c(47.2700, -122.4100), c(47.3500, -122.4400), c(47.4500, -122.4300)),
    minutes   = 180, ship_type = 31L, sog = 6
  )
)

# Linear interpolation along a polyline, n points.
interp_route <- function(wp, n) {
  seg_len <- sqrt(diff(wp[, 1])^2 + diff(wp[, 2])^2)
  cum <- c(0, cumsum(seg_len))
  total <- cum[length(cum)]
  targets <- seq(0, total, length.out = n)

  lat <- numeric(n); lon <- numeric(n)
  for (i in seq_len(n)) {
    d <- targets[i]
    k <- max(which(cum <= d))
    if (k >= nrow(wp)) { lat[i] <- wp[nrow(wp), 1]; lon[i] <- wp[nrow(wp), 2]; next }
    frac <- if (seg_len[k] == 0) 0 else (d - cum[k]) / seg_len[k]
    lat[i] <- wp[k, 1] + frac * (wp[k + 1, 1] - wp[k, 1])
    lon[i] <- wp[k, 2] + frac * (wp[k + 1, 2] - wp[k, 2])
  }
  cbind(lat, lon)
}

bearing <- function(lat1, lon1, lat2, lon2) {
  dlon <- (lon2 - lon1) * cos(mean(c(lat1, lat2)) * pi / 180)
  (atan2(dlon, lat2 - lat1) * 180 / pi) %% 360
}

# ---- vessel roster -----------------------------------------------------------

vessels <- data.frame(
  mmsi = c("366712340", "366712341", "366712342", "366712343",
           "367123450", "338112233", "366998877", "367445566",
           "338001122", "366554433"),
  ship_name = c("MV CEDAR POINT", "MV SALISH REACH", "MV ELWHA BAY",
                "MV ORCA STRAIT", "PACIFIC CARRIER", "NORTHERN TRADER",
                "SOUND TANKER", "PUGET TUG", "SALMON SEEKER", "HARBOR SERVICE"),
  route = c("bainbridge", "bainbridge", "kingston", "clinton",
            "cargo_in", "cargo_in", "tanker_out", "tug", "tug", "tug"),
  ship_type = c(60L, 60L, 60L, 60L, 70L, 70L, 80L, 31L, 30L, 52L),
  length_m = c(115, 115, 100, 90, 230, 195, 180, 30, 22, 25),
  beam_m = c(24, 24, 22, 20, 32, 28, 30, 10, 7, 8),
  draught_m = c(5.2, 5.2, 4.8, 4.4, 11.5, 9.8, 10.4, 3.2, 2.4, 2.6),
  stringsAsFactors = FALSE
)

# ---- position reports --------------------------------------------------------

make_positions <- function() {
  out <- list()

  for (i in seq_len(nrow(vessels))) {
    v <- vessels[i, ]
    rt <- routes[[v$route]]
    n_per_leg <- max(3L, round(rt$minutes * 60 / PING_SEC))

    # Ferries run many round trips a day; freight runs once or twice.
    trips_per_day <- if (v$ship_type == 60L) 12 else 1
    leg_gap_min <- if (v$ship_type == 60L) 15 else 240

    for (day in seq_len(N_DAYS) - 1L) {
      t_cursor <- DAY_START + day * 86400 + runif(1, 0, 3600)

      for (trip in seq_len(trips_per_day)) {
        wp <- rt$waypoints
        # Alternate direction on each leg.
        if (trip %% 2 == 0) wp <- wp[nrow(wp):1, , drop = FALSE]

        xy <- interp_route(wp, n_per_leg)
        # Navigational jitter, roughly 20 m.
        xy[, 1] <- xy[, 1] + rnorm(n_per_leg, 0, 0.0002)
        xy[, 2] <- xy[, 2] + rnorm(n_per_leg, 0, 0.0002)

        times <- t_cursor + seq(0, by = PING_SEC, length.out = n_per_leg)

        cog <- c(
          vapply(seq_len(n_per_leg - 1L), function(k) {
            bearing(xy[k, 1], xy[k, 2], xy[k + 1, 1], xy[k + 1, 2])
          }, numeric(1)),
          NA
        )
        cog[n_per_leg] <- cog[n_per_leg - 1L]

        # Slow at the ends of each leg, cruise in the middle.
        prof <- sin(seq(0, pi, length.out = n_per_leg))
        sog <- rt$sog * (0.25 + 0.75 * prof) + rnorm(n_per_leg, 0, 0.4)
        sog[sog < 0] <- 0

        out[[length(out) + 1L]] <- data.frame(
          mmsi = v$mmsi,
          time_utc = times,
          lat = xy[, 1],
          lon = xy[, 2],
          sog_kn = round(sog, 1),
          # %%360 AFTER rounding, not before: 359.6 rounds to 360, and 360 is
          # the AIS "course not available" sentinel. A sentinel value must never
          # appear in stored data - it is recoded to NA at parse time, so its
          # presence here would be an inconsistency the pipeline cannot express.
          cog_deg = round(cog, 1) %% 360,
          heading_deg = round((cog + rnorm(n_per_leg, 0, 3)) %% 360, 0) %% 360,
          nav_status = 0L,
          msg_type = "PositionReport",
          ingested_at = times + runif(n_per_leg, 0.2, 2),
          stringsAsFactors = FALSE
        )

        t_cursor <- times[n_per_leg] + leg_gap_min * 60
        if (t_cursor > DAY_START + (day + 1L) * 86400) break
      }
    }
  }

  pos <- do.call(rbind, out)

  # A handful of realistic defects, so filter_ais_quality() has something to do
  # and students see that real feeds are not clean. Deliberately NOT sentinel
  # values: those are recoded at parse time and would never reach a store.
  n <- nrow(pos)
  pos$sog_kn[sample(n, 3)] <- c(140, 99.9, 210)      # implausible speeds
  pos$lat[sample(n, 2)] <- c(21.30, 40.10)           # outside the bounding box
  pos <- rbind(pos, pos[sample(n, 12), ])            # duplicate reports

  pos[order(pos$time_utc, pos$mmsi), ]
}

positions <- make_positions()

static <- data.frame(
  mmsi = vessels$mmsi,
  time_utc = DAY_START + seq_len(nrow(vessels)) * 360,
  ship_name = vessels$ship_name,
  call_sign = paste0("W", sprintf("%s", sample(1000:9999, nrow(vessels)))),
  imo = as.character(9000000 + seq_len(nrow(vessels)) * 137),
  ship_type = vessels$ship_type,
  length_m = vessels$length_m,
  beam_m = vessels$beam_m,
  draught_m = vessels$draught_m,
  destination = c("BAINBRIDGE", "SEATTLE", "KINGSTON", "CLINTON", "SEATTLE",
                  "TACOMA", "ANACORTES", "TACOMA", "SEATTLE", "EVERETT"),
  ingested_at = DAY_START + seq_len(nrow(vessels)) * 360,
  stringsAsFactors = FALSE
)

# ---- tides -------------------------------------------------------------------
#
# A two-constituent harmonic (M2 + K1), which reproduces the mixed semidiurnal
# pattern of Puget Sound: two unequal highs and two unequal lows per day. It is
# NOT a NOAA prediction and must not be used as one. Regenerate this file with
# real data if you need real tides:
#
#   get_coops("9447130", "predictions", begin_date = ..., end_date = ...)

make_tides <- function() {
  times <- seq(DAY_START, DAY_START + N_DAYS * 86400, by = 360)
  h <- as.numeric(difftime(times, DAY_START, units = "hours"))

  level <- 2.0 +
    1.45 * sin(2 * pi * h / 12.4206 + 0.6) +   # M2, principal lunar semidiurnal
    0.75 * sin(2 * pi * h / 23.9345 + 2.1)     # K1, lunar diurnal

  data.frame(
    station = "9447130",
    product = "predictions",
    variable = "prediction",
    time_utc = times,
    value = round(level, 3),
    units = "metric",
    datum = "MLLW",
    qualifier = NA_character_,
    flags = NA_character_,
    quality = NA_character_,
    stringsAsFactors = FALSE
  )
}

tides <- make_tides()

# ---- write -------------------------------------------------------------------

for (obj in c("positions", "static", "tides")) {
  x <- get(obj)
  attr(x, "synthetic") <- TRUE
  attr(x, "generated_by") <- "data-raw/make_sample_data.R"
  assign(obj, x)
}

dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
saveRDS(positions, "inst/extdata/sample_ais_positions.rds", compress = "xz")
saveRDS(static, "inst/extdata/sample_vessel_static.rds", compress = "xz")
saveRDS(tides, "inst/extdata/sample_coops_obs.rds", compress = "xz")

cat(sprintf("positions:     %6d rows, %d vessels, %s to %s\n",
            nrow(positions), length(unique(positions$mmsi)),
            format(min(positions$time_utc)), format(max(positions$time_utc))))
cat(sprintf("vessel_static: %6d rows\n", nrow(static)))
cat(sprintf("tides:         %6d rows, %.2f to %.2f m\n",
            nrow(tides), min(tides$value), max(tides$value)))
cat("\nWritten to inst/extdata/. This data is SYNTHETIC.\n")
