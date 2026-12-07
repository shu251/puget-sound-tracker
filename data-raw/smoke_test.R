# Staged smoke test.
#
#   devtools::load_all(".")
#   source("data-raw/smoke_test.R")
#
# Runs the pipeline one library boundary at a time and reports each stage
# pass/fail rather than stopping at the first error, so a single run tells you
# everything that is broken instead of one thing at a time.
#
# Writes to a temporary store, so it cannot touch real data. AIS stages are
# skipped unless AISSTREAM_API_KEY is set.

results <- list()

stage <- function(name, expr) {
  out <- tryCatch(
    {
      val <- force(expr)
      results[[name]] <<- list(ok = TRUE, msg = "", value = val)
      cat(sprintf("PASS  %s\n", name))
      invisible(val)
    },
    error = function(e) {
      results[[name]] <<- list(ok = FALSE, msg = conditionMessage(e))
      cat(sprintf("FAIL  %-34s %s\n", name, conditionMessage(e)))
      invisible(NULL)
    },
    warning = function(w) {
      results[[name]] <<- list(ok = TRUE, msg = conditionMessage(w))
      cat(sprintf("WARN  %-34s %s\n", name, conditionMessage(w)))
      invisible(NULL)
    }
  )
  out
}

skip <- function(name, why) {
  results[[name]] <<- list(ok = NA, msg = why)
  cat(sprintf("SKIP  %-34s %s\n", name, why))
}

tmp_store <- file.path(tempdir(), "pst-smoke")
dir.create(tmp_store, showWarnings = FALSE, recursive = TRUE)
cat("Temporary store:", tmp_store, "\n\n")

# ---- 1. httr2 boundary: live CO-OPS ------------------------------------------

cat("-- CO-OPS connector (httr2) --\n")

latest <- stage("get_coops / date = latest", {
  get_coops("9447130", "water_level", date = "latest", quiet = TRUE)
})

preds <- stage("get_coops / range", {
  get_coops("9447130", "predictions", range = 48, quiet = TRUE)
})

hilo <- stage("get_coops / interval = hilo", {
  get_coops("9447130", "predictions",
            begin_date = Sys.Date() - 3, end_date = Sys.Date(),
            interval = "hilo", quiet = TRUE)
})

# Not every station has a working met sensor, and station metadata listing
# "Meteorological" as an available product does not mean wind is reporting
# today. Seattle (9447130) lists it and returns nothing; Friday Harbor
# (9449880) actually reports. Try candidates rather than asserting one station.
wind_ok <- FALSE
for (st in c("9449880", "9447130", "9444900", "9446484")) {
  d <- tryCatch(get_coops(st, "wind", range = 6, quiet = TRUE),
                error = function(e) NULL)
  if (!is.null(d) && nrow(d) > 0) {
    stage(sprintf("get_coops / multi-variable (wind @ %s)", st), {
      stopifnot(all(c("wind_speed", "wind_direction", "wind_gust") %in% d$variable))
      d
    })
    wind_ok <- TRUE
    break
  }
}
if (!wind_ok) skip("get_coops / multi-variable (wind)", "no station reporting wind right now")

stage("get_coops / auto-chunking", {
  d <- get_coops("9447130", "predictions",
                 begin_date = Sys.Date() - 120, end_date = Sys.Date(),
                 interval = "h", quiet = TRUE)
  stopifnot(nrow(d) > 2000)
  d
})

# An unknown station returns HTTP 400, not a 200 with an error body, so this
# exercises the status-error path rather than the parse path. Both must name
# CO-OPS, the station, and the product.
stage("get_coops / HTTP error names the station", {
  bad <- tryCatch(
    get_coops("9999999", "water_level", date = "latest", quiet = TRUE),
    error = function(e) conditionMessage(e)
  )
  stopifnot(is.character(bad), grepl("CO-OPS", bad), grepl("9999999", bad))
  bad
})

# The other failure mode: a valid station, a product it does not serve, which
# comes back as HTTP 200 with an {"error": ...} body.
stage("get_coops / body error names the station", {
  bad <- tryCatch(
    get_coops("9447130", "wind",
              begin_date = "1850-01-01", end_date = "1850-01-02", quiet = TRUE),
    error = function(e) conditionMessage(e)
  )
  stopifnot(is.character(bad), grepl("CO-OPS", bad))
  bad
})

stage("get_coops_stations + filter_bbox", {
  st <- get_coops_stations() |> filter_bbox()
  stopifnot(nrow(st) > 0)
  st
})

# ---- 2. arrow boundary: the store --------------------------------------------

cat("\n-- Local store (arrow) --\n")

if (!requireNamespace("arrow", quietly = TRUE)) {
  skip("store", "arrow not installed")
} else if (is.null(preds)) {
  skip("store", "no CO-OPS data to store")
} else {
  stage("store_append / first write", {
    r <- store_append(preds, "coops_obs", root = tmp_store, quiet = TRUE)
    stopifnot(r$written == nrow(preds))
    r
  })

  stage("store_append / idempotent", {
    r <- store_append(preds, "coops_obs", root = tmp_store, quiet = TRUE)
    stopifnot(r$written == 0, r$skipped == nrow(preds))
    r
  })

  stage("store_append / no partition clobber", {
    # The bug that would silently destroy data: a second write into a partition
    # that already exists.
    before <- nrow(store_read("coops_obs", root = tmp_store))
    extra <- preds
    extra$time_utc <- extra$time_utc + 30   # 30 s offset -> all new keys
    store_append(extra, "coops_obs", root = tmp_store, quiet = TRUE)
    after <- nrow(store_read("coops_obs", root = tmp_store))
    stopifnot(after == before * 2)
    after
  })

  stage("store_read / date filter", {
    d <- store_read("coops_obs", from = Sys.Date() - 1, root = tmp_store)
    stopifnot(nrow(d) > 0, all(as.Date(d$time_utc) >= Sys.Date() - 1))
    d
  })

  stage("store_read / lazy", {
    d <- store_read("coops_obs", root = tmp_store, collect = FALSE) |>
      dplyr::filter(value > 0) |>
      dplyr::collect()
    stopifnot(nrow(d) > 0)
    d
  })

  stage("store_summary", {
    s <- store_summary(root = tmp_store)
    stopifnot(nrow(s) == 1, s$rows > 0, !is.na(s$first_day))
    s
  })

  stage("store_append / schema violation refused", {
    bad <- preds
    bad$value <- as.character(bad$value)
    msg <- tryCatch(
      store_append(bad, "coops_obs", root = tmp_store, quiet = TRUE),
      error = function(e) conditionMessage(e)
    )
    stopifnot(is.character(msg), grepl("Column types", msg))
    msg
  })
}

# ---- 3. analysis layer, including the sf boundary ----------------------------

cat("\n-- Summarisation --\n")

phases <- if (!is.null(preds)) stage("tidal_phase", {
  p <- tidal_phase(preds)
  stopifnot(all(c("flood", "ebb") %in% p$phase))
  p
}) else {
  skip("tidal_phase", "no CO-OPS data")
  NULL
}

# Synthetic vessels, so the analysis layer can be tested with no AIS key.
fake_ais <- local({
  t0 <- if (!is.null(preds)) min(preds$time_utc) else Sys.time() - 86400
  n <- 200
  tibble::tibble(
    mmsi = rep(c("366000001", "366000002"), each = n / 2),
    time_utc = rep(t0 + seq(0, by = 300, length.out = n / 2), 2),
    lat = 47.5 + rep(seq(0, 0.4, length.out = n / 2), 2),
    lon = -122.5 + rep(seq(0, 0.3, length.out = n / 2), 2),
    sog_kn = runif(n, 4, 18),
    cog_deg = runif(n, 0, 359),
    heading_deg = runif(n, 0, 359),
    nav_status = 0L,
    msg_type = "PositionReport",
    ingested_at = Sys.time()
  )
})

clean <- stage("filter_ais_quality", {
  d <- filter_ais_quality(fake_ais, quiet = TRUE)
  stopifnot(nrow(d) > 0, !is.null(attr(d, "dropped")))
  d
})

tracks <- stage("build_trajectories", {
  d <- build_trajectories(clean)
  stopifnot("track_id" %in% names(d))
  d
})

stage("summarise_tracks", {
  s <- summarise_tracks(tracks)
  stopifnot(nrow(s) > 0, all(is.finite(s$max_sog_kn) | is.na(s$max_sog_kn)))
  s
})

if (!is.null(phases)) {
  stage("join_tidal_phase", {
    j <- join_tidal_phase(tracks, phases, max_diff_min = 60)
    stopifnot(nrow(j) == nrow(tracks), "phase" %in% names(j))
    j
  })
} else {
  skip("join_tidal_phase", "no tidal phases")
}

if (!requireNamespace("sf", quietly = TRUE)) {
  skip("grid_traffic", "sf not installed")
} else {
  stage("grid_traffic (sf)", {
    g <- grid_traffic(clean, cell_m = 500)
    stopifnot(nrow(g) > 0, !is.null(attr(g, "coverage_note")))
    stopifnot(sf::st_crs(g)$epsg == 32610)
    g
  })
}

# ---- 4. websocket boundary ---------------------------------------------------

cat("\n-- AIS stream (websocket) --\n")

if (!nzchar(Sys.getenv("AISSTREAM_API_KEY"))) {
  skip("stream_ais", "AISSTREAM_API_KEY not set")
} else if (!requireNamespace("websocket", quietly = TRUE)) {
  skip("stream_ais", "websocket not installed")
} else {
  stage("ais_subscription", {
    j <- jsonlite::fromJSON(ais_subscription(Sys.getenv("AISSTREAM_API_KEY")),
                            simplifyVector = FALSE)
    stopifnot(length(j$BoundingBoxes[[1]]) == 2)
    j
  })

  stage("stream_ais / 60 s", {
    log <- stream_ais(duration = 60, flush_every = 30,
                      root = tmp_store, quiet = TRUE)
    cat("      connection log:\n")
    print(log)
    stopifnot(nrow(log) > 0)
    # A connection that received no messages is not a successful stream, even
    # though it returns a tidy log. Say so here rather than failing later at
    # the store, which reports a missing directory and hides the real cause.
    if (sum(log$messages) == 0) {
      stop("connected but received 0 messages - run ais_diagnose() for detail")
    }
    log
  })

  stage("stored positions readable", {
    d <- store_read("ais_positions", root = tmp_store)
    stopifnot(nrow(d) > 0, is.character(d$mmsi))
    # Sentinels must not have survived into the store.
    stopifnot(!any(d$heading_deg == 511, na.rm = TRUE))
    stopifnot(!any(d$sog_kn > 102, na.rm = TRUE))
    d
  })
}

# ---- summary -----------------------------------------------------------------

cat("\n", strrep("-", 62), "\n", sep = "")
ok <- vapply(results, function(r) isTRUE(r$ok), logical(1))
na <- vapply(results, function(r) is.na(r$ok), logical(1))

cat(sprintf("%d passed, %d failed, %d skipped\n", sum(ok), sum(!ok & !na), sum(na)))

if (any(!ok & !na)) {
  cat("\nFailures:\n")
  for (nm in names(results)[!ok & !na]) {
    cat(sprintf("  %-34s %s\n", nm, results[[nm]]$msg))
  }
}
cat("\nStore used:", tmp_store, "\n")
invisible(results)
