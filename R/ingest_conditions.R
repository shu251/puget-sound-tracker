#' Local conditions: ORCA moorings and NDBC stations
#'
#' Two sources that fill the gaps CO-OPS leaves around Bainbridge Island.
#'
#' **ORCA** (Oceanic Remote Chemical-Optical Analyzer) is a network of profiling
#' moorings run by UW/APL and served through NANOOS. Point Wells sits 17 km
#' NNE of the observer in the main basin with no sill between — far better as a
#' local water-column reference than the nearest CO-OPS station reporting water
#' temperature, which is Tacoma, 40 km south and behind a sill.
#'
#' It profiles 0–100 m and carries far more than temperature: salinity,
#' chlorophyll-a, nitrate, oxygen, PAR and turbidity, updating daily.
#'
#' **NDBC** WPOW1 (West Point) is a C-MAN station 7 km due east, reporting wind,
#' air temperature and pressure every hour. It has no water temperature sensor
#' and no precipitation sensor.
#'
#' Both return the `coops_obs` schema so everything downstream — the store, the
#' plots, the app — treats them identically to CO-OPS. `station` carries the
#' source identifier and `product` the source name.
#'
#' @source <https://erddap.nanoos.org/erddap/> and
#'   <https://www.ndbc.noaa.gov/>
#' @name ingest_conditions
NULL

# ---- ORCA --------------------------------------------------------------------

#' ORCA moorings
#'
#' @return A tibble: `name`, `dataset_id`, `label`, `lat`, `lon`.
#' @export
#' @examples
#' orca_stations()
orca_stations <- function() {
  tibble::tibble(
    name = c("pointwells", "carrinlet", "hansville", "twanoh", "dabobbay",
             "hoodsport"),
    dataset_id = c("orca_hydro_pointwells", "orca_hydro_carrinlet",
                   "orca_hydro_hansville", "orca_hydro_twanoh",
                   "orca_hydro_dabobbay", "orca_hydro_hoodsport"),
    label = c("Point Wells (NPBY1)", "Carr Inlet (NPBY2)", "Hansville (ORCA3)",
              "Twanoh (ORCA1)", "Dabob Bay (ORCA4)", "Hoodsport (ORCA2)"),
    lat = c(47.76117, 47.28000, 47.90600, 47.37500, 47.80300, 47.42500),
    lon = c(-122.39717, -122.73000, -122.62700, -123.00800, -122.80300, -123.11300)
  )
}

#' ORCA variables, mapped to tidy names
#'
#' @return A named character vector: ERDDAP variable name to tidy name.
#' @export
#' @examples
#' orca_variables()
orca_variables <- function() {
  c(
    sea_water_temperature = "water_temperature",
    sea_water_practical_salinity = "salinity",
    mass_concentration_of_chlorophyll_a_in_sea_water = "chlorophyll_a",
    mole_concentration_of_nitrate_in_sea_water = "nitrate",
    mass_concentration_of_oxygen_in_sea_water = "oxygen",
    fractional_saturation_of_oxygen_in_sea_water = "oxygen_saturation",
    sea_water_turbidity = "turbidity",
    par = "par"
  )
}


#' Build an ORCA griddap URL
#'
#' Exposed so you can see, and paste into a browser, exactly what was requested.
#' ERDDAP's own error pages are the fastest way to diagnose a rejected query.
#'
#' @param variable Character vector of ERDDAP variable names.
#' @param dataset_id Character. e.g. `"orca_hydro_pointwells"`.
#' @param t1,t2 Character. ISO 8601 bounds.
#' @param depth Numeric length 2.
#' @return The URL, as a string.
#' @export
#' @examples
#' orca_url("sea_water_temperature", "orca_hydro_pointwells",
#'          "2026-08-06T00:00:00Z", "2026-08-13T00:00:00Z", c(0, 3))
orca_url <- function(variable, dataset_id, t1, t2, depth = c(0, 3)) {
  slice <- sprintf("[(%s):(%s)][(%.2f):(%.2f)]", t1, t2, depth[1], depth[2])
  query <- paste0(variable, slice, collapse = ",")
  sprintf("https://erddap.nanoos.org/erddap/griddap/%s.csv?%s",
          dataset_id, query)
}

# Pull ERDDAP's own diagnosis out of a failing response. Its error pages carry
# a "Query error:" line naming the axis and the constraint that was rejected.
erddap_error_body <- function(resp) {
  txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) NULL)
  if (is.null(txt) || !nzchar(txt)) return(NULL)

  # ERDDAP replies in plain text or JSON depending on the extension. Either way
  # the useful line contains "Query error" or "Error".
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  hit <- grep("Query error|SimpleException|Error\\{|message", lines, value = TRUE)
  out <- if (length(hit) > 0) hit else utils::head(lines, 5)
  trimws(paste(utils::head(out, 5), collapse = " "))
}

#' Fetch ORCA mooring data
#'
#' The ORCA hydro datasets are **griddap**, not tabledap — the dimensions are
#' `cast_start_time` and `depth`, and the query syntax is
#' `variable[(t1):(t2)][(d1):(d2)]`. Asking for the whole 0–100 m profile over
#' any useful span returns tens of megabytes, so `depth` defaults to the top
#' three metres: the surface layer is what a shore observer's "sea temperature"
#' means.
#'
#' @param variable Character. One or more names from
#'   `names(orca_variables())`.
#' @param station Character. A mooring name from [orca_stations()].
#' @param from,to Date or datetime bounds. Defaults to the last 7 days.
#' @param depth Numeric length 2. Depth range in metres, `c(min, max)`.
#' @param max_tries Integer. HTTP retries.
#'
#' @return A tibble in the `coops_obs` schema. `datum` carries the depth in
#'   metres, since for a profiling mooring the depth is exactly the reference
#'   the value is measured against.
#'
#' @source <https://erddap.nanoos.org/erddap/griddap/orca_hydro_pointwells.html>
#' @export
#' @examples
#' \dontrun{
#' get_orca("sea_water_temperature")
#' get_orca(c("sea_water_temperature", "mass_concentration_of_chlorophyll_a_in_sea_water"),
#'          from = Sys.Date() - 30)
#' }
get_orca <- function(variable = "sea_water_temperature",
                     station = "pointwells",
                     from = Sys.Date() - 7,
                     to = Sys.Date() + 1,
                     depth = c(0, 3),
                     max_tries = 3) {
  known <- orca_variables()
  bad <- setdiff(variable, names(known))
  if (length(bad) > 0) {
    cli::cli_abort(c(
      "Unknown ORCA variable{?s}: {.val {bad}}.",
      "i" = "Available: {.val {names(known)}}."
    ))
  }

  st <- orca_stations()
  i <- match(station, st$name)
  if (is.na(i)) {
    cli::cli_abort(c(
      "Unknown ORCA station {.val {station}}.",
      "i" = "Available: {.val {st$name}}."
    ))
  }

  t1 <- format(as.POSIXct(from, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  t2 <- format(as.POSIXct(to, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # griddap: one bracketed range per dimension, in dimension order.
  # CSV rather than JSON - the same slice is several times smaller on the wire,
  # and these profiles are large.
  url <- orca_url(variable, st$dataset_id[i], t1, t2, depth)

  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent("puget-sound-tracker") |>
      httr2::req_retry(max_tries = max_tries) |>
      # ERDDAP puts a precise, human-readable diagnosis in the body of a 4xx -
      # which variable, which axis, what was wrong with the constraint. Throwing
      # that away and reporting "HTTP 400 Bad Request" turns a two-second fix
      # into a guessing game.
      httr2::req_error(body = erddap_error_body) |>
      httr2::req_perform(),
    httr2_error = function(cnd) {
      cli::cli_abort(c(
        "ORCA request failed for {.val {station}}.",
        "x" = conditionMessage(cnd),
        "i" = "The query was:",
        " " = url,
        "i" = "Paste that into a browser to see ERDDAP's full response.",
        "i" = "Dataset page: {.url https://erddap.nanoos.org/erddap/griddap/{st$dataset_id[i]}.html}"
      ), call = NULL)
    }
  )

  txt <- httr2::resp_body_string(resp)
  orca_parse(txt, station = st$label[i], known = known)
}

# ERDDAP CSV has two header lines: names, then units. Separated from the HTTP
# layer so it can be tested against a saved response.
orca_parse <- function(txt, station, known = orca_variables()) {
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 3L) return(coops_empty_obs())

  nms <- strsplit(lines[1], ",", fixed = TRUE)[[1]]
  units <- strsplit(lines[2], ",", fixed = TRUE)[[1]]

  df <- utils::read.csv(text = paste(lines[-2], collapse = "\n"),
                        stringsAsFactors = FALSE, check.names = FALSE)
  if (nrow(df) == 0L) return(coops_empty_obs())

  time_col <- intersect(c("cast_start_time", "time", "sample_time"), names(df))[1]
  if (is.na(time_col)) {
    cli::cli_abort(c(
      "No recognised time column in the ORCA response.",
      "i" = "Columns were {.val {names(df)}}."
    ))
  }

  # ERDDAP writes ISO 8601 for time axes with proper units metadata, and raw
  # seconds otherwise. Handle both.
  tv <- df[[time_col]]
  time_utc <- if (is.numeric(tv)) {
    as.POSIXct(tv, origin = "1970-01-01", tz = "UTC")
  } else {
    as.POSIXct(sub("Z$", "", tv), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  }

  value_cols <- intersect(names(known), names(df))
  if (length(value_cols) == 0L) {
    cli::cli_abort(c(
      "No recognised value columns in the ORCA response.",
      "i" = "Columns were {.val {names(df)}}.",
      "i" = "If NANOOS renamed a variable, update {.fn orca_variables}."
    ))
  }

  pieces <- lapply(value_cols, function(v) {
    tibble::tibble(
      station = station,
      product = "orca_hydro",
      variable = unname(known[[v]]),
      time_utc = time_utc,
      value = suppressWarnings(as.numeric(df[[v]])),
      units = "metric",
      # For a profiling mooring the depth IS the reference the value is taken
      # against, so it belongs where the datum goes.
      datum = if ("depth" %in% names(df)) paste0(df$depth, " m") else NA_character_,
      qualifier = NA_character_,
      flags = NA_character_,
      quality = NA_character_
    )
  })

  out <- do.call(rbind, pieces)
  out <- out[!is.na(out$value), , drop = FALSE]
  tibble::as_tibble(out[order(out$time_utc, out$variable), , drop = FALSE])
}

# ---- NDBC --------------------------------------------------------------------

#' Fetch an NDBC station's recent observations
#'
#' Parses the fixed-width `realtime2` feed. `MM` marks a missing value and is
#' recoded to `NA` — leaving it as the string it is would silently poison any
#' numeric column.
#'
#' WPOW1 (West Point) is the relevant station for Bainbridge: 7 km due east,
#' hourly wind, air temperature and pressure. It has **no** water temperature
#' and **no** precipitation sensor, so it cannot answer either of those.
#'
#' @param station Character. NDBC station ID, e.g. `"WPOW1"`.
#' @param max_tries Integer. HTTP retries.
#' @return A tibble in the `coops_obs` schema.
#' @source <https://www.ndbc.noaa.gov/>
#' @export
#' @examples
#' \dontrun{
#' get_ndbc("WPOW1")
#' }
get_ndbc <- function(station = "WPOW1", max_tries = 3) {
  url <- sprintf("https://www.ndbc.noaa.gov/data/realtime2/%s.txt",
                 toupper(station))

  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent("puget-sound-tracker") |>
      httr2::req_retry(max_tries = max_tries) |>
      httr2::req_perform(),
    httr2_error = function(cnd) {
      cli::cli_abort(c(
        "NDBC request failed for station {.val {station}}.",
        "x" = conditionMessage(cnd),
        "i" = "Check the station is active: {.url https://www.ndbc.noaa.gov/station_page.php?station={tolower(station)}}"
      ), call = NULL)
    }
  )

  ndbc_parse(httr2::resp_body_string(resp), station = toupper(station))
}

ndbc_parse <- function(txt, station) {
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 3L) return(coops_empty_obs())

  # Two comment lines: names, then units.
  nms <- strsplit(trimws(sub("^#", "", lines[1])), "\\s+")[[1]]
  body <- lines[!startsWith(lines, "#")]
  if (length(body) == 0L) return(coops_empty_obs())

  df <- utils::read.table(text = paste(body, collapse = "\n"),
                          col.names = nms, stringsAsFactors = FALSE,
                          na.strings = "MM", check.names = FALSE)

  time_utc <- as.POSIXct(
    sprintf("%04d-%02d-%02d %02d:%02d", df$YY, df$MM, df$DD, df$hh, df$mm),
    format = "%Y-%m-%d %H:%M", tz = "UTC"
  )

  # NDBC name -> tidy name. Anything absent from the feed is skipped.
  map <- c(WDIR = "wind_direction", WSPD = "wind_speed", GST = "wind_gust",
           PRES = "air_pressure", ATMP = "air_temperature",
           WTMP = "water_temperature", DEWP = "dew_point",
           VIS = "visibility", WVHT = "wave_height")

  present <- intersect(names(map), names(df))
  pieces <- lapply(present, function(v) {
    val <- suppressWarnings(as.numeric(df[[v]]))
    if (all(is.na(val))) return(NULL)   # sensor present in the header, no data
    tibble::tibble(
      station = station, product = "ndbc",
      variable = unname(map[[v]]),
      time_utc = time_utc, value = val, units = "metric",
      datum = NA_character_, qualifier = NA_character_,
      flags = NA_character_, quality = NA_character_
    )
  })
  pieces <- Filter(Negate(is.null), pieces)

  if (length(pieces) == 0L) return(coops_empty_obs())

  out <- do.call(rbind, pieces)
  out <- out[!is.na(out$value), , drop = FALSE]
  tibble::as_tibble(out[order(out$time_utc, out$variable), , drop = FALSE])
}

# ---- one call for the whole conditions panel ---------------------------------

#' Refresh every local conditions source into the store
#'
#' Pulls tide, weather and water column from their respective sources and
#' appends them. Each source is attempted independently: one being down does
#' not cost you the others, and what failed is reported rather than swallowed.
#'
#' @param root Character. Store root.
#' @param days Numeric. How far back to pull.
#' @param quiet Logical.
#' @return Invisibly, a tibble: `source`, `rows`, `status`.
#' @export
#' @examples
#' \dontrun{
#' refresh_conditions()
#' store_summary()
#' }
refresh_conditions <- function(root = store_root(), days = 3, quiet = FALSE) {
  jobs <- list(
    list(
      name = "CO-OPS tide (Seattle 9447130)",
      f = function() {
        dplyr::bind_rows(
          get_coops("9447130", "water_level", begin_date = Sys.Date() - days,
                    end_date = Sys.Date() + 1, quiet = TRUE),
          get_coops("9447130", "predictions", begin_date = Sys.Date() - days,
                    end_date = Sys.Date() + 2, quiet = TRUE)
        )
      }
    ),
    list(
      name = "NDBC West Point (WPOW1)",
      f = function() get_ndbc("WPOW1")
    ),
    list(
      name = "ORCA Point Wells",
      f = function() {
        get_orca(c("sea_water_temperature", "sea_water_practical_salinity",
                   "mass_concentration_of_chlorophyll_a_in_sea_water"),
                 from = Sys.Date() - days)
      }
    )
  )

  out <- lapply(jobs, function(j) {
    res <- tryCatch(j$f(), error = function(e) e)
    if (inherits(res, "error")) {
      if (!quiet) cli::cli_warn("{j$name}: {conditionMessage(res)}")
      return(tibble::tibble(source = j$name, rows = 0, status = "failed"))
    }
    if (nrow(res) == 0L) {
      return(tibble::tibble(source = j$name, rows = 0, status = "no data"))
    }
    w <- store_append(res, "coops_obs", root = root, quiet = TRUE)
    if (!quiet) cli::cli_inform("{j$name}: {w$written} new row{?s}.")
    tibble::tibble(source = j$name, rows = w$written, status = "ok")
  })

  invisible(dplyr::bind_rows(out))
}
