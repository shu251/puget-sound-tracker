#' NOAA CO-OPS Data Retrieval API connector
#'
#' Fetches observations and predictions from the NOAA Center for Operational
#' Oceanographic Products and Services (CO-OPS) Data Retrieval API and returns
#' them as a tidy tibble in the project's `coops_obs` schema.
#'
#' @source <https://api.tidesandcurrents.noaa.gov/api/prod/> and
#'   `DATA_SOURCES.md` section 2.
#' @name ingest_coops
NULL

# ---- constants ---------------------------------------------------------------

coops_base_url <- function() {
  "https://api.tidesandcurrents.noaa.gov/api/prod/datagetter"
}

#' Products this connector understands
#'
#' @return A character vector of valid `product` values.
#' @export
#' @examples
#' coops_products()
coops_products <- function() {
  c(
    # water level
    "water_level", "hourly_height", "high_low", "daily_mean", "daily_max_min",
    "monthly_mean", "one_minute_water_level", "predictions", "air_gap",
    # currents
    "currents", "currents_predictions",
    # meteorological
    "wind", "air_pressure", "air_temperature", "water_temperature",
    "conductivity", "salinity", "humidity", "visibility",
    # model
    "ofs_water_level"
  )
}

# Products for which CO-OPS requires a vertical datum.
coops_datum_products <- function() {
  c(
    "water_level", "hourly_height", "high_low", "daily_mean", "daily_max_min",
    "monthly_mean", "one_minute_water_level", "predictions", "ofs_water_level"
  )
}

#' Vertical datums accepted by CO-OPS
#' @return A character vector of valid `datum` values.
#' @export
coops_datums <- function() {
  c("CRD", "IGLD", "LWD", "MHHW", "MHW", "MTL", "MSL", "MLW", "MLLW",
    "NAVD", "STND")
}

# Maps the short keys CO-OPS returns onto tidy variable names, per product.
# Any key not listed here is dropped, except the ones handled structurally
# (`t` time, `f` flags, `q` quality, `type`/`dr` qualifier, `b` bin).
coops_value_keys <- function(product) {
  switch(product,
    wind = c(s = "wind_speed", d = "wind_direction", g = "wind_gust"),
    currents = c(s = "current_speed", d = "current_direction"),
    currents_predictions = c(
      Velocity_Major = "current_speed", Direction = "current_direction",
      Speed = "current_speed"
    ),
    predictions = c(v = "prediction"),
    high_low = c(v = "water_level"),
    daily_max_min = c(v = "water_level"),
    water_level = c(v = "water_level", s = "sigma"),
    one_minute_water_level = c(v = "water_level"),
    hourly_height = c(v = "water_level", s = "sigma"),
    daily_mean = c(v = "water_level"),
    monthly_mean = c(v = "water_level"),
    ofs_water_level = c(v = "water_level"),
    # everything else is a single-variable met product named after itself
    stats::setNames("v", product)
  )
}

# ---- request-span limits -----------------------------------------------------

#' Maximum request span, in days, for a CO-OPS product
#'
#' CO-OPS caps how much data a single request may cover, and the cap depends on
#' the underlying data interval rather than on the product alone. `get_coops()`
#' uses this to split long requests automatically; you should rarely need to
#' call it directly.
#'
#' @param product Character. A value from [coops_products()].
#' @param interval Character or `NULL`. The `interval` request parameter.
#' @return A single numeric: the maximum span in days.
#' @source <https://api.tidesandcurrents.noaa.gov/api/prod/> ("Data request
#'   limits").
#' @export
#' @examples
#' coops_max_span_days("water_level")            # 6-minute data -> ~1 month
#' coops_max_span_days("predictions", "h")       # hourly -> 1 year
#' coops_max_span_days("one_minute_water_level") # 1-minute -> 4 days
coops_max_span_days <- function(product, interval = NULL) {
  product <- match.arg(product, coops_products())

  # Daily and monthly aggregates have their own, much longer limits.
  if (product %in% c("daily_mean", "daily_max_min")) return(365 * 10)
  if (product == "monthly_mean") return(365 * 200)
  if (product == "one_minute_water_level") return(4)

  # high_low returns a handful of extremes per day; treat as hourly-ish.
  if (product %in% c("high_low", "hourly_height")) return(365)

  # For the rest, the interval argument decides.
  if (!is.null(interval)) {
    if (identical(interval, "h")) return(365)
    if (identical(interval, "hilo")) return(365)
    if (identical(interval, "1")) return(4)
  }

  # Default: 6-minute data, capped at one month.
  31
}

# ---- date handling -----------------------------------------------------------

# Normalise a user-supplied date/time to the CO-OPS "yyyyMMdd HH:mm" form.
# Accepts Date, POSIXct, or character in a few forgiving formats.
coops_format_datetime <- function(x, arg = "date") {
  if (inherits(x, "POSIXt")) {
    return(format(as.POSIXct(x, tz = "UTC"), "%Y%m%d %H:%M", tz = "UTC"))
  }
  if (inherits(x, "Date")) {
    return(format(x, "%Y%m%d"))
  }
  if (!is.character(x) || length(x) != 1L) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a length-1 Date, POSIXct, or character string.",
      "x" = "Got {.cls {class(x)}} of length {length(x)}."
    ))
  }

  x <- trimws(x)
  # Already in CO-OPS form.
  if (grepl("^[0-9]{8}( [0-9]{2}:[0-9]{2})?$", x)) return(x)
  # ISO-ish forms.
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) {
    return(format(as.Date(x), "%Y%m%d"))
  }
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}", x)) {
    parsed <- as.POSIXct(sub("T", " ", x), tz = "UTC")
    return(format(parsed, "%Y%m%d %H:%M", tz = "UTC"))
  }

  cli::cli_abort(c(
    "Could not interpret {.arg {arg}} = {.val {x}} as a date.",
    "i" = "Use a Date, a POSIXct, {.val YYYY-MM-DD}, or {.val YYYYMMDD HH:MM}."
  ))
}

# Parse a CO-OPS-form string back to POSIXct, for span arithmetic.
coops_parse_datetime <- function(x) {
  if (nchar(x) == 8L) {
    as.POSIXct(x, format = "%Y%m%d", tz = "UTC")
  } else {
    as.POSIXct(x, format = "%Y%m%d %H:%M", tz = "UTC")
  }
}

# Vectorised form, for checking chunk boundaries.
coops_parse_datetime_vec <- function(x) {
  as.POSIXct(
    vapply(x, function(i) as.character(coops_parse_datetime(i)), character(1)),
    tz = "UTC"
  )
}

#' Split a date range into API-legal chunks
#'
#' @param begin_date,end_date Strings in CO-OPS `yyyyMMdd[ HH:mm]` form.
#' @param max_days Numeric. Maximum span per chunk, from
#'   [coops_max_span_days()].
#' @return A tibble with columns `begin_date` and `end_date`, one row per
#'   request that should be issued.
#' @export
#' @examples
#' coops_chunk_dates("20240101", "20240401", max_days = 31)
coops_chunk_dates <- function(begin_date, end_date, max_days) {
  start <- coops_parse_datetime(begin_date)
  stop_ <- coops_parse_datetime(end_date)

  if (is.na(start) || is.na(stop_)) {
    cli::cli_abort("Could not parse {.arg begin_date} or {.arg end_date}.")
  }
  if (stop_ < start) {
    cli::cli_abort(c(
      "{.arg end_date} is before {.arg begin_date}.",
      "x" = "begin = {begin_date}, end = {end_date}."
    ))
  }

  span_days <- as.numeric(difftime(stop_, start, units = "days"))
  if (span_days <= max_days) {
    return(tibble::tibble(begin_date = begin_date, end_date = end_date))
  }

  # Build left-closed chunks, stepping by max_days, minus one minute so
  # consecutive chunks do not both include the boundary observation.
  step <- max_days * 24 * 60 * 60
  starts <- seq(from = start, to = stop_, by = step)
  ends <- c(starts[-1] - 60, stop_)

  has_time <- nchar(begin_date) > 8L || nchar(end_date) > 8L
  fmt <- if (has_time) "%Y%m%d %H:%M" else "%Y%m%d"

  tibble::tibble(
    begin_date = format(starts, fmt, tz = "UTC"),
    end_date = format(ends, fmt, tz = "UTC")
  )
}

# ---- response parsing --------------------------------------------------------

# Turn one parsed JSON body into the coops_obs schema.
# Kept separate from the HTTP layer so it can be tested against saved fixtures
# with no network.
coops_parse_body <- function(body, station, product, datum, units) {
  if (!is.null(body$error)) {
    # Passed as {msg} rather than pasted in directly: cli glue-interpolates
    # bullet text, so a server message containing braces would crash the error
    # handler instead of reporting the error. Interpolated *values* are not
    # re-interpolated, so this is safe.
    msg <- body$error$message
    cli::cli_abort(c(
      "CO-OPS returned an error for station {.val {station}}, product {.val {product}}.",
      "x" = "{msg}"
    ))
  }

  rows <- body$data %||% body$predictions %||% body$AirGap %||% NULL

  if (is.null(rows) || length(rows) == 0L) {
    return(coops_empty_obs())
  }

  # jsonlite::fromJSON(simplifyDataFrame = TRUE) gives a data.frame; the
  # simplifyVector = FALSE path gives a list of lists. Handle both.
  df <- if (is.data.frame(rows)) rows else coops_bind_rows(rows)

  keys <- coops_value_keys(product)
  present <- intersect(names(keys), names(df))

  if (length(present) == 0L) {
    cli::cli_abort(c(
      "No recognised value columns in the CO-OPS response.",
      "i" = "Product {.val {product}} expected any of {.val {names(keys)}}.",
      "i" = "Response had {.val {names(df)}}.",
      "i" = "If CO-OPS changed its schema, update {.fn coops_value_keys}."
    ))
  }

  time_utc <- as.POSIXct(df$t, format = "%Y-%m-%d %H:%M", tz = "UTC")

  qualifier <- if ("type" %in% names(df)) {
    as.character(df$type)
  } else if ("dr" %in% names(df)) {
    as.character(df$dr)
  } else {
    NA_character_
  }

  pieces <- lapply(present, function(k) {
    tibble::tibble(
      station = as.character(station),
      product = product,
      variable = unname(keys[[k]]),
      time_utc = time_utc,
      value = suppressWarnings(as.numeric(df[[k]])),
      units = units,
      datum = datum %||% NA_character_,
      qualifier = qualifier,
      flags = if ("f" %in% names(df)) as.character(df$f) else NA_character_,
      quality = if ("q" %in% names(df)) as.character(df$q) else NA_character_
    )
  })

  out <- do.call(rbind, pieces)
  out[order(out$time_utc, out$variable), , drop = FALSE]
}

coops_empty_obs <- function() {
  tibble::tibble(
    station = character(),
    product = character(),
    variable = character(),
    time_utc = as.POSIXct(character(), tz = "UTC"),
    value = numeric(),
    units = character(),
    datum = character(),
    qualifier = character(),
    flags = character(),
    quality = character()
  )
}

# Bind a list-of-lists response into a data.frame of character columns.
coops_bind_rows <- function(rows) {
  keys <- unique(unlist(lapply(rows, names)))
  cols <- lapply(keys, function(k) {
    vapply(rows, function(r) {
      v <- r[[k]]
      if (is.null(v)) NA_character_ else as.character(v)
    }, character(1))
  })
  names(cols) <- keys
  as.data.frame(cols, stringsAsFactors = FALSE)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- the main entry point ----------------------------------------------------

#' Fetch NOAA CO-OPS observations or predictions
#'
#' Retrieves one product from one CO-OPS station over one time window and
#' returns it as a tidy tibble. Requests that exceed the API's per-request span
#' limit are split automatically and rebound, with a polite pause between calls.
#'
#' Times are always requested and returned in **UTC**. This is deliberate: tidal
#' analysis is where mixed time zones cause real analytical errors, so no
#' function in this package returns local time. Convert in the display layer.
#'
#' @param station Character. CO-OPS station ID — 7 digits for water level and
#'   meteorological stations (e.g. `"9447130"`, Seattle), alphanumeric for
#'   current stations (e.g. `"cb1401"`).
#' @param product Character. One of [coops_products()]. Default
#'   `"water_level"`.
#' @param begin_date,end_date Start and end of the window. A `Date`, a
#'   `POSIXct`, or a string in `"YYYY-MM-DD"` or `"YYYYMMDD HH:MM"` form.
#' @param range Numeric. Hours of data, used instead of, or together with, one
#'   of `begin_date`/`end_date`.
#' @param date Character. One of `"today"`, `"latest"`, `"recent"`. Mutually
#'   exclusive with the other time arguments.
#' @param datum Character. Vertical datum, required for water-level products.
#'   One of [coops_datums()]. Default `"MLLW"` where required, `NULL`
#'   otherwise.
#' @param units Character. `"metric"` (default) or `"english"`.
#' @param interval Character or `NULL`. `"h"` for hourly, `"hilo"` for high/low
#'   extremes, or a number of minutes, for predictions and currents.
#' @param bin Integer or `NULL`. Depth bin, currents only.
#' @param vel_type Character or `NULL`. `"speed_dir"` or `"default"`, current
#'   predictions only.
#' @param application Character. Identifier sent to NOAA for their request logs.
#'   Leave at the default so NOAA can see who is calling.
#' @param max_tries Integer. HTTP retry attempts per request. Default 4.
#' @param pause Numeric. Seconds to sleep between chunked requests. CO-OPS
#'   throttles heavy single-source querying, so do not set this to 0 for large
#'   backfills.
#' @param quiet Logical. Suppress progress messages for chunked requests.
#'
#' @return A tibble in the `coops_obs` schema, one row per station-variable-time:
#'   \describe{
#'     \item{station}{character. CO-OPS station ID.}
#'     \item{product}{character. The requested product.}
#'     \item{variable}{character. Tidy variable name, e.g. `"water_level"`,
#'       `"wind_speed"`, `"prediction"`. Multi-variable products such as
#'       `wind` return several rows per timestamp.}
#'     \item{time_utc}{POSIXct, UTC.}
#'     \item{value}{double, in `units`.}
#'     \item{units}{character. `"metric"` or `"english"`.}
#'     \item{datum}{character, or `NA` for products with no datum.}
#'     \item{qualifier}{character. `"H"`/`"L"` for high-low predictions,
#'       compass text for wind direction, `NA` otherwise.}
#'     \item{flags}{character. CO-OPS QC flag string, preserved verbatim.}
#'     \item{quality}{character. CO-OPS quality level, e.g. `"p"`
#'       (preliminary), `"v"` (verified).}
#'   }
#'
#' @source <https://api.tidesandcurrents.noaa.gov/api/prod/>. See
#'   `DATA_SOURCES.md` section 2 for parameters and limits.
#' @export
#' @examples
#' \dontrun{
#' # Latest observed water level at Seattle
#' get_coops("9447130", "water_level", date = "latest")
#'
#' # Last 24 hours
#' get_coops("9447130", "water_level", range = 24)
#'
#' # High and low tide predictions for a week
#' get_coops(
#'   "9447130", "predictions",
#'   begin_date = "2026-08-10", end_date = "2026-08-17",
#'   interval = "hilo"
#' )
#'
#' # A year of hourly predictions - split into chunks automatically
#' get_coops(
#'   "9447130", "predictions",
#'   begin_date = "2025-01-01", end_date = "2025-12-31",
#'   interval = "h"
#' )
#' }
get_coops <- function(station,
                      product = "water_level",
                      begin_date = NULL,
                      end_date = NULL,
                      range = NULL,
                      date = NULL,
                      datum = NULL,
                      units = c("metric", "english"),
                      interval = NULL,
                      bin = NULL,
                      vel_type = NULL,
                      application = "puget-sound-tracker",
                      max_tries = 4,
                      pause = 1,
                      quiet = FALSE) {

  # -- validate -------------------------------------------------------------
  if (!is.character(station) || length(station) != 1L) {
    cli::cli_abort(c(
      "{.arg station} must be a single station ID string.",
      "i" = "Station IDs keep leading zeros, so pass them as character.",
      "i" = "Use {.fn get_coops_stations} to look one up."
    ))
  }
  product <- match.arg(product, coops_products())
  units <- match.arg(units)

  if (product %in% coops_datum_products()) {
    if (is.null(datum)) {
      datum <- "MLLW"
      if (!quiet) {
        cli::cli_inform("Using {.val MLLW} datum for product {.val {product}}.")
      }
    }
    datum <- match.arg(datum, coops_datums())
  } else if (!is.null(datum)) {
    cli::cli_warn(
      "Product {.val {product}} takes no datum; ignoring {.arg datum}."
    )
    datum <- NULL
  }

  # -- resolve the time window ----------------------------------------------
  time_args <- c(
    begin_date = !is.null(begin_date), end_date = !is.null(end_date),
    range = !is.null(range), date = !is.null(date)
  )
  if (!any(time_args)) {
    cli::cli_abort(c(
      "No time window given.",
      "i" = "Supply one of: {.arg begin_date} + {.arg end_date}, \\
             {.arg begin_date} + {.arg range}, {.arg end_date} + {.arg range}, \\
             {.arg range} alone, or {.arg date}."
    ))
  }
  if (!is.null(date) && any(time_args[c("begin_date", "end_date", "range")])) {
    cli::cli_abort(
      "{.arg date} cannot be combined with {.arg begin_date}, {.arg end_date}, or {.arg range}."
    )
  }
  if (!is.null(date)) {
    date <- match.arg(date, c("today", "latest", "recent"))
  }

  # -- build the chunk list -------------------------------------------------
  if (!is.null(begin_date)) begin_date <- coops_format_datetime(begin_date, "begin_date")
  if (!is.null(end_date)) end_date <- coops_format_datetime(end_date, "end_date")

  chunks <- if (!is.null(begin_date) && !is.null(end_date)) {
    coops_chunk_dates(begin_date, end_date, coops_max_span_days(product, interval))
  } else {
    tibble::tibble(begin_date = begin_date %||% NA_character_,
                   end_date = end_date %||% NA_character_)
  }

  n <- nrow(chunks)
  if (n > 1L && !quiet) {
    cli::cli_inform(
      "Splitting request into {n} chunk{?s} to respect the CO-OPS \\
       {coops_max_span_days(product, interval)}-day limit for this interval."
    )
  }

  # -- fetch ----------------------------------------------------------------
  out <- vector("list", n)
  for (i in seq_len(n)) {
    if (i > 1L && pause > 0) Sys.sleep(pause)

    body <- coops_fetch(
      station = station, product = product,
      begin_date = if (is.na(chunks$begin_date[i])) NULL else chunks$begin_date[i],
      end_date = if (is.na(chunks$end_date[i])) NULL else chunks$end_date[i],
      range = range, date = date, datum = datum, units = units,
      interval = interval, bin = bin, vel_type = vel_type,
      application = application, max_tries = max_tries
    )
    out[[i]] <- coops_parse_body(body, station, product, datum, units)
  }

  result <- do.call(rbind, out)

  # De-duplicate on the chunk boundaries.
  dplyr::distinct(
    tibble::as_tibble(result),
    .data$station, .data$product, .data$variable, .data$time_utc,
    .keep_all = TRUE
  )
}

# One HTTP request. Separated so tests can stub it.
coops_fetch <- function(station, product, begin_date, end_date, range, date,
                        datum, units, interval, bin, vel_type, application,
                        max_tries) {
  query <- list(
    station = station,
    product = product,
    begin_date = begin_date,
    end_date = end_date,
    range = range,
    date = date,
    datum = datum,
    units = units,
    time_zone = "gmt",   # always; see the note in the docs above
    interval = interval,
    bin = bin,
    vel_type = vel_type,
    format = "json",
    application = application
  )
  query <- query[!vapply(query, is.null, logical(1))]

  req <- httr2::request(coops_base_url()) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_user_agent(
      "puget-sound-tracker (https://github.com/; skhu@tamu.edu)"
    ) |>
    httr2::req_retry(
      max_tries = max_tries,
      backoff = function(i) min(2^i, 30),
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
    ) |>
    httr2::req_error(body = coops_error_body)

  # CO-OPS reports failures two different ways: sometimes HTTP 200 with an
  # {"error": ...} body, and sometimes an HTTP 4xx (an unknown station ID
  # returns 400). Left alone, the first surfaces as a clear message from
  # coops_parse_body() and the second as a bare httr2 status error that names
  # neither the station nor the product. Callers should not have to know which
  # kind of failure they hit, so both are funnelled into one message here.
  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_error = function(cnd) {
      cli::cli_abort(
        c(
          "CO-OPS request failed for station {.val {station}}, product {.val {product}}.",
          "x" = conditionMessage(cnd),
          "i" = "Check the station offers this product: {.url https://tidesandcurrents.noaa.gov/stations.html}",
          "i" = "An unknown station ID returns HTTP 400."
        ),
        call = NULL
      )
    }
  )

  httr2::resp_body_json(resp, simplifyVector = TRUE)
}

# Pull CO-OPS' own message out of a failing response, so users see the real
# problem rather than a bare status code.
coops_error_body <- function(resp) {
  parsed <- tryCatch(
    httr2::resp_body_json(resp, simplifyVector = TRUE),
    error = function(e) NULL
  )
  if (!is.null(parsed$error$message)) parsed$error$message else NULL
}
