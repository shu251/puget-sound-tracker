#' OpenSky Network connector
#'
#' Aircraft state vectors for a bounding box. Unlike AIS this is a plain REST
#' endpoint — poll it, get everything currently in the box.
#'
#' Authentication changed in 2025: OpenSky now uses the OAuth2 client
#' credentials flow. Tokens last 30 minutes and are refreshed here
#' automatically, so nothing outside this file ever handles one. Anonymous
#' access still works but is limited to 400 credits a day at 10-second
#' resolution, against 4,000 at 5-second for a registered client — for a live
#' map that difference decides whether the thing is usable.
#'
#' @source <https://openskynetwork.github.io/opensky-api/rest.html>
#' @name ingest_opensky
NULL

opensky_url <- function() "https://opensky-network.org/api/states/all"

opensky_token_url <- function() {
  paste0("https://auth.opensky-network.org/auth/realms/opensky-network",
         "/protocol/openid-connect/token")
}

# Token cache. Kept in a package-local environment rather than passed around,
# so that callers cannot accidentally log or serialise a credential.
.opensky <- new.env(parent = emptyenv())

#' Fetch (and cache) an OpenSky access token
#'
#' Called automatically by [get_opensky()]. Exposed mainly so you can check
#' your credentials work without pulling data.
#'
#' @param client_id,client_secret Character. Default to the
#'   `OPENSKY_CLIENT_ID` and `OPENSKY_CLIENT_SECRET` environment variables.
#' @param force Logical. Fetch a new token even if the cached one is valid.
#' @return The access token, invisibly.
#' @export
#' @examples
#' \dontrun{
#' opensky_token()
#' }
opensky_token <- function(client_id = Sys.getenv("OPENSKY_CLIENT_ID"),
                          client_secret = Sys.getenv("OPENSKY_CLIENT_SECRET"),
                          force = FALSE) {
  if (!nzchar(client_id) || !nzchar(client_secret)) {
    cli::cli_abort(c(
      "No OpenSky credentials.",
      "i" = "Add {.code OPENSKY_CLIENT_ID} and {.code OPENSKY_CLIENT_SECRET} \\
             to {.file .Renviron} and restart R.",
      "i" = "Create a client at {.url https://opensky-network.org/my-opensky}."
    ))
  }

  # Refresh a minute early rather than discovering expiry as a 401 mid-poll.
  if (!force && !is.null(.opensky$token) &&
      !is.null(.opensky$expires) && Sys.time() < .opensky$expires - 60) {
    return(invisible(.opensky$token))
  }

  resp <- httr2::request(opensky_token_url()) |>
    httr2::req_body_form(
      grant_type = "client_credentials",
      client_id = client_id,
      client_secret = client_secret
    ) |>
    httr2::req_user_agent("puget-sound-tracker") |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()

  body <- httr2::resp_body_json(resp, simplifyVector = TRUE)

  if (is.null(body$access_token)) {
    cli::cli_abort(c(
      "OpenSky returned no access token.",
      "i" = "Check the client id and secret are correct and the client is active."
    ))
  }

  .opensky$token <- body$access_token
  .opensky$expires <- Sys.time() + (body$expires_in %||% 1800)
  invisible(.opensky$token)
}

# ---- state vectors -----------------------------------------------------------

# OpenSky returns states as an unnamed array of 17-18 element arrays. The
# positional contract is the entire API - there are no field names on the wire -
# so it is written down once, here, and any change in length is caught rather
# than silently shifting every column by one.
opensky_fields <- function() {
  c("icao24", "callsign", "origin_country", "time_position", "last_contact",
    "lon", "lat", "baro_altitude", "on_ground", "velocity", "true_track",
    "vertical_rate", "sensors", "geo_altitude", "squawk", "spi",
    "position_source", "category")
}

#' Fetch current aircraft states in a bounding box
#'
#' @param bbox Numeric, `c(lat_min, lat_max, lon_min, lon_max)`. Defaults to
#'   the Puget Sound working extent.
#' @param anonymous Logical. Skip authentication. Heavily rate limited; useful
#'   only for a quick check.
#' @param max_tries Integer. HTTP retry attempts.
#'
#' @return A tibble in the `aircraft_states` schema:
#'   \describe{
#'     \item{icao24}{character. Permanent 24-bit ICAO address, lower case. The
#'       stable identifier — callsigns change between flights.}
#'     \item{callsign}{character, trimmed; `NA` when not broadcast.}
#'     \item{time_utc}{POSIXct, UTC. Time of the position report.}
#'     \item{lat,lon}{double, WGS84.}
#'     \item{alt_m}{double. Geometric altitude where available, barometric
#'       otherwise. Metres above mean sea level.}
#'     \item{on_ground}{logical.}
#'     \item{velocity_ms}{double, metres per second.}
#'     \item{track_deg}{double. True track, 0 = north.}
#'     \item{vertical_rate_ms}{double. Positive is climbing.}
#'     \item{squawk}{character.}
#'     \item{category}{integer. Aircraft category, 0–20.}
#'     \item{ingested_at}{POSIXct, UTC.}
#'   }
#'
#' @source <https://openskynetwork.github.io/opensky-api/rest.html>
#' @export
#' @examples
#' \dontrun{
#' get_opensky()
#' get_opensky() |> dplyr::filter(!on_ground) |> dplyr::arrange(alt_m)
#' }
get_opensky <- function(bbox = psound_bbox(), anonymous = FALSE,
                        max_tries = 3) {
  req <- httr2::request(opensky_url()) |>
    httr2::req_url_query(
      lamin = bbox[["lat_min"]], lamax = bbox[["lat_max"]],
      lomin = bbox[["lon_min"]], lomax = bbox[["lon_max"]]
    ) |>
    httr2::req_user_agent("puget-sound-tracker") |>
    httr2::req_retry(
      max_tries = max_tries,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
    )

  if (!anonymous) {
    req <- httr2::req_auth_bearer_token(req, opensky_token())
  }

  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_error = function(cnd) {
      status <- tryCatch(httr2::resp_status(cnd$resp), error = function(e) NA)
      hint <- if (identical(status, 429L)) {
        "You are out of credits. Anonymous access allows 400/day, a registered client 4,000."
      } else if (identical(status, 401L)) {
        "Authentication failed. Check OPENSKY_CLIENT_ID and OPENSKY_CLIENT_SECRET."
      } else {
        "Check {.url https://opensky-network.org/} for service status."
      }
      cli::cli_abort(
        c("OpenSky request failed.", "x" = conditionMessage(cnd), "i" = hint),
        call = NULL
      )
    }
  )

  body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  opensky_parse(body)
}

# Separated from the HTTP layer so it can be tested against a saved fixture.
opensky_parse <- function(body, ingested_at = Sys.time()) {
  states <- body$states

  # A quiet sky is a legitimate answer, not an error.
  if (is.null(states) || length(states) == 0L) return(opensky_empty())

  n_fields <- length(states[[1]])
  if (n_fields < 17L) {
    cli::cli_abort(c(
      "OpenSky state vectors have {n_fields} fields; expected at least 17.",
      "i" = "The API is positional — there are no names on the wire — so a \\
             change in length shifts every column.",
      "i" = "Check the field list in {.fn opensky_fields} against the current docs."
    ))
  }

  at <- function(i) {
    vapply(states, function(s) {
      v <- s[[i]]
      if (is.null(v)) NA_real_ else as.numeric(v)
    }, numeric(1))
  }
  chr <- function(i) {
    vapply(states, function(s) {
      v <- s[[i]]
      if (is.null(v)) NA_character_ else as.character(v)
    }, character(1))
  }

  callsign <- trimws(chr(2))
  callsign[!nzchar(callsign)] <- NA_character_

  # Geometric altitude is the better number when present; barometric is the
  # fallback. Mixing them silently would put an aircraft in the wrong place
  # vertically by up to a few hundred metres.
  geo_alt <- at(14)
  baro_alt <- at(8)
  alt <- ifelse(is.na(geo_alt), baro_alt, geo_alt)

  tibble::tibble(
    icao24 = tolower(chr(1)),
    callsign = callsign,
    time_utc = as.POSIXct(at(4), origin = "1970-01-01", tz = "UTC"),
    lat = at(7),
    lon = at(6),
    alt_m = alt,
    on_ground = vapply(states, function(s) isTRUE(s[[9]]), logical(1)),
    velocity_ms = at(10),
    track_deg = at(11),
    vertical_rate_ms = at(12),
    squawk = chr(15),
    category = if (n_fields >= 18L) as.integer(at(18)) else NA_integer_,
    ingested_at = as.POSIXct(ingested_at, tz = "UTC")
  )
}

opensky_empty <- function() {
  tibble::tibble(
    icao24 = character(), callsign = character(),
    time_utc = as.POSIXct(character(), tz = "UTC"),
    lat = numeric(), lon = numeric(), alt_m = numeric(),
    on_ground = logical(), velocity_ms = numeric(), track_deg = numeric(),
    vertical_rate_ms = numeric(), squawk = character(), category = integer(),
    ingested_at = as.POSIXct(character(), tz = "UTC")
  )
}

#' Poll OpenSky into the local store
#'
#' @param bbox Numeric bounding box.
#' @param duration Numeric. Seconds to keep polling. `Inf` runs until
#'   interrupted.
#' @param every Numeric. Seconds between polls. Do not go below 5: that is the
#'   API's own resolution, and faster polling only burns credits.
#' @param root Character. Store root.
#' @param quiet Logical.
#' @return Invisibly, the number of rows written.
#' @export
#' @examples
#' \dontrun{
#' poll_opensky(duration = 600, every = 15)
#' }
poll_opensky <- function(bbox = psound_bbox(), duration = 600, every = 15,
                         root = store_root(), quiet = FALSE) {
  if (every < 5) {
    cli::cli_warn("OpenSky resolution is 5 s; polling faster only spends credits.")
  }

  deadline <- Sys.time() + duration
  written <- 0L

  repeat {
    states <- get_opensky(bbox)
    if (nrow(states) > 0) {
      res <- store_append(states, "aircraft_states", root = root, quiet = TRUE)
      written <- written + res$written
      if (!quiet) {
        cli::cli_inform("{nrow(states)} aircraft; {res$written} new row{?s}.")
      }
    } else if (!quiet) {
      cli::cli_inform("No aircraft in the box.")
    }

    if (Sys.time() + every >= deadline) break
    Sys.sleep(every)
  }

  if (!quiet) cli::cli_inform("Wrote {written} row{?s} total.")
  invisible(written)
}
