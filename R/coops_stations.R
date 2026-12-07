#' Look up CO-OPS stations
#'
#' Queries the CO-OPS Metadata API for the station registry. Use this rather
#' than hard-coding station IDs from a web page — NOAA adds, retires, and
#' renumbers stations.
#'
#' @param type Character. Station class to list. `"waterlevels"` (default),
#'   `"currents"`, `"met"`, `"tidepredictions"`, or `"currentpredictions"`.
#' @param units Character. `"metric"` (default) or `"english"`.
#' @param max_tries Integer. HTTP retry attempts. Default 4.
#'
#' @return A tibble with columns `station` (character ID), `name`, `state`,
#'   `lat`, `lon`, `timezone`, `tidal`, and `affiliations`.
#'
#' @source <https://api.tidesandcurrents.noaa.gov/mdapi/prod/>
#' @export
#' @examples
#' \dontrun{
#' stations <- get_coops_stations()
#' dplyr::filter(stations, state == "WA")
#' }
get_coops_stations <- function(type = c("waterlevels", "currents", "met",
                                        "tidepredictions", "currentpredictions"),
                               units = c("metric", "english"),
                               max_tries = 4) {
  type <- match.arg(type)
  units <- match.arg(units)

  resp <- httr2::request(
    "https://api.tidesandcurrents.noaa.gov/mdapi/prod/webapi/stations.json"
  ) |>
    httr2::req_url_query(type = type, units = units) |>
    httr2::req_user_agent("puget-sound-tracker") |>
    httr2::req_retry(max_tries = max_tries) |>
    httr2::req_perform()

  body <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  coops_parse_stations(body)
}

# Separated from the HTTP call so it can be tested against a saved fixture.
coops_parse_stations <- function(body) {
  st <- body$stations
  if (is.null(st) || length(st) == 0L) {
    cli::cli_abort("The CO-OPS metadata response contained no stations.")
  }

  tibble::tibble(
    station = as.character(st$id),
    name = as.character(st$name),
    state = as.character(st$state),
    lat = as.numeric(st$lat),
    lon = as.numeric(st$lng),
    timezone = as.character(st$timezone),
    tidal = as.logical(st$tidal),
    affiliations = as.character(st$affiliations)
  )
}

#' Filter stations to a bounding box
#'
#' @param stations A tibble from [get_coops_stations()].
#' @param bbox Numeric vector of length 4, `c(lat_min, lat_max, lon_min,
#'   lon_max)`. Defaults to the Puget Sound working extent from
#'   `inst/extdata/psound_bbox.json`.
#' @return `stations`, filtered.
#' @export
#' @examples
#' \dontrun{
#' get_coops_stations() |> filter_bbox()
#' }
filter_bbox <- function(stations, bbox = psound_bbox()) {
  if (length(bbox) != 4L) {
    cli::cli_abort("{.arg bbox} must be c(lat_min, lat_max, lon_min, lon_max).")
  }
  dplyr::filter(
    stations,
    .data$lat >= bbox[[1]], .data$lat <= bbox[[2]],
    .data$lon >= bbox[[3]], .data$lon <= bbox[[4]]
  )
}

#' The Puget Sound working extent
#'
#' Defined once, in `inst/extdata/psound_bbox.json`, and read from there by
#' every part of the package. Do not hard-code this box anywhere else.
#'
#' @return A named numeric vector: `lat_min`, `lat_max`, `lon_min`, `lon_max`.
#' @export
#' @examples
#' psound_bbox()
psound_bbox <- function() {
  path <- system.file("extdata", "psound_bbox.json", package = "pugetsoundtracker")
  if (!nzchar(path)) {
    cli::cli_abort("Could not find {.file psound_bbox.json} in the installed package.")
  }
  b <- jsonlite::fromJSON(path)
  c(lat_min = b$lat_min, lat_max = b$lat_max,
    lon_min = b$lon_min, lon_max = b$lon_max)
}
