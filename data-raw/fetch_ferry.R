# Save upcoming Seattle - Bainbridge Island sailings for the dashboard.
# Source: Washington State Ferries' published GTFS schedule (no access code).
# Run from the repository root:  Rscript data-raw/fetch_ferry.R
# To read another zip (for testing):  Rscript data-raw/fetch_ferry.R path/to/gtfs.zip
library(readr)
library(dplyr)

args <- commandArgs(trailingOnly = TRUE)
gtfs_zip <- if (length(args) > 0) args[1] else tempfile(fileext = ".zip")
if (length(args) == 0) {
  download.file(
    "https://business.wsdot.wa.gov/Transit/csv_files/wsf/google_transit.zip",
    gtfs_zip, mode = "wb"
  )
}

gtfs_dir <- tempfile()
unzip(gtfs_zip, exdir = gtfs_dir)

# Read one GTFS table as text; NULL if the feed does not include it
read_gtfs <- function(name) {
  path <- file.path(gtfs_dir, paste0(name, ".txt"))
  if (file.exists(path)) read_csv(path, col_types = cols(.default = col_character()))
}

stops <- read_gtfs("stops")
stop_times <- read_gtfs("stop_times") |>
  mutate(stop_sequence = as.integer(stop_sequence))
trips <- read_gtfs("trips")

# Service dates: yesterday (for after-midnight sailings) through 10 days ahead
today <- as.Date(format(Sys.time(), tz = "America/Los_Angeles", "%Y-%m-%d"))
days <- tibble(day = seq(today - 1, today + 10, by = "day")) |>
  mutate(
    ymd = format(day, "%Y%m%d"),
    weekday = c("sunday", "monday", "tuesday", "wednesday", "thursday",
                "friday", "saturday")[as.POSIXlt(day)$wday + 1]
  )

# Which service runs on which date: weekly pattern plus holiday exceptions
calendar <- read_gtfs("calendar")
exceptions <- read_gtfs("calendar_dates")
service <- tibble(service_id = character(), ymd = character())

if (!is.null(calendar)) {
  service <- bind_rows(lapply(seq_len(nrow(days)), function(i) {
    calendar |>
      filter(.data[[days$weekday[i]]] == "1",
             start_date <= days$ymd[i], end_date >= days$ymd[i]) |>
      transmute(service_id, ymd = days$ymd[i])
  }))
}
if (!is.null(exceptions)) {
  added <- exceptions |>
    filter(exception_type == "1", date %in% days$ymd) |>
    transmute(service_id, ymd = date)
  removed <- exceptions |>
    filter(exception_type == "2") |>
    transmute(service_id, ymd = date)
  service <- service |>
    bind_rows(added) |>
    anti_join(removed, by = c("service_id", "ymd")) |>
    distinct()
}

# Upcoming departures (UTC) for trips that call at `from` and later at `to`
sailings <- function(from, to) {
  visits <- function(pattern) {
    ids <- stops$stop_id[grepl(pattern, stops$stop_name, ignore.case = TRUE)]
    stop_times |> filter(stop_id %in% ids)
  }
  visits(from) |>
    inner_join(visits(to) |> select(trip_id, arrive_sequence = stop_sequence),
               by = "trip_id", relationship = "many-to-many") |>
    filter(stop_sequence < arrive_sequence) |>
    inner_join(trips |> select(trip_id, service_id), by = "trip_id") |>
    inner_join(service, by = "service_id", relationship = "many-to-many") |>
    mutate(
      # GTFS times count from "noon minus 12 h" and may pass 24:00
      seconds = vapply(strsplit(departure_time, ":"), function(x)
        sum(as.numeric(x) * c(3600, 60, 1)), numeric(1)),
      noon = as.POSIXct(paste(ymd, "12:00"), format = "%Y%m%d %H:%M",
                        tz = "America/Los_Angeles"),
      departs = noon - 12 * 3600 + seconds
    ) |>
    filter(departs > Sys.time()) |>
    distinct(departs) |>
    arrange(departs) |>
    pull(departs) |>
    format("%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

ferry <- list(
  generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  from_bainbridge = sailings("Bainbridge", "Seattle"),
  from_seattle = sailings("Seattle", "Bainbridge")
)

# Fail loudly rather than publish an empty schedule
stopifnot(length(ferry$from_bainbridge) > 0, length(ferry$from_seattle) > 0)
jsonlite::write_json(ferry, "docs/spotter/ferry.json", auto_unbox = TRUE)
