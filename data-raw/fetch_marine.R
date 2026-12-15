# Save the NWS marine forecast (zone PZZ135, Puget Sound and Hood Canal) for the dashboard.
# Source: public text file from the National Weather Service, no access code.
# Run from the repository root:  Rscript data-raw/fetch_marine.R
# To read a saved file instead (for testing):  Rscript data-raw/fetch_marine.R path/to/pzz135.txt
library(readr)
library(dplyr)

args <- commandArgs(trailingOnly = TRUE)
source_file <- if (length(args) > 0) args[1] else
  "https://tgftp.nws.noaa.gov/data/forecasts/marine/coastal/pz/pzz135.txt"

lines <- trimws(read_lines(source_file))
start <- grep("^PZZ135-", lines)[1]
stopifnot(!is.na(start))
block <- lines[start:length(lines)]
block <- block[seq_len(match("$$", block, nomatch = length(block) + 1) - 1)]

# "230 AM PST Tue Dec 15 2026"
issued <- grep("^\\d{3,4} [AP]M P[SD]T ", block, value = TRUE)[1]
stopifnot(!is.na(issued))
issued_at <- issued |>
  sub(" P[SD]T \\w{3}", "", x = _) |>
  sub("^(\\d{3}) ", "0\\1 ", x = _) |>
  as.POSIXct(format = "%I%M %p %b %d %Y", tz = "America/Los_Angeles")

# A line starting ".NAME..." opens a period; "...TEXT..." is an advisory headline
body <- block[-seq_len(match(issued, block))]
body <- body[body != ""]
entries <- tibble(line = body, group = cumsum(grepl("^\\.(\\.\\.)?[A-Z]", body))) |>
  filter(group > 0) |>
  summarise(text = paste(line, collapse = " "), .by = group)

is_advisory <- startsWith(entries$text, "...")
periods <- entries |>
  filter(!is_advisory) |>
  mutate(
    name = sub("^\\.([^.]+)\\.\\.\\..*$", "\\1", text),
    forecast = sub("^\\.[^.]+\\.\\.\\.", "", text)
  ) |>
  select(name, forecast) |>
  slice_head(n = 3)
stopifnot(nrow(periods) > 0)

jsonlite::write_json(
  list(
    issued = issued,
    issued_utc = format(issued_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    advisories = as.list(gsub("^\\.+|\\.+$", "", entries$text[is_advisory])),
    periods = periods
  ),
  "docs/spotter/marine.json", auto_unbox = TRUE
)
