# Save recent AlertSeattle posts (Seattle Office of Emergency Management) for the dashboard.
# Source: https://alert.seattle.gov/feed/ (public RSS, no access code).
# Run from the repository root:  Rscript data-raw/fetch_alerts.R
# To read a saved feed instead (for testing):  Rscript data-raw/fetch_alerts.R path/to/feed.xml
library(xml2)
library(dplyr)

args <- commandArgs(trailingOnly = TRUE)
feed_file <- if (length(args) > 0) args[1] else tempfile(fileext = ".xml")
if (length(args) == 0) {
  download.file("https://alert.seattle.gov/feed/", feed_file, quiet = TRUE,
                headers = c("User-Agent" = "Mozilla/5.0 (Bainbridge dashboard)"))
}

items <- xml_find_all(read_xml(feed_file), "//item")
text_of <- function(node, tag) xml_text(xml_find_first(node, tag))

alerts <- tibble(
  title = vapply(items, text_of, character(1), "title"),
  link = vapply(items, text_of, character(1), "link"),
  published = vapply(items, text_of, character(1), "pubDate"),
  summary = vapply(items, text_of, character(1), "description")
) |>
  mutate(
    # "Sat, 17 Oct 2026 17:31:35 +0000" in UTC; the locale must be English
    published_utc = as.POSIXct(published, format = "%a, %d %b %Y %H:%M:%S", tz = "UTC"),
    # Feed summaries can hold HTML: keep plain text only, trimmed
    summary = summary |>
      gsub("<[^>]*>", " ", x = _) |>
      gsub("&amp;", "&", x = _) |>
      gsub("&[a-z#0-9]+;", " ", x = _) |>
      gsub("\\s+", " ", x = _) |>
      trimws() |>
      substr(1, 200),
    published_utc = format(published_utc, "%Y-%m-%dT%H:%M:%SZ")
  ) |>
  # Only links back to the alert site are published
  filter(startsWith(link, "https://alert.seattle.gov/"), !is.na(published_utc)) |>
  arrange(desc(published_utc)) |>
  slice_head(n = 10) |>
  select(title, link, published_utc, summary)

# An empty feed is plausible on a quiet day, but a feed we cannot read is not
stopifnot(length(items) > 0)
jsonlite::write_json(
  list(generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), alerts = alerts),
  "docs/spotter/alerts.json", auto_unbox = TRUE
)
