#!/usr/bin/env Rscript
# Unattended AIS ingestion.
#
#   Rscript data-raw/stream_overnight.R >> logs/ais.log 2>&1
#
# Requires AISSTREAM_API_KEY in .Renviron. Runs until killed, flushing to the
# store every minute, and prunes anything older than the retention window on
# startup so the disk does not fill.

suppressMessages(library(pugetsoundtracker))

RETENTION_DAYS <- as.integer(Sys.getenv("PST_RETENTION_DAYS", "90"))

message("[", format(Sys.time(), tz = "UTC"), " UTC] starting AIS ingestion")

store_prune("ais_positions", before = Sys.Date() - RETENTION_DAYS,
            dry_run = FALSE)

log <- stream_ais(
  duration = Inf,
  flush_every = 60,
  quiet = FALSE
)

print(log)
