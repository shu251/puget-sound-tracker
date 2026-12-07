# Builds inst/extdata/stations.rds from the CO-OPS Metadata API.
#
# Run this by hand when you want to refresh the registry; do not call it at
# package load. The point is that station IDs are verified against NOAA rather
# than trusted from a table someone typed out.
#
#   Rscript data-raw/build_station_registry.R

library(pugetsoundtracker)
library(dplyr)

types <- c("waterlevels", "currents", "met")

stations <- purrr::map_dfr(types, function(ty) {
  message("Fetching ", ty, " stations ...")
  Sys.sleep(1)   # be polite to NOAA
  get_coops_stations(type = ty) |>
    mutate(station_type = ty)
})

psound <- stations |>
  filter_bbox() |>
  arrange(station_type, desc(lat))

message(nrow(psound), " stations inside the Puget Sound working extent:")
print(psound, n = Inf)

saveRDS(psound, "inst/extdata/stations.rds")
message("Wrote inst/extdata/stations.rds")
