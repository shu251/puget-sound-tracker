# Save the latest Point Wells (ORCA) water temperature for the spotter page.
# Run from the repository root:  Rscript data-raw/fetch_pointwells.R
library(readr)
library(dplyr)

# %5B and %5D are encoded square brackets: last 41 casts, 1 m depth.
# Use the uw.edu host name; the server's certificate does not cover washington.edu.
# The newest cast can be empty at 1 m, so keep the newest one with a value.
url <- paste0(
  "https://nwem.apl.uw.edu/erddap/griddap/npby1_L3_depthgridded_025.csv",
  "?sea_water_temperature%5Blast-40:last%5D%5B(1.0)%5D"
)

latest <- read_csv(url, col_types = cols(.default = col_character())) |>
  slice(-1) |>                                   # first row holds the units
  transmute(
    time_utc = cast_start_time,
    depth_m = as.numeric(depth),
    temp_c = as.numeric(sea_water_temperature)
  ) |>
  filter(!is.na(temp_c)) |>
  slice_max(time_utc, n = 1, with_ties = FALSE)   # newest usable cast

stopifnot(nrow(latest) == 1)
jsonlite::write_json(as.list(latest), "docs/spotter/water.json", auto_unbox = TRUE)
