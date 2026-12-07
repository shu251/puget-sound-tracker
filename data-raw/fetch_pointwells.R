# Save the latest Point Wells (ORCA) water temperature for the spotter page.
# Run from the repository root:  Rscript data-raw/fetch_pointwells.R
library(readr)
library(dplyr)

# %5B and %5D are encoded square brackets: latest cast, 1 m depth
url <- paste0(
  "https://nwem.apl.washington.edu/erddap/griddap/npby1_L3_depthgridded_025.csv",
  "?sea_water_temperature%5B(last)%5D%5B(1.0)%5D"
)

latest <- read_csv(url, col_types = cols(.default = col_character())) |>
  slice(-1) |>                                   # first row holds the units
  transmute(
    time_utc = cast_start_time,
    depth_m = as.numeric(depth),
    temp_c = as.numeric(sea_water_temperature)
  ) |>
  filter(!is.na(temp_c))

stopifnot(nrow(latest) == 1)
jsonlite::write_json(as.list(latest), "docs/spotter/water.json", auto_unbox = TRUE)
