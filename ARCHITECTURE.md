# Architecture

## Design principles

1. **Tidy in, tidy out.** Every connector returns a tibble with a documented schema.
   No S4 classes, no R6 unless a stateful websocket forces it.
2. **Ingestion is separable from display.** The Shiny app never calls an upstream API
   directly. It reads from the local store. This makes the app testable offline and
   keeps a dropped API key from taking down the interface.
3. **Every module is teachable.** If a function needs more than a paragraph to
   explain, it is doing too much. Each `R/` file maps to one tutorial in
   `docs/tutorials/`.
4. **Uncertainty is a first-class output.** AIS undercounts vessels, and the
   undercount is structured, not random (O'Hara et al. 2022). Coverage caveats travel
   with the data, not just in the README.

## Component map

```
                 ┌──────────────────┐
  AISStream.io   │ R/ingest_ais.R   │  websocket client, one bounding box
  (websocket) ──►│                  │  → parse → tibble(ais_positions)
                 └────────┬─────────┘
                          │
                 ┌────────▼─────────┐
  NOAA CO-OPS    │ R/ingest_coops.R │  httr2 polling, one station × product
  (REST)      ──►│                  │  → parse → tibble(coops_obs)
                 └────────┬─────────┘
                          │
                 ┌────────▼─────────┐
                 │ R/store.R        │  append-only Parquet, partitioned by date
                 │                  │  + retention / compaction
                 └────────┬─────────┘
                          │
                 ┌────────▼─────────┐
                 │ R/summarise.R    │  tidyverse: dedupe, snap to grid,
                 │                  │  join traffic × tide phase
                 └────────┬─────────┘
                          │
                 ┌────────▼─────────┐
                 │ app/             │  Shiny + leaflet + bslib
                 └──────────────────┘
```

## Directory layout

```
puget-sound-tracker/
├── R/                     # package functions, one concern per file
│   ├── ingest_ais.R
│   ├── ingest_coops.R
│   ├── store.R
│   ├── summarise.R
│   └── utils_spatial.R
├── app/                   # Shiny application
│   ├── app.R
│   └── modules/           # one Shiny module per map layer
├── data-raw/              # scripts that build packaged reference data
├── inst/extdata/          # Puget Sound boundary, station registry
├── tests/testthat/        # unit tests; API calls mocked with vcr
├── docs/
│   ├── tutorials/         # Quarto, student-facing
│   └── decisions/         # ADRs, numbered
├── DATA_SOURCES.md
├── ARCHITECTURE.md
├── ROADMAP.md
└── CONTRIBUTING.md
```

## Core schemas

### `ais_positions`

| Column | Type | Notes |
|---|---|---|
| `mmsi` | character | Keep as character; leading zeros are meaningful |
| `time_utc` | POSIXct (UTC) | From the AIS message, not receipt time |
| `lat`, `lon` | double | WGS84 decimal degrees |
| `sog_kn` | double | Speed over ground, knots |
| `cog_deg` | double | Course over ground, 0–359.9 |
| `heading_deg` | integer | 511 = not available; recode to `NA` |
| `nav_status` | integer | AIS navigational status code |
| `msg_type` | character | e.g. `PositionReport` |
| `ingested_at` | POSIXct (UTC) | Receipt time, for latency diagnostics |

### `coops_obs`

| Column | Type | Notes |
|---|---|---|
| `station` | character | CO-OPS station ID; character, because leading zeros matter |
| `product` | character | e.g. `water_level`, `predictions`, `wind` |
| `variable` | character | Tidy variable name: `water_level`, `sigma`, `prediction`, `wind_speed`, `current_direction`, ... |
| `time_utc` | POSIXct (UTC) | Always requested with `time_zone=gmt` |
| `value` | double | Units per `units` |
| `units` | character | `metric` throughout |
| `datum` | character | `MLLW` for water level; `NA` where the product has no datum |
| `qualifier` | character | `H`/`L` for high-low predictions, compass text for wind direction, else `NA` |
| `flags` | character | Raw CO-OPS QC flag string, verbatim |
| `quality` | character | `p` preliminary, `v` verified |

One row per station-variable-time. Multi-variable products (`wind`, `currents`)
return several rows per timestamp rather than several columns — this is what lets
tides, wind, and currents be row-bound without reshaping. Pivot at the point of
analysis, not at ingest.

Vessel static data (name, type, dimensions) lives in a separate slowly-changing
`vessel_static` table keyed on `mmsi`, joined at display time. Position reports and
static reports arrive as different AIS message types and at very different rates;
merging them at ingest would either bloat storage or silently drop identity.

## Time handling

Everything is stored in UTC. Conversion to `America/Los_Angeles` happens only in the
Shiny UI layer. Tide and current work is where mixed timezones cause real analytical
errors, so no function outside the app is allowed to return local time.

## Coordinate reference systems

Storage is EPSG:4326 (lat/lon). Any distance, density, or area computation reprojects
to EPSG:32610 (UTC zone 10N) first. Doing density on unprojected degrees in a
47°N basin distorts cell area by roughly a third in the north–south direction.

## Trajectory and phase conventions

- A gap longer than 30 minutes in a vessel's position reports starts a new
  `track_id`. Joining across a longer gap fabricates a transit through water the
  vessel was never observed in.
- Tidal phase is classified from the sign of the local rate of change in water
  level, with a slack band of ±0.05 m/hr. It is **water level, not current** —
  in Puget Sound these are not in phase, and current work needs a current
  station.
- Phase is local. `tidal_phase()` refuses to classify more than one station at
  once; high tide reaches Olympia over an hour after Seattle.
- Traffic joins to tide by nearest time, with a 30-minute ceiling. Beyond that,
  phase is `NA` rather than a fabricated match.

## What this design does not do (yet)

- No historical AIS backfill. AISStream is a live feed with no archive; historical
  work needs Marine Cadastre bulk downloads, which is a separate connector.
- No collision-risk or noise modeling. Those are downstream analyses, not tracker
  features.
- No multi-user auth. Single-lab deployment assumed.

## References

O'Hara, P.D., et al. (2022). Automated identification system for ships data as a proxy
for marine vessel related stressors. *Science of the Total Environment*, 865, 160987.
https://doi.org/10.1016/j.scitotenv.2022.160987
