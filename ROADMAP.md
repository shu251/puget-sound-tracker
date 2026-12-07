# Roadmap

Milestones are in build order. Each one ends in a working, demonstrable state — no
milestone leaves the repo in a half-wired condition. Each also ships its tutorial;
a milestone without a tutorial is not done.

---

## M0 — Documentation and scaffolding  *(done bar CI)*

- [x] README, ARCHITECTURE, DATA_SOURCES, ROADMAP, CONTRIBUTING, CODE_OF_CONDUCT
- [x] `DESCRIPTION` + package skeleton
- [ ] `renv` lockfile
- [x] Directory layout per ARCHITECTURE.md
- [x] `.Rbuildignore`
- [ ] GitHub Actions R-CMD-check workflow

**Done when:** `devtools::check()` passes on an empty package.

---

## M1 — NOAA CO-OPS connector  *(code complete)*

Start here, not with AIS. It is a plain REST API with no key, no socket, and
verifiable answers — the right surface to establish the project's testing and
documentation patterns on.

- [x] `get_coops()` — one station × one product × one time window → tibble
- [x] Request chunking against the interval/span limits in DATA_SOURCES.md
- [x] Retry with backoff; polite `Sys.sleep()` between chunked calls
- [x] `get_coops_stations()` against the Metadata API
- [ ] `data-raw/build_station_registry.R` → `inst/extdata/stations.rds`
- [x] testthat suite against committed JSON fixtures (no live calls in CI)
- [x] Tutorial: *Pulling Puget Sound tides with R*

**Done when:** a student can plot 30 days of Seattle water level in five lines.

---

## M2 — Local store  *(code complete, untested against a real store)*

- [x] `store_append()` / `store_read()` over partitioned Parquet via `arrow`
- [x] Date partitioning, schema enforcement, idempotent append (dedupe on
      `mmsi` + `time_utc`)
- [x] Retention and compaction helper
- [ ] Benchmark: decide Parquet vs DuckDB on a realistic week of Puget Sound AIS

**Done when:** a week of CO-OPS data round-trips with a stable schema and
re-running ingestion creates no duplicates.

---

## M3 — AIS connector  *(code complete, never run against the live socket)*

- [x] Websocket client with the 3-second subscribe handshake
- [x] Reconnect with exponential backoff and connection-health logging
- [x] `PositionReport` and `ShipStaticData` parsers → the two documented schemas
- [x] `heading_deg == 511` → `NA`, and the rest of the AIS sentinel recodes
- [x] Long-running ingest script suitable for `launchd`/cron/systemd
- [x] Tutorial: *Streaming live AIS into R*

**Done when:** a 24-hour unattended run survives at least one forced disconnect and
writes a clean day of positions.

---

## M4 — Summarisation layer  *(code complete)*

- [x] Trajectory reconstruction per MMSI, with gap-splitting
- [x] Speed/position sanity filters (implausible SOG, land positions, duplicates)
- [x] Projected density gridding (EPSG:32610)
- [x] Join traffic to tidal phase from M1 — the actual scientific hook
- [x] Coverage-caveat metadata attached to every summary product

**Done when:** a traffic-by-tidal-phase summary for Admiralty Inlet runs end to end.

---

## M5 — Shiny interface  *(code complete, never launched)*

- [x] Leaflet base map, Puget Sound extent
- [x] Live vessel layer with vessel-type styling and click-through detail
- [x] Tide/current panel tied to the selected station
- [x] Time scrubber over the stored window
- [x] Persistent, visible AIS-coverage caveat in the UI
- [x] `bslib` theming, mobile-tolerable layout

**Done when:** the app runs from a cold clone against the local store with no API key.

---

## MV — Verification gate  *(blocking everything below)*

Nothing above has been executed. It was written in an environment with no CRAN
access, so only pure logic was exercised (61 checks, all passing); every line
touching `httr2`, `arrow`, `sf`, `websocket`, or `shiny` is unrun.

- [ ] `renv::restore()` / install dependencies
- [ ] `devtools::document()` — regenerate `man/` and reconcile `NAMESPACE`
- [ ] `devtools::test()` — 60+ tests across three files
- [ ] `devtools::check()` clean
- [ ] One live `get_coops()` call, checked against a published tide table
- [ ] One live `stream_ais(duration = 120)` with a real key
      **PARKED 2026-08-13**: AISStream was in an outage — the websocket
      frontend accepted subscriptions and held connections open while
      delivering no data, on any bounding box. Not a code fault and not an
      account fault. Retry when the service is back; `ais_diagnose()` is the
      tool. The AIS parsers remain unproven against real traffic, which is
      the one genuine gap left in this gate.
- [x] `shiny::runApp("app")` runnable via `use_sample_data()` with no key
- [ ] `shiny::runApp("app")` against a store of **real** data

**Done when:** the above all pass and the roadmap ticks above are earned rather
than asserted.

---

## M6 — Teaching release

- [ ] Quarto tutorial site published via GitHub Pages
- [x] Bundled sample dataset so tutorials run with no key and no network
- [ ] Exercises with solutions for lab onboarding
- [ ] `CITATION.cff`, Zenodo DOI
- [ ] Tag v0.1.0

**Done when:** a new lab member completes the tutorial series unassisted.

---

## Deliberately out of scope

- Historical AIS backfill (needs a Marine Cadastre bulk connector — separate project)
- Flight tracking (dropped from the original brief; the marine side is the science)
- Underwater-noise or collision-risk modeling (downstream analysis, not tracker)
- Multi-tenant hosting or auth
