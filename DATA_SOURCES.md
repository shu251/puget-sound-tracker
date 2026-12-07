---

editor_options: 
  markdown: 
    wrap: 72
---

# Data sources

Two upstream sources at launch. Each connector in `R/` documents its parameters against this file; if the upstream API changes, this file is updated first.

------------------------------------------------------------------------

## 1. AISStream.io — live AIS vessel positions

**Type:** WebSocket, JSON **Endpoint:** `wss://stream.aisstream.io/v0/stream` (secure websocket only; `ws://` is rejected) **Auth:** API key, obtained by GitHub login at <https://aisstream.io/> **Docs:** <https://aisstream.io/documentation>

### Subscribing

A subscription message must be sent within **3 seconds** of connecting or the server closes the socket.

``` json
{
  "APIKey": "<key>",
  "BoundingBoxes": [[[46.9, -123.3], [48.6, -122.2]]],
  "FilterMessageTypes": ["PositionReport", "ShipStaticData"]
}
```

- `APIKey` and `BoundingBoxes` are required.
- `FiltersShipMMSI` (optional) accepts at most 50 MMSI values.
- Coordinates are decimal degrees: latitude −90 to 90, longitude −180 to 180.
- Bounding boxes are `[[lat1, lon1], [lat2, lon2]]` corner pairs.

### Puget Sound bounding box

Working extent, roughly Olympia to the Strait of Juan de Fuca approach:

```         
lat  46.90 to  48.60
lon -123.30 to -122.20
```

This is defined once in `inst/extdata/psound_bbox.json` and imported everywhere — never hard-coded in a connector.

### Message types

24+ AIS message types are relayed. We consume two:

| Type | Contains | Rate |
|------------------------|------------------------|------------------------|
| `PositionReport` | lat, lon, SOG, COG, heading, nav status | seconds to minutes per vessel |
| `ShipStaticData` | name, callsign, IMO, ship type, dimensions, destination | \~every 6 min per vessel |

Each message carries a `MetaData` block (MMSI, ship name, time) alongside the decoded AIS payload.

### Diagnosing a silent stream

A subscription that is accepted but delivers nothing is the characteristic
failure here, and it is not distinguishable from success at the socket level.
Observed behaviour with an inactive key: the socket opens, the subscription is
accepted (the server does **not** close it at the 3-second mark, so the JSON was
valid), the connection is held open indefinitely, and no messages ever arrive.
There is no error frame.

`ais_diagnose()` exists for this. The decisive test is a worldwide box with no
message filter, which should deliver hundreds of messages per second:

```r
ais_diagnose(bbox = ais_bbox_world(), message_types = NULL, duration = 20)
```

Nothing worldwide means the problem is upstream of your client — either the
key or the service itself.

Distinguishing the two matters, and the socket cannot tell you: **a service
outage and an inactive key look identical from here.** On 2026-08-13 this
project hit an AISStream outage in which the websocket frontend kept accepting
subscriptions and holding connections open while no data flowed at all. The
only way to tell them apart is out of band — check the key is listed and active
at <https://aisstream.io/apikeys>, and check the service status (their Discord
is the usual place an outage gets acknowledged) before concluding anything
about your own credentials.

### Limits and caveats

- Maximum **1 subscription update per second**.
- A world-wide subscription requires the client to sustain 300+ messages/second. A Puget Sound box is far below that, but the client must still drain the socket promptly or the server will disconnect it.
- The service is **BETA**: no SLA, no uptime guarantee. The ingestion loop must assume disconnects and reconnect with exponential backoff.
- No commercial licensing terms are published. Treat the feed as research/ non-commercial use and re-check terms before any redistribution of raw messages.

### Scientific caveat — do not skip this

AIS is a biased sample of vessel traffic, not a census. Carriage requirements exempt most recreational and many small commercial vessels. In the Canadian Salish Sea — directly adjacent to and hydrographically continuous with our study area — shore-based camera monitoring at Boundary Pass found **up to 72% of vessel passages were not broadcasting AIS**, rising to 96% in some vessel categories, with strong summer and weekend peaks reflecting recreational traffic (O'Hara et al. 2022). Aerial surveys on the Canadian Pacific coast independently put non-AIS traffic at \~70%, of which 53% were recreational (Serra-Sogas et al. 2021). Coastal Scottish surveys found only 43% of vessels transmitting, varying by season, region, and vessel type (Hague et al. 2025).

Consequence for this project: any density, count, or exposure product must be labeled as AIS-derived, and the UI must state that recreational traffic is systematically underrepresented, especially in summer and on weekends.

------------------------------------------------------------------------

## 2. NOAA CO-OPS — tides, currents, water level, meteorology

**Type:** REST, JSON/CSV/XML **Endpoint:** `https://api.tidesandcurrents.noaa.gov/api/prod/datagetter` **Auth:** none **Docs:** <https://api.tidesandcurrents.noaa.gov/api/prod/> **Metadata API:** <https://api.tidesandcurrents.noaa.gov/mdapi/prod/>

### Parameters

| Parameter | Required | Notes |
|------------------------|------------------------|------------------------|
| `station` | yes | 7-char ID for water level/met (e.g. `9447130`); alphanumeric for currents (e.g. `cb1401`) |
| `product` | yes | see table below |
| `format` | yes | `json` for this project |
| `units` | yes | `metric` throughout |
| `time_zone` | yes | **`gmt` always** — see ARCHITECTURE.md on time handling |
| `datum` | conditional | mandatory for water-level products (`MLLW`, `MHHW`, `MSL`, `NAVD`); not used for air gap |
| date/time | yes | one of: `begin_date`+`end_date`; `begin_date`+`range`; `end_date`+`range`; `date` (`today`/`latest`/`recent`); or `range` (hours back from now) |
| `interval` | optional | `h` (hourly) or minute-based, for predictions and currents |
| `bin` | optional | depth bin, currents only |
| `vel_type` | optional | `speed_dir` or default, current predictions only |
| `application` | optional | identifier string for NOAA's logs — **set this** to `puget-sound-tracker` |

### Products used

- **Water levels:** `water_level`, `predictions`, `hourly_height`, `high_low`
- **Currents:** `currents`, `currents_predictions`, `currents_header`
- **Meteorological (context):** `wind`, `air_pressure`, `water_temperature`

Also available and not currently used: `one_minute_water_level`, `daily_mean`, `daily_max_min`, `monthly_mean`, `air_gap`, `air_temperature`, `conductivity`, `visibility`, `humidity`, `salinity`, `ofs_water_level`.

### Request-length limits

| Data interval | Max span per request |
|---------------|----------------------|
| 1-minute      | 4 days               |
| 6-minute      | 1 month              |
| Hourly        | 1 year               |
| Daily means   | 10 years             |
| Monthly means | 200 years            |

The connector must chunk any longer request and rebind — this belongs in `get_coops()`, not in user code.

### Rate limiting

CO-OPS throttles high-volume single-source querying. Practice: space calls with a sleep, set `application`, and cache aggressively. Backfill loops get a `Sys.sleep(1)` minimum between requests.

### Puget Sound stations of interest

| Station | Name                 | Use                           |
|---------|----------------------|-------------------------------|
| 9447130 | Seattle              | Primary water level reference |
| 9446484 | Tacoma               | South Sound                   |
| 9444900 | Port Townsend        | Admiralty Inlet approach      |
| 9449880 | Friday Harbor        | North, San Juan Islands       |
| 9446807 | Olympia (Budd Inlet) | Far south                     |

**Water level is not meteorology.** A station's metadata may list
"Meteorological" among its products while the `wind` product returns
`No data was found`. Seattle (9447130) does exactly this; Friday Harbor
(9449880) reports wind. Metadata describes what a station is provisioned for,
not what its sensors are returning today — check the product, not the station
listing, before depending on a met series.

Station IDs are verified against the Metadata API at build time by `data-raw/build_station_registry.R` rather than trusted from this table — treat this list as a starting point, not as truth.

------------------------------------------------------------------------


---

## 3. ORCA moorings (NANOOS / UW-APL) — water column

**Type:** ERDDAP **griddap** — not tabledap. The dimensions are
`cast_start_time` and `depth`, and the query syntax is
`variable[(t1):(t2)][(d1):(d2)]`. A tabledap-style query returns 404.

**Endpoint:** `https://erddap.nanoos.org/erddap/griddap/orca_hydro_<station>.csv`
**Auth:** none

**Point Wells** (`orca_hydro_pointwells`, 47.7612, −122.3972) is the relevant
mooring: 17 km NNE of the observer, main basin, no sill between. Compare with
Tacoma — the nearest CO-OPS station reporting water temperature — at 40 km south
and behind a sill.

Variables: `sea_water_temperature`, `sea_water_practical_salinity`,
`mass_concentration_of_chlorophyll_a_in_sea_water`,
`mole_concentration_of_nitrate_in_sea_water`,
`mass_concentration_of_oxygen_in_sea_water`,
`fractional_saturation_of_oxygen_in_sea_water`, `par`, `sea_water_turbidity`.
Profiles 0–100 m on a 0.25 m grid, one or more casts per day.

**Response size is the practical constraint.** The full profile over any useful
span is tens of megabytes and will 413 through a proxy. Constrain `depth`
tightly — `get_orca()` defaults to the top 3 m — and prefer `.csv` over `.json`.

## 4. NDBC WPOW1 (West Point) — weather

**Type:** fixed-width text
**Endpoint:** `https://www.ndbc.noaa.gov/data/realtime2/WPOW1.txt`
**Auth:** none

7 km due east of the observer. Hourly wind direction/speed/gust, air
temperature, pressure. Missing values are the literal string `MM` and must be
recoded — left alone they poison any numeric column.

**Verified absent at this station:** water temperature (`WTMP`) and all wave
fields report `MM` continuously, and there is no precipitation sensor. Sea
temperature comes from ORCA; rain has no source in this stack yet.

## Adding a source

See `CONTRIBUTING.md` § "Adding a data connector". Every new source needs an entry in this file covering: endpoint, auth, parameters, limits, license, and known bias.

## References

Hague, E., et al. (2025). AIS data underrepresents vessel traffic around coastal Scotland. *Marine Policy*, 175, 106719. <https://doi.org/10.1016/j.marpol.2025.106719>

O'Hara, P.D., Serra-Sogas, N., Pearce, K., Smallshaw, L., Canessa, R., & Rosenberger, D. (2022). Automated identification system for ships data as a proxy for marine vessel related stressors. *Science of the Total Environment*, 865, 160987. <https://doi.org/10.1016/j.scitotenv.2022.160987>

Serra-Sogas, N., O'Hara, P.D., Pearce, K., Smallshaw, L., & Canessa, R. (2021). Using aerial surveys to fill gaps in AIS vessel traffic data to inform threat assessments, vessel management and planning. *Marine Policy*, 133, 104765. <https://doi.org/10.1016/j.marpol.2021.104765>

Robards, M.D., et al. (2016). Conservation science and policy applications of the marine vessel Automatic Identification System (AIS) — a review. *Bulletin of Marine Science*, 92(1), 75–103. <https://doi.org/10.5343/bms.2015.1034>
