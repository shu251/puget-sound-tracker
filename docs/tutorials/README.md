# Tutorials

Student-facing walkthroughs. Each one is a Quarto document that runs start to finish
on a machine with the package installed — no prior knowledge of the upstream API
assumed, and no API key required except where explicitly noted.

## Planned

| File | Topic | Milestone | Status |
|---|---|---|---|
| `01-tides.qmd` | Pulling Puget Sound tides and water level from NOAA CO-OPS | M1 | **draft** |
| `02-storage.qmd` | Storing time series locally with Parquet | M2 | **draft** |
| `03-ais-stream.qmd` | Streaming live AIS vessel positions into R | M3 | **draft** |
| `04-trajectories.qmd` | From position pings to vessel tracks | M4 | not started |
| `05-traffic-tides.qmd` | Joining vessel traffic to tidal phase | M4 | **draft** |
| `06-shiny.qmd` | Building the live map | M5 | not started |

## Running them without a key

Every tutorial except 03 runs on the bundled synthetic sample data:

```r
use_sample_data()
```

Tutorial 03 streams live AIS and needs an AISStream key. The rest work offline.

## Writing a tutorial

Each tutorial follows the same shape:

1. **What you will be able to do** — one sentence, concrete.
2. **What you need** — packages, keys, prior tutorials.
3. **The smallest working example** — runnable in under ten lines, in the first
   screenful. Reward before explanation.
4. **What just happened** — unpack the example, one concept at a time.
5. **Doing it for real** — the messy version: errors, rate limits, missing data.
6. **Try it yourself** — two or three exercises, solutions collapsed at the bottom.

Rules:

- Show output. A tutorial where the reader cannot tell whether their result is right
  is not a tutorial.
- Use real Puget Sound data, real station IDs, real MMSIs. Toy data teaches toy
  habits.
- Every dataset used must either ship with the package or be fetchable in the
  tutorial itself.
- Explain the caveat where it bites. The AIS coverage bias belongs in the AIS
  tutorial, not just in `DATA_SOURCES.md`.
- Prefer `|>` and tidyverse verbs; the reader is learning the lab's dialect, not
  just this package.
