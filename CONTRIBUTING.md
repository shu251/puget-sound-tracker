# Contributing

This is a lab tool. The contribution bar is not "does it work" — it is "can a new
graduate student read this in a year and change it safely."

## Getting set up

```bash
git clone <repo-url>
cd puget-sound-tracker
```

```r
install.packages("renv")
renv::restore()
devtools::load_all()
devtools::test()
```

## Code style

- **tidyverse throughout.** `dplyr`/`tidyr`/`purrr` over base subsetting; the native
  pipe `|>`; `%in%` over nested `|`.
- **Snake case** for everything: objects, functions, columns, files.
- **Verb-first function names.** `get_coops()`, `parse_position_report()`,
  `summarise_traffic_density()`.
- **No side effects at load.** No `library()` in `R/`; declare in `DESCRIPTION` and
  use `pkg::fun()`. No `setwd()`, no `rm(list = ls())`, ever.
- **Explicit over clever.** A five-line pipe a student can read beats a one-line
  `reduce()` they cannot.
- **80 characters.** Wrap pipes one verb per line.
- Style enforced by `styler::style_pkg()`; lint with `lintr`.

## Documentation

Every exported function needs roxygen2 with:

- `@param` for every argument, including units and allowed values
- `@return` naming the columns of the returned tibble
- `@examples` that run without an API key (use `\dontrun{}` only where a key is
  genuinely required, and provide a cached alternative)
- `@source` linking the upstream API section in `DATA_SOURCES.md`

## Testing

- `testthat` for everything in `R/`.
- **No live API calls in tests.** Record fixtures with `vcr` and commit the cassettes.
- Every bug fix opens with a failing test.
- Parsers get tested against at least one real, ugly captured message — including the
  malformed and sentinel cases (`heading_deg == 511`, missing MMSI, zero-length
  static data).

## Branching and review

- Branch from `main`: `feature/<short-name>`, `fix/<short-name>`,
  `docs/<short-name>`.
- Small, focused PRs. One connector, one bug, one tutorial.
- PR description states: what changed, why, how it was tested, and whether
  `DATA_SOURCES.md` needs updating.
- `devtools::check()` clean before requesting review.

## Commit messages

Imperative, one line, scoped:

```
feat(coops): chunk requests exceeding the 6-minute interval limit
fix(ais): recode heading 511 to NA
docs(tutorials): add tide-pulling walkthrough
```

## Adding a data connector

The full checklist. A connector PR missing any of these will be sent back:

1. **Document the source first.** Add a `DATA_SOURCES.md` section covering endpoint,
   auth, every parameter, request limits, rate limits, license, and known bias. Write
   this before writing code.
2. **One function, one concern.** `get_<source>()` returns a tibble. Fetching,
   parsing, and storing are separate functions.
3. **Declare the schema** in roxygen `@return` and add it to ARCHITECTURE.md.
4. **Handle the limits in the connector**, not in user code — chunking, backoff,
   pagination, and reconnection are the library's job.
5. **Fail loudly and usefully.** `cli::cli_abort()` with the failing request, not a
   bare `stop("error")`. Never return a silently truncated tibble.
6. **Record fixtures** and write tests, including one failure-mode test.
7. **Write the tutorial.** `docs/tutorials/<source>.qmd`, runnable start to finish by
   someone who has never used the API.
8. **State the bias.** If the source systematically misses part of the phenomenon —
   as AIS does — say so in the docs and carry it into any derived product.

## Documenting decisions

Non-obvious architectural choices get a short ADR in `docs/decisions/`, numbered
sequentially: context, decision, consequences. Half a page. The point is that
"why is it done this way" has an answer six months later.

## Scientific claims

Any factual claim about the marine environment, vessel traffic, or data quality —
in code comments, docs, or the UI — needs a peer-reviewed citation with a DOI. Blog
posts and vendor documentation may be cited for API behavior, never for science.
