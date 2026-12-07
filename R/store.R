#' Local append-only Parquet store
#'
#' A thin, opinionated wrapper over `arrow` for keeping ingested time series on
#' disk. Two rules make this safe to run unattended:
#'
#' 1. **Appends are idempotent.** Re-running an ingestion over a window that has
#'    already been written does not create duplicate rows. Every dataset
#'    declares a key, and appends de-duplicate against what is already on disk
#'    for the partitions being touched.
#' 2. **Schemas are enforced on write.** A tibble missing a column, or carrying
#'    a column of the wrong type, is rejected at the door rather than producing
#'    a dataset that reads back inconsistently months later.
#'
#' Data is partitioned by `date_utc` (derived from `time_utc`), which is what
#' nearly every query here filters on.
#'
#' @name store
NULL

# ---- dataset registry --------------------------------------------------------

#' Datasets known to the store
#'
#' Each entry declares the columns, their types, and the key used to
#' de-duplicate on append. Adding a dataset means adding it here first.
#'
#' @return A named list of dataset specifications.
#' @export
#' @examples
#' names(store_datasets())
#' store_datasets()$ais_positions$key
store_datasets <- function() {
  list(
    coops_obs = list(
      key = c("station", "product", "variable", "time_utc"),
      types = c(
        station = "character", product = "character", variable = "character",
        time_utc = "POSIXct", value = "double", units = "character",
        datum = "character", qualifier = "character", flags = "character",
        quality = "character"
      )
    ),
    ais_positions = list(
      key = c("mmsi", "time_utc"),
      types = c(
        mmsi = "character", time_utc = "POSIXct", lat = "double",
        lon = "double", sog_kn = "double", cog_deg = "double",
        heading_deg = "double", nav_status = "integer",
        msg_type = "character", ingested_at = "POSIXct"
      )
    ),
    aircraft_states = list(
      key = c("icao24", "time_utc"),
      types = c(
        icao24 = "character", callsign = "character", time_utc = "POSIXct",
        lat = "double", lon = "double", alt_m = "double",
        on_ground = "logical", velocity_ms = "double", track_deg = "double",
        vertical_rate_ms = "double", squawk = "character",
        category = "integer", ingested_at = "POSIXct"
      )
    ),
    vessel_static = list(
      key = c("mmsi", "time_utc"),
      types = c(
        mmsi = "character", time_utc = "POSIXct", ship_name = "character",
        call_sign = "character", imo = "character", ship_type = "integer",
        length_m = "double", beam_m = "double", draught_m = "double",
        destination = "character", ingested_at = "POSIXct"
      )
    )
  )
}

# ---- paths -------------------------------------------------------------------

#' Root directory of the local store
#'
#' Defaults to `data/store` under the project root. Override with the
#' `PST_STORE_ROOT` environment variable — set it in `.Renviron`, not in code,
#' so the path does not travel in the repository.
#'
#' @return A file path, as a string.
#' @export
#' @examples
#' store_root()
store_root <- function() {
  Sys.getenv("PST_STORE_ROOT", unset = file.path("data", "store"))
}

store_path <- function(dataset, root = store_root()) {
  file.path(root, dataset)
}

# Open a dataset with the partition column typed explicitly.
#
# Hive partition types are inferred from the directory names, and
# "date_utc=2026-08-13" is just as readable as a string. If arrow infers string
# here, then `filter(date_utc >= as.Date(from))` compares a string to a Date:
# depending on the arrow version that either errors or, worse, does a
# lexicographic comparison that happens to look right for ISO dates and is
# wrong the moment anything else is involved. Declaring the schema removes the
# guesswork.
store_open <- function(path) {
  arrow::open_dataset(
    path,
    partitioning = arrow::schema(date_utc = arrow::date32())
  )
}

# ---- validation --------------------------------------------------------------

# Checks a tibble against its declared schema. Returns the data invisibly,
# reordered to the declared column order, or aborts.
store_validate <- function(data, dataset) {
  spec <- store_datasets()[[dataset]]
  if (is.null(spec)) {
    cli::cli_abort(c(
      "Unknown dataset {.val {dataset}}.",
      "i" = "Known datasets: {.val {names(store_datasets())}}.",
      "i" = "Declare new ones in {.fn store_datasets}."
    ))
  }

  expected <- names(spec$types)
  missing <- setdiff(expected, names(data))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "Data does not match the {.val {dataset}} schema.",
      "x" = "Missing column{?s}: {.val {missing}}."
    ))
  }

  extra <- setdiff(names(data), expected)
  if (length(extra) > 0) {
    cli::cli_warn(
      "Dropping column{?s} not in the {.val {dataset}} schema: {.val {extra}}."
    )
  }

  data <- data[, expected, drop = FALSE]

  wrong <- character()
  for (col in expected) {
    want <- spec$types[[col]]
    got <- store_type_of(data[[col]])
    if (!identical(want, got)) {
      wrong <- c(wrong, sprintf("%s: expected %s, got %s", col, want, got))
    }
  }
  if (length(wrong) > 0) {
    cli::cli_abort(c(
      "Column types do not match the {.val {dataset}} schema.",
      stats::setNames(wrong, rep("x", length(wrong))),
      "i" = "Coerce before writing; the store will not guess."
    ))
  }

  invisible(data)
}

# A zero-row tibble with the dataset's declared columns and types.
store_empty <- function(dataset) {
  types <- store_datasets()[[dataset]]$types
  cols <- lapply(types, function(ty) {
    switch(ty,
      character = character(),
      double = numeric(),
      integer = integer(),
      logical = logical(),
      POSIXct = as.POSIXct(character(), tz = "UTC"),
      character()
    )
  })
  names(cols) <- names(types)
  tibble::as_tibble(cols)
}

store_type_of <- function(x) {
  if (inherits(x, "POSIXct")) return("POSIXct")
  if (is.integer(x)) return("integer")
  if (is.double(x)) return("double")
  if (is.character(x)) return("character")
  if (is.logical(x)) return("logical")
  class(x)[1]
}

# ---- write -------------------------------------------------------------------

#' Append data to the local store
#'
#' Validates against the declared schema, drops rows already present (matched on
#' the dataset's key), and writes the remainder as Parquet partitioned by UTC
#' date.
#'
#' @param data A tibble matching the dataset schema. See [store_datasets()].
#' @param dataset Character. One of `names(store_datasets())`.
#' @param root Character. Store root directory. See [store_root()].
#' @param quiet Logical. Suppress the summary message.
#'
#' @return Invisibly, a list with `written` (rows written) and `skipped` (rows
#'   already present).
#' @export
#' @examples
#' \dontrun{
#' tides <- get_coops("9447130", "water_level", range = 24)
#' store_append(tides, "coops_obs")
#'
#' # Running it again writes nothing - appends are idempotent.
#' store_append(tides, "coops_obs")
#' }
store_append <- function(data, dataset, root = store_root(), quiet = FALSE) {
  rlang::check_installed("arrow", "to use the local Parquet store.")

  data <- store_validate(data, dataset)
  if (nrow(data) == 0L) {
    if (!quiet) cli::cli_inform("Nothing to write.")
    return(invisible(list(written = 0L, skipped = 0L)))
  }

  spec <- store_datasets()[[dataset]]
  data$date_utc <- as.Date(data$time_utc, tz = "UTC")

  path <- store_path(dataset, root)
  n_in <- nrow(data)

  # Compare only against the partitions this write touches - reading the whole
  # dataset to de-duplicate a day of data would not scale.
  if (dir.exists(path)) {
    existing <- tryCatch(
      store_open(path) |>
        dplyr::filter(.data$date_utc %in% !!unique(data$date_utc)) |>
        dplyr::select(dplyr::all_of(spec$key)) |>
        dplyr::collect(),
      error = function(e) NULL
    )
    if (!is.null(existing) && nrow(existing) > 0) {
      data <- dplyr::anti_join(data, existing, by = spec$key)
    }
  }

  # Guard against duplicates inside the incoming batch too. Done in base R
  # rather than dplyr::distinct(across(...), .keep_all = TRUE), which is
  # discouraged in dplyr >= 1.1 (pick() is the modern spelling) and whose
  # behaviour has shifted across versions. duplicated() has not changed since
  # R 1.x and needs no tidyselect at all.
  data <- data[!duplicated(data[, spec$key, drop = FALSE]), , drop = FALSE]

  n_out <- nrow(data)
  if (n_out > 0L) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)

    # Every write gets its own file names. arrow's default basename_template is
    # "part-{i}.parquet", so a second append into an existing partition would
    # write part-0.parquet again and, with existing_data_behavior = "overwrite",
    # silently destroy the data already there. A timestamped prefix makes the
    # names unique, which is what actually makes this store append-only.
    stamp <- format(Sys.time(), "%Y%m%dT%H%M%OS3", tz = "UTC")

    arrow::write_dataset(
      data, path,
      partitioning = "date_utc",
      format = "parquet",
      basename_template = paste0(stamp, "-part-{i}.parquet"),
      existing_data_behavior = "overwrite"
    )
  }

  if (!quiet) {
    cli::cli_inform(
      "{.val {dataset}}: wrote {n_out} row{?s}, skipped {n_in - n_out} already present."
    )
  }
  invisible(list(written = n_out, skipped = n_in - n_out))
}

# ---- read --------------------------------------------------------------------

#' Read data back out of the local store
#'
#' Returns a lazy `arrow` dataset by default so you can filter before pulling
#' anything into memory. Set `collect = TRUE` for a tibble.
#'
#' @param dataset Character. One of `names(store_datasets())`.
#' @param from,to Optional `Date` or date-like strings bounding `date_utc`.
#'   Filtering here is cheap — it skips whole partitions.
#' @param root Character. Store root directory.
#' @param collect Logical. Pull into memory as a tibble. Default `TRUE`.
#'
#' @return A tibble, or an `arrow` Dataset if `collect = FALSE`.
#' @export
#' @examples
#' \dontrun{
#' store_read("coops_obs", from = "2026-08-01", to = "2026-08-08")
#'
#' # Lazy, for anything large:
#' store_read("ais_positions", collect = FALSE) |>
#'   dplyr::filter(sog_kn > 20) |>
#'   dplyr::collect()
#' }
store_read <- function(dataset, from = NULL, to = NULL, root = store_root(),
                       collect = TRUE) {
  rlang::check_installed("arrow", "to use the local Parquet store.")

  path <- store_path(dataset, root)

  # Two different situations, deliberately treated differently:
  #   - the directory does not exist: you never wrote this dataset. An error,
  #     because silently returning nothing would let a typo in `dataset` look
  #     like "no data yet".
  #   - the directory exists but holds no files: you wrote it and then pruned
  #     it. Zero rows is the honest answer, and downstream bind_rows() still
  #     works because the schema is intact.
  if (!dir.exists(path)) {
    cli::cli_abort(c(
      "No {.val {dataset}} data in the store.",
      "i" = "Looked in {.path {path}}.",
      "i" = "Set {.envvar PST_STORE_ROOT} if your store lives elsewhere."
    ))
  }

  if (length(list.files(path, pattern = "\\.parquet$", recursive = TRUE)) == 0L) {
    empty <- store_empty(dataset)
    return(if (collect) empty else empty)
  }

  ds <- store_open(path)
  if (!is.null(from)) ds <- dplyr::filter(ds, .data$date_utc >= !!as.Date(from))
  if (!is.null(to)) ds <- dplyr::filter(ds, .data$date_utc <= !!as.Date(to))

  if (collect) tibble::as_tibble(dplyr::collect(ds)) else ds
}

#' What is in the store
#'
#' @param root Character. Store root directory.
#' @return A tibble with one row per dataset: `dataset`, `rows`, `first_day`,
#'   `last_day`, `size_mb`.
#' @export
#' @examples
#' \dontrun{
#' store_summary()
#' }
store_summary <- function(root = store_root()) {
  rlang::check_installed("arrow", "to use the local Parquet store.")

  rows <- lapply(names(store_datasets()), function(ds) {
    path <- store_path(ds, root)
    if (!dir.exists(path)) return(NULL)

    d <- store_open(path)
    days <- sort(unique(dplyr::pull(dplyr::collect(dplyr::select(d, "date_utc")))))
    files <- list.files(path, recursive = TRUE, full.names = TRUE)

    # Count through dplyr rather than Dataset$num_rows: the active binding is
    # not present in older arrow releases, and this works everywhere.
    n_rows <- d |>
      dplyr::summarise(n = dplyr::n()) |>
      dplyr::collect() |>
      dplyr::pull("n")

    tibble::tibble(
      dataset = ds,
      rows = as.numeric(n_rows),
      first_day = if (length(days)) min(days) else as.Date(NA),
      last_day = if (length(days)) max(days) else as.Date(NA),
      size_mb = round(sum(file.size(files)) / 1024^2, 2)
    )
  })

  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out)) {
    cli::cli_inform("The store at {.path {root}} is empty.")
    return(tibble::tibble(
      dataset = character(), rows = numeric(),
      first_day = as.Date(character()), last_day = as.Date(character()),
      size_mb = numeric()
    ))
  }
  tibble::as_tibble(out)
}

#' Drop partitions older than a cutoff
#'
#' AIS accumulates quickly. Call this from the ingestion cron rather than
#' letting the disk fill.
#'
#' @param dataset Character. One of `names(store_datasets())`.
#' @param before Date. Partitions strictly before this date are removed.
#' @param root Character. Store root directory.
#' @param dry_run Logical. If `TRUE` (default), report what would be removed
#'   without removing it.
#' @return Invisibly, a character vector of partition directories affected.
#' @export
#' @examples
#' \dontrun{
#' store_prune("ais_positions", before = Sys.Date() - 90)            # dry run
#' store_prune("ais_positions", before = Sys.Date() - 90, dry_run = FALSE)
#' }
store_prune <- function(dataset, before, root = store_root(), dry_run = TRUE) {
  path <- store_path(dataset, root)
  if (!dir.exists(path)) return(invisible(character()))

  parts <- list.dirs(path, recursive = FALSE, full.names = TRUE)
  dates <- suppressWarnings(as.Date(sub("^date_utc=", "", basename(parts))))
  drop <- parts[!is.na(dates) & dates < as.Date(before)]

  if (length(drop) == 0L) {
    cli::cli_inform("Nothing to prune in {.val {dataset}}.")
    return(invisible(character()))
  }

  if (dry_run) {
    cli::cli_inform(c(
      "Would remove {length(drop)} partition{?s} from {.val {dataset}}.",
      "i" = "Re-run with {.code dry_run = FALSE} to actually delete."
    ))
  } else {
    unlink(drop, recursive = TRUE)
    cli::cli_inform("Removed {length(drop)} partition{?s} from {.val {dataset}}.")
  }
  invisible(drop)
}
