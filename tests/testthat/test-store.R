
# These tests need `arrow` and touch a temporary directory. They are the
# regression suite for the two bugs found on first live run of store_append():
#   1. existing_data_behavior = "overwrite_or_ignore" is not a valid value in
#      the R bindings ("overwrite", "error", "delete_matching" are).
#   2. With arrow's default basename_template, a second append into a partition
#      rewrites part-0.parquet and destroys what was already there.

skip_if_not_installed("arrow")

fake_obs <- function(n = 10, start = "2026-08-13 00:00:00") {
  t0 <- as.POSIXct(start, tz = "UTC")
  tibble::tibble(
    station = "9447130",
    product = "predictions",
    variable = "prediction",
    time_utc = t0 + seq(0, by = 360, length.out = n),
    value = seq_len(n) + 0.5,
    units = "metric",
    datum = "MLLW",
    qualifier = NA_character_,
    flags = NA_character_,
    quality = NA_character_
  )
}

test_that("a first append writes every row", {
  root <- withr::local_tempdir()
  res <- store_append(fake_obs(10), "coops_obs", root = root, quiet = TRUE)

  expect_equal(res$written, 10L)
  expect_equal(res$skipped, 0L)
  expect_equal(nrow(store_read("coops_obs", root = root)), 10L)
})

test_that("re-appending the same data writes nothing", {
  root <- withr::local_tempdir()
  d <- fake_obs(10)

  store_append(d, "coops_obs", root = root, quiet = TRUE)
  res <- store_append(d, "coops_obs", root = root, quiet = TRUE)

  expect_equal(res$written, 0L)
  expect_equal(res$skipped, 10L)
  expect_equal(nrow(store_read("coops_obs", root = root)), 10L)
})

test_that("appending new rows to an existing partition does not destroy it", {
  # The regression test for bug 2. Both batches land on the same UTC date, so
  # they write into the same partition directory.
  root <- withr::local_tempdir()

  store_append(fake_obs(10, "2026-08-13 00:00:00"), "coops_obs",
               root = root, quiet = TRUE)
  store_append(fake_obs(10, "2026-08-13 06:00:00"), "coops_obs",
               root = root, quiet = TRUE)

  out <- store_read("coops_obs", root = root)
  expect_equal(nrow(out), 20L)
  expect_equal(dplyr::n_distinct(out$time_utc), 20L)
})

test_that("a partially overlapping append keeps both old and new rows", {
  root <- withr::local_tempdir()

  store_append(fake_obs(10, "2026-08-13 00:00:00"), "coops_obs",
               root = root, quiet = TRUE)
  # 5 rows overlap, 5 are new
  res <- store_append(fake_obs(15, "2026-08-13 00:00:00"), "coops_obs",
                      root = root, quiet = TRUE)

  expect_equal(res$written, 5L)
  expect_equal(res$skipped, 10L)
  expect_equal(nrow(store_read("coops_obs", root = root)), 15L)
})

test_that("duplicates within a single batch are collapsed", {
  root <- withr::local_tempdir()
  d <- fake_obs(5)
  res <- store_append(rbind(d, d), "coops_obs", root = root, quiet = TRUE)

  expect_equal(res$written, 5L)
  expect_equal(nrow(store_read("coops_obs", root = root)), 5L)
})

test_that("data spanning midnight lands in two partitions", {
  root <- withr::local_tempdir()
  store_append(fake_obs(20, "2026-08-13 23:00:00"), "coops_obs",
               root = root, quiet = TRUE)

  parts <- list.dirs(file.path(root, "coops_obs"), recursive = FALSE)
  expect_equal(length(parts), 2L)
  expect_equal(nrow(store_read("coops_obs", root = root)), 20L)
})

test_that("date filters skip partitions without losing rows", {
  root <- withr::local_tempdir()
  store_append(fake_obs(20, "2026-08-13 23:00:00"), "coops_obs",
               root = root, quiet = TRUE)

  only_14th <- store_read("coops_obs", from = "2026-08-14", root = root)
  expect_true(all(as.Date(only_14th$time_utc) == as.Date("2026-08-14")))
  expect_lt(nrow(only_14th), 20L)
  expect_gt(nrow(only_14th), 0L)
})

test_that("schema violations are rejected before anything is written", {
  root <- withr::local_tempdir()
  bad <- fake_obs(5)
  bad$value <- as.character(bad$value)

  expect_error(store_append(bad, "coops_obs", root = root), "Column types")
  expect_false(dir.exists(file.path(root, "coops_obs")))
})

test_that("a missing column is an error naming the column", {
  root <- withr::local_tempdir()
  bad <- fake_obs(5)
  bad$datum <- NULL

  expect_error(store_append(bad, "coops_obs", root = root), "datum")
})

test_that("an unknown dataset is refused", {
  root <- withr::local_tempdir()
  expect_error(
    store_append(fake_obs(5), "not_a_dataset", root = root),
    "Unknown dataset"
  )
})

test_that("reading a dataset that was never written is a clear error", {
  root <- withr::local_tempdir()
  expect_error(store_read("coops_obs", root = root), "No .* data in the store")
})

test_that("store_summary reports what is there", {
  root <- withr::local_tempdir()
  store_append(fake_obs(10), "coops_obs", root = root, quiet = TRUE)

  s <- store_summary(root = root)
  expect_equal(s$dataset, "coops_obs")
  expect_equal(s$rows, 10)
  expect_equal(s$first_day, as.Date("2026-08-13"))
})

test_that("pruning is a dry run unless told otherwise", {
  root <- withr::local_tempdir()
  store_append(fake_obs(10), "coops_obs", root = root, quiet = TRUE)

  store_prune("coops_obs", before = "2026-09-01", root = root)
  expect_equal(nrow(store_read("coops_obs", root = root)), 10L)

  store_prune("coops_obs", before = "2026-09-01", root = root, dry_run = FALSE)

  # The directory survives, empty. That is a different situation from never
  # having written the dataset, and store_read() distinguishes them: an emptied
  # store reads back as zero rows with the schema intact, so downstream
  # bind_rows() still works.
  out <- store_read("coops_obs", root = root)
  expect_equal(nrow(out), 0L)
  expect_named(out, names(store_datasets()$coops_obs$types))
})

test_that("an emptied store and an absent one are different", {
  root <- withr::local_tempdir()

  # Never written -> error.
  expect_error(store_read("coops_obs", root = root), "No .* data in the store")

  # Written then emptied -> zero rows, no error.
  store_append(fake_obs(10), "coops_obs", root = root, quiet = TRUE)
  store_prune("coops_obs", before = "2026-09-01", root = root, dry_run = FALSE)
  expect_no_error(store_read("coops_obs", root = root))
})
