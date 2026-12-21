context("STAC")

# ------------------------------------------------------------------------------
# Helpers to build local fixtures. These let most of the STAC workflow
# (search -> download -> open -> read) be tested without hitting the network.
# ------------------------------------------------------------------------------

# Write a small parquet file that looks like the STAC continuous/daily files.
# Rows are generated for `range(start_i, end_i)` days beginning 2026-01-01, for
# each of the parameter codes. `value_offset` makes it easy to tell which file
# a row came from.
write_stac_parquet <- function(
  path,
  monitoring_location_id = "USGS-00000001",
  start_i = 0,
  end_i = 5,
  value_offset = 0,
  last_modified = "2026-02-01",
  parameter_codes = c("00060", "00065")
) {
  codes <- paste0("('", parameter_codes, "')", collapse = ", ")

  query <- sprintf(
    "COPY (
       SELECT
         'ts_' || parameter_code AS time_series_id,
         '%s' AS monitoring_location_id,
         parameter_code,
         '00011' AS statistic_id,
         TIMESTAMP '2026-01-01' + INTERVAL (i) DAY AS time,
         CAST(i + %s AS VARCHAR) AS value,
         'ft3/s' AS unit_of_measure,
         'Approved' AS approval_status,
         CAST(NULL AS VARCHAR[]) AS qualifier,
         TIMESTAMP '%s' AS last_modified
       FROM range(%s, %s) t(i), (VALUES %s) p(parameter_code)
     ) TO '%s' (FORMAT PARQUET)",
    monitoring_location_id,
    value_offset,
    last_modified,
    start_i,
    end_i,
    codes,
    normalizePath(path, winslash = "/", mustWork = FALSE)
  )

  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, query)
  invisible(path)
}

# Build a fake STAC "feature" (the same structure search_stac returns).
make_feature <- function(id, collection, hrefs) {
  assets <- lapply(hrefs, function(x) list(href = x))
  list(id = id, collection = collection, assets = assets)
}

# Create fixture parquet files and features for one site. Returns a list with
# the features and a lookup table mapping fake urls to local files.
make_stac_fixture <- function(dir, id = "USGS-00000001") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)

  hist_file <- file.path(dir, paste0("continuous_", id, "_historical.parquet"))
  curr_file <- file.path(dir, paste0("continuous_", id, "_current.parquet"))
  daily_file <- file.path(dir, paste0("daily_", id, "_data.parquet"))

  # Historical has days 0-4, current has days 3-7 (so days 3 and 4 overlap).
  # The newer "current" file has the more recent last_modified.
  write_stac_parquet(
    hist_file,
    id,
    start_i = 0,
    end_i = 5,
    value_offset = 0,
    last_modified = "2026-02-01"
  )
  write_stac_parquet(
    curr_file,
    id,
    start_i = 3,
    end_i = 8,
    value_offset = 100,
    last_modified = "2026-03-01"
  )
  write_stac_parquet(daily_file, id, start_i = 0, end_i = 5)

  lookup <- c(hist_file, curr_file, daily_file)
  names(lookup) <- basename(lookup)

  fake_url <- function(f) paste0("https://example.com/stac-files/", basename(f))

  continuous <- make_feature(
    id,
    "continuous",
    list(historical = fake_url(hist_file), current = fake_url(curr_file))
  )
  daily <- make_feature(id, "daily", list(data = fake_url(daily_file)))

  list(
    continuous = continuous,
    daily = daily,
    lookup = lookup,
    files = list(
      historical = hist_file,
      current = curr_file,
      daily = daily_file
    )
  )
}

# Replace the file download with a copy from the local fixtures.
# `counter` is an environment where the number of "downloads" is tallied.
mock_download <- function(lookup, counter) {
  # Tie the mock to the calling test so it is undone when that test ends
  env <- parent.frame()
  counter$n <- 0
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      counter$n <- counter$n + 1
      url <- sub("\\?.*$", "", req$url)
      file.copy(lookup[[basename(url)]], path, overwrite = TRUE)
      invisible(NULL)
    },
    .package = "httr2",
    .env = env
  )
}

# ------------------------------------------------------------------------------
# search_stac helpers
# ------------------------------------------------------------------------------

test_that("add_in_filter builds equality and IN filters", {
  expect_equal(
    add_in_filter(monitoring_location_id = "USGS-01435000"),
    "monitoring_location_id = 'USGS-01435000'"
  )

  expect_equal(
    add_in_filter(monitoring_location_id = c("USGS-01435000", "USGS-05406360")),
    "monitoring_location_id IN ('USGS-01435000', 'USGS-05406360')"
  )

  expect_equal(
    add_in_filter(state_name = "Wisconsin", site_type = "Stream"),
    c("state_name = 'Wisconsin'", "site_type = 'Stream'")
  )
})

test_that("add_like_filter builds LIKE filters for HUCs", {
  expect_equal(
    add_like_filter(hydrologic_unit_code = "07090002"),
    "hydrologic_unit_code LIKE '07090002%'"
  )

  expect_equal(
    add_like_filter(hydrologic_unit_code = c("0709000203", "0709000204")),
    paste0(
      "hydrologic_unit_code LIKE '0709000203%' OR ",
      "hydrologic_unit_code LIKE '0709000204%'"
    )
  )
})

test_that("add_datetime_filter formats dates and rejects periods", {
  out <- add_datetime_filter(end_datetime = c("2026-01-01", NA))
  expect_equal(names(out), "end_datetime")
  expect_true(grepl("2026-01-01", out[["end_datetime"]]))

  out2 <- add_datetime_filter(
    start_datetime = "2025-01-01",
    end_datetime = "2026-01-01"
  )
  expect_equal(names(out2), c("start_datetime", "end_datetime"))

  expect_error(
    add_datetime_filter(end_datetime = "P7D"),
    "Periods are not supported"
  )
})

test_that("search_stac builds the expected request", {
  captured <- new.env()
  captured$n <- 0

  local_mocked_bindings(
    req_perform_iterative = function(req, ...) {
      captured$n <- captured$n + 1
      captured$url <- req$url
      list(httr2::response_json(body = list(features = list(list(id = "a")))))
    },
    .package = "httr2"
  )

  features <- search_stac(
    monitoring_location_id = "USGS-01435000",
    collections = "daily"
  )

  expect_equal(captured$n, 1)
  expect_length(features, 1)

  url <- utils::URLdecode(captured$url)
  expect_true(grepl("/search", url, fixed = TRUE))
  expect_true(grepl("collections=daily", url, fixed = TRUE))
  expect_true(grepl(
    "monitoring_location_id = 'USGS-01435000'",
    url,
    fixed = TRUE
  ))
  expect_true(grepl("limit=", url, fixed = TRUE))
})

test_that("search_stac handles multiple sites, collections, and HUCs", {
  captured <- new.env()

  local_mocked_bindings(
    req_perform_iterative = function(req, ...) {
      captured$url <- req$url
      list(httr2::response_json(body = list(features = list())))
    },
    .package = "httr2"
  )

  search_stac(
    monitoring_location_id = c("USGS-01435000", "USGS-05406360"),
    collections = c("daily", "continuous")
  )
  url <- utils::URLdecode(captured$url)
  expect_true(grepl("collections=daily,continuous", url, fixed = TRUE))
  expect_true(grepl(
    "monitoring_location_id IN ('USGS-01435000', 'USGS-05406360')",
    url,
    fixed = TRUE
  ))

  search_stac(hydrologic_unit_code = "07090002")
  url <- utils::URLdecode(captured$url)
  expect_true(grepl("hydrologic_unit_code LIKE '07090002%'", url, fixed = TRUE))

  search_stac(
    county_name = "Dane County",
    state_name = "Wisconsin",
    site_type = "Stream",
    end_datetime = c("2026-01-01", NA),
    collections = "daily"
  )
  url <- utils::URLdecode(captured$url)
  expect_true(grepl("county_name = 'Dane County'", url, fixed = TRUE))
  expect_true(grepl("state_name = 'Wisconsin'", url, fixed = TRUE))
  expect_true(grepl("site_type = 'Stream'", url, fixed = TRUE))
  expect_true(grepl("end_datetime=", url, fixed = TRUE))
})

test_that("search_stac chunks long lists of monitoring locations", {
  captured <- new.env()
  captured$n <- 0

  local_mocked_bindings(
    req_perform_iterative = function(req, ...) {
      captured$n <- captured$n + 1
      list(httr2::response_json(
        body = list(features = list(list(id = captured$n)))
      ))
    },
    .package = "httr2"
  )

  features <- search_stac(
    monitoring_location_id = paste0("USGS-0000000", 1:5),
    collections = "daily",
    chunk_size = 2
  )

  # 5 sites in chunks of 2 = 3 requests, with the features combined
  expect_equal(captured$n, 3)
  expect_length(features, 3)
})

test_that("search_stac validates collections and periods", {
  expect_error(search_stac(collections = "not_a_collection"))
  expect_error(
    search_stac(end_datetime = "P7D", collections = "daily"),
    "Periods are not supported"
  )
})

# ------------------------------------------------------------------------------
# download_stac
# ------------------------------------------------------------------------------

test_that("download_stac saves a Hive-partitioned structure", {
  skip_if_not_installed("duckdb")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_hive"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  out_dir <- file.path(tempdir(), "dl_hive")
  dir.create(out_dir, showWarnings = FALSE)

  path <- download_stac(
    features = list(fx$continuous),
    file_directory = out_dir,
    output_returned = "directory",
    download_structure = "hive"
  )

  expect_equal(path, file.path(out_dir, "continuous"))
  partition <- file.path(path, "monitoring_location_id=USGS-00000001")
  expect_true(dir.exists(partition))
  expect_setequal(
    list.files(partition),
    c("historical.parquet", "current.parquet")
  )
  expect_equal(counter$n, 2)

  # Hive is the default structure
  out_dir2 <- file.path(tempdir(), "dl_hive_default")
  dir.create(out_dir2, showWarnings = FALSE)
  path2 <- download_stac(
    features = list(fx$continuous),
    file_directory = out_dir2
  )
  expect_true(dir.exists(file.path(
    path2,
    "monitoring_location_id=USGS-00000001"
  )))
})

test_that("download_stac saves a collection folder structure", {
  skip_if_not_installed("duckdb")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_flat"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  out_dir <- file.path(tempdir(), "dl_flat")
  dir.create(out_dir, showWarnings = FALSE)

  files <- download_stac(
    features = list(fx$continuous),
    file_directory = out_dir,
    output_returned = "files",
    download_structure = "collection_folder"
  )

  expect_setequal(
    basename(files),
    c(
      "historical_USGS-00000001.parquet",
      "current_USGS-00000001.parquet"
    )
  )
  expect_true(all(file.exists(files)))
  # No monitoring_location_id= folders
  expect_false(any(grepl("monitoring_location_id=", list.dirs(out_dir))))
  expect_equal(
    normalizePath(unique(dirname(files))),
    normalizePath(file.path(out_dir, "continuous"))
  )
})

test_that("download_stac handles multiple collections", {
  skip_if_not_installed("duckdb")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_multi"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  out_dir <- file.path(tempdir(), "dl_multi")
  dir.create(out_dir, showWarnings = FALSE)

  path <- download_stac(
    features = list(fx$continuous, fx$daily),
    file_directory = out_dir
  )

  expect_setequal(
    basename(path),
    c("continuous", "daily")
  )
  expect_true(file.exists(file.path(
    out_dir,
    "daily",
    "monitoring_location_id=USGS-00000001",
    "data.parquet"
  )))
})

test_that("download_stac respects overwrite and showWarnings", {
  skip_if_not_installed("duckdb")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_overwrite"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  out_dir <- file.path(tempdir(), "dl_overwrite")
  dir.create(out_dir, showWarnings = FALSE)

  download_stac(features = list(fx$continuous), file_directory = out_dir)
  expect_equal(counter$n, 2)

  # The folder already exists now, so a warning is expected:
  expect_warning(
    download_stac(
      features = list(fx$continuous),
      file_directory = out_dir,
      overwrite = FALSE
    ),
    "Files already exist"
  )
  # overwrite = FALSE: nothing new downloaded
  expect_equal(counter$n, 2)

  # overwrite = TRUE (the default) downloads again
  download_stac(
    features = list(fx$continuous),
    file_directory = out_dir,
    showWarnings = FALSE
  )
  expect_equal(counter$n, 4)
})

test_that("download_stac can update just the 'current' continuous asset", {
  skip_if_not_installed("duckdb")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_current"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  out_dir <- file.path(tempdir(), "dl_current")
  dir.create(out_dir, showWarnings = FALSE)

  download_stac(features = list(fx$continuous), file_directory = out_dir)
  expect_equal(counter$n, 2)

  features_current <- lapply(list(fx$continuous), function(f) {
    keep <- intersect("current", names(f[["assets"]]))
    f[["assets"]] <- f[["assets"]][keep]
    f
  })

  files <- download_stac(
    features = features_current,
    file_directory = out_dir,
    output_returned = "files",
    showWarnings = FALSE
  )

  expect_equal(counter$n, 3)
  expect_equal(basename(files), "current.parquet")
})

test_that("download_stac validates its arguments", {
  fx <- make_stac_fixture(file.path(tempdir(), "fx_args"))

  expect_error(
    download_stac(
      features = list(fx$continuous),
      file_directory = tempdir(),
      output_returned = "nope"
    )
  )
  expect_error(
    download_stac(
      features = list(fx$continuous),
      file_directory = tempdir(),
      download_structure = "nope"
    )
  )
})

# ------------------------------------------------------------------------------
# open_stac_parquet, count_data, initial_connection
# ------------------------------------------------------------------------------

test_that("initial_connection returns a usable DuckDB connection", {
  skip_if_not_installed("duckdb")

  # Don't try to install httpfs/add a secret in this test
  old_token <- Sys.getenv("STAC_USGS_PAT", unset = NA)
  Sys.unsetenv("STAC_USGS_PAT")
  on.exit(
    {
      if (!is.na(old_token)) Sys.setenv(STAC_USGS_PAT = old_token)
    },
    add = TRUE
  )

  con <- initial_connection()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  expect_true(DBI::dbIsValid(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT 1 AS x")$x, 1)
})

test_that("open_stac_parquet opens features and local folders lazily", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_open"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  # Features pointing at local files (like the cloud workflow, but offline)
  local_features <- list(make_feature(
    "USGS-00000001",
    "continuous",
    list(
      historical = fx$files$historical,
      current = fx$files$current
    )
  ))

  old_token <- Sys.getenv("STAC_USGS_PAT", unset = NA)
  Sys.unsetenv("STAC_USGS_PAT")
  on.exit(
    {
      if (!is.na(old_token)) Sys.setenv(STAC_USGS_PAT = old_token)
    },
    add = TRUE
  )

  con <- initial_connection()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tbl_features <- open_stac_parquet(features = local_features, con = con)
  expect_s3_class(tbl_features, "tbl_lazy")

  # 2 files * 5 days * 2 parameter codes
  expect_equal(
    dplyr::collect(dplyr::count(tbl_features))$n,
    20
  )

  # Open the downloaded local files:
  out_dir <- file.path(tempdir(), "dl_open")
  dir.create(out_dir, showWarnings = FALSE)
  local_path <- download_stac(
    features = list(fx$continuous),
    file_directory = out_dir
  )

  tbl_local <- open_stac_parquet(features = local_path, con = con)
  expect_s3_class(tbl_local, "tbl_lazy")
  expect_true(all(
    c("time_series_id", "monitoring_location_id", "time", "value") %in%
      dplyr::tbl_vars(tbl_local)
  ))

  summary_df <- tbl_local |>
    dplyr::mutate(value = as.numeric(value)) |>
    dplyr::summarize(
      n_obs = dplyr::n(),
      max_val = max(value, na.rm = TRUE),
      .by = c(monitoring_location_id, parameter_code)
    ) |>
    dplyr::arrange(parameter_code) |>
    dplyr::collect()

  expect_equal(nrow(summary_df), 2)
  expect_equal(summary_df$parameter_code, c("00060", "00065"))
  expect_equal(summary_df$n_obs, c(10, 10))
  expect_equal(summary_df$max_val, c(107, 107))

  # Hive-partitioned download can be filtered by monitoring_location_id
  filtered <- tbl_local |>
    dplyr::filter(monitoring_location_id == "USGS-00000001") |>
    dplyr::collect()
  expect_equal(nrow(filtered), 20)

  expect_error(
    open_stac_parquet(features = "folder/does/not/exist", con = con),
    "Unknown features"
  )
})

test_that("count_data counts rows without loading the data", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_count"))
  counter <- new.env()
  mock_download(fx$lookup, counter)

  old_token <- Sys.getenv("STAC_USGS_PAT", unset = NA)
  Sys.unsetenv("STAC_USGS_PAT")
  on.exit(
    {
      if (!is.na(old_token)) Sys.setenv(STAC_USGS_PAT = old_token)
    },
    add = TRUE
  )

  con <- initial_connection()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  local_features <- list(make_feature(
    "USGS-00000001",
    "continuous",
    list(
      historical = fx$files$historical,
      current = fx$files$current
    )
  ))

  n_features <- count_data(features = local_features, con = con) |>
    dplyr::collect()
  expect_equal(as.numeric(n_features$total_rows), 20)

  out_dir <- file.path(tempdir(), "dl_count")
  dir.create(out_dir, showWarnings = FALSE)
  local_path <- download_stac(
    features = list(fx$continuous),
    file_directory = out_dir
  )

  n_local <- count_data(features = local_path, con = con) |>
    dplyr::collect()
  expect_equal(as.numeric(n_local$total_rows), 20)

  expect_error(
    count_data(features = "folder/does/not/exist", con = con),
    "Unknown features"
  )
})

test_that("get_all_hrefs finds nested hrefs", {
  assets <- list(
    list(
      historical = list(href = "a.parquet", type = "parquet"),
      current = list(href = "b.parquet", type = "parquet")
    ),
    list(data = list(href = "c.parquet"))
  )
  expect_setequal(
    get_all_hrefs(assets),
    c("a.parquet", "b.parquet", "c.parquet")
  )
  expect_null(get_all_hrefs("not a list"))
})

# ------------------------------------------------------------------------------
# fix_continuous_overlap
# ------------------------------------------------------------------------------

test_that("fix_continuous_overlap keeps the most recent last_modified", {
  df <- data.frame(
    time_series_id = "a",
    time = as.POSIXct(
      c(
        "2026-01-01",
        "2026-01-02",
        "2026-01-03",
        "2026-01-03",
        "2026-01-04"
      ),
      tz = "UTC"
    ),
    last_modified = as.POSIXct(
      c(
        "2026-02-01",
        "2026-02-01",
        "2026-02-01",
        "2026-03-01",
        "2026-03-01"
      ),
      tz = "UTC"
    ),
    value = 1:5
  )

  out <- fix_continuous_overlap(df)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 4)
  # The duplicated time (row 3 vs row 4) keeps the newer record (value 4)
  expect_equal(out$value[out$time == as.POSIXct("2026-01-03", tz = "UTC")], 4)
  expect_equal(out$value, c(1, 2, 4, 5))
})

test_that("fix_continuous_overlap leaves data without duplicates alone", {
  df <- data.frame(
    time_series_id = c("a", "a", "b"),
    time = as.POSIXct(c("2026-01-01", "2026-01-02", "2026-01-01"), tz = "UTC"),
    last_modified = as.POSIXct("2026-02-01", tz = "UTC"),
    value = 1:3
  )

  expect_identical(fix_continuous_overlap(df), df)
})

test_that("fix_continuous_overlap only dedupes within a time_series_id", {
  df <- data.frame(
    time_series_id = c("a", "b"),
    time = as.POSIXct("2026-01-01", tz = "UTC"),
    last_modified = as.POSIXct("2026-02-01", tz = "UTC"),
    value = 1:2
  )

  expect_equal(nrow(fix_continuous_overlap(df)), 2)
})

test_that("fix_continuous_overlap returns a data.table for data.table input", {
  dt <- data.table::data.table(
    time_series_id = "a",
    time = as.POSIXct(c("2026-01-01", "2026-01-01"), tz = "UTC"),
    last_modified = as.POSIXct(c("2026-02-01", "2026-03-01"), tz = "UTC"),
    value = 1:2
  )

  out <- fix_continuous_overlap(dt)
  expect_true(data.table::is.data.table(out))
  expect_equal(nrow(out), 1)
  expect_equal(out$value, 2)
})

# ------------------------------------------------------------------------------
# read_waterdata_continuous_bulk, read_waterdata_daily_bulk
# ------------------------------------------------------------------------------

# Mock the pieces that need the network, and point the STAC "search" at the
# local fixture files.
mock_stac_search <- function(features) {
  # Tie the mock to the calling test so it is undone when that test ends
  env <- parent.frame()
  searched <- new.env()
  searched$args <- NULL

  local_mocked_bindings(
    search_stac = function(...) {
      searched$args <- list(...)
      features
    },
    # Used when the arguments need a metadata lookup, which is another request
    add_non_stac_search = function(
      monitoring_location_id = NA_character_,
      collection = NA_character_,
      site_limits = 1000,
      ...
    ) {
      list(
        monitoring_location_id = monitoring_location_id,
        collections = collection,
        limit = site_limits,
        chunk_size = 50
      )
    },
    log_stac_limit = function() invisible(NULL),
    .env = env
  )

  searched
}

local_features_for <- function(fx, collection) {
  if (collection == "continuous") {
    list(make_feature(
      "USGS-00000001",
      "continuous",
      list(
        historical = fx$files$historical,
        current = fx$files$current
      )
    ))
  } else {
    list(make_feature(
      "USGS-00000001",
      "daily",
      list(data = fx$files$daily)
    ))
  }
}

test_that("read_waterdata_continuous_bulk returns period of record data", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_bulk_cont"))
  searched <- mock_stac_search(local_features_for(fx, "continuous"))

  df <- read_waterdata_continuous_bulk(
    monitoring_location_id = "USGS-00000001"
  )

  expect_equal(searched$args$monitoring_location_id, "USGS-00000001")
  expect_equal(searched$args$collections, "continuous")

  expect_s3_class(df, "data.frame")
  expect_true(all(
    c(
      "time_series_id",
      "monitoring_location_id",
      "parameter_code",
      "time",
      "value",
      "approval_status",
      "qualifier",
      "last_modified"
    ) %in%
      names(df)
  ))
  expect_true(is.numeric(df$value))
  expect_true(is.character(df$qualifier))

  # historical (days 0-4) + current (days 3-7), overlapping days are dropped:
  # 8 unique days * 2 parameter codes
  expect_equal(nrow(df), 16)
  expect_false(any(duplicated(df[, c("time_series_id", "time")])))

  # The overlapping days come from the "current" file (more recent last_modified)
  overlap <- df[
    df$parameter_code == "00060" &
      as.Date(df$time) %in% as.Date(c("2026-01-04", "2026-01-05")),
  ]
  expect_equal(sort(overlap$value), c(103, 104))
})

test_that("read_waterdata_continuous_bulk filters on parameter_code and time", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_bulk_cont_filter"))
  mock_stac_search(local_features_for(fx, "continuous"))

  df_pcode <- read_waterdata_continuous_bulk(
    monitoring_location_id = "USGS-00000001",
    parameter_code = "00060"
  )
  expect_equal(unique(df_pcode$parameter_code), "00060")
  expect_equal(nrow(df_pcode), 8)

  df_both <- read_waterdata_continuous_bulk(
    monitoring_location_id = "USGS-00000001",
    parameter_code = c("00060", "00065")
  )
  expect_setequal(unique(df_both$parameter_code), c("00060", "00065"))

  # The fixture data covers 2026-01-01 through 2026-01-08, so the start
  # date has to fall inside that range for the filter to drop anything.
  start <- c("2026-01-04", NA)

  df_time <- read_waterdata_continuous_bulk(
    monitoring_location_id = "USGS-00000001",
    parameter_code = "00060",
    time = start
  )
  expect_true(all(df_time$time >= as.POSIXct(start[1], tz = "UTC")))
  # Days 2026-01-04 through 2026-01-08:
  expect_equal(nrow(df_time), 5)

  df_end <- read_waterdata_continuous_bulk(
    monitoring_location_id = "USGS-00000001",
    parameter_code = "00060",
    time = c(NA, "2026-01-02")
  )
  expect_equal(nrow(df_end), 2)
})

test_that("read_waterdata_daily_bulk returns period of record data", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_bulk_daily"))
  searched <- mock_stac_search(local_features_for(fx, "daily"))

  df <- read_waterdata_daily_bulk(
    monitoring_location_id = "USGS-00000001"
  )

  expect_equal(searched$args$collections, "daily")
  expect_equal(nrow(df), 10)
  expect_true(is.numeric(df$value))

  df_filtered <- read_waterdata_daily_bulk(
    monitoring_location_id = "USGS-00000001",
    parameter_code = "00065",
    time = c("2026-01-03", NA),
    approval_status = "Approved"
  )
  expect_equal(unique(df_filtered$parameter_code), "00065")
  expect_true(all(df_filtered$time >= as.Date("2026-01-03")))
  expect_equal(nrow(df_filtered), 3)
})

test_that("por functions enforce site_limits and memory_MB_limit", {
  skip_if_not_installed("duckdb")

  # Both of these checks happen before any data are requested
  expect_error(
    read_waterdata_continuous_bulk(
      monitoring_location_id = c("USGS-01", "USGS-02", "USGS-03"),
      site_limits = 2
    ),
    "exceed site_limits"
  )
  expect_error(
    read_waterdata_daily_bulk(
      monitoring_location_id = c("USGS-01", "USGS-02", "USGS-03"),
      site_limits = 2
    ),
    "exceed site_limits"
  )

  expect_error(
    check_memory(1e9, memory_MB_limit = 1, ncol = 10),
    "memory_MB_limit"
  )
  expect_silent(check_memory(10, memory_MB_limit = 1000, ncol = 10))

  expect_error(
    read_waterdata_daily_bulk(
      monitoring_location_id = "USGS-01",
      not_an_argument = TRUE
    )
  )
})

test_that("get_stac_data checks memory when there are many features", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")

  fx <- make_stac_fixture(file.path(tempdir(), "fx_memory"))

  # More than 10 continuous features triggers the memory check
  many_features <- rep(local_features_for(fx, "continuous"), 11)
  mock_stac_search(many_features)

  expect_error(
    suppressMessages(
      read_waterdata_continuous_bulk(
        monitoring_location_id = "USGS-00000001",
        memory_MB_limit = 0.0001
      )
    ),
    "memory_MB_limit"
  )
})

test_that("split_stac_args separates STAC and non-STAC arguments", {
  args <- list(
    monitoring_location_id = "USGS-01435000",
    county_name = NA_character_,
    state_name = "Wisconsin",
    site_type = NA_character_,
    bbox = NA,
    hydrologic_unit_code = NA_character_,
    site_type_code = NA_character_,
    parameter_code = "00060",
    time_series_id = NA_character_,
    time = NA_character_,
    approval_status = NA_character_,
    statistic_id = NA_character_
  )

  out <- split_stac_args(args, collections = "daily")

  expect_equal(names(out), c("non_stac_args", "stac_args"))
  expect_equal(out$stac_args$monitoring_location_id, "USGS-01435000")
  expect_equal(out$stac_args$state_name, "Wisconsin")
  expect_equal(out$stac_args$collections, "daily")
  expect_equal(out$non_stac_args$parameter_code, "00060")
  expect_true(is.na(out$non_stac_args$time_series_id))
})

# ------------------------------------------------------------------------------
# Live tests of the examples (these hit the STAC service)
# ------------------------------------------------------------------------------

test_that("search_stac live examples work", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  skip_if_offline()

  monitoring_location_id <- c("USGS-01435000", "USGS-05406360")

  features_2_sites <- search_stac(
    monitoring_location_id = monitoring_location_id,
    collections = c("daily", "continuous")
  )

  expect_true(length(features_2_sites) >= 2)
  expect_setequal(
    unique(sapply(features_2_sites, function(x) x[["collection"]])),
    c("daily", "continuous")
  )
  expect_true(all(sapply(features_2_sites, function(x) {
    x[["properties"]][["monitoring_location_id"]] %in% monitoring_location_id
  })))
  expect_true(all(sapply(features_2_sites, function(x) {
    length(x[["assets"]]) >= 1
  })))

  features_county <- search_stac(
    county_name = "Dane County",
    state_name = "Wisconsin",
    site_type = "Stream",
    end_datetime = c("2026-01-01", NA),
    collections = "daily"
  )
  expect_true(length(features_county) > 1)
  expect_equal(
    unique(sapply(features_county, function(x) {
      x[["properties"]][["county_name"]]
    })),
    "Dane County"
  )

  # HUCs return all HUCs that start with the entered value
  features_huc <- search_stac(hydrologic_unit_code = "07090002")
  hucs <- unlist(unique(sapply(features_huc, function(x) {
    x[["properties"]]["hydrologic_unit_code"]
  })))
  expect_true(length(hucs) >= 1)
  expect_true(all(startsWith(hucs, "07090002")))
})

test_that("search -> download -> open live workflow works", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("dbplyr")

  monitoring_location_id <- c("USGS-01435000", "USGS-05406360")

  features <- search_stac(
    monitoring_location_id = monitoring_location_id,
    collections = "daily"
  )

  # Hive-partitioned
  hive_dir <- file.path(tempdir(), "live_hive")
  dir.create(hive_dir, showWarnings = FALSE)
  hive_path <- download_stac(
    features = features,
    file_directory = hive_dir,
    output_returned = "directory",
    download_structure = "hive"
  )
  expect_equal(hive_path, file.path(hive_dir, "daily"))
  expect_true(all(
    paste0("monitoring_location_id=", monitoring_location_id) %in%
      list.files(hive_path)
  ))

  # Collection folder
  flat_dir <- file.path(tempdir(), "live_flat")
  dir.create(flat_dir, showWarnings = FALSE)
  flat_files <- download_stac(
    features = features,
    file_directory = flat_dir,
    output_returned = "files",
    download_structure = "collection_folder"
  )
  expect_true(all(file.exists(flat_files)))
  expect_true(all(grepl("\\.parquet$", flat_files)))

  con <- initial_connection()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # Lazy table on the cloud files
  cloud_tbl <- open_stac_parquet(features = features, con = con)
  expect_s3_class(cloud_tbl, "tbl_lazy")

  # Lazy table on the local files
  local_tbl <- open_stac_parquet(features = hive_path, con = con)
  expect_s3_class(local_tbl, "tbl_lazy")

  local_sites <- local_tbl |>
    dplyr::distinct(monitoring_location_id) |>
    dplyr::collect()
  expect_setequal(local_sites$monitoring_location_id, monitoring_location_id)

  # The local and cloud data should have the same number of rows
  n_cloud <- count_data(features = features, con = con) |> dplyr::collect()
  n_local <- count_data(features = hive_path, con = con) |> dplyr::collect()
  expect_equal(
    as.numeric(n_cloud$total_rows),
    as.numeric(n_local$total_rows)
  )
})

test_that("read_waterdata_daily_bulk live examples work", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("dbplyr")

  df <- read_waterdata_daily_bulk(
    monitoring_location_id = c("USGS-01435000", "USGS-05406360"),
    parameter_code = c("00060", "00065"),
    time = c("2020-01-01", NA),
    approval_status = "Approved"
  )

  expect_true(nrow(df) > 0)
  expect_true(all(df$parameter_code %in% c("00060", "00065")))
  expect_true(all(df$approval_status == "Approved"))
  expect_true(all(df$time >= as.Date("2020-01-01")))
  expect_true(is.numeric(df$value))
})

test_that("read_waterdata_continuous_bulk live examples work", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("dbplyr")

  df <- read_waterdata_continuous_bulk(
    monitoring_location_id = c("USGS-01435000", "USGS-05406360"),
    parameter_code = c("00060", "00065"),
    time = c("2025-01-01", NA)
  )

  expect_true(nrow(df) > 0)
  expect_true(all(df$parameter_code %in% c("00060", "00065")))
  expect_true(all(df$time >= as.Date("2025-01-01")))
  expect_false(any(duplicated(df[, c("time_series_id", "time")])))
  expect_true(is.numeric(df$value))
})

test_that("log_stac_limit runs", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  skip_if_offline()

  expect_no_error(log_stac_limit())
})

# ------------------------------------------------------------------------------
# add_api_token(): STAC key selection (offline)
# ------------------------------------------------------------------------------

stac_key <- function(stac = "", api = "") {
  old <- Sys.getenv(c("STAC_USGS_PAT", "API_USGS_PAT"), unset = NA)
  on.exit({
    for (nm in names(old)) {
      if (is.na(old[[nm]])) {
        Sys.unsetenv(nm)
      } else {
        do.call(Sys.setenv, as.list(old[nm]))
      }
    }
  })
  Sys.setenv(STAC_USGS_PAT = stac, API_USGS_PAT = api)
  req <- add_api_token(httr2::request("https://example.com"), token = "STAC")
  unname(unlist(httr2::req_get_headers(req, redacted = "reveal")["X-Api-Key"]))
}

test_that("STAC token prefers STAC_USGS_PAT", {
  expect_equal(stac_key(stac = "stac-key", api = "api-key"), "stac-key")
})

test_that("STAC token falls back to API_USGS_PAT", {
  expect_equal(stac_key(stac = "", api = "api-key"), "api-key")
})

test_that("STAC token sends no key when neither is set", {
  expect_null(stac_key(stac = "", api = ""))
})
