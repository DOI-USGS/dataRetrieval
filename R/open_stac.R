#' Create a lazy-tibble from STAC parquet files
#'
#' @param features return from search_stac
#' @param con Connection
#'
#' @export
#' @examplesIf is_dataRetrieval_user()
#'
#' \donttest{
#'
#' monitoring_location_id <- c("USGS-01435000", "USGS-05406360")
#'
#' features <- search_stac(
#'     monitoring_location_id = monitoring_location_id,
#'     collections = c("continuous"))
#'
#' ###################################################
#' # No download, no load: Returns lazy table
#' # con_1 <- initial_connection()
#' # data_tbl <- open_stac_parquet(features = features,
#' #                       con = con_1)
#' # head(data_tbl)
#' # dplyr::count(data_tbl)
#'
#' # summarize_data <- data_tbl |>
#' #    dplyr::mutate(value = as.numeric(value)) |>
#' #    dplyr::summarize(count = dplyr::n(),
#' #                     start = min(time, na.rm = TRUE),
#' #                     end = max(time, na.rm = TRUE),
#' #                     max_val = max(value, na.rm = TRUE),
#' #                     .by = c(time_series_id,
#' #                             monitoring_location_id,
#' #                             parameter_code)) |>
#' #    dplyr::collect()
#' #
#' # summarize_data
#' # log_limit("STAC")
#' # DBI::dbDisconnect(con_1)
#'
#' #########################################################
#' # Download data locally, no load: Returns lazy table
#' raw_data_store <- file.path(tempdir(), "test_1")
#' dir.create(raw_data_store, showWarnings = FALSE)
#'
#' local_path <- download_stac(
#'   features = features,
#'   file_directory = raw_data_store)
#'
#' # con_2 <- initial_connection()
#' #
#' # data_tbl <- open_stac(features = local_path,
#' #                       con = con_2)
#' # head(data_tbl)
#' # log_stac_limit()
#' #
#' # DBI::dbDisconnect(con_2)
#' # log_limit("STAC")
#'
#' }
open_stac_parquet <- function(
  con,
  features
) {
  if (is.list(features)) {
    assets <- sapply(features, function(x) x[["assets"]])
    urls <- get_all_hrefs(assets)
    path_to_data <- dplyr::sql(sprintf(
      "SELECT * FROM read_parquet([%s], union_by_name = true)",
      paste(sprintf("'%s'", urls), collapse = ", ")
    ))
  } else {
    # Check if files exist
    if (all(file.exists(features))) {
      if (length(features) > 1) {
        path_to_data <- dplyr::sql(sprintf(
          "SELECT * FROM read_parquet([%s], union_by_name = true)",
          paste(sprintf("'%s'", features), collapse = ", ")
        ))
      } else {
        path_to_data <- dplyr::sql(sprintf(
          "SELECT * FROM read_parquet('%s/**/*.parquet')",
          features
        ))
      }
    } else {
      stop("Unknown features.")
    }
  }

  data_con <- dplyr::tbl(con, path_to_data)

  return(data_con)
}


#' Get a count of rows to be returned
#'
#' @param features return from search_stac
#' @param con Connection
#'
#' @export
#' @examplesIf is_dataRetrieval_user()
#'
#' \donttest{
#'
#' monitoring_location_id <- c("USGS-01435000", "USGS-05406360")
#'
#' features <- search_stac(
#'     monitoring_location_id = monitoring_location_id,
#'     collections = c("continuous"))
#'
#' ###################################################
#' # No download, no load: Returns lazy table
#' # con_1 <- initial_connection()
#' # data_tbl <- count_data(features = features,
#' #                       con = con_1)
#' # data_tbl |> dplyr::collect()
#' # log_stac_limit()
#' # DBI::dbDisconnect(con_1)
#'
#' #########################################################
#' # Download data locally, no load: Returns lazy table
#' # raw_data_store <- file.path(tempdir(), "test_1")
#' # dir.create(raw_data_store, showWarnings = FALSE)
#' #
#' # local_path <- download_stac(
#' #   features = features,
#' #   file_directory = raw_data_store)
#' #
#' # con_2 <- initial_connection()
#' #
#' # data_tbl <- count_data(features = local_path,
#' #                       con = con_2)
#' # data_tbl
#' # DBI::dbDisconnect(con_2)
#'
#'
#' }
count_data <- function(con, features) {
  if (is.list(features)) {
    assets <- sapply(features, function(x) x[["assets"]])
    urls <- get_all_hrefs(assets)
    path_to_data <- dplyr::sql(sprintf(
      "SELECT 
      SUM(num_rows) AS total_rows
      FROM parquet_file_metadata([%s])",
      paste(sprintf("'%s'", urls), collapse = ", ")
    ))
  } else {
    # Check if files exist
    if (file.exists(features)) {
      path_to_data <- dplyr::sql(sprintf(
        "SELECT
        SUM(num_rows) AS total_rows
        FROM parquet_file_metadata('%s/**/*.parquet')",
        features
      ))
    } else {
      stop("Unknown features.")
    }
  }

  data_con <- dplyr::tbl(con, path_to_data)

  return(data_con)
}


clean_stac_cols <- function(x) {
  if ("value" %in% names(x)) {
    x$value <- as.numeric(x$value)
  }

  if ("qualifier" %in% names(x)) {
    x$qualifier <- as.character(x$qualifier)
    x$qualifier[x$qualifier == "NULL"] <- NA_character_
  }
  return(x)
}


get_all_hrefs <- function(x) {
  # Base case: if it's not a list, it can't contain an href key
  if (!is.list(x)) {
    return(NULL)
  }

  current_href <- x[["href"]]

  # Recursively get hrefs from all sub-lists
  sub_hrefs <- lapply(x, get_all_hrefs)

  # Combine current level with deeper levels and remove NULLs
  unlist(c(current_href, sub_hrefs), use.names = FALSE)
}

#' Initialize connection using duckdb and USGS API token
#'
#' Uses DBI and duckdb to establish a connection with a STAC_USGS_PAT X-Api-Key
#' (or API_USGS_PAT if STAC_USGS_PAT is not set). The key is only sent to
#' api.waterdata.usgs.gov.
#'
#' @export
#' @return Database connection
#'
#' @examplesIf is_dataRetrieval_user()
#'
#' \donttest{
#' con <- initial_connection()
#'
#' DBI::dbDisconnect(con)
#' }
initial_connection <- function() {
  con <- con <- DBI::dbConnect(duckdb::duckdb(home = tempfile("duckdb_")))

  token <- stac_token()
  if (token != "") {
    DBI::dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
    # Scope the key to the Water Data host so DuckDB doesn't send it to
    # other hosts; double single quotes so the token can't break the SQL.
    extra_headers <- sprintf(
      "CREATE SECRET http_headers (
TYPE http,
SCOPE 'https://api.waterdata.usgs.gov/',
EXTRA_HTTP_HEADERS MAP {'X-Api-Key': '%s'}
);",
      gsub("'", "''", token, fixed = TRUE)
    )

    DBI::dbExecute(con, extra_headers)
  }
  return(con)
}


add_non_stac_search <- function(
  monitoring_location_id = NA_character_,
  county_name = NA_character_,
  state_name = NA_character_,
  site_type = NA_character_,
  site_type_code = NA_character_,
  hydrologic_unit_code = NA_character_,
  bbox = NA,
  time_series_id = NA_character_,
  parameter_code = NA_character_,
  time = NA_character_,
  approval_status = NA_character_,
  statistic_id = NA_character_,
  site_limits = 1000,
  data_type = NA_character_,
  collection = NA_character_,
  ...
) {
  start_end <- get_start_end(time)

  non_stac_args <- list(
    monitoring_location_id = monitoring_location_id,
    county_name = county_name,
    state_name = state_name,
    site_type = site_type,
    bbox = bbox,
    hydrologic_unit_code = hydrologic_unit_code,
    site_type_code = site_type_code,
    id = time_series_id,
    parameter_code = parameter_code,
    statistic_id = statistic_id,
    data_type = data_type
  )

  if ("start_search" %in% names(start_end)) {
    if (!is.na(start_end[["start_search"]])) {
      non_stac_args[["begin"]] <- start_end[["start_search"]]
    }
  }

  if ("end_search" %in% names(start_end)) {
    if (!is.na(start_end[["end_search"]])) {
      non_stac_args[["end"]] <- start_end[["end_search"]]
    }
  }

  ts_meta <- do.call(what = read_waterdata_combined_meta, args = non_stac_args)

  if (length(unique(ts_meta$monitoring_location_id)) > site_limits) {
    stop("Unique monitoring_location_id exceed site_limits")
  }

  if (nrow(ts_meta) == 0) {
    stop("No monitoring locations were found with the specified criteria.")
  }

  search_features <- list(
    monitoring_location_id = unique(ts_meta$monitoring_location_id),
    collections = collection,
    limit = site_limits,
    chunk_size = 50
  )

  return(search_features)
}
