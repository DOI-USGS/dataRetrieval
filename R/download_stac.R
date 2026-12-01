#' Download STAC files
#'
#' Download STAC files based on filter parameters.
#'
#' @param features Output from search_stac
#' @param file_directory Folder to store parquet files.
#' @param output_returned Output of this function is either a vector of file
#' paths that point to each individual file ("files"), or the subfolder of
#' partitioned parquet files ("directory")
#' @param download_structure  Options are either "hive" or "collection_folder".
#' Default is "hive" which will save the data in a
#' Hive-partitioned format. "collection_folder" will save the data in
#' a single folder based on file_directory and collection.
#' @param showWarnings Logical, whether to show a warning if the
#' file_directory already has subdirectory of the requested collection.
#' @param overwrite Logical, whether to overwrite local files
#' @export
#' @details
#' Downloaded files are structured as partitioned parquet files.
#' The partitioning is defined by the feature id, which in most cases is
#' monitoring_location_id. Each collection is stored in a
#' subfolder of the file_directory, and within those subfolders are partitioned
#' parquet files.
#'
#' @return vector of individual file paths to downloaded data if output_returned
#' is "files". vector of folder paths to the data if output_returned is "directory"
#' @examplesIf is_dataRetrieval_user()
#'
#' \donttest{
#'
#' monitoring_location_id <- c("USGS-01435000", "USGS-05406360")
#' file_out_dir <- tempdir()
#'
#' features_2_sites <- search_stac(
#'     monitoring_location_id = monitoring_location_id)
#'
#' files_out <- download_stac_parquet(
#'     features = features_2_sites,
#'     file_directory = file_out_dir,
#'     output_returned = "files",
#'     download_structure = "collection_folder")
#'
#' log_stac_limit()
#'
#' file_out_dane <- tempdir()
#' dane_county_features <- search_stac(
#'     county_name = "Dane County",
#'     state_name = "Wisconsin",
#'     site_type = "Stream",
#'     collections = "daily",
#'     end_datetime = c("2026-10-01", NA)
#' )
#' log_stac_limit()
#'
#' files_out_county <- download_stac_parquet(
#'   features = dane_county_features,
#'   file_directory = file_out_dane,
#'   download_structure = "hive",
#'   output_returned = "directory")
#'
#' log_stac_limit()
#'
#' }
download_stac <- function(
  features,
  file_directory = tempdir(),
  output_returned = "directory",
  download_structure = "hive",
  showWarnings = TRUE,
  overwrite = TRUE
) {
  match.arg(output_returned, c("directory", "files"))
  match.arg(download_structure, c("hive", "collection_folder"))

  multiple_files <- length(features) > 1
  collections <- unlist(unique(sapply(features, function(x) x["collection"])))
  multiple_assests <- length(collections) > 1

  if (showWarnings) {
    unique_folders <- file.path(file_directory, collections)
    for (i in unique_folders) {
      if (length(list.dirs(i)) > 0) {
        warning("Files already existed within: ", i)
      }
    }
  }

  paths_out <- c()

  for (f in features) {
    assets <- f[["assets"]]

    urls <- sapply(assets, function(x) x[["href"]])

    id <- f[["id"]]

    ml <- sapply(strsplit(id, "\\."), function(x) x[[1]])

    collection <- f[["collection"]]

    p1 <- file.path(
      file_directory,
      collection
    )

    dir.create(p1, showWarnings = FALSE)

    if (download_structure == "hive") {
      partition_path <- file.path(
        p1,
        paste0("monitoring_location_id=", ml)
      )

      dir.create(partition_path, showWarnings = FALSE)
    } else {
      partition_path <- p1
    }

    for (i in seq_along(urls)) {
      rating <- grepl(pattern = ".rdb", id)

      if (rating) {
        path_to_save <- file.path(partition_path, id)
      } else {
        if (download_structure == "hive") {
          path_to_save <- file.path(
            partition_path,
            paste0(names(urls[i]), ".parquet")
          )
        } else {
          path_to_save <- file.path(
            partition_path,
            paste0(names(urls[i]), "_", id, ".parquet")
          )
        }
      }

      if (output_returned == "files") {
        paths_out <- c(paths_out, path_to_save)
      }

      if (!overwrite) {
        if (file.exists(path_to_save)) {
          #move on if we don't want to overwrite and the file already exists
          next()
        }
      }

      if (isTRUE(getOption("dataRetrieval.verbose"))) {
        message("Downloading ", id, ": ", collection)
      }

      resp <- httr2::request(urls[i]) |>
        basic_request() |>
        httr2::req_perform(path = path_to_save)
    }

    if (output_returned == "directory") {
      paths_out <- unique(c(paths_out, p1))
    }
  }

  return(paths_out)
}
