#' Log remaining requests
#'
#' Can be used to check how many how many requests are available. Different limits
#' are placed on the OGC and STAC services.
#'
#' @param base Can be "OGC" and/or "STAC"
#' @return message describing remaining requests for the current hour
#' @export
#'
#' @examplesIf is_dataRetrieval_user()
#'
#' \donttest{
#' log_limit()
#' log_limit("STAC")
#' log_limit("OGC")
#'
#' limits_logged <- log_limit()
#' limits_logged
#'
#' }
log_limit <- function(base = c("OGC", "STAC")) {
  match.arg(base, c("OGC", "STAC"), several.ok = TRUE)

  ogc <- NA
  stac <- NA

  if ("OGC" %in% base) {
    ogc <- log_ogc_limits()
  }

  if ("STAC" %in% base) {
    stac <- log_stac_limit()
  }

  limits <- c(ogc, stac)
  limits <- limits[!is.na(limits)]
  invisible(limits)
}

#' Grab the limit from an already existing response
#'
#' @param resp A httr2 response
#' @noRd
#' @return message if verbose is TRUE
log_rate_limit <- function(resp) {
  header_info <- httr2::resp_headers(resp)
  if ("x-ratelimit-remaining" %in% names(header_info)) {
    if (isTRUE(getOption("dataRetrieval.verbose"))) {
      message(
        "Remaining requests this hour:",
        header_info$`x-ratelimit-remaining`,
        " "
      )
    }
  }
}

#' Check STAC limits
#'
#' If using a STAC_USGS_PAT token, retrieve the remaining requests
#' for the hour.
#'
#' @noRd
#' @return message on how many requests are for this hour.
log_stac_limit <- function() {
  resp <- httr2::request("https://api.waterdata.usgs.gov/stac") |>
    httr2::req_url_path_append(getOption("dataRetrieval.api_version_stac")) |>
    httr2::req_url_path_append("search") |>
    httr2::req_url_query(limit = 1) |>
    basic_request(token = "STAC") |>
    httr2::req_perform()

  header_info <- httr2::resp_headers(resp)
  search_limit <- header_info$`x-ratelimit-remaining`
  if ("x-ratelimit-remaining" %in% names(header_info)) {
    message(
      "Remaining STAC search requests this hour:",
      search_limit
    )
  }

  features <- httr2::resp_body_json(resp)[["features"]]

  # Ask for one byte rather than downloading the whole file.
  resp2 <- httr2::request(features[[1]][["assets"]][["data"]][["href"]]) |>
    basic_request(token = "STAC") |>
    httr2::req_headers(Range = "bytes=0-0") |>
    httr2::req_perform()

  header2_info <- httr2::resp_headers(resp2)
  download_limit <- header2_info$`x-ratelimit-remaining`
  if ("x-ratelimit-remaining" %in% names(header2_info)) {
    message(
      "Remaining STAC files requests this hour:",
      download_limit
    )
  }

  limits_left <- as.numeric(c(
    search_limit,
    download_limit
  ))
  names(limits_left) <- c("STAC_search", "STAC_download")

  invisible(limits_left)
}

#' Check OGC limits
#'
#' If using a API_USGS_PAT token, retrieve the remaining requests for the hour.
#'
#' @noRd
#' @return message on how many requests are for this hour.
log_ogc_limits <- function() {
  ogc_resp <- setup_api(base = "OGC", service = "daily") |>
    httr2::req_method("HEAD") |>
    httr2::req_perform()

  headers <- httr2::resp_headers(ogc_resp)
  ogc_limits <- headers$`x-ratelimit-remaining`
  if ("x-ratelimit-remaining" %in% names(headers)) {
    message(
      "Remaining OGC files requests this hour:",
      ogc_limits
    )
  }
  limits_left <- as.numeric(ogc_limits)
  names(limits_left) <- "OGC"
  invisible(limits_left)
}
