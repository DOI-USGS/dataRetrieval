#' Walk through the pages
#'
#' @param req httr2 initial request
#'
#' @noRd
#' @return data.frame with attributes
walk_pages <- function(req) {
  resps <- httr2::req_perform_iterative(
    req,
    next_req = next_req_url,
    max_reqs = Inf,
    on_error = "stop"
  )

  failures <- resps |> httr2::resps_failures()

  return_list <- resps |>
    httr2::resps_successes() |>
    httr2::resps_data(\(resp) get_resp_data(resp))

  return(return_list)
}

#' Get single response data frame
#'
#' Depending on skipGeometry to decide to use sf or not.
#'
#' @noRd
#'
#' @param resp httr2 response from last request
#'
#' @return data.frame
#'
get_resp_data <- function(resp) {
  body <- httr2::resp_body_json(resp)
  use_sf <- !grepl("skipGeometry=true", resp$url, ignore.case = TRUE)

  if (isTRUE(body[["numberReturned"]] == 0)) {
    return(data.frame())
  }

  return_df <- read_geojson(httr2::resp_body_string(resp), body[["features"]])

  return_df <- coerce_num_cols(return_df, is_sf = TRUE)

  return_df <- coerce_time_cols(return_df, is_sf = TRUE)

  return_df <- coerce_qualifier_cols(return_df, is_sf = TRUE)

  if ("altitude_accuracy" %in% names(return_df)) {
    return_df$altitude_accuracy <- as.character(return_df$altitude_accuracy)
  }

  if (!use_sf) {
    return_df <- sf::st_drop_geometry(return_df)
    if ("AsGeoJSON(geometry)" %in% names(return_df)) {
      return_df <- return_df[, !names(return_df) %in% "AsGeoJSON(geometry)"]
    }
  }

  return(return_df)
}

#' Read GeoJSON with the correct times
#'
#' `sf` ignores the UTC offset of a time, and reads the rest in the time zone
#' of the session. The times are therefore parsed again from the text. A time
#' without an offset is UTC, as the Water Data APIs mean it.
#'
#' @param x character GeoJSON
#' @param features list of the features in `x`, parsed from JSON
#'
#' @noRd
#' @return sf data frame
#'
read_geojson <- function(x, features) {
  df <- sf::read_sf(x)

  time_cols <- names(df)[vapply(df, inherits, logical(1), what = "POSIXct")]
  for (time_col in time_cols) {
    times <- vapply(
      features,
      function(feature) {
        time <- feature[["properties"]][[time_col]]
        if (is.null(time)) NA_character_ else time
      },
      character(1)
    )
    times <- lubridate::fast_strptime(
      chartr(" ", "T", times),
      c(
        "%Y-%m-%dT%H:%M:%OS%z",
        "%Y-%m-%dT%H:%M:%OS",
        "%Y-%m-%dT%H:%M%z",
        "%Y-%m-%dT%H:%M",
        "%Y-%m-%d"
      ),
      tz = "UTC",
      lt = FALSE
    )
    # Like sf, leave the time zone for display unset
    attr(times, "tzone") <- NULL
    df[[time_col]] <- times
  }

  df
}

#' Next request URL
#'
#' Custom function to find the "next" URL from the API response.
#' @seealso [httr2::req_perform_iterative]
#'
#' @param resp httr2 response from last request
#' @param req httr2 request from last time
#'
#' @noRd
#' @return the url for the next request
#'
next_req_url <- function(resp, req) {
  body <- httr2::resp_body_json(resp)

  if (isTRUE(body[["code"]] == "InvalidQuery")) {
    message(body[["description"]])
    return(NULL)
  }

  if (isTRUE(body[["numberReturned"]] == 0)) {
    return(NULL)
  }

  log_rate_limit(resp)

  if ("links" %in% names(body)) {
    links <- body$links
    if (any(sapply(links, function(x) x$rel) == "next")) {
      next_index <- which(sapply(links, function(x) x$rel) == "next")

      next_url <- links[[next_index]][["href"]]

      return(httr2::req_url(req = req, url = next_url))
    }
  } else if (!is.null(body[["next"]])) {
    return(httr2::req_url_query(req, next_token = body[["next"]]))
  } else {
    return(NULL)
  }
}


get_csv <- function(req, limit) {
  skip_geo <- grepl("skipGeometry=true", req$url, ignore.case = TRUE)
  resp <- httr2::req_perform(req)

  log_rate_limit(resp)

  if (httr2::resp_has_body(resp)) {
    return_list <- httr2::resp_body_string(resp)
    df <- data.table::fread(
      input = return_list,
      data.table = FALSE,
      colClasses = "character"
    )

    df <- unescape_quotes(df)

    df <- coerce_num_cols(df, is_sf = FALSE)

    df <- coerce_time_cols(df, is_sf = FALSE)

    if (skip_geo) {
      df <- df[, names(df)[!names(df) %in% c("x", "y")]]
    } else {
      if (all(c("x", "y") %in% names(df))) {
        df <- sf::st_as_sf(df, coords = c("x", "y"))
        sf::st_crs(df) <- 4269
      }
    }

    if (nrow(df) == limit) {
      warning(
        "Missing data is probable. Use no_paging = FALSE to 
ensure all requested data is returned."
      )
    }
  } else {
    df <- data.frame()
  }

  return(df)
}

coerce_qualifier_cols <- function(df, is_sf = FALSE) {
  if ("qualifier" %in% names(df)) {
    df$qualifier <- as.character(vapply(
      X = df$qualifier,
      FUN = function(x) {
        x[is.na(x)] <- ""
        paste(x, collapse = ", ")
      },
      FUN.VALUE = c(NA_character_)
    ))
  }
  return(df)
}

coerce_time_cols <- function(df, is_sf = FALSE) {
  included_time_cols <- names(df)[names(df) %in% time_periods]
  if (length(included_time_cols) == 0) {
    return(df)
  }

  check_df <- if (is_sf) {
    sf::st_drop_geometry(df[, included_time_cols, drop = FALSE])
  } else {
    df[, included_time_cols, drop = FALSE]
  }

  if (any(vapply(check_df, is.character, TRUE))) {
    df[, included_time_cols] <- lapply(check_df, function(x) {
      as.POSIXct(x, tz = "UTC")
    })
  }
  return(df)
}

coerce_num_cols <- function(df, is_sf = FALSE) {
  included_num_cols <- names(df)[names(df) %in% numeric_columns]
  if (length(included_num_cols) == 0) {
    return(df)
  }

  check_df <- if (is_sf) {
    sf::st_drop_geometry(df[, included_num_cols, drop = FALSE])
  } else {
    df[, included_num_cols, drop = FALSE]
  }

  if (!all(vapply(check_df, is.numeric, logical(1)))) {
    df[, included_num_cols] <- lapply(check_df, as.numeric)
  }
  df
}

