context("importRDB")
test_that("CRAN-friendly importRDB test", {
  filePath <- system.file("extdata", package = "dataRetrieval")
  fileName <- "RDB1Example.txt"
  fullPath <- file.path(filePath, fileName)
  importUserRDB <- importRDB1(fullPath)

  # default is to turn dates to characters
  expect_is(importUserRDB$datetime, "Date")
})

context("importWaterML1")
test_that("CRAN-friendly importWaterML1 test", {
  filePath <- system.file("extdata", package = "dataRetrieval")
  fileName <- "WaterML1Example.xml"
  fullPath <- file.path(filePath, fileName)
  importUserWML1 <- importWaterML1(fullPath, asDateTime = TRUE)
  # default is to turn dates to characters
  expect_is(importUserWML1$dateTime, "POSIXct")
})

context("importWaterML2")

test_that("importWaterML2 internal test", {
  filePath <- system.file("extdata", package = "dataRetrieval")
  fileName <- "WaterML2Example.xml"
  xml_full <- xml2::read_xml(file.path(filePath, fileName))
  measurementTS <- xml2::xml_find_all(xml_full, "//wml2:MeasurementTimeseries")
  UserData <- importWaterML2(measurementTS)
  expect_is(UserData$value, "numeric")
})


context("importWQP_noCRAN")

test_that("External WQP tests", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()

  url2 <- constructWQPURL("USGS-01594440", "01075", "", "", legacy = TRUE)
  rawSample2 <- suppressWarnings(importWQP(url2))
  expect_is(rawSample2$ActivityStartDateTime, "POSIXct")
})

context("get_resp_data")

test_that("times are read with their UTC offset, and as UTC without one", {
  old_tz <- Sys.getenv("TZ", unset = NA)
  on.exit(if (is.na(old_tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old_tz))
  Sys.setenv(TZ = "America/Chicago")

  # The clocks in Chicago skip the fourth time.
  times <- c(
    '"2017-11-13T06:00:00+00:00"',
    '"2019-05-10T16:25:19.500000+00:00"',
    '"1983-09-22T00:00:00-06:00"',
    '"2026-03-08T02:30:00"',
    "null"
  )
  features <- paste0(
    '{"type": "Feature", "geometry": null, "properties": {"time": ',
    times,
    "}}",
    collapse = ","
  )
  resp <- httr2::response(
    url = "https://api.waterdata.usgs.gov",
    headers = "Content-Type: application/geo+json",
    body = charToRaw(paste0(
      '{"type": "FeatureCollection", "features": [',
      features,
      "]}"
    ))
  )

  expect_equal(
    format(get_resp_data(resp)$time, "%Y-%m-%d %H:%M:%OS1", tz = "UTC"),
    c(
      "2017-11-13 06:00:00.0",
      "2019-05-10 16:25:19.5",
      "1983-09-22 06:00:00.0",
      "2026-03-08 02:30:00.0",
      NA
    )
  )
})

context("importWQP")

test_that("WQP dates with a time of day are converted", {
  df <- importWQP(
    "id,ResourceDate\n1,2000-01-01 00:00:00\n2,2000-01-02\n3,\n"
  )

  expect_equal(df$ResourceDate, as.Date(c("2000-01-01", "2000-01-02", NA)))
})

test_that("doubled quotes in csv text are unescaped", {
  df <- importWQP('id,note\n1,"SITESAMP=""Y"""\n2,"plain, text"\n3,""\n')
  expect_equal(df$note, c('SITESAMP="Y"', "plain, text", ""))

  # Quotes are not special in the tsv format, so they stay as they are.
  df_tsv <- importWQP('id\tnote\n1\ta ""b""\n', csv = FALSE)
  expect_equal(df_tsv$note, 'a ""b""')

  # The Water Data APIs with no_paging = TRUE:
  resp <- httr2::response(
    body = charToRaw('id,monitoring_location_name\n1,"KINSEY 20"" TRUNKLINE"\n')
  )
  df_no_paging <- httr2::with_mocked_responses(
    \(req) resp,
    get_csv(httr2::request("https://api.waterdata.usgs.gov"), limit = 10)
  )
  expect_equal(df_no_paging$monitoring_location_name, 'KINSEY 20" TRUNKLINE')
})
