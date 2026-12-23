test_that("write_ts preserves series name for a single series in wide format", {
  tsl <- list(myseries = ts(1:4, start = c(2020, 1), frequency = 4))

  tmp <- tempfile()
  csv_path <- paste0(tmp, ".csv")
  on.exit(unlink(csv_path), add = TRUE)

  suppressWarnings(write_ts(tsl, fname = tmp, format = "csv", wide = TRUE))
  out <- data.table::fread(csv_path)

  expect_equal(names(out), c("date", "myseries"))
  expect_equal(out$myseries, 1:4)
})

test_that("write_ts preserves series name for a single series in transposed wide format", {
  tsl <- list(myseries = ts(1:4, start = c(2020, 1), frequency = 4))

  tmp <- tempfile()
  csv_path <- paste0(tmp, ".csv")
  on.exit(unlink(csv_path), add = TRUE)

  suppressWarnings(write_ts(tsl, fname = tmp, format = "csv", wide = TRUE, transpose = TRUE))
  out <- data.table::fread(csv_path)

  expect_equal(names(out), c("series", "2020 Q1", "2020 Q2", "2020 Q3", "2020 Q4"))
  expect_equal(out$series, "myseries")
})

test_that("write_ts preserves list name for single 1-column ts, xts, and spaced names in wide format", {
  tsl_mat <- list(myseries = ts(matrix(1:4, ncol = 1), start = c(2020, 1), frequency = 4))
  capture.output(out_mat <- suppressWarnings(write_ts(tsl_mat, format = "csv", wide = TRUE)))
  expect_equal(names(out_mat), c("date", "myseries"))

  tsl_spaced <- list("Air Passengers" = ts(1:4, start = c(2020, 1), frequency = 4))
  capture.output(out_spaced <- suppressWarnings(write_ts(tsl_spaced, format = "csv", wide = TRUE)))
  expect_equal(names(out_spaced), c("date", "Air Passengers"))

  tsl_xts <- list(
    myxts = xts::xts(
      matrix(1:4, ncol = 1, dimnames = list(NULL, "inner")),
      order.by = zoo::as.yearqtr(2020 + 0:3 / 4)
    )
  )
  capture.output(out_xts <- suppressWarnings(write_ts(tsl_xts, format = "csv", wide = TRUE)))
  expect_equal(names(out_xts), c("date", "myxts"))

  tsl_multi <- list(
    a = ts(1:4, start = c(2020, 1), frequency = 4),
    b = ts(5:8, start = c(2020, 1), frequency = 4)
  )
  capture.output(out_multi <- suppressWarnings(write_ts(tsl_multi, format = "csv", wide = TRUE)))
  expect_equal(names(out_multi), c("date", "a", "b"))
})
