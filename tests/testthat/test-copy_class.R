test_that("ts_ts accepts renamed time and value columns", {
  original <- ts_df(AirPassengers)
  renamed <- setNames(original, c("date", "n"))

  expect_warning(result <- suppressMessages(ts_ts(renamed)), NA)
  expect_equal(result, ts_ts(original))
})

test_that("copy_class preserves time in the time column", {
  input <- data.frame(date = as.Date("2000-01-01") + 0:3, n = 2000:2003)
  template <- data.frame(date = as.Date("2010-01-01") + 0:3, n = 2100:2103)

  result <- copy_class(
    input, template,
    preserve.time = TRUE,
    preserve.names = TRUE
  )

  expect_equal(result$date, template$date)
  expect_equal(result$n, input$n)
})
