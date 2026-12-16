test_that("retropolation gives the correct results", {
  short.ts <- ts_span(mdeaths, start = "1976-01")
  retro <- ts_chain(short.ts, fdeaths)

  # anchor value
  expect_equal(
    ts_span(retro, start = 1976.1, end = 1976.1),
    ts_span(short.ts, start = 1976.1, end = 1976.1)
  )

  # pc rates
  expect_equal(
    ts_span(ts_pc(retro), end = 1976.1),
    ts_span(ts_pc(fdeaths), end = 1976.1)
  )
  expect_equal(
    ts_span(ts_pc(retro), start = 1976.2),
    ts_span(ts_pc(mdeaths), start = 1976.2)
  )
})

test_that("chaining backwards preserves the original observations", {
  main <- ts(c(1, 2, 4, 8), start = 1990)
  extension <- ts_span(ts(c(10, 15), start = 1993), start = 1989, extend = TRUE)
  expect_equal(ts_chain(main, extension), ts(c(NA, 1, 2, 4, 8, 12), start = 1989))

  dates <- as.Date("2020-01-01") + 0:5
  main <- data.frame(time = dates[c(2, 4, 6)], value = c(10, 20, 40))
  extension <- data.frame(time = dates[c(1, 4)], value = c(1, 2))
  expect_equal(
    ts_chain(main, extension),
    data.frame(time = dates[c(1, 2, 4, 6)], value = c(10, 10, 20, 40))
  )
})
