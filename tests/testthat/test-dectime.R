test_that("dectime <-> POSIXct round trip is exact in any time zone (#228)", {
  old_tz <- Sys.getenv("TZ", unset = NA)
  on.exit(if (is.na(old_tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old_tz))

  for (tz in c("UTC", "Europe/Zurich", "Pacific/Auckland", "America/New_York")) {
    Sys.setenv(TZ = tz)
    times <- c(
      seq(as.POSIXct("2000-01-01"), length.out = 5, by = "1 sec"),
      as.POSIXct(c("2000-03-30 23:00:00", "2005-01-03", "2023-12-31 23:59:59"))
    )
    for (i in seq_along(times)) {
      x <- times[i]
      expect_equal(
        as.numeric(dectime_to_POSIXct(POSIXct_to_dectime(x))),
        as.numeric(x),
        tolerance = 0,
        info = paste(tz, format(x))
      )
    }
  }
})
