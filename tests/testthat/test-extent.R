test_that("the five-day trailing mean averages the days with data", {
  d <- data.frame(date = as.Date("2000-01-01") + 0:9, extent = 1:10)
  d <- add_trailing_mean(d)
  expect_equal(d$extent5[1], 1)
  expect_equal(d$extent5[3], mean(1:3))
  expect_equal(d$extent5[5], mean(1:5))
  expect_equal(d$extent5[10], mean(6:10))
})

test_that("an every-other-day record averages two or three values", {
  d <- data.frame(date = as.Date("1985-01-01") + seq(0, 18, by = 2), extent = 1:10)
  d <- add_trailing_mean(d)
  # Day 9 (value 5): the five calendar days ending on it hold days 5, 7 and 9.
  expect_equal(d$extent5[5], mean(3:5))
})

test_that("nothing is carried across a gap", {
  d <- data.frame(date = as.Date(c("1987-11-28", "1987-11-30", "1988-01-13", "1988-01-14")),
                  extent = c(10, 10, 4, 4))
  d <- add_trailing_mean(d)
  expect_equal(d$extent5[3], 4)
  expect_equal(d$extent5[4], 4)
})

test_that("lines are split at gaps longer than max_gap days", {
  d <- data.frame(date = as.Date(c("1987-11-28", "1987-11-30", "1987-12-02", "1988-01-13",
                                   "1988-01-14")),
                  year = c(1987, 1987, 1987, 1988, 1988), extent = 1)
  g <- add_line_groups(d, max_gap = 3)
  expect_equal(g$piece, c(1, 1, 1, 1, 1))
  d2 <- data.frame(date = as.Date(c("1990-01-01", "1990-01-02", "1990-01-10")),
                   year = 1990, extent = 1)
  expect_equal(add_line_groups(d2)$piece, c(1, 1, 2))
})

test_that("monthly departures use the baseline mean for the same calendar month", {
  m <- expand.grid(year = 1979:2012, month = 1:12)
  m$extent <- m$month + ifelse(m$year > 2010, 1, 0)
  m$date <- as.Date(sprintf("%04d-%02d-01", m$year, m$month))
  a <- monthly_departures(m, baseline = c(1981, 2010))
  expect_equal(unique(a$anom[a$year <= 2010]), 0)
  expect_equal(unique(a$anom[a$year > 2010]), 1)
})

# A record in which every year follows the same straight line down, so the
# right answer for each day of the year is known. Years are 365 days long here.
falling_years <- function(years = 1980:2011, rate = 0.2, step = 1) {
  date <- seq(as.Date(sprintf("%d-01-01", min(years))),
              as.Date(sprintf("%d-12-31", max(years))), by = step)
  doy <- as.integer(format(date, "%j"))
  data.frame(date = date, year = as.integer(format(date, "%Y")), extent = 100 - rate * doy)
}

test_that("the five-day climatology lags a falling extent by two days", {
  b <- five_day_climatology(falling_years(), baseline = c(1981, 2010))
  expect_equal(nrow(b), 366)
  # The five days ending on day 348 are centered on day 346.
  expect_equal(b$p50[b$doy == 348], 100 - 0.2 * 346)
  expect_equal(b$mean[b$doy == 348], 100 - 0.2 * 346)
  expect_equal(b$p90[b$doy == 348] - b$p10[b$doy == 348], 0)
})

test_that("an every-other-day record gives the same five-day climatology", {
  b <- five_day_climatology(falling_years(step = 2), baseline = c(1981, 2010))
  # Days with a value average t, t-2 and t-4; the days between average t-1 and t-3.
  expect_equal(b$p50[b$doy %in% 100:110], 100 - 0.2 * (98:108))
})

test_that("a five-day mean on the baseline shows no departure", {
  d <- falling_years()
  b <- five_day_climatology(d, baseline = c(1981, 2010))
  x <- add_trailing_mean(d)
  x <- x[x$date == as.Date("2011-12-14"), ]
  expect_equal(x$extent5, b$p50[b$doy == 348])
  expect_lt(x$extent, b$p50[b$doy == 348])   # the single day sits below it
})

test_that("a gap in the baseline years is left out of the five-day climatology", {
  d <- falling_years()
  d <- d[!(d$date > as.Date("1987-12-02") & d$date < as.Date("1988-01-13")), ]
  b <- five_day_climatology(d, baseline = c(1981, 2010))
  expect_false(anyNA(b$p50))
  expect_equal(b$p50[b$doy == 348], 100 - 0.2 * 346)
})

test_that("a record that does not cover the baseline is refused", {
  expect_error(five_day_climatology(falling_years(1990:2011)), "does not cover")
})
