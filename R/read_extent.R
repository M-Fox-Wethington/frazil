# --- Extent tables ------------------------------------------------------------

#' Daily sea ice extent
#'
#' Reads `S_seaice_extent_daily_v4.0.csv` from the cache: the Southern
#' Hemisphere extent in million km2 for every day from 26 October 1978. The
#' record before August 1987 has a value every other day, and there is a gap
#' from early December 1987 to mid-January 1988.
#'
#' @param cache The folder [nsidc_download()] filled.
#' @return A data frame with `date`, `year`, `extent` (million km2), `missing`
#'   and `source`, sorted by date.
#' @export
read_daily_extent <- function(cache = frazil_paths()$cache) {
  f <- cache_file(cache, "daily/data/S_seaice_extent_daily_v4.0.csv")
  readr::read_csv(f, skip = 2,
                  col_names = c("year", "month", "day", "extent", "missing", "source"),
                  col_types = "iiiddc", trim_ws = TRUE, progress = FALSE) |>
    filter(!is.na(extent)) |>
    mutate(date = as.Date(sprintf("%04d-%02d-%02d", year, month, day))) |>
    select(date, year, extent, missing, source) |>
    arrange(date)
}

#' Five-day trailing mean of daily extent
#'
#' The smoothing NSIDC uses when it reports daily extent and announces the
#' annual maximum and minimum. Each value averages the days with data in the
#' five calendar days ending on that date, so an every-other-day stretch
#' averages two or three values and nothing is carried across a gap.
#'
#' @param d The table from [read_daily_extent()], or any data frame with `date`
#'   and `extent` columns sorted by date.
#' @param k Window length in days.
#' @return `d` with an `extent5` column.
#' @export
add_trailing_mean <- function(d, k = 5) {
  t  <- as.numeric(d$date)
  cs <- c(0, cumsum(d$extent))
  lo <- findInterval(t - k + 0.5, t) + 1
  i  <- seq_along(t)
  d$extent5 <- (cs[i + 1] - cs[lo]) / (i - lo + 1)
  d
}

#' Split each year's line at gaps in the record
#'
#' Adds a `line_id` that changes wherever the record skips more than `max_gap`
#' days, so a gap is drawn as a gap.
#'
#' @param d A data frame with `date` and `year`.
#' @param max_gap Longest gap in days drawn as a continuous line.
#' @return `d` with `piece` and `line_id` columns.
#' @export
add_line_groups <- function(d, max_gap = 3) {
  d |>
    arrange(date) |>
    group_by(year) |>
    mutate(piece = cumsum(c(TRUE, diff(as.numeric(date)) > max_gap))) |>
    ungroup() |>
    mutate(line_id = paste(year, piece, sep = "_"))
}

#' Day-of-year climatology of daily extent, 1981 to 2010
#'
#' Reads `S_seaice_extent_climatology_1981-2010_v4.0.csv`: for each day of the
#' year, the mean, standard deviation and the 10th, 25th, 50th, 75th and 90th
#' percentiles of extent over 1981 to 2010.
#'
#' The table describes single-day extent. Five-day trailing means belong against
#' [five_day_climatology()], because a trailing mean lags the day it is dated to.
#'
#' @inheritParams read_daily_extent
#' @return A data frame with `doy`, `mean`, `sd`, `p10`, `p25`, `p50`, `p75`
#'   and `p90`.
#' @export
read_climatology <- function(cache = frazil_paths()$cache) {
  f <- cache_file(cache, "daily/data/S_seaice_extent_climatology_1981-2010_v4.0.csv")
  readr::read_csv(f, skip = 2,
                  col_names = c("doy", "mean", "sd", "p10", "p25", "p50", "p75", "p90"),
                  col_types = "iddddddd", trim_ws = TRUE, progress = FALSE)
}

#' Day-of-year climatology of five-day mean extent
#'
#' The baseline for the five-day trailing means that [add_trailing_mean()]
#' gives. NSIDC's own table ([read_climatology()]) describes single-day extent,
#' and a trailing mean lags by about two days. While ice is melting fast in
#' December the lag puts a five-day mean about 0.4 million km2 above the
#' single-day value, so comparing it with NSIDC's table understates a shortfall.
#'
#' The five-day mean is taken for every calendar day of the baseline years,
#' over the days with data in the five calendar days ending on it. A day needs
#' at least two values, which the every-other-day record before August 1987
#' always has, so the gap of 1987-88 is left out. The statistics are then taken
#' by day of the year. The same steps run on single-day extent, with the
#' every-other-day record interpolated, reproduce NSIDC's median to within 0.06
#' million km2 on every day of the year.
#'
#' @param d The table from [read_daily_extent()], not cut to fewer years than
#'   `baseline`.
#' @param baseline First and last year of the baseline.
#' @inheritParams read_daily_extent
#' @return A data frame with the columns of [read_climatology()].
#' @export
five_day_climatology <- function(d = read_daily_extent(cache), baseline = c(1981, 2010),
                                 cache = frazil_paths()$cache) {
  if (min(d$year) > baseline[1] || max(d$year) < baseline[2]) {
    stop(sprintf("The daily record given does not cover the baseline years %d to %d.",
                 baseline[1], baseline[2]), call. = FALSE)
  }
  day <- seq(as.Date(sprintf("%d-01-01", baseline[1])),
             as.Date(sprintf("%d-12-31", baseline[2])), by = "day")
  t  <- as.numeric(d$date)
  cs <- c(0, cumsum(d$extent))
  hi <- findInterval(as.numeric(day) + 0.5, t)
  lo <- findInterval(as.numeric(day) - 4.5, t)
  data.frame(doy = as.integer(format(day, "%j")), n_days = hi - lo,
             extent5 = (cs[hi + 1] - cs[lo + 1]) / (hi - lo)) |>
    filter(n_days >= 2) |>
    group_by(doy) |>
    summarise(mean = mean(extent5), sd = stats::sd(extent5),
              p10 = quantile(extent5, 0.10, names = FALSE),
              p25 = quantile(extent5, 0.25, names = FALSE),
              p50 = quantile(extent5, 0.50, names = FALSE),
              p75 = quantile(extent5, 0.75, names = FALSE),
              p90 = quantile(extent5, 0.90, names = FALSE), .groups = "drop")
}

#' Monthly mean sea ice extent
#'
#' Reads the twelve `S_MM_extent_v4.0.csv` files, one row per month since
#' November 1978. NSIDC marks missing months (December 1987 and January 1988)
#' with -9999, which become `NA`.
#'
#' @inheritParams read_daily_extent
#' @return A data frame with `year`, `month`, `source`, `region`, `extent`,
#'   `area` and `date` (the first of the month), sorted by date.
#' @export
read_monthly_extent <- function(cache = frazil_paths()$cache) {
  files <- vapply(sprintf("monthly/data/S_%02d_extent_v4.0.csv", 1:12),
                  function(rel) cache_file(cache, rel), character(1))
  lapply(files, \(f) readr::read_csv(
    f, skip = 1, col_names = c("year", "month", "source", "region", "extent", "area"),
    col_types = "iiccdd", trim_ws = TRUE, progress = FALSE)) |>
    bind_rows() |>
    mutate(extent = if_else(extent < 0, NA_real_, extent),
           area   = if_else(area < 0, NA_real_, area),
           date   = as.Date(sprintf("%04d-%02d-01", year, month))) |>
    arrange(date)
}

#' Monthly departures from the 1981 to 2010 mean
#'
#' Adds each month's departure from the mean extent for the same calendar
#' month over the baseline years.
#'
#' @param m The table from [read_monthly_extent()].
#' @param baseline First and last year of the baseline.
#' @return `m` with `base` and `anom` columns (million km2).
#' @export
monthly_departures <- function(m, baseline = c(1981, 2010)) {
  base <- m |>
    filter(year >= baseline[1], year <= baseline[2]) |>
    group_by(month) |>
    summarise(base = mean(extent, na.rm = TRUE), .groups = "drop")
  m |> left_join(base, by = "month") |> mutate(anom = extent - base)
}

# A cached NSIDC file, with a message that says how to get it when it is absent.
cache_file <- function(cache, rel) {
  f <- file.path(cache, rel)
  if (!file.exists(f)) {
    stop(sprintf("%s is not in the cache at %s. Run nsidc_download() first.",
                 basename(rel), cache), call. = FALSE)
  }
  f
}
