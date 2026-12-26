# The classification tests need several time periods and occupied cells, but not
# the full example dataset. Evenly spaced rows retain the complete date range in
# a 200-point fixture rather than taking 200 records from only the earliest dates.
data_sf <- memphis_robberies[unique(round(seq(
  1,
  nrow(memphis_robberies),
  length.out = 200
))), ]
cell_size <- 0.03

result <- hotspot_classify(data_sf, cell_size = cell_size, quiet = TRUE)

# CHECK INPUTS -----------------------------------------------------------------

# Note that common inputs are tested in `validate_inputs()` and tested in the
# corresponding test file

test_that("error if no Date/POSIX columns present in the data", {
  expect_error(
    hotspot_classify(data_sf[, c("uid", "offense_type", "geometry")])
  )
})

test_that("error if multiple Date/POSIX columns present and none specified", {
  data_sf2 <- data_sf
  data_sf2$date2 <- data_sf$date
  expect_error(hotspot_classify(data_sf2))
})

test_that("error if specified `time` column is not Date/POSIX", {
  expect_error(hotspot_classify(data_sf, time = "offense_type"))
})

test_that("error if specified `time` column is not present in the data", {
  expect_error(hotspot_classify(data_sf, time = "some_column"))
})

test_that("error if inputs don't have correct types", {
  expect_error(hotspot_classify(data_sf, period = 1))
  expect_error(hotspot_classify(data_sf, period = "foo"))
  expect_error(hotspot_classify(data_sf, start = "foo"))
  expect_error(hotspot_classify(data_sf, collapse = "foo"))
  expect_error(hotspot_classify(data_sf, params = "foo"))
})

test_that("error if inputs aren't of correct length", {
  expect_error(hotspot_classify(data_sf, period = c("1 month", "1 week")))
  expect_error(
    hotspot_classify(data_sf, start = as.Date(c("2022-02-12", "2022-02-13")))
  )
  expect_error(hotspot_classify(data_sf, collapse = "foo"))
  expect_error(
    hotspot_classify(data_sf, params = hotspot_classify_params()[1:2])
  )
})

test_that("error if values are of the correct type/length but are invalid", {
  expect_error(hotspot_classify(data_sf, start = Sys.Date()))
  expect_error(hotspot_classify(data_sf, start = as.Date("2019-06-01")))
})



# CHECK OUTPUTS ----------------------------------------------------------------

## Correct outputs ----

test_that("function produces an SF tibble with the class hspt_c", {
  expect_s3_class(result, "sf")
  expect_s3_class(result, "tbl_df")
  expect_s3_class(result, "hspt_c")
})

test_that("output object has the required column names", {
  expect_equal(names(result), c("hotspot_category", "geometry"))
})

test_that("columns in output have the required types", {
  expect_type(result$hotspot_category, "character")
  expect_true(sf::st_is(result$geometry[[1]], "POLYGON"))
})

test_that("automatic period and cell size are reported", {
  # Automatic cell-size selection is tested directly elsewhere. Mock its value
  # here so this orchestration branch remains covered without recreating the
  # fine grid that made the original classification tests slow.
  local_mocked_bindings(
    set_cell_size = function(...) cell_size,
    .package = "sfhotspot"
  )

  messages <- capture_messages(automatic <- hotspot_classify(data_sf))

  expect_true(any(grepl("period.*set to.*automatically", messages)))
  expect_s3_class(automatic, "hspt_c")
})

test_that("p-values are not adjusted again across periods (#94)", {
  testthat::local_mocked_bindings(
    gistar = function(counts, ...) {
      counts$gistar <- 1
      counts$pvalue <- c(0.01, rep(1, nrow(counts) - 1))
      counts
    },
    .package = "sfhotspot"
  )

  classified <- hotspot_classify(
    data_sf,
    period = "1 month",
    cell_size = cell_size,
    quiet = TRUE
  )

  expect_identical(classified$hotspot_category[[1]], "persistent hotspot")
})

test_that("cell size is extracted silently from a supplied grid (#87)", {
  data_projected <- sf::st_transform(data_sf, 2843)
  # The regression is about extracting a supplied cell size, so use a coarse
  # grid that keeps the repeated classifications small.
  grid <- hotspot_grid(data_projected, cell_size = 5000, quiet = TRUE)

  # Regression test for https://github.com/mpjashby/sfhotspot/issues/87
  messages <- testthat::capture_messages(
    grid_result <- hotspot_classify(
      data_projected,
      period = "1 month",
      grid = grid
    )
  )
  expected <- hotspot_classify(
    data_projected,
    period = "1 month",
    grid = grid,
    params = hotspot_classify_params(
      nb_dist = get_cell_size(grid) * sqrt(2)
    ),
    quiet = TRUE
  )

  expect_false(any(grepl("Cell size set", messages, fixed = TRUE)))
  expect_equal(grid_result$hotspot_category, expected$hotspot_category)
})

test_that("Date and POSIXct inputs work across period types (#100)", {
  data_date <- data_sf
  data_date$date <- as.Date(data_date$date)

  expect_s3_class(
    hotspot_classify(
      data_date,
      period = "1 month",
      cell_size = cell_size,
      quiet = TRUE
    ),
    "hspt_c"
  )

  # Exercise the `unit == "year"` branch for both Date and POSIXct
  years_seq <- rep(
    c("2020-06-15", "2021-06-15", "2022-06-15", "2023-06-15", "2024-06-15"),
    length.out = nrow(data_sf)
  )
  data_years_date <- data_date
  data_years_date$date <- as.Date(years_seq)
  expect_s3_class(
    hotspot_classify(
      data_years_date,
      period = "1 year",
      cell_size = cell_size,
      quiet = TRUE
    ),
    "hspt_c"
  )

  data_years_posix <- data_sf
  data_years_posix$date <- as.POSIXct(
    paste(years_seq, "12:00:00"),
    tz = "UTC"
  )
  expect_s3_class(
    hotspot_classify(
      data_years_posix,
      period = "1 year",
      cell_size = cell_size,
      quiet = TRUE
    ),
    "hspt_c"
  )

  # Exercise sub-day POSIXct periods (`!inherits(dates, "Date")`)
  data_hours <- data_sf
  data_hours$date <- seq(
    as.POSIXct("2024-02-27 12:00:00", tz = "UTC"),
    as.POSIXct("2024-02-29 23:59:59", tz = "UTC"),
    length.out = nrow(data_hours)
  )
  expect_s3_class(
    hotspot_classify(
      data_hours,
      period = "12 hours",
      cell_size = cell_size,
      quiet = TRUE
    ),
    "hspt_c"
  )
})

test_that("data ending on 29 February is classified without dropping points (#100)", {
  leap_dates <- rep(
    c("2023-10-15", "2023-11-15", "2023-12-15", "2024-01-15", "2024-02-29"),
    length.out = nrow(data_sf)
  )

  data_leap_date <- data_sf
  data_leap_date$date <- as.Date(leap_dates)

  period_totals_date <- integer()
  local_mocked_bindings(
    gistar = function(counts, ...) {
      period_totals_date <<- c(period_totals_date, sum(counts$n))
      counts$gistar <- 1
      counts$pvalue <- 1
      counts
    },
    .package = "sfhotspot"
  )

  leap_date_result <- hotspot_classify(
    data_leap_date,
    period = "1 month",
    cell_size = cell_size,
    quiet = TRUE
  )
  expect_s3_class(leap_date_result, "hspt_c")
  expect_length(period_totals_date, 5)
  expect_equal(sum(period_totals_date), nrow(data_leap_date))

  data_leap_posix <- data_sf
  data_leap_posix$date <- as.POSIXct(
    ifelse(
      leap_dates == "2024-02-29",
      "2024-02-29 23:59:59",
      paste(leap_dates, "12:00:00")
    ),
    tz = "UTC"
  )

  period_totals_posix <- integer()
  local_mocked_bindings(
    gistar = function(counts, ...) {
      period_totals_posix <<- c(period_totals_posix, sum(counts$n))
      counts$gistar <- 1
      counts$pvalue <- 1
      counts
    },
    .package = "sfhotspot"
  )

  leap_posix_result <- hotspot_classify(
    data_leap_posix,
    period = "1 month",
    cell_size = cell_size,
    quiet = TRUE
  )
  expect_s3_class(leap_posix_result, "hspt_c")
  expect_length(period_totals_posix, 5)
  expect_equal(sum(period_totals_posix), nrow(data_leap_posix))
})
