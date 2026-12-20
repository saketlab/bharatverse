test_that("context sources are listed but not connectable", {
  x <- list_surveys()
  expect_setequal(x$survey[x$type == "context"], c("census", "weather", "air"))
  expect_true("tus" %in% x$survey[x$type == "survey"])
  expect_equal(.bv_survey_ids(c("rainfall", "PM2.5", "time use")), c("weather", "air", "tus"))
  expect_error(connect_survey("weather"), "context source")
  expect_true(is.na(survey_data_path("census", must_exist = FALSE)))
  expect_message(print(describe_survey("air")), "on demand")
})

test_that("context functions validate input before downloading", {
  expect_error(add_context(data.frame(x = 1), "population"), "state")
  expect_error(.bv_check_states("Atlantis"), "Unknown state")
  expect_error(.bv_check_years("2019"), "years")
  expect_equal(.bv_check_states(c("Orissa", "odisha")), "Odisha")
})

test_that("monthly context becomes yearly totals and means", {
  m <- tibble::tibble(
    state = "Kerala", year = 2019L, month = rep(1:12, 2),
    variable = rep(c("rainfall", "tmax"), each = 12), value = rep(c(10, 30), each = 12), unit = "x"
  )
  y <- .bv_yearly(m)
  expect_equal(y$rainfall_mm, 120)
  expect_equal(y$tmax_c, 30)
})

test_that("time use activities are searchable", {
  skip_if_not_installed("timeusesurveyindia")
  expect_true(any(list_indicators("tus")$topic == "Time use"))
})

test_that("rows match the year fieldwork started", {
  x <- tibble::tibble(
    state = "Kerala", year = c(2015.5, 2024, 2020, 2018.5),
    round = c("NFHS-4 (2015-16)", "HCES 2023-24", "NFHS-5 (2019-21)", NA)
  )
  expect_equal(.bv_start_year(x), c(2015L, 2023L, 2019L, 2018L))
  expect_equal(.bv_start_year(x["year"]), c(2015L, 2024L, 2020L, 2018L))
  expect_error(add_context(data.frame(state = "Kerala", year = "2019-21")), "numeric")
})

test_that("partial years give NA, not a low total", {
  m <- tibble::tibble(
    state = "Kerala", year = rep(2019:2020, c(12, 6)), month = c(1:12, 1:6),
    variable = "rainfall", value = 10, unit = "mm"
  )
  y <- .bv_yearly(m)
  expect_equal(y$rainfall_mm[y$.year == 2019], 120)
  expect_true(is.na(y$rainfall_mm[y$.year == 2020]))
})

test_that("add_context replaces its columns, keeps the audit, and joins one row per row", {
  monthly <- function(v) tibble::tibble(state = "Kerala", year = 2019L, month = 1:12, variable = v, value = 1, unit = "x")
  local_mocked_bindings(
    weather = function(...) structure(monthly("rainfall"), bv_audit = .bv_audit_row("Kerala", "ok", 12L)),
    air_quality = function(...) structure(monthly("pm25")[0, ], bv_audit = .bv_audit_row("2019-1", "error", 0L, "boom"))
  )
  est <- tibble::tibble(state = c("Kerala", "Kerala", "All India"), year = 2019.5, value = 1:3)
  a <- add_context(est, c("rainfall", "pm25"))
  b <- add_context(a, c("rainfall", "pm25"))
  expect_equal(nrow(b), 3L)
  expect_named(b, c("state", "year", "value", "rainfall_mm", "pm25_ugm3"))
  expect_equal(b$rainfall_mm, c(12, 12, NA))
  expect_true(all(is.na(b$pm25_ugm3)))
  expect_true("error" %in% skipped(b)$status)
})

test_that("weather() averages the grid over any polygons, monthly or daily", {
  skip_if_not_installed("sf")
  skip_if_not_installed("varunayan")
  sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 10), c(x0 + 1, 10), c(x0 + 1, 11), c(x0, 11), c(x0, 10))))
  polys <- sf::st_sf(id = c("a", "b"), geometry = sf::st_sfc(sq(70), sq(80), crs = 4326))
  days <- as.Date(c("2019-01-01", "2019-01-02", "2019-02-01"))
  grid <- expand.grid(date = days, latitude = 10.5, longitude = c(70.5, 80.5))
  grid$temperature <- ifelse(grid$longitude < 75, 30, 20) + as.numeric(format(grid$date, "%d"))
  grid$rainfall <- 5
  local_mocked_bindings(
    download_imd_temperature = function(...) list("t"),
    read_imd_temperature = function(...) grid[c("date", "latitude", "longitude", "temperature")],
    download_imd_rainfall = function(...) list("r"),
    read_imd_rainfall = function(...) grid[c("date", "latitude", "longitude", "rainfall")],
    .package = "varunayan"
  )
  m <- weather(years = 2019, variable = c("tmax", "rainfall"), by = polys)
  tm <- m[m$variable == "tmax", ]
  expect_equal(tm$value[tm$id == "a" & tm$month == 1], 31.5)
  expect_equal(tm$value[tm$id == "b" & tm$month == 2], 21)
  rf <- m[m$variable == "rainfall", ]
  expect_equal(rf$value[rf$id == "a" & rf$month == 1], 10)
  d <- weather(years = 2019, variable = "tmax", by = polys, daily = TRUE)
  expect_equal(nrow(d), 6L)
  expect_s3_class(d$date, "Date")
  expect_true(all(skipped(d)$status == "ok"))
  expect_error(weather("Kerala", 2019, by = polys), "not both")
  expect_error(weather("Kerala", 2019, by = "village"))
})
