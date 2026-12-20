test_that(".bv_hour reads HHMM and rejects impossible times", {
  expect_equal(.bv_hour(c(800, 1359, 2359, 2400, 1275, NA)), c(8L, 13L, 23L, NA, NA, NA))
})

test_that("hour_effects finds a curve that is not just who is home", {
  skip_if_not_installed("fixest")
  set.seed(3)
  n <- 30000
  x <- tibble::tibble(
    psu = sample(1:300, n, TRUE), sex = sample(c("female", "male"), n, TRUE),
    age = sample(15:80, n, TRUE), wt = 1, fasting = sample(0:1, n, TRUE)
  )
  # men are measured later and have higher BP; the true curve is +1 mmHg per hour
  x$hour <- pmin(21L, pmax(6L, as.integer(round(10 + 4 * (x$sex == "male") + rnorm(n, sd = 3)))))
  x$systolic_bp <- 115 + 8 * (x$sex == "male") + (x$hour - 8) + rnorm(n)
  r <- hour_effects(x, "systolic_bp")
  expect_equal(r$estimate[r$hour == 8], 0)
  expect_equal(r$estimate[r$hour == 14], 6, tolerance = 0.05)
  expect_setequal(unique(hour_effects(x, "systolic_bp", by = "fasting")$group), c("0", "1"))
  expect_error(hour_effects(x, "systolic_bp", ref = 3), "ref")
  expect_error(biomarker_times("lasi"), "record the time")
})

test_that("plot_hour_effects puts surveys in rows when groups are survey / group", {
  skip_if_not_installed("ggplot2")
  r <- data.frame(
    outcome = "glucose", group = rep(c("nfhs4 / fed", "nfhs5 / fed"), each = 2),
    hour = c(8, 9, 8, 9), estimate = c(0, 1, 0, 2), conf_low = c(0, 0, 0, 1), conf_high = c(0, 2, 0, 3)
  )
  g <- plot_hour_effects(r)
  expect_setequal(unique(g$data$.panel), c("nfhs4", "nfhs5"))
  expect_equal(unique(g$data$group), "fed")
})

test_that("biomarker_times() cleans readings as biomarkers() does", {
  src <- .BV_TIMES$nfhs4[[1]]
  raw <- as.data.frame(stats::setNames(rep(list(rep(1, 4)), length(src$cols)), src$cols))
  raw$sb15h <- 9
  raw$sb16s <- 140
  raw$sb23s <- c(130, 120, NA, NA)
  raw$sb27s <- c(120, NA, 999, 110)
  raw$sb70 <- c(25, 30, 500, 600)
  local_mocked_bindings(
    survey_table = function(con, table) raw,
    .bv_nfhs_fn = function(pkg, name) function(x) rep("Kerala", length(x))
  )
  y <- .bv_times_table(src, con = NULL, survey = "nfhs4")
  expect_equal(y$systolic_bp, c(125, 120, 140, 110))
  expect_equal(y$glucose, c(NA, 30, 500, NA))
})
