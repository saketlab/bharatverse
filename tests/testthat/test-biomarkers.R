test_that("weather_effects recovers a within-district slope and skips unmeasured outcomes", {
  skip_if_not_installed("fixest")
  set.seed(1)
  n <- 4000
  x <- tibble::tibble(
    survey = "nfhs5", state = "Kerala", district = sample(1:20, n, TRUE),
    year = 2019L, month = sample(1:12, n, TRUE), weather_level = "district-day", wt = 1
  )
  # hot districts have higher BP; the within-district slope is -0.2 per C
  x$tmax_c <- 25 + x$district / 2 + rnorm(n, sd = 3)
  x$systolic_bp <- 110 + 3 * x$district - 0.2 * x$tmax_c + rnorm(n)
  x$hba1c <- NA_real_
  r <- weather_effects(x, c("systolic_bp", "hba1c"), "tmax_c", per = 5)
  expect_equal(r$outcome, "systolic_bp")
  expect_equal(r$estimate, -1, tolerance = 0.1)
  expect_equal(r$fixed_effects, "district x year-month")
  expect_error(weather_effects(x[, 1:4], "systolic_bp"), "add_weather")
})

test_that("add_weather uses district-day, state-day and state-month as available", {
  x <- tibble::tibble(
    survey = c("nfhs5", "nfhs3", "lasi"), state = "Kerala", district = c(7L, NA, NA),
    year = c(2019L, 2006L, 2018L), month = c(3L, 2L, 3L), day = c(2L, 30L, NA)
  )
  # 2006-02-30 is invalid and should become NA
  x2 <- tibble::tibble(
    survey = c("nfhs5", "nfhs3", "nfhs3", "lasi"), state = "Kerala", district = c(7L, NA, NA, NA),
    year = c(2019L, 2006L, 2006L, 2018L), month = c(3L, 2L, 4L, 3L), day = c(2L, 30L, 10L, NA)
  )
  local_mocked_bindings(
    survey_districts = function(s) "polys",
    weather = function(state = NULL, years, variable, by = "state", daily = FALSE) {
      if (daily && identical(by, "polys")) {
        out <- tibble::tibble(district = 7L, date = as.Date("2019-03-02"), value = 35)
      } else if (daily) {
        out <- tibble::tibble(state = "Kerala", date = as.Date("2006-04-10"), value = 33)
      } else {
        out <- tibble::tibble(state = "Kerala", year = 2018L, month = 3L, value = 31)
      }
      structure(out, bv_audit = .bv_audit_row("x", "ok", 1L))
    }
  )
  y <- add_weather(x2, "tmax")
  expect_equal(y$tmax_c, c(35, NA, 33, 31))
  expect_equal(y$weather_level, c("district-day", "state-day", "state-day", "state-month"))
  expect_true("unmatched" %in% skipped(y)$status)
  # as.Date() errors when the first element is invalid
  y_bad <- add_weather(x[2, ], "tmax")
  expect_true(is.na(y_bad$tmax_c))
})

test_that("biomarkers and survey_districts reject invalid surveys and groups", {
  expect_error(biomarkers("hces"), "No biomarkers")
  expect_error(biomarkers("nfhs5", groups = "aliens"), "groups")
  expect_error(biomarkers("nfhs5", groups = character()), "groups")
  expect_error(survey_districts("lasi"), "nfhs4")
  expect_error(survey_districts("nfhs2"), "nfhs4")
})

test_that(".bv_anemia applies WHO cutoffs for children, women, pregnant women and men", {
  hb <- c(10.5, 11.5, 11.5, 12.5, 13.5, NA)
  grp <- c("children", "women", "women", "men", "men", "women")
  preg <- c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  expect_equal(.bv_anemia(hb, grp, preg), c(100, 100, 0, 100, 0, NA_real_))
})

test_that("weather_effects handles multi-group data and partially measured outcomes", {
  skip_if_not_installed("fixest")
  set.seed(3)
  n <- 9000
  grp <- rep(c("women", "men", "children"), each = n / 3)
  dist <- sample(1:20, n, TRUE)
  tmax <- 30 + dist / 3 + rnorm(n, sd = 3)
  x <- tibble::tibble(
    survey = "nfhs5", state = "Kerala", district = dist,
    year = 2019L, month = sample(1:12, n, TRUE), weather_level = "district-day",
    wt = 1, group = grp, tmax_c = tmax,
    hemoglobin = ifelse(grp == "men", 14, ifelse(grp == "women", 11.5, 10)) +
      0.5 * dist -
      ifelse(grp == "men", 0.04, ifelse(grp == "women", 0.02, 0.01)) * tmax + rnorm(n, sd = 0.05),
    systolic_bp = ifelse(grp == "children", NA_real_, 120 - 0.2 * tmax + rnorm(n)),
    bmi = ifelse(grp == "women", 22 + rnorm(n), NA_real_)
  )
  # pooled regression absorbs group baselines
  p <- weather_effects(x, "hemoglobin", "tmax_c", per = 5)
  expect_equal(p$estimate, -mean(c(0.1, 0.2, 0.05)), tolerance = 0.1)
  r <- weather_effects(x, c("hemoglobin", "systolic_bp", "bmi"), "tmax_c", per = 5, by = "group")
  hb <- r[r$outcome == "hemoglobin" & !startsWith(r$group, "difference:"), ]
  expect_setequal(hb$group, c("children", "men", "women"))
  expect_equal(hb$n, rep(3000L, 3))
  expect_equal(hb$estimate[hb$group == "women"], -0.1, tolerance = 0.1)
  expect_equal(hb$estimate[hb$group == "men"], -0.2, tolerance = 0.1)
  expect_equal(hb$estimate[hb$group == "children"], -0.05, tolerance = 0.1)
  bp <- r[r$outcome == "systolic_bp", ]
  expect_equal(bp$group, c("men", "women", "difference: women - men"))
  expect_equal(bp$n, c(3000L, 3000L, 6000L))
  bm <- r[r$outcome == "bmi", ]
  expect_equal(bm$group, "women")
  expect_equal(bm$n, 3000L)
})

test_that("by gives group slopes, and adjust removes a difference that is really wealth", {
  skip_if_not_installed("fixest")
  set.seed(2)
  n <- 20000
  x <- tibble::tibble(
    survey = "nfhs5", state = "Kerala", district = sample(1:30, n, TRUE),
    year = 2019L, month = sample(1:12, n, TRUE), weather_level = "district-day",
    wt = 1, wealth = sample(1:5, n, TRUE)
  )
  x$ac_cooler <- rbinom(n, 1, x$wealth / 6)
  x$tmax_c <- 30 + rnorm(n, sd = 4)
  # heat lowers BP less in richer households; AC itself does nothing
  x$systolic_bp <- 120 - (0.3 - 0.05 * x$wealth) * x$tmax_c + rnorm(n)
  raw <- weather_effects(x, "systolic_bp", by = "ac_cooler")
  adj <- weather_effects(x, "systolic_bp", by = "ac_cooler", adjust = "wealth")
  expect_equal(raw$group, c("0", "1", "difference: 1 - 0"))
  expect_gt(raw$estimate[3], 0.2)
  expect_equal(adj$estimate[3], 0, tolerance = 0.05)
  expect_true(adj$conf_low[3] < 0 && adj$conf_high[3] > 0)
  expect_equal(weather_effects(x, "systolic_bp")$group, "all")
})

test_that("two-digit NFHS-2 years become four digits", {
  expect_equal(.bv_year4(c(98, 99, 0, 2005)), c(1998L, 1999L, 2000L, 2005L))
})

test_that("plot_weather_cells averages state-months and drops small cells", {
  skip_if_not_installed("ggplot2")
  x <- tibble::tibble(
    survey = "s", state = rep(c("A", "B"), c(30, 5)), year = 2020L, month = 1L,
    tmax_c = rep(c(30, 35), c(30, 5)), wt = 1, systolic_bp = rep(c(120, 110), c(30, 5))
  )
  d <- plot_weather_cells(x, "systolic_bp")$data
  expect_equal(nrow(d), 1)
  expect_equal(c(d$value, d$n), c(120, 30))
})

test_that(".bv_hypertension and .bv_bp_mean follow DHS cutoffs and readings 2-3", {
  expect_equal(.bv_hypertension(c(140, 130, 120, NA), c(80, 90, 80, 80)), c(100, 100, 0, NA_real_))
  raw <- tibble::tibble(r1 = c(140, 135, 999), r2 = c(120, NA, NA), r3 = c(110, NA, NA))
  expect_equal(.bv_bp_mean(raw, c("r1", "r2", "r3"), 60, 250), c(115, 135, NA_real_))
})

test_that("add_weather attaches lagged and lead monthly weather across year boundaries", {
  x <- tibble::tibble(
    survey = "lasi", state = "Kerala", district = NA_integer_,
    year = c(2019L, 2019L), month = c(1L, 12L), day = NA_integer_
  )
  grid <- tibble::tibble(
    state = "Kerala",
    year = c(2018L, 2018L, 2019L, 2019L, 2019L, 2019L, 2020L),
    month = c(11L, 12L, 1L, 2L, 10L, 11L, 1L),
    value = c(28, 29, 30, 31, 32, 33, 34)
  )
  grid <- dplyr::bind_rows(grid, tibble::tibble(state = "Kerala", year = 2019L, month = 12L, value = 35))
  local_mocked_bindings(
    weather = function(state = NULL, years, variable, by = "state", daily = FALSE) {
      structure(grid[grid$year %in% years, ], bv_audit = .bv_audit_row("x", "ok", 1L))
    }
  )
  y <- add_weather(x, "tmax", lags = c(-1, 1, 2))
  expect_equal(y$tmax_c, c(30, 35))
  expect_equal(y$tmax_c_lag1, c(29, 33))
  expect_equal(y$tmax_c_lag2, c(28, 32))
  expect_equal(y$tmax_c_lead1, c(31, 34))
  expect_error(add_weather(x, "tmax", lags = 0), "non-zero")
  expect_error(add_weather(x, "tmax", lags = 1.5), "non-zero")
})

test_that("weather_effects accepts custom fixed effects such as state + ym", {
  skip_if_not_installed("fixest")
  set.seed(4)
  n <- 3000
  st <- sample(c("Kerala", "Bihar", "Punjab", "Assam", "Odisha", "Gujarat"), n, TRUE)
  mo <- sample(1:12, n, TRUE)
  tmax <- 25 + 8 * sin(mo * pi / 6) + rnorm(n, sd = 2)
  x <- tibble::tibble(
    survey = "lasi", state = st, year = 2018L, month = mo,
    weather_level = "state-month", wt = 1, tmax_c = tmax,
    hba1c = 5.5 + 0.04 * tmax + rnorm(n, sd = 0.05)
  )
  r <- weather_effects(x, "hba1c", "tmax_c", per = 5, fe = c("state", "ym"))
  expect_equal(r$estimate, 0.2, tolerance = 0.1)
  expect_equal(r$fixed_effects, "state + ym")
})

test_that("surveys keep their colour and display name", {
  skip_if_not_installed("ggplot2")
  s <- scale_colour_bv(c("fasting", "nfhs5", "fed"))
  expect_equal(unname(s$palette(3)[c("nfhs5", "fasting")]), unname(bv_colors()[c("orange", "blue")]))
  expect_equal(
    bv_label(c("nfhs5", "systolic_bp", "hypertension", "anemia", "fev1", "grip_strength", "pulse", "women", "x")),
    c(
      "NFHS-5", "Systolic BP (mmHg)", "Measured hypertension (%)", "Anaemia (%)", "FEV1 (L)",
      "Handgrip strength (kg)", "Resting pulse (bpm)", "Women", "x"
    )
  )
})

test_that(".bv_lasi_med and .bv_grip_max handle skip patterns and missing values", {
  expect_equal(.bv_lasi_med(c(2, 1, 1, 1, NA), c(NA, 1, 2, NA, NA)), c(0L, 1L, 0L, NA_integer_, NA_integer_))
  expect_equal(
    .bv_lasi_med(c(2, 1, 1, 1, 1, NA), c(NA, 1, 2, 2, NA, NA), c(NA, 2, 1, 2, 2, NA)),
    c(0L, 1L, 1L, 0L, NA_integer_, NA_integer_)
  )
  g <- tibble::tibble(bm028 = c(20, 0, NA), bm029 = c(25, 999, NA), bm030 = c(22, NA, NA), bm031 = c(24, NA, NA))
  expect_equal(.bv_grip_max(g), c(25, NA_real_, NA_real_))
})

test_that("weather_effects warns on mixed weather_level, supports state-day, controls, weights and joint exposures", {
  skip_if_not_installed("fixest")
  set.seed(5)
  n <- 3000
  st <- sample(c("Kerala", "Bihar", "Punjab", "Assam", "Odisha", "Gujarat"), n, TRUE)
  mo <- sample(1:12, n, TRUE)
  tmax <- 30 + rnorm(n, sd = 3)
  rain <- 100 + rnorm(n, sd = 40)
  ht <- 160 + rnorm(n, sd = 8)
  x <- tibble::tibble(
    survey = "nfhs3", state = st, year = 2006L, month = mo,
    weather_level = c("state-month", rep("state-day", n - 1L)),
    wt = 1, wt_alt = runif(n, 0.5, 2), tmax_c = tmax, rainfall_mm = rain, height = ht,
    fev1 = 2.0 + 0.02 * tmax + 0.001 * rain + 0.02 * ht + rnorm(n, sd = 0.05)
  )
  expect_warning(
    r <- weather_effects(x, "fev1",
      exposure = c("tmax_c", "rainfall_mm"), per = c(5, 100),
      controls = "height", weights = "wt_alt"
    ),
    "mixed"
  )
  expect_equal(r$fixed_effects, c("state x year-month", "state x year-month"))
  expect_equal(r$exposure, c("tmax_c", "rainfall_mm"))
  expect_equal(r$estimate, c(0.1, 0.1), tolerance = 0.05)
  x_sub <- x[-1, ]
  x_sub$grp2 <- rep(c("a", "b"), length.out = nrow(x_sub))
  x_sub$state[1] <- "SingletonState"
  r_unw <- weather_effects(x_sub, "fev1", "tmax_c", per = 5, by = "grp2", weights = FALSE)
  expect_equal(sum(r_unw$n[1:2]), r_unw$n[3])
  expect_equal(r_unw$n[3], nrow(x_sub) - 1L)
})
