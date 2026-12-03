test_that("list_surveys covers the surveys and context sources with stable columns", {
  x <- list_surveys()
  expect_equal(x$survey, c(paste0("nfhs", 1:5), "lasi", "hces", "cmse", "nhts", "tus", "census", "weather", "air"))
  expect_named(x, c(
    "survey", "type", "name", "years", "population", "measures", "unit",
    "package", "installed", "has_data"
  ))
  expect_true(all(nzchar(x$measures)))
  expect_true("nhts" %in% list_surveys(topic = "travel")$survey)
})

test_that("survey names users type resolve to ids", {
  expect_equal(.bv_survey_ids(c("NFHS-5", "consumption", "travel", "LASI")), c("nfhs5", "hces", "nhts", "lasi"))
  expect_equal(.bv_survey_ids("nfhs"), paste0("nfhs", 1:5))
  expect_error(.bv_survey_ids("dhs"), class = "bharatverse_unknown_survey")
})

test_that("describe_survey returns its parts and prints", {
  d <- describe_survey("lasi")
  expect_s3_class(d, "bharatverse_survey")
  expect_gt(nrow(d$indicators), 0L)
  expect_message(print(d), "Longitudinal Ageing Study")
})

test_that("harmonised_indicators is one row per indicator with known values", {
  h <- harmonised_indicators(kind = "all")
  expect_false(anyDuplicated(h[c("indicator", "kind")]) > 0)
  expect_true(all(h$comparability %in% c("direct", "with_caveats", "conceptual")))
  expect_true(all(h$n_surveys >= 1L))
  expect_false(any(names(.BV_TOPICS) %in% h$topic))
  expect_setequal(h$indicator[h$can_estimate], .bv_estimable())
  expect_true(all(grepl("lasi", harmonised_indicators(survey = "lasi")$surveys)))
})

test_that("crosswalk lists every survey that measures an indicator", {
  cw <- crosswalk("electricity")
  expect_true(all(c(paste0("nfhs", 1:5), "lasi", "hces") %in% cw$survey))
  expect_gt(nrow(crosswalk("hypertension")), 0L)
  expect_error(crosswalk("no such thing at all"), "No harmonised indicator")
  expect_true(all(crosswalk(survey = "hces")$survey == "hces"))
})

test_that("indicator search works offline", {
  expect_true(all(c("women_internet", "men_internet") %in% find_indicator("internet")$indicator))
  expect_true(all(list_indicators("hces")$survey == "hces"))
  expect_gt(nrow(list_topics()), 5L)
})

test_that("state names standardise and map to older borders", {
  expect_equal(standardise_state(c("Orissa", "NCT of Delhi")), c("Odisha", "Delhi"))
  expect_equal(match_state_borders(c("Telangana", "Jharkhand"), era = "nfhs1"), c("Andhra Pradesh", "Bihar"))
})

test_that("each indicator has one comparability and no duplicate crosswalk rows", {
  cw <- crosswalk()
  expect_false(anyDuplicated(cw[c("indicator", "kind", "survey", "round", "measured_as")]) > 0)
  h <- harmonised_indicators(kind = "all")
  direct <- harmonised_indicators(comparability = "direct")
  expect_true(all(direct$indicator %in% h$indicator[h$comparability == "direct"]))
  expect_equal(h$comparability[h$indicator == "improved_water"], "with_caveats")
  li <- list_indicators(c("lasi", "nfhs5"))
  expect_false(anyDuplicated(li[c("survey", "indicator")]) > 0)
})

test_that("bad survey input gives a clear error", {
  expect_error(describe_survey("nfhs"), "one survey")
  expect_error(survey_data_path(c("lasi", "hces")), "one survey")
  expect_error(list_indicators(NA), class = "bharatverse_unknown_survey")
  expect_error(crosswalk("anaemia (women"), "No harmonised indicator")
})

test_that("compare_indicator refuses state with residence", {
  expect_error(compare_indicator("electricity", by = "residence", state = "Kerala"), "national only")
})
