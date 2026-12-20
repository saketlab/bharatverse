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
  expect_true(all(grepl("lasi", harmonised_indicators(survey = "lasi", kind = "all")$surveys)))

  h_all <- harmonised_indicators(survey = c("nfhs", "lasi"), match = "all")
  expect_setequal(
    h_all$indicator,
    c("electricity", "population_under_15", "sex_ratio", "women_10yrs_school", "women_ever_attended_school")
  )
  expect_true(all(vapply(h_all$surveys, function(s) {
    all(c(paste0("nfhs", 1:5), "lasi") %in% trimws(strsplit(s, ",")[[1]]))
  }, logical(1))))
  expect_equal(nrow(harmonised_indicators(survey = c("nfhs1", "nhts"), match = "all")), 0L)
})

test_that("common_indicators intersects across surveys and degrades cleanly when packages are absent", {
  expect_error(common_indicators("lasi"), "at least two surveys")

  nl <- common_indicators(c("nfhs", "lasi"))
  expect_named(nl, c(
    "indicator", "label", "topic", "kind", "comparability",
    "surveys", "n_surveys", "source", "can_estimate", "estimate_with", "note"
  ))
  expect_setequal(
    nl$indicator,
    c("electricity", "population_under_15", "sex_ratio", "women_10yrs_school", "women_ever_attended_school")
  )
  expect_true(all(nl$source == "harmonised"))
  expect_false(any(nl$can_estimate)) # LASI electricity/demographics not in compare_indicator()

  n5l <- common_indicators(c("nfhs5", "lasi"))
  expect_true(all(c("hypertension_60plus", "diabetes_60plus") %in% n5l$indicator[n5l$can_estimate]))
  expect_true(all(n5l$estimate_with[n5l$can_estimate] == "compare_indicator"))

  nh <- common_indicators(c("nfhs", "hces"))
  expect_equal(nh$indicator, "electricity")
  expect_true(nh$can_estimate)
  expect_equal(nh$estimate_with, "compare_indicator")

  # offline, without member packages
  nfhs_harm <- common_indicators("nfhs", source = "harmonised")
  expect_true(all(c("electricity", "institutional_births", "tfr", "imr", "dpt_3") %in% nfhs_harm$indicator))
  expect_equal(nfhs_harm$estimate_with[nfhs_harm$indicator == "electricity"], "compare_indicator")
  expect_equal(nfhs_harm$estimate_with[nfhs_harm$indicator == "tfr"], "compare_nfhs")

  local_mocked_bindings(.bv_installed = function(pkg) pkg != "nfhs1")
  nfhs_partial <- common_indicators("nfhs")
  expect_true(all(nfhs_partial$source == "harmonised"))
  aud <- skipped(nfhs_partial)
  expect_equal(aud$survey, "nfhs1")
  expect_equal(aud$status, "package_missing")

  skip_if_not_installed("nfhs1")
  skip_if_not_installed("nfhs2")
  skip_if_not_installed("nfhs3")
  skip_if_not_installed("nfhs4")
  skip_if_not_installed("nfhs5")
  local_mocked_bindings(.bv_installed = function(pkg) requireNamespace(pkg, quietly = TRUE))
  nfhs_all <- common_indicators("nfhs")
  expect_equal(nrow(nfhs_all), 39L)
  expect_true(all(c("stunting", "underweight", "wasting", "female_sterilization", "women_married_before_18") %in% nfhs_all$indicator))
  expect_false("penta_or_dpt_3" %in% nfhs_all$indicator) # deduplicated against dpt_3
  expect_true(all(nfhs_all$can_estimate))
  expect_equal(nrow(common_indicators("nfhs", source = "factsheet")), 30L)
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

test_that("fuzzy indicator search matches typos, spelling variants, and multi-word queries", {
  m <- find_indicator("measels", fuzzy = TRUE)
  expect_true("similarity" %in% names(m))
  expect_true("measles_1" %in% m$indicator)
  expect_true(all(diff(m$similarity) <= 0))
  expect_true(all(m$similarity >= 0.75))

  cs <- find_indicator("cesarean", fuzzy = TRUE)
  expect_true(all(c("caesarean", "caesarean_public", "caesarean_private") %in% cs$indicator))

  mv <- find_indicator("measels vaccine", fuzzy = TRUE)
  expect_true("measles_1" %in% mv$indicator)
  expect_false("electricity" %in% mv$indicator)

  none <- find_indicator("xyzzyfoobar", fuzzy = TRUE)
  expect_equal(nrow(none), 0L)
  expect_true("similarity" %in% names(none))

  strict <- find_indicator("measels", fuzzy = TRUE, fuzzy_threshold = 0.99)
  expect_equal(nrow(strict), 0L)
  expect_error(find_indicator("measles", fuzzy = "yes"), "TRUE or FALSE")
  expect_error(find_indicator("measles", fuzzy = TRUE, fuzzy_threshold = 1.5), "between 0 and 1")

  expect_error(crosswalk("cesarean"), "fuzzy = TRUE")
  cw_cs <- crosswalk("cesarean", fuzzy = TRUE)
  expect_true("caesarean" %in% cw_cs$indicator)
  expect_true("similarity" %in% names(cw_cs))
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

test_that("install hints name the GitHub owner of each package", {
  expect_equal(
    .bv_install_cmd(c("lasi", "educationsurveyindia")),
    c('pak::pak("saketlab/lasi")', 'pak::pak("saketlab/educationsurveyindia")')
  )
})
