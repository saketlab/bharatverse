test_that("data folders are found under the data root only when built", {
  root <- withr::local_tempdir()
  withr::local_options(bharatverse.data_dir = NULL, lasi.data_dir = NULL, nfhs5.data_dir = NULL)
  withr::local_envvar(BHARATVERSE_DATA_DIR = "", NHTS_PATH = "")
  dir.create(file.path(root, "lasi"))
  file.create(file.path(root, "lasi", "individual.parquet"))
  dir.create(file.path(root, "nfhs5", "raw"), recursive = TRUE)

  set_data_dir(root)
  expect_equal(survey_data_path("lasi"), normalizePath(file.path(root, "lasi")))
  expect_true(is.na(survey_data_path("nfhs5", must_exist = FALSE)))
  expect_error(survey_data_path("nfhs5"), class = "bharatverse_no_data")
  expect_equal(list_surveys()$has_data[list_surveys()$survey == "lasi"], TRUE)
  set_data_dir(NULL)
})

test_that("multi-survey searches skip unusable surveys and say why", {
  withr::local_options(bharatverse.data_dir = withr::local_tempdir(), nfhs5.data_dir = NULL)
  res <- find_variable("weight", surveys = "nfhs5")
  expect_equal(nrow(res), 0L)
  expect_true(skipped(res)$status %in% c("package_missing", "no_data"))
  expect_error(find_variable(""), "non-empty")
})

test_that("compare_indicator rejects indicators it cannot estimate", {
  expect_error(compare_indicator("not_an_indicator"), "Cannot estimate")
})
