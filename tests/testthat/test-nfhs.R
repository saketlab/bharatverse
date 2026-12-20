test_that(".bv_nfhs_pkg identifies NFHS connections even without nfhs_pkg attribute", {
  expect_identical(.bv_nfhs_pkg(structure(list(), nfhs_pkg = "nfhs5")), "nfhs5")
  expect_identical(.bv_nfhs_pkg(structure(list(), bv_survey = "nfhs4")), "nfhs4")
  # older nfhs5_connect() builds set no nfhs_pkg
  legacy_con5 <- structure(list(), nfhs5_partition = character(), nfhs5_data_dir = "/tmp/nfhs5")
  expect_identical(.bv_nfhs_pkg(legacy_con5), "nfhs5")
  # no package attributes at all
  expect_identical(.bv_cons_pkgs(list(nfhs5 = list())), "nfhs5")
  expect_error(.bv_nfhs_pkg(list()), "Cannot tell which NFHS package")
})

test_that("compare_nfhs handles connections missing nfhs_pkg and suggests compare_indicator()", {
  con1 <- structure(list(), nfhs_pkg = "nfhs1")
  con5_legacy <- structure(list(), nfhs5_partition = character())

  fake_fn <- function(pkg, name) {
    if (name == "factsheet_indicators") {
      return(function() {
        if (pkg == "nfhs5") {
          tibble::tibble(indicator = c(7L, 62L), name = c("electricity", "measles_1"), topic = c("Household", "Child vaccination"), label = c("Electricity", "Measles 1"), recode = c("pr", "kr"), status = "reproduces", note = NA_character_)
        } else {
          tibble::tibble(indicator = 7L, name = "electricity", topic = "Household", label = "Electricity", recode = "hr", status = "reproduces", note = NA_character_)
        }
      })
    }
    if (name == "factsheet") {
      return(function(con, level = "state", indicators = NULL, ...) {
        tibble::tibble(
          indicator = ifelse(indicators == "measles_1", 62L, 7L),
          name = indicators,
          v024 = NA_integer_,
          residence = "total",
          value = 50,
          n = 100L
        )
      })
    }
    stop("unexpected fn: ", name)
  }

  local_mocked_bindings(.bv_nfhs_fn = fake_fn)

  # legacy connection without nfhs_pkg
  res_el <- compare_nfhs(list(con1, con5_legacy), indicators = "electricity")
  expect_equal(res_el$round, c("NFHS-1", "NFHS-5"))

  # missing from the NFHS-1 fact sheet, but compare_indicator() covers all rounds
  expect_warning(
    res_m <- suppressMessages(compare_nfhs(list(con1, con5_legacy), indicators = "measles_1")),
    'compare_indicator\\("measles_1", surveys = "nfhs"\\)'
  )
  expect_equal(res_m$round, "NFHS-5")

  # not in any round's fact sheet
  expect_error(
    suppressMessages(compare_nfhs(list(con1, con5_legacy), indicators = "anc_any")),
    'compare_indicator\\("anc_any", surveys = "nfhs"\\)'
  )

  expect_error(
    suppressMessages(compare_nfhs(list(con1, con5_legacy), indicators = "tfr")),
    'type = "fertility"'
  )
})

test_that("nfhs_history suggests compare_indicator() for harmonised-only and partial fact sheet indicators", {
  skip_if_not_installed("nfhs5")

  expect_error(
    nfhs_history("anc_any"),
    'compare_indicator\\("anc_any", surveys = "nfhs"\\)'
  )

  # fact sheet name differs (penta_or_dpt_3)
  expect_error(
    nfhs_history("dpt_3"),
    'compare_indicator\\("dpt_3", surveys = "nfhs"\\)'
  )
  expect_error(
    nfhs_history("dpt_3"),
    'nfhs_history\\("penta_or_dpt_3"\\)'
  )

  # only nfhs5 has measles_1
  real_fn <- .bv_nfhs_fn
  local_mocked_bindings(
    .bv_nfhs_fn = function(pkg, name) {
      if (name == "factsheet_indicators" && pkg != "nfhs5") {
        return(function() {
          d <- real_fn(pkg, name)()
          d[d$name != "measles_1", , drop = FALSE]
        })
      }
      real_fn(pkg, name)
    }
  )

  skip_if_not_installed("nfhs1")
  expect_warning(
    h <- nfhs_history("measles_1", rounds = c(1L, 5L)),
    'compare_indicator\\("measles_1", surveys = "nfhs"\\)'
  )
  expect_match(h$note[h$round_num == 1L], "compare_indicator")
  expect_output(print(h), 'compare_indicator\\("measles_1", surveys = "nfhs"\\)')
})
