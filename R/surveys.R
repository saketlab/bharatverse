# survey registry; subdir is the folder name under the data root
.BV_SURVEYS <- tibble::tribble(
  ~survey, ~name, ~years, ~rounds, ~population, ~measures, ~unit, ~package, ~connect, ~find, ~option, ~subdir, ~access, ~short_name, ~colour, ~owner,
  "nfhs1", "National Family Health Survey 1 (NFHS-1)", "1992-93", "1",
  "Ever-married women 13-49 and their households",
  "Fertility, family planning, maternal and child health, child mortality, immunisation, child nutrition",
  "Household, woman, child", "nfhs1", "nfhs1_connect", "nfhs1_find", "nfhs1.data_dir", "nfhs1",
  "DHS Program, free registration", "NFHS-1", "pink", "saketlab",
  "nfhs2", "National Family Health Survey 2 (NFHS-2)", "1998-99", "1",
  "Ever-married women 15-49 and their households",
  "Fertility, family planning, maternal and child health, child mortality, nutrition, anaemia (first biomarkers)",
  "Household, woman, child", "nfhs2", "nfhs2_connect", "nfhs2_find", "nfhs2.data_dir", "nfhs2",
  "DHS Program, free registration", "NFHS-2", "indigo", "saketlab",
  "nfhs3", "National Family Health Survey 3 (NFHS-3)", "2005-06", "1",
  "Women 15-49, men 15-54 and their households",
  "Fertility, family planning, maternal and child health, nutrition, anaemia, HIV, domestic violence",
  "Household, woman, man, child, couple", "nfhs3", "nfhs3_connect", "nfhs3_find", "nfhs3.data_dir", "nfhs3",
  "DHS Program, free registration", "NFHS-3", "teal", "saketlab",
  "nfhs4", "National Family Health Survey 4 (NFHS-4)", "2015-16", "1",
  "Women 15-49, men 15-54 and their households; district-representative",
  "Fertility, maternal and child health, nutrition, anaemia, blood pressure, blood glucose, tobacco, domestic violence",
  "Household, woman, man, child, couple", "nfhs4", "nfhs4_connect", "nfhs4_find", "nfhs4.data_dir", "nfhs4",
  "DHS Program, free registration", "NFHS-4", "blue", "saketlab",
  "nfhs5", "National Family Health Survey 5 (NFHS-5)", "2019-21", "1",
  "Women 15-49, men 15-54 and their households; district-representative",
  "Fertility, maternal and child health, nutrition, anaemia, blood pressure, blood glucose, tobacco, internet use, domestic violence",
  "Household, woman, man, child, couple", "nfhs5", "nfhs5_connect", "nfhs5_find", "nfhs5.data_dir", "nfhs5",
  "DHS Program, free registration", "NFHS-5", "orange", "saketlab",
  "lasi", "Longitudinal Ageing Study in India (LASI), Wave 1", "2017-18", "Wave 1",
  "Adults 45 and older and their spouses (73,396 people)",
  "Chronic disease, biomarkers, functional and cognitive health, mental health, health care use, work, retirement, pensions, family and social support",
  "Household, person", "lasi", "lasi_connect", "lasi_find", "lasi.data_dir", "lasi",
  "IIPS, free registration", "LASI", "green", "saketlab",
  "hces", "NSS Household Consumption Expenditure Surveys (HCES)", "1983 to 2023-24", "38th to HCES 2023-24 (28 datasets)",
  "Households (all members)",
  "Monthly per capita consumption expenditure (MPCE), spending and quantities by item, food groups, nutrient intake",
  "Household, item", "consumptionsurveyindia", "ics_connect", NA, "ics.data_dir", "consumption_parquet",
  "MoSPI microdata portal, API key (MOSPI_KEY)", "HCES", "purple", "saketlab",
  "cmse", "NSS Comprehensive Modular Survey: Education (CMS-E)", "2025", "80th",
  "Households and all their members",
  "School and college attendance, type of institution, spending on education, private coaching",
  "Household, person", "educationsurveyindia", "esi_connect", "esi_find", "esi.data_dir", "education",
  "MoSPI microdata portal, API key (MOSPI_KEY)", "CMS-E", "red", "saketlab",
  "nhts", "National Household Travel Survey (NHTS)", "2025-26", "80th",
  "Households and all their members",
  "Trips, trip purpose, commute time and cost, mode of travel, departure times, vehicle ownership",
  "Household, person, trip", "householdtravelsurveyindia", NA, NA, NA, "nhts",
  "MoSPI microdata portal, API key (MOSPI_KEY)", "NHTS", "yellow", "saketlab",
  "tus", "Time Use Survey (TUS)", "1998, 2019, 2024", "TUS-1998 (six states), TUS-2019, TUS-2024",
  "Household members aged 6 and older; one 24-hour activity diary each",
  "Time spent on paid work, unpaid domestic and care work, learning, travel, leisure, sleep and self-care",
  "Household, person, activity", "timeusesurveyindia", "tus_connect", NA, "tus.data_dir", "timeuse_parquet",
  "MoSPI microdata portal, API key (MOSPI_KEY)", "TUS", "gray", "saketlab",
  # context sources: downloaded on demand, no microdata
  "census", "Census of India and population projections", "1901 to 2036", "Censuses 1901-2011; projections 2011-2036",
  "Everyone, counted by state, district and sub-district",
  "Population (denominators), age and sex, literacy, workers, housing, languages, SC/ST",
  "State, district, sub-district", "censusindia", NA, NA, NA, NA,
  "Open; downloaded on demand", NA, NA, "saketlab",
  "weather", "IMD gridded rainfall and temperature", "1901 onwards (rainfall), 1951 onwards (temperature)", "Daily grids",
  "Places: 0.25 degree rainfall grid, 1 degree temperature grid",
  "Rainfall, daily maximum and minimum temperature",
  "Grid cell, aggregated to state", "varunayan", NA, NA, NA, NA,
  "Open; downloaded on demand", NA, NA, "saketlab",
  "air", "Satellite PM2.5 (Washington University, V6GL03)", "1998 onwards", "Monthly grids",
  "Places: 0.01 degree global grid",
  "Fine particulate matter (PM2.5) concentration",
  "Grid cell, aggregated to state", "vayuayan", NA, NA, NA, NA,
  "Open; downloaded on demand (one global file per month)", NA, NA, "saketlab"
)
.BV_SURVEYS$type <- ifelse(.BV_SURVEYS$survey %in% c("census", "weather", "air"), "context", "survey")

.BV_ALIASES <- c(
  "nfhs-1" = "nfhs1", "nfhs-2" = "nfhs2", "nfhs-3" = "nfhs3", "nfhs-4" = "nfhs4", "nfhs-5" = "nfhs5",
  "lasi-1" = "lasi", "lasi wave 1" = "lasi",
  "consumption" = "hces", "consumptionsurveyindia" = "hces", "ics" = "hces", "nss consumption" = "hces",
  "education" = "cmse", "educationsurveyindia" = "cmse", "esi" = "cmse", "cms-e" = "cmse",
  "travel" = "nhts", "householdtravelsurveyindia" = "nhts",
  "time use" = "tus", "timeuse" = "tus", "timeusesurveyindia" = "tus",
  "censusindia" = "census", "population" = "census",
  "climate" = "weather", "rainfall" = "weather", "temperature" = "weather", "varunayan" = "weather",
  "air quality" = "air", "pm2.5" = "air", "pm25" = "air", "vayuayan" = "air"
)

# "nfhs" expands to all rounds
.bv_survey_ids <- function(x, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(.BV_SURVEYS$survey)
  }
  if (!is.character(x) || anyNA(x)) {
    .bv_abort("Surveys must be given as names, such as {.val nfhs5}. See {.fn list_surveys}.",
      class = "bharatverse_unknown_survey", call = call
    )
  }
  key <- tolower(trimws(x))
  key <- unlist(lapply(key, function(k) if (k == "nfhs") paste0("nfhs", 1:5) else k))
  out <- ifelse(key %in% .BV_SURVEYS$survey, key, unname(.BV_ALIASES[key]))
  bad <- key[is.na(out)]
  if (length(bad)) {
    .bv_abort(c(
      "x" = "Unknown survey{?s}: {.val {bad}}.",
      "i" = "Known surveys: {.val {(.BV_SURVEYS$survey)}}. See {.fn list_surveys}."
    ), class = "bharatverse_unknown_survey", call = call)
  }
  unique(out)
}

# household surveys only
.bv_default_surveys <- function(x) {
  if (is.null(x)) .BV_SURVEYS$survey[.BV_SURVEYS$type == "survey"] else .bv_survey_ids(x)
}

.bv_spec <- function(survey, call = rlang::caller_env()) {
  id <- .bv_survey_ids(survey, call = call)
  if (length(id) != 1L) {
    .bv_abort(c(
      "x" = "Give one survey here, not {length(id)}: {.val {id}}.",
      "i" = "For example {.val {id[1]}}."
    ), call = call)
  }
  as.list(.BV_SURVEYS[match(id, .BV_SURVEYS$survey), ])
}

.bv_install_cmd <- function(pkg) {
  sprintf('pak::pak("%s/%s")', .BV_SURVEYS$owner[match(pkg, .BV_SURVEYS$package)], pkg)
}

.bv_installed <- function(pkg) vapply(pkg, requireNamespace, logical(1), quietly = TRUE)

#' List the surveys bharatverse covers
#'
#' The starting point: which surveys exist, what years they cover, who they
#' interviewed, what they measure, and whether you have the package and the
#' data to use them. Works offline and needs none of the member packages.
#'
#' Besides the household surveys (`type = "survey"`), it lists three context
#' sources (`type = "context"`) that describe places rather than people:
#' `census` (population and its make-up), `weather` (IMD rainfall and
#' temperature) and `air` (satellite PM2.5). They download on demand, so their
#' `has_data` is `TRUE` once their package is installed. Use them through
#' [population()], [weather()], [air_quality()] and [add_context()].
#'
#' @param topic Optional text to search in `measures` (for example
#'   `"nutrition"` or `"travel"`).
#' @return A tibble with one row per survey or source: `survey` (the id every
#'   other function takes), `type`, `name`, `years`, `population`,
#'   `measures`, `unit`, `package`, `installed` and `has_data`.
#' @seealso [describe_survey()] for one survey in detail,
#'   [harmonised_indicators()] for indicators comparable across surveys.
#' @export
#' @examples
#' list_surveys()
#' list_surveys(topic = "nutrition")
list_surveys <- function(topic = NULL) {
  out <- .BV_SURVEYS
  if (!is.null(topic)) {
    out <- out[grepl(topic, out$measures, ignore.case = TRUE), , drop = FALSE]
  }
  out$installed <- unname(.bv_installed(out$package))
  out$has_data <- ifelse(out$type == "context", out$installed, vapply(
    out$survey, function(s) !is.na(survey_data_path(s, must_exist = FALSE)), logical(1),
    USE.NAMES = FALSE
  ))
  out[, c("survey", "type", "name", "years", "population", "measures", "unit", "package", "installed", "has_data")]
}

#' Describe one survey
#'
#' Prints what a survey measures, who it covers, how to get its data, whether
#' your setup is ready, and which harmonised indicators it contributes to.
#'
#' @param survey A survey id from [list_surveys()] (or a common name such as
#'   `"NFHS-5"` or `"consumption"`).
#' @return Invisibly, a list with the survey's registry entry, its status and
#'   its harmonised indicators.
#' @export
#' @examples
#' describe_survey("lasi")
#' describe_survey("NFHS-5")
describe_survey <- function(survey) {
  spec <- .bv_spec(survey)
  path <- survey_data_path(spec$survey, must_exist = FALSE)
  ind <- harmonised_indicators(survey = spec$survey)
  x <- list(
    spec = spec, installed = unname(.bv_installed(spec$package)),
    data_path = path, indicators = ind
  )
  structure(x, class = "bharatverse_survey")
}

#' @export
print.bharatverse_survey <- function(x, ...) {
  s <- x$spec
  cli::cli_h1(s$name)
  cli::cli_dl(c(
    "Survey id" = "{.val {s$survey}}",
    "Years" = s$years,
    "Rounds" = s$rounds,
    "Who" = s$population,
    "Measures" = s$measures,
    "Units" = s$unit,
    "Data access" = s$access
  ))
  cli::cli_h2("Your setup")
  if (x$installed) {
    cli::cli_alert_success("Package {.pkg {s$package}} is installed.")
  } else {
    cli::cli_alert_danger("Package {.pkg {s$package}} is not installed: {.code {(.bv_install_cmd(s$package))}}")
  }
  if (s$type == "context") {
    cli::cli_alert_info("Downloads on demand: see {.fn add_context}.")
  } else if (!is.na(x$data_path)) {
    cli::cli_alert_success("Data found at {.path {x$data_path}}.")
  } else {
    cli::cli_alert_danger("No data found. Build it with {.pkg {s$package}}, then {.code set_data_dir()}.")
  }
  cli::cli_h2("Harmonised indicators ({nrow(x$indicators)})")
  if (nrow(x$indicators)) {
    shown <- utils::head(x$indicators$indicator, 12)
    cli::cli_text("{.val {shown}}{if (nrow(x$indicators) > 12) ' ...' else ''}")
    cli::cli_text("See {.code harmonised_indicators(survey = \"{s$survey}\")}.")
  } else {
    cli::cli_text("None yet. Use {.code list_indicators(\"{s$survey}\")} for this survey's own indicators.")
  }
  invisible(x)
}
