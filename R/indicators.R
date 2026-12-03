# Each survey's own published indicator list, as a common tibble
.bv_survey_indicators <- function(survey) {
  spec <- .bv_spec(survey)
  if (!.bv_installed(spec$package)) {
    return(NULL)
  }
  if (grepl("^nfhs", survey) || survey == "lasi") {
    fs <- getExportedValue(spec$package, paste0(spec$package, "_factsheet_indicators"))()
    return(tibble::tibble(
      survey = survey, indicator = fs$name, label = fs$label,
      topic = .bv_topic(fs$topic), source = "fact sheet"
    ))
  }
  if (survey == "tus") {
    # ICATUS 2016 activity divisions (TUS 2019 and 2024); estimate with timeusesurveyindia::tus_time_spent()
    a <- timeusesurveyindia::tus_activity_codes(era = "icatus2016")
    a <- a[!duplicated(a$division), ]
    return(tibble::tibble(
      survey = survey, indicator = paste0("time_", a$division),
      label = paste("Time spent on", tolower(a$division_label)),
      topic = "Time use", source = "activity classification"
    ))
  }
  if (survey == "nhts") {
    ids <- unique(householdtravelsurveyindia::pib_factsheet()$indicator)
    return(tibble::tibble(
      survey = survey, indicator = ids, label = gsub("_", " ", ids),
      topic = "Travel", source = "fact sheet"
    ))
  }
  NULL
}

#' List the indicators each survey provides
#'
#' Combines the harmonised indicators (comparable across surveys) with each
#' survey's own fact sheet indicators. The fact sheet lists come from the
#' member packages, so they appear only for packages you have installed. Works
#' without any survey data.
#'
#' @param survey Optional survey ids from [list_surveys()].
#' @param topic Optional text to match in `topic`.
#' @return A tibble with `survey`, `indicator`, `label`, `topic`, `source`
#'   (`"harmonised"`, `"fact sheet"` or, for `tus`, `"activity classification"`) and `harmonised` (`TRUE` when the
#'   indicator also appears in [harmonised_indicators()]).
#' @seealso [find_indicator()] to search this list.
#' @export
#' @examples
#' list_indicators("hces")
#' list_indicators(topic = "vaccination")
list_indicators <- function(survey = NULL, topic = NULL) {
  ids <- .bv_survey_ids(survey)
  xw <- .bv_crosswalk_long()
  xw <- xw[xw$kind == "indicator" & xw$survey %in% ids, , drop = FALSE]
  harm <- tibble::tibble(
    survey = xw$survey, indicator = xw$indicator,
    label = xw$label, topic = xw$topic, source = "harmonised"
  )
  harm <- harm[!duplicated(harm[c("survey", "indicator")]), ]
  own <- dplyr::bind_rows(lapply(ids, .bv_survey_indicators))
  if (nrow(own)) own <- own[!paste(own$survey, own$indicator) %in% paste(harm$survey, harm$indicator), , drop = FALSE]
  out <- dplyr::bind_rows(harm, own)
  out$harmonised <- out$indicator %in% xw$indicator
  if (!is.null(topic)) out <- out[grepl(topic, out$topic, ignore.case = TRUE), , drop = FALSE]
  out[order(match(out$survey, .BV_SURVEYS$survey), out$topic, out$indicator), ]
}

#' Search indicators by keyword
#'
#' Looks for `pattern` in indicator ids, labels and topics across the surveys.
#'
#' @param pattern Text to look for, case-insensitive (a regular expression).
#' @inheritParams list_indicators
#' @return The matching rows of [list_indicators()].
#' @seealso [find_variable()] to search raw survey variables.
#' @export
#' @examples
#' find_indicator("anaemia|anemia")
#' find_indicator("internet")
find_indicator <- function(pattern, survey = NULL) {
  if (!is.character(pattern) || length(pattern) != 1L || !nzchar(pattern)) {
    .bv_abort("{.arg pattern} must be a single non-empty string.")
  }
  x <- list_indicators(survey)
  hit <- grepl(pattern, x$indicator, ignore.case = TRUE) |
    grepl(pattern, x$label, ignore.case = TRUE) |
    grepl(pattern, x$topic, ignore.case = TRUE)
  x[hit, , drop = FALSE]
}
