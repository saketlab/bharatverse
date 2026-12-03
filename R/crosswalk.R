# Builds one long crosswalk (one row per indicator x survey x round) from:
#   health_crosswalk.csv   indicators across NFHS, LASI and HCES (estimable)
#   nfhs_lasi_crosswalk.csv NFHS fact sheet indicators and their LASI matches
#   .BV_NFHS_CROSSWALK / .BV_NFHS_RATES (nfhs.R)  variables and rates across NFHS rounds

.BV_COMPARABILITY <- c(
  direct = "direct", comparable_with_caveat = "with_caveats",
  partial = "with_caveats", conceptual = "conceptual"
)

# One topic vocabulary across the three crosswalks and the fact sheets
.BV_TOPICS <- c(
  "Behavioural risk factors" = "Tobacco and alcohol",
  "Older-adult chronic disease" = "Chronic diseases",
  "Household environment" = "Household",
  "Digital and social determinants" = "Digital access",
  "Household consumption and diet" = "Consumption",
  "Demography & fertility" = "Marriage and fertility",
  "Health & nutrition" = "Nutrition",
  "Adult nutrition" = "Nutrition",
  "Child feeding and nutrition" = "Nutrition",
  "Geography" = "Survey design",
  "Tables" = "Survey design",
  "Demographics" = "Population"
)

.bv_topic <- function(x) ifelse(x %in% names(.BV_TOPICS), unname(.BV_TOPICS[x]), x)

.bv_read_extdata <- function(file) {
  path <- system.file("extdata", file, package = "bharatverse", mustWork = TRUE)
  utils::read.csv(path, colClasses = "character", na.strings = "")
}

.bv_split <- function(x) trimws(strsplit(x, ",", fixed = TRUE)[[1]])

.bv_xw_rows <- function(indicator, label, topic, kind, comparability, survey, round, measured_as, note) {
  tibble::tibble(
    indicator = indicator, label = label, topic = .bv_topic(topic), kind = kind,
    comparability = comparability, survey = survey, round = round,
    measured_as = measured_as, note = note
  )
}

.bv_xw_health <- function() {
  h <- .bv_read_extdata("health_crosswalk.csv")
  dplyr::bind_rows(lapply(seq_len(nrow(h)), function(i) {
    r <- h[i, ]
    cmp <- .BV_COMPARABILITY[[r$comparability]]
    row <- function(survey, round, as) .bv_xw_rows(r$indicator, r$label, r$topic, "indicator", cmp, survey, round, as, r$methodological_note)
    dplyr::bind_rows(
      if (!is.na(r$nfhs_rounds)) lapply(.bv_split(r$nfhs_rounds), function(s) row(s, NA, r$nfhs_indicator %||% NA)),
      if (!is.na(r$lasi_indicator)) row("lasi", "Wave 1", r$lasi_indicator),
      if (!is.na(r$ics_rounds)) lapply(.bv_split(r$ics_rounds), function(s) row("hces", s, r$ics_indicator))
    )
  }))
}

.bv_xw_nfhs_lasi <- function(skip_nfhs) {
  b <- .bv_read_extdata("nfhs_lasi_crosswalk.csv")
  dplyr::bind_rows(lapply(seq_len(nrow(b)), function(i) {
    r <- b[i, ]
    cmp <- .BV_COMPARABILITY[[r$comparability]]
    row <- function(survey, round, as, label = r$nfhs_label) {
      .bv_xw_rows(r$nfhs_name, label, r$nfhs_topic, "indicator", cmp, survey, round, as, r$harmonization_notes)
    }
    lasi_as <- if (!is.na(r$lasi_name)) r$lasi_name else r$lasi_source
    first <- match(r$nfhs_name, b$nfhs_name) == i
    dplyr::bind_rows(
      if (first && !r$nfhs_name %in% skip_nfhs) lapply(.bv_split(r$nfhs_rounds), function(k) row(paste0("nfhs", k), NA, r$nfhs_name)),
      if (!is.na(lasi_as)) row("lasi", "Wave 1", lasi_as, r$lasi_label %|NA|% r$nfhs_label)
    )
  }))
}

.bv_xw_nfhs_rounds <- function() {
  v <- .BV_NFHS_CROSSWALK
  vars <- dplyr::bind_rows(lapply(paste0("nfhs", 1:5), function(s) {
    keep <- !is.na(v[[s]])
    .bv_xw_rows(
      v$concept[keep], gsub("_", " ", v$concept[keep]), v$category[keep], "variable",
      "direct", s, NA, v[[s]][keep], v$notes[keep]
    )
  }))
  r <- .BV_NFHS_RATES
  rates <- dplyr::bind_rows(lapply(paste0("nfhs", 1:5), function(s) {
    .bv_xw_rows(
      r$name, r$label, r$topic, "indicator", "direct", s, NA,
      paste0(s, "_", r$rate_type, "() ", r$rate_key), r$rule
    )
  }))
  dplyr::bind_rows(vars, rates)
}

.bv_crosswalk_long <- function() {
  if (is.null(.bv_cache$crosswalk)) {
    health <- .bv_xw_health()
    out <- dplyr::bind_rows(health, .bv_xw_nfhs_lasi(skip_nfhs = unique(health$indicator)), .bv_xw_nfhs_rounds())
    out <- out[!duplicated(out[c("indicator", "kind", "survey", "round", "measured_as")]), ]
    out$survey_order <- match(out$survey, .BV_SURVEYS$survey)
    out <- out[order(out$indicator, out$survey_order, out$round), setdiff(names(out), "survey_order")]
    .bv_cache$crosswalk <- out
  }
  .bv_cache$crosswalk
}

.bv_estimable <- function() .bv_read_extdata("health_crosswalk.csv")$indicator

#' Indicators that can be compared across surveys
#'
#' The catalogue of harmonised indicators: things measured the same way (or
#' nearly so) in more than one survey or survey round. Each row says which
#' surveys cover the indicator, how comparable they are, and whether
#' [compare_indicator()] can compute it from your data. Works offline.
#'
#' `comparability` is `"direct"` (same question and denominator),
#' `"with_caveats"` (small differences in recall period, age range or
#' denominator, explained in `note`) or `"conceptual"` (same idea, measured
#' differently). `kind` is `"indicator"` (an estimate such as a percentage or
#' rate) or `"variable"` (a raw variable, such as the survey weight, that has
#' different names in different NFHS rounds).
#'
#' @param topic Optional topic, such as `"Maternal care"`. See [list_topics()].
#' @param survey Optional survey ids: keep indicators covered by any of them.
#' @param comparability Optional subset of `c("direct", "with_caveats",
#'   "conceptual")`.
#' @param kind `"indicator"` (default), `"variable"` or `"all"`.
#' @return A tibble with one row per indicator: `indicator`, `label`, `topic`,
#'   `kind`, `comparability`, `surveys` (comma-separated), `n_surveys`,
#'   `can_estimate` and `note`.
#' @seealso [crosswalk()] for how each survey measures one indicator.
#' @export
#' @examples
#' harmonised_indicators()
#' harmonised_indicators(survey = c("lasi", "hces"))
#' harmonised_indicators(topic = "Household environment", comparability = "direct")
harmonised_indicators <- function(topic = NULL, survey = NULL, comparability = NULL,
                                  kind = c("indicator", "variable", "all")) {
  kind <- match.arg(kind)
  x <- .bv_crosswalk_filter(.bv_crosswalk_long(), topic, survey, kind)
  if (!nrow(x)) {
    return(tibble::tibble(
      indicator = character(), label = character(), topic = character(),
      kind = character(), comparability = character(), surveys = character(),
      n_surveys = integer(), can_estimate = logical(), note = character()
    ))
  }
  rank <- c(direct = 1L, with_caveats = 2L, conceptual = 3L)
  out <- dplyr::summarise(
    dplyr::group_by(x, .data$indicator, .data$kind),
    label = .data$label[1], topic = .data$topic[1],
    comparability = names(rank)[max(rank[.data$comparability])],
    surveys = paste(unique(.data$survey), collapse = ", "),
    n_surveys = length(unique(.data$survey)),
    note = .data$note[1],
    .groups = "drop"
  )
  out$can_estimate <- out$indicator %in% .bv_estimable()
  if (!is.null(comparability)) {
    comparability <- match.arg(comparability, c("direct", "with_caveats", "conceptual"), several.ok = TRUE)
    out <- out[out$comparability %in% comparability, , drop = FALSE]
  }
  out[order(out$topic, out$indicator), c(
    "indicator", "label", "topic", "kind", "comparability",
    "surveys", "n_surveys", "can_estimate", "note"
  )]
}

.bv_crosswalk_filter <- function(x, topic, survey, kind = "all") {
  if (kind != "all") x <- x[x$kind == kind, , drop = FALSE]
  if (!is.null(topic)) x <- x[tolower(x$topic) %in% tolower(topic), , drop = FALSE]
  if (!is.null(survey)) x <- x[x$indicator %in% x$indicator[x$survey %in% .bv_survey_ids(survey)], , drop = FALSE]
  x
}

#' How each survey measures an indicator
#'
#' The crosswalk: for one or more harmonised indicators, one row per survey
#' (and round) with the exact source variable or indicator and notes on what
#' differs between surveys.
#'
#' @param indicator Optional indicator ids from [harmonised_indicators()]. A
#'   single string that is not an id is searched for (plain text, any case)
#'   in ids and labels.
#' @param survey Optional survey ids to keep.
#' @return A tibble: `indicator`, `label`, `topic`, `kind`, `comparability`,
#'   `survey`, `round`, `measured_as` and `note`.
#' @export
#' @examples
#' crosswalk("electricity")
#' crosswalk("hypertension")
#' crosswalk(survey = "lasi")
crosswalk <- function(indicator = NULL, survey = NULL) {
  x <- .bv_crosswalk_long()
  if (!is.null(indicator)) {
    if (length(indicator) == 1L && !indicator %in% x$indicator) {
      key <- tolower(indicator)
      hit <- grepl(key, tolower(x$indicator), fixed = TRUE) | grepl(key, tolower(x$label), fixed = TRUE)
      if (!any(hit)) {
        .bv_abort(c(
          "x" = "No harmonised indicator matches {.val {indicator}}.",
          "i" = "See {.fn harmonised_indicators} or {.fn find_indicator}."
        ))
      }
      x <- x[x$indicator %in% x$indicator[hit], , drop = FALSE]
    } else {
      bad <- setdiff(indicator, x$indicator)
      if (length(bad)) .bv_abort("Unknown indicator{?s}: {.val {bad}}. See {.fn harmonised_indicators}.")
      x <- x[x$indicator %in% indicator, , drop = FALSE]
    }
  }
  if (!is.null(survey)) x <- x[x$survey %in% .bv_survey_ids(survey), , drop = FALSE]
  x
}

#' Topics of the harmonised indicators
#'
#' @return A tibble of `topic` and `n_indicators`.
#' @export
#' @examples
#' list_topics()
list_topics <- function() {
  x <- harmonised_indicators(kind = "all")
  out <- dplyr::count(x, .data$topic, name = "n_indicators")
  out[order(-out$n_indicators), ]
}
