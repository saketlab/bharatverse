# backends in estimate-{nfhs,lasi,hces}.R all return .bv_hc_format_rows() rows

.BV_NFHS_META <- list(
  nfhs1 = list(round = "NFHS-1 (1992-93)", year = 1992.5),
  nfhs2 = list(round = "NFHS-2 (1998-99)", year = 1998.5),
  nfhs3 = list(round = "NFHS-3 (2005-06)", year = 2005.5),
  nfhs4 = list(round = "NFHS-4 (2015-16)", year = 2015.5),
  nfhs5 = list(round = "NFHS-5 (2019-21)", year = 2020.0)
)

.BV_ICS_META <- list(
  "HCES-2022-23" = list(round = "HCES 2022-23", year = 2023.0),
  "HCES-2023-24" = list(round = "HCES 2023-24", year = 2024.0)
)

.bv_empty_health_series <- function() {
  tibble::tibble(
    survey = character(), round = character(), year = numeric(),
    indicator = character(), label = character(), state = character(),
    residence = character(), value = numeric(), n = integer(),
    unit = character(), comparability = character()
  )
}

# re-aggregate when pre-2020 UTs merge into one name (DNH + Daman & Diu)
.bv_hc_collapse_states <- function(df, scale = 100) {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }
  df$state <- ifelse(df$state == "All India", "All India", suppressWarnings(standardise_state(df$state)))
  df <- df[!is.na(df$state) & !is.na(df$residence) & df$den > 0, , drop = FALSE]
  if (nrow(df) == 0) {
    return(df)
  }
  agg <- dplyr::summarise(
    dplyr::group_by(df, .data$state, .data$residence),
    num = sum(.data$num, na.rm = TRUE),
    den = sum(.data$den, na.rm = TRUE),
    n = as.integer(sum(.data$n, na.rm = TRUE)),
    .groups = "drop"
  )
  agg$value <- scale * agg$num / agg$den
  agg[, c("state", "residence", "value", "n"), drop = FALSE]
}

# survey_family unused; kept so the ported backends need no edits
.bv_hc_format_rows <- function(df, source, survey_family, round_label, year, meta_row) {
  if (is.null(df) || nrow(df) == 0) {
    return(.bv_empty_health_series())
  }
  tibble::tibble(
    survey = source,
    round = round_label,
    year = as.numeric(year),
    indicator = meta_row$indicator,
    label = meta_row$label,
    state = as.character(df$state),
    residence = as.character(df$residence),
    value = as.numeric(df$value),
    n = as.integer(df$n),
    unit = meta_row$unit,
    comparability = .BV_COMPARABILITY[[meta_row$comparability]]
  )
}

#' Estimate a harmonised indicator in every survey that measures it
#'
#' Computes survey-weighted estimates from your local microdata, using the same
#' definition in each survey as far as the surveys allow, and returns one tidy
#' table ready to plot. Surveys you lack the package or data for are skipped;
#' [skipped()] lists them with the fix.
#'
#' Only indicators with `can_estimate = TRUE` in [harmonised_indicators()] can
#' be computed here. For NFHS fact sheet indicators and rates across rounds,
#' use [compare_nfhs()].
#'
#' How the surveys are aligned:
#' - **LASI** older-adult indicators are restricted to ages 60 and over.
#' - **HCES** (2022-23 and 2023-24) extends household indicators past NFHS-5
#'   and adds MPCE (excluding imputed rent), health spending share and the
#'   share of ultra-processed (NOVA 4) food.
#' - **States** are standardised with [standardise_state()]; merged UTs are
#'   combined from weighted numerators and denominators.
#' Read `note` in [crosswalk()] for the remaining differences between surveys.
#'
#' @param indicator Indicator ids from [harmonised_indicators()].
#' @param surveys Optional survey ids; default every survey that measures the
#'   indicator. Use `"nfhs"` for all five NFHS rounds.
#' @param by `"national"`, `"residence"` (rural, urban and total) or `"state"`.
#' @param state Optional state names (any spelling [standardise_state()]
#'   understands); implies `by = "state"`. Cannot be combined with
#'   `by = "residence"`.
#' @return A tibble: `survey`, `round`, `year`, `indicator`, `label`, `state`,
#'   `residence`, `value`, `n`, `unit` and `comparability`.
#' @export
#' @examples
#' \dontrun{
#' x <- compare_indicator(c("electricity", "clean_cooking_fuel"))
#' skipped(x)
#' compare_indicator("institutional_births", surveys = "nfhs", by = "residence")
#' }
compare_indicator <- function(indicator, surveys = NULL, by = c("national", "residence", "state"),
                              state = NULL) {
  by <- match.arg(by)
  if (!is.null(state) && by == "residence") {
    .bv_abort("Estimates by residence are national only; drop {.arg state} or use {.code by = \"state\"}.")
  }
  if (!is.null(state)) by <- "state"
  xwalk <- tibble::as_tibble(.bv_read_extdata("health_crosswalk.csv"))
  bad <- setdiff(indicator, xwalk$indicator)
  if (length(bad)) {
    .bv_abort(c(
      "x" = "Cannot estimate {.val {bad}}.",
      "i" = "Use an indicator with {.code can_estimate = TRUE} in {.fn harmonised_indicators}."
    ))
  }
  xwalk <- xwalk[match(indicator, xwalk$indicator), , drop = FALSE]
  # surveys the backends can compute, from the same table they read
  covered <- unique(c(
    unlist(lapply(stats::na.omit(xwalk$nfhs_rounds), .bv_split)),
    if (any(!is.na(xwalk$lasi_indicator))) "lasi",
    if (any(!is.na(xwalk$ics_rounds))) "hces"
  ))
  want <- intersect(covered, .bv_default_surveys(surveys))

  parts <- list()
  audits <- lapply(setdiff(.bv_default_surveys(surveys), covered), .bv_audit_row,
    status = "unsupported", detail = "No estimate for this indicator from this survey (see crosswalk())"
  )
  ready <- Filter(function(s) {
    why <- .bv_unavailable(s)
    if (!is.null(why)) audits[[length(audits) + 1L]] <<- why
    is.null(why)
  }, want)

  nfhs <- intersect(ready, names(.BV_NFHS_META))
  if (length(nfhs)) {
    r <- .bv_hc_fetch_nfhs(xwalk$indicator, by, nfhs, xwalk)
    parts$nfhs <- r$data
    audits <- c(audits, list(r$audit))
  }
  if ("lasi" %in% ready) {
    r <- .bv_hc_fetch_lasi(xwalk$indicator, by, xwalk)
    parts$lasi <- r$data
    audits <- c(audits, list(r$audit))
  }
  if ("hces" %in% ready) {
    r <- .bv_hc_fetch_ics(xwalk$indicator, by, names(.BV_ICS_META), xwalk)
    parts$hces <- r$data
    audits <- c(audits, list(r$audit))
  }

  out <- dplyr::bind_rows(c(list(.bv_empty_health_series()), unname(parts)))
  if (!is.null(state)) out <- out[out$state %in% standardise_state(state), , drop = FALSE]
  out <- out[order(match(out$indicator, indicator), out$year, out$state, out$residence), , drop = FALSE]
  attr(out, "bv_audit") <- dplyr::bind_rows(audits)
  out
}
