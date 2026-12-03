#' Search survey variables by keyword
#'
#' Searches variable names and labels in every survey you have data for, and
#' returns one table. Surveys you cannot search yet are skipped; [skipped()]
#' says why and how to fix it. The travel survey (`nhts`) is searched from its
#' file layout and needs only its package, not its data.
#'
#' @param pattern Plain text to look for in names and labels, any case.
#' @param surveys Survey ids from [list_surveys()]. Default: all of them.
#' @return A tibble with `survey`, `table`, `variable` and `label`.
#' @seealso [find_indicator()] to search ready-made indicators instead.
#' @export
#' @examples
#' res <- find_variable("vehicle", surveys = "nhts")
#' res
#' skipped(res)
find_variable <- function(pattern, surveys = NULL) {
  if (!is.character(pattern) || length(pattern) != 1L || !nzchar(pattern)) {
    .bv_abort("{.arg pattern} must be a single non-empty string.")
  }
  runs <- lapply(.bv_default_surveys(surveys), .bv_find_variable_one, pattern = pattern)
  out <- dplyr::bind_rows(lapply(runs, `[[`, "data"))
  if (!nrow(out)) {
    out <- tibble::tibble(
      survey = character(), table = character(),
      variable = character(), label = character()
    )
  }
  attr(out, "bv_audit") <- dplyr::bind_rows(lapply(runs, `[[`, "audit"))
  out
}

.bv_find_variable_one <- function(survey, pattern) {
  spec <- .bv_spec(survey)
  if (spec$type == "context") {
    return(list(audit = .bv_audit_row(survey, "unsupported", 0L, "Context source; no survey variables")))
  }
  if (survey == "nhts") {
    if (!.bv_installed(spec$package)) {
      return(list(audit = .bv_unavailable(survey)))
    }
    lay <- .bv_nhts_layout()
    key <- tolower(pattern)
    hit <- grepl(key, tolower(lay$name), fixed = TRUE) | grepl(key, tolower(lay$label), fixed = TRUE)
    df <- tibble::tibble(survey = survey, table = lay$table[hit], variable = lay$name[hit], label = lay$label[hit])
    return(.bv_find_result(survey, df))
  }
  why <- .bv_unavailable(survey)
  if (!is.null(why)) {
    return(list(audit = why))
  }
  df <- tryCatch(.bv_with_connection(survey, function(con) .bv_search_con(con, spec, pattern)),
    error = function(e) e
  )
  if (inherits(df, "error")) {
    return(list(audit = .bv_connect_error_audit(survey, df)))
  }
  .bv_find_result(survey, df)
}

.bv_find_result <- function(survey, df) {
  status <- if (nrow(df)) "ok" else "empty"
  list(data = df, audit = .bv_audit_row(survey, status, nrow(df)))
}

# member label search; column names when built without the labels database
.bv_search_con <- function(con, spec, pattern) {
  res <- NULL
  if (!is.na(spec$find)) {
    res <- tryCatch(getExportedValue(spec$package, spec$find)(con, pattern), error = function(e) NULL)
  } else if (spec$survey == "hces") {
    res <- tryCatch(consumptionsurveyindia::ics_search_vars(con, pattern), error = function(e) NULL)
  }
  if (!is.null(res) && nrow(res) > 0L) {
    return(tibble::tibble(
      survey = spec$survey,
      table = as.character(.bv_col(res, c("table", "table_name"))),
      variable = as.character(res$variable),
      label = as.character(.bv_col(res, c("variable_label", "label")))
    ))
  }
  cols <- DBI::dbGetQuery(con, paste(
    "SELECT table_name, column_name FROM information_schema.columns",
    "WHERE table_name NOT LIKE 'meta_%' AND column_name ILIKE ? ESCAPE '\\'"
  ), params = list(paste0("%", gsub("([%_\\\\])", "\\\\\\1", pattern), "%")))
  tibble::tibble(
    survey = spec$survey, table = cols$table_name,
    variable = cols$column_name, label = NA_character_
  )
}

# first of cols present in df, else NA
.bv_col <- function(df, cols) {
  hit <- intersect(cols, names(df))
  if (length(hit)) df[[hit[1]]] else rep(NA_character_, nrow(df))
}
