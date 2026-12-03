.bv_cache <- new.env(parent = emptyenv())

.bv_abort <- function(message, class = NULL, call = rlang::caller_env()) {
  cli::cli_abort(message, class = c(class, "bharatverse_error"), call = call, .envir = parent.frame())
}

.bv_regex_escape <- function(x) {
  gsub("([.\\^$*+?()\\[\\]{}|])", "\\\\\\1", x, perl = TRUE)
}

# One row of the "what happened per survey" table attached to multi-survey results
.bv_audit_row <- function(survey, status, n_rows = 0L, detail = NA_character_, fix = NA_character_) {
  tibble::tibble(
    survey = survey, status = status, n_rows = as.integer(n_rows),
    detail = detail, fix = fix
  )
}

.bv_connect_error_audit <- function(survey, err) {
  .bv_audit_row(survey, "error", 0L, conditionMessage(err))
}

#' What happened for each survey in a multi-survey result
#'
#' Functions that query several surveys at once ([find_variable()],
#' [compare_indicator()]) skip a survey whose package is not installed or whose
#' data is not on disk instead of failing. `skipped()` shows which surveys were
#' used, which were skipped, and how to fix each one.
#'
#' @param x A result from [find_variable()] or [compare_indicator()].
#' @return A tibble with `survey`, `status` (`"ok"`, `"empty"`,
#'   `"package_missing"`, `"no_data"`, `"unsupported"` or `"error"`), `n_rows`,
#'   `detail` and `fix`.
#' @export
#' @examples
#' res <- find_variable("vehicle", surveys = "nhts")
#' skipped(res)
skipped <- function(x) {
  attr(x, "bv_audit") %||% .bv_audit_row(character(), character())
}

`%||%` <- function(a, b) if (is.null(a)) b else a
