#' Tell bharatverse where your survey data lives
#'
#' Point bharatverse at one folder that holds a subfolder per survey
#' (`nfhs1` ... `nfhs5`, `lasi`, `consumption_parquet`, `education`, `nhts`).
#' Each member package builds these folders; bharatverse only reads them.
#' Without this, bharatverse falls back to each member package's own option
#' (such as `options(nfhs5.data_dir = ...)`).
#'
#' The setting lasts for the R session. To keep it, add
#' `BHARATVERSE_DATA_DIR=/path/to/data` to your `~/.Renviron`.
#'
#' @param path Folder containing one subfolder per survey.
#' @return Invisibly, the previous value.
#' @seealso [survey_data_path()] to see which folder each survey resolves to.
#' @export
#' @examples
#' old <- set_data_dir(tempdir())
#' set_data_dir(old)
set_data_dir <- function(path) {
  if (!is.null(path) && (!is.character(path) || length(path) != 1L || is.na(path))) {
    .bv_abort("{.arg path} must be a single folder path.")
  }
  old <- options(bharatverse.data_dir = if (is.null(path)) NULL else path.expand(path))
  invisible(old$bharatverse.data_dir)
}

.bv_data_root <- function() {
  root <- getOption("bharatverse.data_dir")
  if (is.null(root)) {
    env <- Sys.getenv("BHARATVERSE_DATA_DIR")
    if (nzchar(env)) root <- env
  }
  root
}

# A built survey folder holds Parquet or DuckDB files; nhts may be a zip file
.bv_has_files <- function(path) {
  !is.null(path) && !is.na(path) && nzchar(path) && file.exists(path) &&
    (!dir.exists(path) || length(list.files(path, pattern = "\\.(parquet|duckdb|zip|TXT)$")) > 0L)
}

#' Where a survey's data is
#'
#' Checks, in order: the bharatverse data folder from [set_data_dir()], then
#' the member package's own option (for example `nfhs5.data_dir`), then the
#' `NHTS_PATH` environment variable for the travel survey.
#'
#' @param survey A survey id from [list_surveys()].
#' @param must_exist If `TRUE` (default), stop with setup instructions when no
#'   data is found. If `FALSE`, return `NA`.
#' @return The folder (or, for `nhts`, the zip file or folder) path.
#' @export
#' @examples
#' survey_data_path("nfhs5", must_exist = FALSE)
survey_data_path <- function(survey, must_exist = TRUE) {
  spec <- .bv_spec(survey)
  if (spec$type == "context") {
    return(NA_character_)
  }
  root <- .bv_data_root()
  candidates <- c(
    if (!is.null(root)) file.path(path.expand(root), spec$subdir),
    if (!is.na(spec$option)) getOption(spec$option),
    if (spec$survey == "nhts") Sys.getenv("NHTS_PATH"),
    if (spec$survey == "cmse") tools::R_user_dir("educationsurveyindia", "data"),
    if (spec$survey == "tus") tools::R_user_dir("timeusesurveyindia", "data")
  )
  for (p in candidates) {
    if (.bv_has_files(p)) {
      return(normalizePath(p))
    }
  }
  if (must_exist) {
    .bv_abort(c(
      "x" = "No data found for {.val {spec$survey}} ({spec$name}).",
      "i" = "Get the data: {spec$access}. Build it with the {.pkg {spec$package}} package.",
      "i" = "Then run {.code set_data_dir(\"/folder/with/{spec$subdir}\")} on its parent folder."
    ), class = "bharatverse_no_data")
  }
  NA_character_
}
