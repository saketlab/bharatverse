#' Open a survey
#'
#' Opens a survey's data through its own package and returns a connection that
#' [survey_tables()], [survey_table()] and the member package's own functions
#' all accept. For the DuckDB-based surveys (NFHS, LASI, HCES, CMS-E) this is
#' the member package's DuckDB connection. The travel survey (`nhts`) has no
#' database, so its connection only records where the data is.
#'
#' @param survey A survey id from [list_surveys()].
#' @param path Optional data location. Default: [survey_data_path()].
#' @param ... Passed to the member package's connect function.
#' @return A connection. Close it with [disconnect_survey()].
#' @export
#' @examples
#' \dontrun{
#' con <- connect_survey("nfhs5")
#' survey_tables(con)
#' disconnect_survey(con)
#' }
connect_survey <- function(survey, path = NULL, ...) {
  spec <- .bv_spec(survey)
  if (spec$type == "context") {
    .bv_abort(c(
      "x" = "{.val {spec$survey}} is a context source with nothing to connect to.",
      "i" = "Use {.fn population}, {.fn weather}, {.fn air_quality} or {.fn add_context}."
    ))
  }
  if (!.bv_installed(spec$package)) {
    .bv_abort(c(
      "x" = "Package {.pkg {spec$package}} is needed for {.val {spec$survey}}.",
      "i" = "{.code {(.bv_install_cmd(spec$package))}}"
    ), class = "bharatverse_package_missing")
  }
  path <- path %||% survey_data_path(spec$survey)
  if (spec$survey == "nhts") {
    con <- structure(list(path = path), class = "bharatverse_nhts")
  } else {
    con <- getExportedValue(spec$package, spec$connect)(path, ...)
  }
  attr(con, "bv_survey") <- spec$survey
  if (grepl("^nfhs[1-5]$", spec$survey) && is.null(attr(con, "nfhs_pkg"))) {
    attr(con, "nfhs_pkg") <- spec$survey
  }
  con
}

#' Close a survey connection
#'
#' Safe to call twice or on a connection that is already closed.
#'
#' @param con A connection from [connect_survey()].
#' @return `NULL`, invisibly.
#' @export
disconnect_survey <- function(con) {
  if (inherits(con, "DBIConnection") && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
  invisible(NULL)
}

.bv_con_survey <- function(con) {
  s <- attr(con, "bv_survey")
  if (is.null(s)) .bv_abort("{.arg con} must come from {.fn connect_survey}.")
  s
}

.bv_nhts_layout <- function() {
  path <- system.file("extdata", "nhts_layout.csv", package = "householdtravelsurveyindia")
  if (!nzchar(path)) .bv_abort("Package {.pkg householdtravelsurveyindia} is needed for {.val nhts}.")
  utils::read.csv(path, stringsAsFactors = FALSE)
}

#' List the tables in a survey
#'
#' @param con A connection from [connect_survey()].
#' @return A character vector of table names.
#' @export
survey_tables <- function(con) {
  if (.bv_con_survey(con) == "nhts") {
    return(unique(.bv_nhts_layout()$table))
  }
  tbls <- DBI::dbListTables(con)
  tbls[!grepl("^meta_", tbls)]
}

#' Get one table of a survey
#'
#' @param con A connection from [connect_survey()].
#' @param table A name from [survey_tables()].
#' @return For DuckDB surveys, a lazy table: use `dplyr` verbs on it, then
#'   `dplyr::collect()`. For `nhts`, a data frame read from the survey files.
#' @export
#' @examples
#' \dontrun{
#' con <- connect_survey("lasi")
#' survey_table(con, "individual") |> dplyr::count(residence)
#' disconnect_survey(con)
#' }
survey_table <- function(con, table) {
  tbls <- survey_tables(con)
  if (!table %in% tbls) {
    .bv_abort(c("x" = "No table {.val {table}}.", "i" = "Tables: {.val {tbls}}."))
  }
  if (.bv_con_survey(con) == "nhts") {
    return(householdtravelsurveyindia::nhts_read(table, path = con$path))
  }
  dplyr::tbl(con, table)
}

.bv_with_connection <- function(survey, fn) {
  con <- suppressMessages(connect_survey(survey))
  on.exit(disconnect_survey(con), add = TRUE)
  fn(con)
}

# Why a survey cannot be used right now, or NULL when it can
.bv_unavailable <- function(survey) {
  spec <- .bv_spec(survey)
  if (spec$type == "context") {
    return(.bv_audit_row(survey, "unsupported", 0L, "Context source; see add_context()"))
  }
  if (!.bv_installed(spec$package)) {
    return(.bv_audit_row(
      survey, "package_missing", 0L,
      sprintf("Package '%s' is not installed", spec$package),
      .bv_install_cmd(spec$package)
    ))
  }
  if (is.na(survey_data_path(survey, must_exist = FALSE))) {
    return(.bv_audit_row(survey, "no_data", 0L, "No data found", "set_data_dir()"))
  }
  NULL
}
