.BV_DATA_REPO <- "saketlab/bharatverse-data"

#' Download a survey's data
#'
#' Fetches a survey's prebuilt data from the private release repository
#' `saketlab/bharatverse-data` into the data folder, so [connect_survey()] finds
#' it. Each survey is one release, tagged with its id (`"nfhs5"`, `"lasi"`,
#' `"hces"`, ...), holding the survey's files (or, for nested folders, a tar
#' split into parts) plus a SHA-256 checksum file; every file is checked before
#' anything is put in place.
#'
#' You need access to the repository and the [`gh` CLI](https://cli.github.com)
#' signed in (`gh auth login`). The data are unit-level records under
#' no-redistribution licences: register with the survey's provider (see
#' [describe_survey()]) before using them.
#'
#' @param survey A survey id from [list_surveys()].
#' @param dest Folder to put the survey's folder in. Defaults to the folder from
#'   [set_data_dir()].
#' @param overwrite Replace the survey's folder if it already exists. Default
#'   `FALSE`.
#' @return Invisibly, the path of the survey's folder.
#' @export
#' @examples
#' \dontrun{
#' set_data_dir("~/data")
#' download_survey("nfhs5")
#' }
download_survey <- function(survey, dest = .bv_data_root(), overwrite = FALSE) {
  spec <- .bv_spec(survey)
  if (spec$type == "context") {
    .bv_abort("{.val {spec$survey}} downloads on demand; there is nothing to fetch.")
  }
  if (is.null(dest) || !nzchar(dest)) {
    .bv_abort(c(
      "x" = "No data folder to download into.",
      "i" = "Run {.code set_data_dir(\"~/data\")} first, or pass {.arg dest}."
    ))
  }
  dest <- path.expand(dest)
  target <- file.path(dest, spec$subdir)
  if (file.exists(target) && !overwrite) {
    .bv_abort(c(
      "x" = "{.path {target}} already exists.",
      "i" = "Use {.code overwrite = TRUE} to replace it."
    ))
  }
  gh <- Sys.which("gh")
  if (!nzchar(gh)) {
    .bv_abort("The {.code gh} CLI is needed to reach {.val {(.BV_DATA_REPO)}}: {.url https://cli.github.com}.")
  }

  tmp <- tempfile("bv_download_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  cli::cli_inform("Downloading {.val {spec$survey}} from {.val {(.BV_DATA_REPO)}}.")
  status <- system2(gh, c("release", "download", spec$survey, "-R", .BV_DATA_REPO, "-D", tmp))
  if (status != 0L) {
    .bv_abort(c(
      "x" = "Could not download {.val {spec$survey}} from {.val {(.BV_DATA_REPO)}}.",
      "i" = "Check {.code gh auth status} and that you can see the repository; not every survey is hosted there."
    ))
  }

  # unpack beside the target, then swap; a failure never leaves half a folder
  staged <- tempfile("bv_unpack_", tmpdir = dest)
  dir.create(staged, recursive = TRUE)
  on.exit(unlink(staged, recursive = TRUE), add = TRUE)
  .bv_unpack_release(tmp, spec$survey, staged, spec$subdir)
  unpacked <- file.path(staged, spec$subdir)
  if (!dir.exists(unpacked)) {
    .bv_abort("Release {.val {spec$survey}} does not contain a {.file {spec$subdir}} folder.")
  }
  if (file.exists(target)) unlink(target, recursive = TRUE)
  if (!file.rename(unpacked, target)) .bv_abort("Could not move the data into {.path {target}}.")
  cli::cli_inform(c("v" = "{.val {spec$survey}} is in {.path {target}}."))
  invisible(target)
}

# <tag>.sha256 lists the assets: the survey's files, or <tag>.tar.part-* pieces of one tar
.bv_unpack_release <- function(dir, tag, exdir, subdir) {
  sums <- utils::read.table(file.path(dir, paste0(tag, ".sha256")),
    col.names = c("sha256", "file"), colClasses = "character"
  )
  present <- setdiff(list.files(dir), paste0(tag, ".sha256"))
  if (nrow(sums) == 0L || !setequal(present, sums$file)) {
    .bv_abort("The files of release {.val {tag}} do not match its checksum file; push it again.")
  }
  got <- cli::hash_file_sha256(file.path(dir, sums$file))
  bad <- sums$file[got != sums$sha256]
  if (length(bad)) .bv_abort("Checksum mismatch in {.file {bad}}.")

  parts <- sort(grep(paste0("^", .bv_regex_escape(tag), "\\.tar\\.part-"), sums$file, value = TRUE))
  if (length(parts) == 0L) {
    out <- file.path(exdir, subdir)
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    ok <- file.rename(file.path(dir, sums$file), file.path(out, sums$file))
    if (!all(ok)) .bv_abort("Could not move the files into {.path {out}}.")
    return(invisible(exdir))
  }
  tar <- file.path(dir, paste0(tag, ".tar"))
  file.create(tar)
  for (p in file.path(dir, parts)) {
    if (!file.append(tar, p)) .bv_abort("Could not join {.file {p}} to {.file {tar}}.")
    unlink(p) # keeps one copy of the data on disk
  }
  if (utils::untar(tar, exdir = exdir) != 0L) .bv_abort("Could not unpack {.file {tar}}.")
  unlink(tar)
  invisible(exdir)
}
