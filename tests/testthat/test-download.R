# mirrors mirror.sh
fake_release <- function(dir, tag, subdir) {
  src <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(src, subdir))
  writeLines(strrep("x", 5000), file.path(src, subdir, "household.parquet"))
  tar <- file.path(dir, "whole.tar")
  withr::with_dir(src, utils::tar(tar, subdir))
  bytes <- readBin(tar, "raw", file.size(tar))
  unlink(tar)
  starts <- seq(1, length(bytes), by = 4000)
  parts <- sprintf("%s.tar.part-a%s", tag, letters[seq_along(starts)])
  for (i in seq_along(starts)) {
    writeBin(bytes[starts[i]:min(starts[i] + 3999, length(bytes))], file.path(dir, parts[i]))
  }
  sums <- cli::hash_file_sha256(file.path(dir, parts))
  writeLines(paste(sums, parts, sep = "  "), file.path(dir, paste0(tag, ".sha256")))
  parts
}

test_that("a split release is verified, joined and unpacked", {
  dl <- withr::local_tempdir()
  out <- withr::local_tempdir()
  parts <- fake_release(dl, "lasi", "lasi")
  expect_gt(length(parts), 1L)
  .bv_unpack_release(dl, "lasi", out, "lasi")
  expect_equal(readLines(file.path(out, "lasi", "household.parquet")), strrep("x", 5000))
})

test_that("a release of plain files is verified and moved into the survey folder", {
  dl <- withr::local_tempdir()
  out <- withr::local_tempdir()
  writeLines("a", file.path(dl, "household.parquet"))
  writeLines("b", file.path(dl, "labels.duckdb"))
  files <- c("household.parquet", "labels.duckdb")
  sums <- cli::hash_file_sha256(file.path(dl, files))
  writeLines(paste(sums, files, sep = "  "), file.path(dl, "nfhs5.sha256"))
  .bv_unpack_release(dl, "nfhs5", out, "nfhs5")
  expect_setequal(list.files(file.path(out, "nfhs5")), files)
  expect_equal(readLines(file.path(out, "nfhs5", "labels.duckdb")), "b")
})

test_that("a corrupted or incomplete release is refused", {
  dl <- withr::local_tempdir()
  parts <- fake_release(dl, "lasi", "lasi")
  writeBin(as.raw(1:10), file.path(dl, parts[1]))
  expect_error(.bv_unpack_release(dl, "lasi", withr::local_tempdir(), "lasi"), "Checksum mismatch")
  unlink(file.path(dl, parts[2]))
  expect_error(.bv_unpack_release(dl, "lasi", withr::local_tempdir(), "lasi"), "do not match")
})

test_that("download_survey checks where it would write before downloading", {
  withr::local_options(bharatverse.data_dir = NULL)
  withr::local_envvar(BHARATVERSE_DATA_DIR = "")
  expect_error(download_survey("lasi"), "No data folder")
  root <- withr::local_tempdir()
  dir.create(file.path(root, "lasi"))
  expect_error(download_survey("lasi", dest = root), "already exists")
  expect_error(download_survey("weather", dest = root), "nothing to fetch")
})
