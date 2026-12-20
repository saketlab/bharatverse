# knit .Rmd.orig to .Rmd locally; CI lacks the microdata
#
# Usage:
#   Rscript vignettes/prebuild.R
#   Rscript vignettes/prebuild.R getting-started

library(knitr)

vignette_dir <- "vignettes"
orig_files <- list.files(vignette_dir, pattern = "\\.Rmd\\.orig$")
only <- commandArgs(trailingOnly = TRUE)
if (length(only)) orig_files <- intersect(orig_files, paste0(only, ".Rmd.orig"))

if (length(orig_files) == 0) {
  message("No .Rmd.orig files found.")
  quit(status = 0)
}

message(sprintf("Pre-building %d vignette(s)...", length(orig_files)))
opts_chunk$set(fig.cap = "", error = FALSE)

old_wd <- setwd(vignette_dir)
on.exit(setwd(old_wd), add = TRUE)

failed <- character()
for (orig in orig_files) {
  out <- sub("\\.orig$", "", orig)
  message(sprintf("  Knitting %s -> %s", orig, out))
  tmp <- paste0(out, ".tmp")
  tryCatch(
    {
      knit(orig, output = tmp, envir = new.env(parent = globalenv()))
      file.rename(tmp, out)
      message(sprintf("  OK: %s", out))
    },
    error = function(e) {
      message(sprintf("  FAILED: %s - %s", orig, conditionMessage(e)))
      failed <<- c(failed, orig)
    },
    finally = unlink(tmp)
  )
}

if (length(failed)) {
  message(sprintf("FAILED: %s", paste(failed, collapse = ", ")))
  quit(status = 1)
}
message("Done.")
