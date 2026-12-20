#!/usr/bin/env Rscript
# All the logos in one honeycomb with a transparent background, for slides.
# bharatverse is in the centre. The other packages must be next to this one.
# Usage, from the package root: Rscript data-raw/logo_family.R
# Writes data-raw/logo_family.svg and data-raw/logo_family.png.
rows <- list(
  c("nfhs1", "nfhs2", "nfhs3", "nfhs4"),
  c("nfhs5", "bharatverse", "lasi"),
  c("consumptionsurveyindia", "educationsurveyindia", "householdtravelsurveyindia", "timeusesurveyindia")
)
w <- 1040
h <- 1200
gap <- 56
dx <- w + gap
dy <- 0.75 * h + gap * sqrt(3) / 2

place <- function(pkg, x, y) {
  svg <- paste(readLines(file.path("..", pkg, "man/figures/logo.svg"), warn = FALSE), collapse = "\n")
  svg <- sub("^<\\?xml[^>]*>\\s*", "", svg)
  # ids must be different in each logo, because they are now in one document
  svg <- gsub("(id=['\"]|url\\(#|href=['\"]#)", paste0("\\1", pkg, "-"), svg)
  sub("<svg ", sprintf("<svg x='%.1f' y='%.1f' ", x, y), svg, fixed = TRUE)
}
logos <- unlist(lapply(seq_along(rows), function(i) {
  n <- length(rows[[i]])
  Map(place, rows[[i]], (4 - n) * dx / 2 + (seq_len(n) - 1) * dx, (i - 1) * dy)
}))
size <- c(4 * dx - gap, 2 * dy + h)
out <- "data-raw/logo_family.svg"
writeLines(c(
  sprintf("<svg xmlns='http://www.w3.org/2000/svg' width='%.0f' height='%.0f' viewBox='0 0 %.1f %.1f'>", size[1], size[2], size[1], size[2]),
  logos, "</svg>"
), out)
rsvg::rsvg_png(out, "data-raw/logo_family.png", width = 4000)
