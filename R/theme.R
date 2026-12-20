#' Package colours
#'
#' The colours used by the package's plots.
#'
#' @return A named character vector of hex colours.
#' @export
#' @examples
#' bv_colors()[c("blue", "orange")]
bv_colors <- function() {
  c(
    blue = "#007AFF", orange = "#FF9500", green = "#34C759", purple = "#AF52DE",
    red = "#FF3B30", teal = "#30B0C7", indigo = "#5856D6", pink = "#FF2D55",
    yellow = "#FFCC00", gray = "#8E8E93"
  )
}

.BV_LABELS <- c(
  systolic_bp = "Systolic BP (mmHg)", diastolic_bp = "Diastolic BP (mmHg)",
  hypertension = "Measured hypertension (%)", pulse = "Resting pulse (bpm)",
  hemoglobin = "Haemoglobin (g/dL)", anemia = "Anaemia (%)",
  glucose = "Glucose (mg/dL)", hba1c = "HbA1c (%)",
  fev1 = "FEV1 (L)", fvc = "FVC (L)", grip_strength = "Handgrip strength (kg)",
  bmi = "BMI (kg/m\u00b2)", height = "Height (cm)",
  age = "Age (years)", urban = "Urban share", wealth = "Wealth quintile",
  tmax_c = "Maximum temperature (\u00b0C)", tmin_c = "Minimum temperature (\u00b0C)",
  rainfall_mm = "Monthly rainfall (mm)",
  all = "All", women = "Women", men = "Men", children = "Children"
)

#' Plain-language labels
#'
#' Turns column names and survey ids into display labels
#' (`"systolic_bp"` -> "Systolic BP (mmHg)", `"nfhs5"` -> "NFHS-5"); other
#' values pass through. Use as a ggplot2 `labels` or `labeller` function.
#'
#' @param x A character vector.
#' @return A character vector of the same length.
#' @export
#' @examples
#' bv_label(c("nfhs5", "systolic_bp", "nfhs4 / fasting"))
bv_label <- function(x) {
  x <- as.character(x)
  labels <- c(.BV_LABELS, stats::setNames(.BV_SURVEYS$short_name, .BV_SURVEYS$survey))
  out <- unname(labels[x])
  # compound group names such as "nfhs4 / fasting"
  rest <- gsub("\\bnfhs([1-6])\\b", "NFHS-\\1", x[is.na(out)])
  out[is.na(out)] <- gsub("\\blasi\\b", "LASI", rest)
  out
}

#' Package ggplot theme
#'
#' Clean background, horizontal gridlines only, secondary-grey axis text,
#' bold panel titles, legend on top without a title.
#'
#' @param base_size Base font size.
#' @return A ggplot2 theme.
#' @export
#' @examples
#' \dontrun{
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() +
#'   theme_bv()
#' }
theme_bv <- function(base_size = 13) {
  .bv_need("ggplot2")
  label <- "#3C3C43"
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "#1D1D1F"),
      axis.text = ggplot2::element_text(colour = label),
      axis.title = ggplot2::element_text(colour = label, size = ggplot2::rel(0.9)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#E5E5EA", linewidth = 0.4),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = ggplot2::rel(0.95)),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.2)),
      plot.title.position = "plot",
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      panel.spacing = ggplot2::unit(1.2, "lines")
    )
}

#' Colour scale for surveys and groups
#'
#' Survey ids keep a fixed colour and display name everywhere (`nfhs5` is
#' always orange and shown as "NFHS-5"). Pass `values` (the column being
#' coloured) for other groups; they take the package colours in order.
#'
#' @param values Optional vector of the values being coloured. Without it
#'   only survey ids get colours.
#' @param aesthetics `"colour"`, `"fill"` or both.
#' @return A ggplot2 scale.
#' @export
#' @examples
#' \dontrun{
#' ggplot2::ggplot(fx, ggplot2::aes(estimate, survey, colour = survey)) +
#'   scale_colour_bv()
#' }
scale_colour_bv <- function(values = NULL, aesthetics = c("colour", "fill")) {
  .bv_need("ggplot2")
  pal <- bv_colors()
  v <- if (is.null(values)) .bv_default_surveys(NULL) else unique(as.character(values))
  cols <- unname(pal[.BV_SURVEYS$colour[match(v, .BV_SURVEYS$survey)]])
  cols[is.na(cols)] <- setdiff(pal, cols)[seq_len(sum(is.na(cols)))]
  ggplot2::scale_colour_manual(
    values = stats::setNames(cols, v), labels = bv_label,
    aesthetics = aesthetics
  )
}
