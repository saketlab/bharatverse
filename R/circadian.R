# time is HHMM, hour a plain hour; sex is a column or a fixed value
.BV_TIMES <- list(
  nfhs5 = list(list(
    table = "household_member", sex = "hv104",
    cols = c(
      psu = "hv001", wt = "hv005", state = "hv024", urban = "hv025", age = "hv105",
      wealth = "hv270", district = "shdist", year = "hv807y", month = "hv807m", day = "hv807d",
      time = "shb17", sbp1 = "shb18s", dbp1 = "shb18d", sbp2 = "shb25s", dbp2 = "shb25d",
      sbp3 = "shb29s", dbp3 = "shb29d", glucose_time = "shb73", glucose = "shb74",
      meal = "shb53", height_f = "ha3", height_m = "hb3"
    )
  )),
  nfhs4 = list(
    list(
      table = "individual", sex = "female",
      cols = c(
        psu = "v001", wt = "v005", state = "v024", urban = "v025", age = "v012",
        wealth = "v190", district = "sdistri", year = "v007", month = "v006", day = "v016",
        hour = "sb15h", sbp1 = "sb16s", dbp1 = "sb16d", sbp2 = "sb23s", dbp2 = "sb23d",
        sbp3 = "sb27s", dbp3 = "sb27d", glucose_hour = "sb69h", glucose = "sb70",
        meal = "sb51", height_f = "v438"
      )
    ),
    list(
      table = "men", sex = "male",
      cols = c(
        psu = "mv001", wt = "mv005", state = "mv024", urban = "mv025", age = "mv012",
        wealth = "mv190", district = "smdistri", year = "mv007", month = "mv006", day = "mv016",
        hour = "smb15h", sbp1 = "smb16s", dbp1 = "smb16d", sbp2 = "smb23s", dbp2 = "smb23d",
        sbp3 = "smb27s", dbp3 = "smb27d", glucose_hour = "smb69h", glucose = "smb70",
        meal = "smb51"
      )
    )
  )
)

#' Biomarkers with the clock time they were measured
#'
#' NFHS-4 and NFHS-5 record the clock time of the blood pressure readings
#' and of the glucose test. One row per measured adult (NFHS-4: women 15-49
#' and men 15-54; NFHS-5: all adults in the household).
#'
#' @param surveys Any of `"nfhs4"`, `"nfhs5"`.
#' @return A tibble: `survey`, `state`, `district`, `psu`, `year`, `month`,
#'   `day` (NFHS-5: the biomarker visit; NFHS-4: the interview), `hour` (of
#'   the first BP reading, 0-23), `wt`, `sex` (`"female"`/`"male"`), `age`,
#'   `wealth` (1-5), `urban`, `sbp1`-`sbp3`, `dbp1`-`dbp3` (the three
#'   readings), `systolic_bp`, `diastolic_bp` (mean of readings 2 and 3, the
#'   DHS standard; the other one if either is missing, reading 1 if both are,
#'   as in [biomarkers()]), `glucose` (mg/dL), `glucose_hour`, `hours_since_meal`,
#'   `height` (cm; NFHS-4 women only). Out-of-range values are `NA`.
#' @export
#' @examples
#' \dontrun{
#' biomarker_times(c("nfhs4", "nfhs5"))
#' }
biomarker_times <- function(surveys = c("nfhs4", "nfhs5")) {
  surveys <- .bv_survey_ids(surveys)
  bad <- setdiff(surveys, names(.BV_TIMES))
  if (length(bad)) .bv_abort("Only {.val {names(.BV_TIMES)}} record the time of each measurement, not {.val {bad}}.")
  dplyr::bind_rows(lapply(surveys, function(s) {
    con <- connect_survey(s)
    on.exit(disconnect_survey(con))
    dplyr::bind_rows(lapply(.BV_TIMES[[s]], .bv_times_table, con = con, survey = s))
  }))
}

.bv_times_table <- function(src, con, survey) {
  m <- src$cols
  sex_col <- if (src$sex %in% c("female", "male")) NULL else c(sex = src$sex)
  first <- m[[if ("time" %in% names(m)) "time" else "hour"]]
  r <- dplyr::collect(dplyr::filter(
    dplyr::select(survey_table(con, src$table), dplyr::all_of(c(m, sex_col))),
    !is.na(.data[[if ("time" %in% names(m)) "time" else "hour"]]) | !is.na(.data$glucose)
  ))
  col <- function(n) if (n %in% names(r)) r[[n]] else rep(NA_real_, nrow(r))
  hr <- function(n, t) if (t %in% names(r)) .bv_hour(r[[t]]) else .bv_hour(col(n) * 100)
  sex <- if (is.null(sex_col)) rep(src$sex, nrow(r)) else ifelse(r$sex == 2, "female", "male")
  sbp <- lapply(c("sbp1", "sbp2", "sbp3"), function(v) .bv_clip(col(v), 60, 250))
  dbp <- lapply(c("dbp1", "dbp2", "dbp3"), function(v) .bv_clip(col(v), 30, 150))
  tibble::tibble(
    survey = survey,
    state = suppressWarnings(standardise_state(.bv_nfhs_fn(survey, "state_label")(r$state))),
    district = as.integer(r$district), psu = as.integer(r$psu),
    year = as.integer(r$year), month = as.integer(r$month), day = as.integer(r$day),
    hour = hr("hour", "time"), wt = r$wt / 1e6, sex = sex, age = as.integer(r$age),
    wealth = as.integer(r$wealth), urban = as.integer(r$urban == 1),
    sbp1 = sbp[[1]], sbp2 = sbp[[2]], sbp3 = sbp[[3]],
    dbp1 = dbp[[1]], dbp2 = dbp[[2]], dbp3 = dbp[[3]],
    systolic_bp = .bv_bp_mean(r, c("sbp1", "sbp2", "sbp3"), 60, 250),
    diastolic_bp = .bv_bp_mean(r, c("dbp1", "dbp2", "dbp3"), 30, 150),
    glucose = .bv_clip(col("glucose"), 30, 500), glucose_hour = hr("glucose_hour", "glucose_time"),
    hours_since_meal = .bv_clip(col("meal"), 0, 24),
    height = .bv_clip(ifelse(sex == "female", col("height_f"), col("height_m")), 1000, 2200) / 10
  )
}

.bv_hour <- function(hhmm) {
  h <- as.integer(hhmm) %/% 100L
  ifelse(h >= 0 & h <= 23 & as.integer(hhmm) %% 100L < 60, h, NA_integer_)
}

#' How outcomes change with the clock hour of measurement
#'
#' Compares people in the same PSU (village or urban block) and of the same
#' 5-year age band and sex who were measured at different hours, which
#' accounts for who is at home at each hour.
#'
#' @param x A data frame such as [biomarker_times()] returns, with `psu`,
#'   `sex`, `age`, `wt` and an hour column.
#' @param outcomes Outcome columns.
#' @param hour Column holding the clock hour (default `"hour"`).
#' @param hours Hours to keep. The default, 6 to 21, drops the few night
#'   times, which are mostly afternoon times written on a 12-hour clock.
#' @param ref Reference hour; each estimate is the difference from it.
#' @param by Optional column(s) whose groups each get their own curve, such
#'   as `"survey"` or `c("survey", "fasting")`.
#' @return A tibble: `outcome`, `group`, `hour`, `estimate`, `conf_low`,
#'   `conf_high` (95%, clustered by PSU), `n`. The reference hour has
#'   estimate 0.
#' @export
#' @examples
#' \dontrun{
#' hour_effects(biomarker_times(), c("systolic_bp", "glucose"))
#' }
hour_effects <- function(x, outcomes, hour = "hour", hours = 6:21, ref = 8, by = NULL) {
  .bv_need("fixest")
  miss <- setdiff(c("psu", "sex", "age", "wt", hour, outcomes, by), names(x))
  if (length(miss)) .bv_abort("{.arg x} needs column{?s} {.val {miss}}.")
  if (!ref %in% hours) .bv_abort("{.arg ref} must be one of {.arg hours}.")
  x <- x[x[[hour]] %in% hours & !is.na(x$age), ]
  x$.hour <- x[[hour]]
  x$.age_sex <- paste(x$sex, pmin(x$age %/% 5L, 16L))
  # PSU numbers repeat across surveys
  x$.psu <- if ("survey" %in% names(x)) paste(x$survey, x$psu) else x$psu
  # every model copies x, so keep only the columns used
  x <- x[unique(c(outcomes, by, "wt", ".hour", ".psu", ".age_sex"))]
  groups <- if (is.null(by)) list(all = x) else split(x, interaction(x[by], drop = TRUE, sep = " / "))
  rows <- list()
  for (g in names(groups)) {
    for (o in outcomes) {
      d <- groups[[g]][!is.na(groups[[g]][[o]]), ]
      if (!nrow(d)) next
      f <- stats::as.formula(paste0("`", o, "` ~ i(.hour, ref = ", ref, ") | .psu + .age_sex"))
      m <- fixest::feols(f, data = d, weights = ~wt, cluster = ~.psu, notes = FALSE, warn = FALSE)
      ct <- unname(fixest::coeftable(m))
      h <- as.integer(sub("^.hour::", "", rownames(fixest::coeftable(m))))
      rows[[paste(g, o)]] <- tibble::tibble(
        outcome = o, group = g, hour = c(ref, h),
        estimate = c(0, ct[, 1]),
        conf_low = c(0, ct[, 1] - 1.96 * ct[, 2]),
        conf_high = c(0, ct[, 1] + 1.96 * ct[, 2]),
        n = stats::nobs(m)
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  out[order(out$outcome, out$group, out$hour), ]
}

#' Plot clock-hour curves
#'
#' @param x Output of [hour_effects()].
#' @return A ggplot: one panel per outcome, one line per group, with 95% CIs.
#'   Groups named `"<survey> / <group>"` (from `by = c("survey", ...)`) get one
#'   row of panels per survey.
#' @export
#' @examples
#' \dontrun{
#' plot_hour_effects(hour_effects(biomarker_times(), "systolic_bp"))
#' }
plot_hour_effects <- function(x) {
  .bv_need("ggplot2")
  ref <- unique(x$hour[x$estimate == 0 & x$conf_low == 0])
  # one row of panels per survey, so a survey's colour never stands for a group
  split_survey <- all(grepl(" / ", x$group))
  if (split_survey) {
    x$.panel <- sub(" / .*", "", x$group)
    x$group <- sub("^[^/]+ / ", "", x$group)
  }
  g <- ggplot2::ggplot(x, ggplot2::aes(.data$hour, .data$estimate, colour = .data$group, fill = .data$group)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#8E8E93", linewidth = 0.4) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$conf_low, ymax = .data$conf_high), alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.8) +
    (if (split_survey) {
      ggplot2::facet_grid(.panel ~ outcome, scales = "free_y", labeller = ggplot2::as_labeller(bv_label))
    } else {
      ggplot2::facet_wrap(~outcome, scales = "free_y", labeller = ggplot2::as_labeller(bv_label))
    }) +
    ggplot2::scale_x_continuous(breaks = seq(6, 21, 3)) +
    ggplot2::labs(
      x = "Clock hour of measurement", y = paste0("Difference from ", ref[1], ":00 (95% CI)"),
      colour = NULL, fill = NULL
    ) +
    scale_colour_bv(x$group) +
    theme_bv()
  if (length(unique(x$group)) == 1) g <- g + ggplot2::guides(colour = "none", fill = "none")
  g
}
