.BV_WEATHER_LEVELS <- list(
  "district-day" = list(id = "district", daily = TRUE, fe = "district^ym", label = "district x year-month"),
  "state-day" = list(id = "state", daily = TRUE, fe = "state^ym", label = "state x year-month"),
  "state-month" = list(id = "state", daily = FALSE, fe = "state", label = "state")
)

# state borders at sampling, as an era of match_state_borders()
.BV_STATE_ERA <- list(nfhs2 = "nfhs2", nfhs3 = "nfhs3", lasi = "nfhs4")

.bv_state_shapes_for <- function(survey, states) {
  era <- .BV_STATE_ERA[[survey]]
  if (is.null(era)) {
    return(NULL)
  }
  unions <- split(.BV_CANONICAL_STATES, match_state_borders(.BV_CANONICAL_STATES, era))
  active <- unions[lengths(unions) > 1L & names(unions) %in% states]
  if (!length(active)) {
    return(NULL)
  }
  shapes <- .bv_state_shapes()
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  merged <- lapply(names(active), function(nm) {
    sub <- shapes[shapes$state %in% active[[nm]], ]
    sf::st_sf(state = nm, geometry = sf::st_union(sub))
  })
  rest_st <- setdiff(states, names(active))
  keep <- shapes[shapes$state %in% rest_st, ]
  do.call(rbind, c(list(keep), merged))
}

.bv_lag_col <- function(col, k) {
  paste0(col, if (k > 0L) paste0("_lag", k) else paste0("_lead", abs(k)))
}

.bv_check_lags <- function(lags, call = rlang::caller_env()) {
  if (is.null(lags)) {
    return(integer())
  }
  if (!is.numeric(lags) || anyNA(lags) || any(lags != floor(lags)) || any(lags == 0)) {
    .bv_abort("{.arg lags} must be non-zero integers (months before; negative for lead).", call = call)
  }
  unique(as.integer(lags))
}

# parses each distinct date once; as.Date() is slow on microdata
.bv_make_date <- function(year, month, day) {
  key <- year * 10000 + month * 100 + day
  i <- which(!duplicated(key))
  u <- as.Date(sprintf("%d-%02d-%02d", year[i], month[i], day[i]), format = "%Y-%m-%d")
  u[match(key, key[i])]
}

.bv_attach_monthly_lags <- function(d, wm, id_col, col, lags) {
  m0 <- d$year * 12L + d$month - 1L
  for (k in lags) {
    lc <- .bv_lag_col(col, k)
    d$.ly <- (m0 - k) %/% 12L
    d$.lm <- (m0 - k) %% 12L + 1L
    wk <- stats::setNames(wm[c(id_col, "year", "month", "value")], c(id_col, ".ly", ".lm", lc))
    d <- dplyr::left_join(d, wk, by = c(id_col, ".ly", ".lm"))
    d$.ly <- d$.lm <- NULL
  }
  d
}

.bv_add_weather_level <- function(d, survey, level, variable, col, lags, lag_cols) {
  id <- .BV_WEATHER_LEVELS[[level]]$id
  daily <- .BV_WEATHER_LEVELS[[level]]$daily
  audits <- list()
  if (daily) d$date <- .bv_make_date(d$year, d$month, d$day)
  ok <- if (id == "district") {
    !is.na(d$year)
  } else {
    d$state %in% .BV_CANONICAL_STATES & !is.na(if (daily) d$date else d$year + d$month)
  }
  if (!any(ok)) {
    d[c(col, lag_cols)] <- NA_real_
  } else {
    states <- unique(d$state[ok])
    polys <- if (id == "district") survey_districts(survey) else .bv_state_shapes_for(survey, states)
    fetch <- function(years, daily) {
      if (is.null(polys)) {
        weather(states, years, variable, daily = daily)
      } else {
        weather(years = years, variable = variable, by = polys, daily = daily)
      }
    }
    m0 <- d$year[ok] * 12L + d$month[ok] - 1L
    lag_yrs <- unlist(lapply(lags, function(k) (m0 - k) %/% 12L))
    yrs <- sort(unique(c(d$year[ok], if (!daily) lag_yrs)))
    w <- fetch(yrs, daily)
    audits <- list(attr(w, "bv_audit"))
    when <- if (daily) "date" else c("year", "month")
    d <- dplyr::left_join(d, stats::setNames(w[c(id, when, "value")], c(id, when, col)), by = c(id, when))
    if (length(lags)) {
      wm <- if (daily) .bv_monthly(w, id, variable) else w
      extra_yrs <- setdiff(sort(unique(lag_yrs)), yrs)
      if (length(extra_yrs)) {
        wx <- fetch(extra_yrs, FALSE)
        audits <- c(audits, list(attr(wx, "bv_audit")))
        wm <- dplyr::bind_rows(wm, wx[c(id, "year", "month", "value")])
      }
      d <- .bv_attach_monthly_lags(d, wm, id, col, lags)
    }
  }
  d$date <- NULL
  d$weather_level <- level
  n_miss <- sum(is.na(d[[col]]))
  if (n_miss > 0L) {
    audits <- c(audits, list(.bv_audit_row(survey, "unmatched", n_miss, paste(level, "rows without weather"))))
  }
  list(data = d, audits = audits)
}

#' Add the weather of each respondent's place and time
#'
#' Rows with a `district` and `day` (NFHS-4, NFHS-5) get the value for their
#' survey's own district on that day ([survey_districts()], `"district-day"`);
#' rows with a `day` but no `district` (NFHS-2, NFHS-3) get their state's daily
#' value (`"state-day"`), using historical pre-split state boundaries where
#' applicable; rows without a `day` (LASI) get their state's monthly value
#' (`"state-month"`). Optional `lags` also attach monthly weather from earlier
#' (positive) or later (negative, lead placebo) months, useful for biomarkers
#' that integrate exposure over months such as HbA1c.
#'
#' @param x A data frame such as [biomarkers()] returns: `survey`, `state`,
#'   `year`, `month`, and optionally `district` and `day`.
#' @param variable One of `"tmax"`, `"tmin"`, `"rainfall"`.
#' @param lags Optional integer vector of monthly lags (positive = months
#'   before measurement, added as `<col>_lag<k>`; negative = months after,
#'   added as `<col>_lead<k>`). Default `NULL`.
#' @return `x` with `<variable>_c` (or `rainfall_mm`), any lagged columns, and
#'   `weather_level` (`"district-day"`, `"state-day"` or `"state-month"`).
#'   Fetch failures and unmatched rows are listed by [skipped()].
#' @export
#' @examples
#' \dontrun{
#' add_weather(biomarkers(), "tmax")
#' add_weather(biomarkers("lasi"), "tmax", lags = c(-1, 1, 2, 3))
#' }
add_weather <- function(x, variable = c("tmax", "tmin", "rainfall"), lags = NULL) {
  variable <- match.arg(variable)
  lags <- .bv_check_lags(lags)
  miss <- setdiff(c("survey", "state", "year", "month"), names(x))
  if (length(miss)) .bv_abort("{.arg x} needs column{?s} {.val {miss}}.")
  col <- .BV_CONTEXT_COLS[[variable]]
  lag_cols <- vapply(lags, function(k) .bv_lag_col(col, k), character(1))
  x <- tibble::as_tibble(x)
  x[c(col, lag_cols, "weather_level")] <- NULL
  has_dist <- if ("district" %in% names(x)) !is.na(x$district) else rep(FALSE, nrow(x))
  has_day <- if ("day" %in% names(x)) !is.na(x$day) else rep(FALSE, nrow(x))
  level <- ifelse(has_day, ifelse(has_dist, "district-day", "state-day"), "state-month")
  x$.row <- seq_len(nrow(x))
  parts <- list()
  audits <- list()
  for (lv in names(.BV_WEATHER_LEVELS)) {
    for (s in unique(x$survey[level == lv])) {
      res <- .bv_add_weather_level(x[level == lv & x$survey == s, ], s, lv, variable, col, lags, lag_cols)
      parts <- c(parts, list(res$data))
      audits <- c(audits, res$audits)
    }
  }

  out <- dplyr::bind_rows(parts)
  out <- out[order(out$.row), ]
  out$.row <- NULL
  attr(out, "bv_audit") <- dplyr::bind_rows(audits)
  out
}

#' Change in each outcome per unit of weather, within place and time
#'
#' Fits one fixed-effects regression per survey and outcome with
#' \pkg{fixest}. By default, `"district-day"` rows compare people measured in
#' the same district and survey month (`district^ym` fixed effects, standard
#' errors clustered by district); `"state-day"` rows compare people in the same
#' state and survey month (`state^ym` fixed effects, clustered by state);
#' `"state-month"` rows compare months within a state (`state` fixed effects,
#' clustered by state; pass `fe = c("state", "month")` or `c("state", "ym")`
#' to absorb seasonality). When `x` contains a multi-level `group` column (such
#' as women, men and children from [biomarkers()]), `group` is also absorbed in
#' the fixed effects so baseline differences between groups do not confound
#' pooled slopes.
#'
#' With `by`, the slope is estimated separately for each group (such as
#' households with and without an air conditioner or cooler), and
#' `"difference"` rows compare each group with the first. With `adjust`, the
#' slope may also vary with those columns (such as wealth and residence);
#' they are centred, so each group's slope is at the same average mix of
#' them.
#'
#' @param x Output of [add_weather()].
#' @param outcomes Outcome columns, such as `c("systolic_bp", "hemoglobin")`.
#' @param exposure One or more weather columns, such as `"tmax_c"` or
#'   `c("tmax_c", "rainfall_mm")` (fitted jointly when multiple columns are
#'   supplied).
#' @param per Slope reported for each `per` units of `exposure` (default 5;
#'   length 1 or `length(exposure)`).
#' @param by Optional column whose groups get their own slope. Cannot be
#'   combined with multiple `exposure` columns.
#' @param adjust Optional columns whose levels may also change the slope.
#' @param controls Optional linear control covariates (such as
#'   `c("height", "age")`) included on the right-hand side.
#' @param fe Optional character vector of fixed-effect terms overriding the
#'   default (such as `c("state", "ym")`, `c("state", "month")`,
#'   `c("district", "ym")` or `"psu"`). `"ym"` refers to `year * 100 + month`.
#' @param weights Name of the weight column (default `"wt"`, or `"wt_dbs"` /
#'   `"wt_spiro"` for LASI sub-modules), or `FALSE`/`NULL` for unweighted
#'   estimates.
#' @param cluster Optional column name for standard-error clustering,
#'   overriding the default (`"district"` for `"district-day"`, `"state"`
#'   otherwise).
#' @return A tibble: `survey`, `outcome`, (`exposure` when multiple exposures
#'   are fitted jointly,) `group` (`"all"` without `by`), `estimate`,
#'   `conf_low`, `conf_high` (95%), `p_value`, `n`, `fixed_effects`. Outcomes a
#'   survey did not measure, and surveys without `by` values, are left out.
#' @export
#' @examples
#' \dontrun{
#' b <- add_weather(biomarkers(), "tmax")
#' weather_effects(b, c("systolic_bp", "hemoglobin"), "tmax_c")
#' weather_effects(b, "systolic_bp", by = "ac_cooler", adjust = c("wealth", "urban"))
#' }
weather_effects <- function(x, outcomes, exposure = "tmax_c", per = 5,
                            by = NULL, adjust = NULL, controls = NULL,
                            fe = NULL, weights = "wt", cluster = NULL) {
  .bv_need("fixest")
  multi_exp <- length(exposure) > 1L
  if (multi_exp && (!is.null(by) || !is.null(adjust))) {
    .bv_abort("Multiple {.arg exposure} columns cannot be combined with {.arg by} or {.arg adjust}.")
  }
  if (!is.numeric(per) || anyNA(per) || any(per <= 0) || !(length(per) %in% c(1L, length(exposure)))) {
    .bv_abort("{.arg per} must be positive numbers of length 1 or {.code length(exposure)}.")
  }
  per <- rep_len(per, length(exposure))
  wt_col <- if (isFALSE(weights) || is.null(weights)) NULL else as.character(weights)
  if (!is.null(wt_col) && length(wt_col) != 1L) .bv_abort("{.arg weights} must be a single column name or {.code FALSE}.")
  fe_vars <- if (is.null(fe)) character() else unique(unlist(strsplit(fe, "\\^")))
  need <- c(
    "survey", "state", "year", "month", "weather_level", exposure, outcomes,
    by, adjust, controls, cluster, setdiff(fe_vars, "ym")
  )
  if (!is.null(wt_col) && !(identical(wt_col, "wt") && !"wt" %in% names(x))) need <- c(need, wt_col)
  miss <- setdiff(need, names(x))
  if (length(miss)) .bv_abort("{.arg x} needs column{?s} {.val {miss}}; run {.fn add_weather} first.")

  x <- tibble::as_tibble(x)
  x$.wt <- if (is.null(wt_col) || !wt_col %in% names(x)) rep(1, nrow(x)) else as.numeric(x[[wt_col]])
  x$ym <- x$year * 100L + x$month
  if (!multi_exp) x$.exposure <- x[[exposure]] / per
  # every model copies x, so keep only the columns used
  x <- x[intersect(c(need, "group", "district", "ym", ".wt", ".exposure"), names(x))]
  rows <- list()

  for (s in unique(x$survey)) {
    keep <- x$survey == s & !is.na(x$.wt) & x$.wt > 0 & !is.na(x$weather_level)
    for (v in c(exposure, by, adjust, controls, cluster, fe_vars)) keep <- keep & !is.na(x[[v]])
    d <- x[keep, ]
    if (!nrow(d)) next
    lvls <- table(d$weather_level)
    lvl <- names(which.max(lvls))
    if (length(lvls) > 1L) {
      n_drop <- sum(d$weather_level != lvl)
      cli::cli_warn(
        "Survey {.val {s}} has mixed {.code weather_level}; dropping {n_drop} non-{.val {lvl}} row{?s}."
      )
      d <- d[d$weather_level == lvl, ]
    }
    level <- .BV_WEATHER_LEVELS[[lvl]] %||% .BV_WEATHER_LEVELS[["state-month"]]
    if (!level$id %in% names(d)) .bv_abort("{.arg x} needs {.val {level$id}} for {.val {lvl}} rows.")
    d <- d[!is.na(d[[level$id]]), ]
    if (!nrow(d)) next
    base_fe <- fe %||% level$fe
    fe_label <- if (is.null(fe)) level$label else paste(fe, collapse = " + ")
    cl_var <- cluster %||% level$id
    for (o in outcomes) {
      do <- d[!is.na(d[[o]]), ]
      if (!nrow(do)) next
      by_ok <- if (!is.null(by) && length(unique(do[[by]])) > 1L) by else character()
      adj_ok <- adjust[vapply(adjust, function(a) length(unique(do[[a]])) > 1L, logical(1))]
      grp_ok <- if ("group" %in% names(do) && !"group" %in% c(by, adjust, controls, fe_vars) &&
        length(unique(stats::na.omit(do$group))) > 1L) {
        "group"
      } else {
        character()
      }
      fe_rhs <- paste(c(base_fe, grp_ok, by_ok, adj_ok), collapse = " + ")
      if (multi_exp) {
        exp_cols <- paste0(".e_x", seq_along(exposure))
        for (i in seq_along(exposure)) do[[exp_cols[i]]] <- do[[exposure[i]]] / per[i]
        rhs_terms <- c(exp_cols, controls)
        w <- diag(length(exposure))
        rownames(w) <- exposure
        colnames(w) <- exp_cols
      } else {
        terms <- .bv_slope_terms(do, by, adj_ok)
        do[names(terms$cols)] <- terms$cols
        rhs_terms <- c(names(terms$cols), controls)
        w <- terms$contrasts
      }
      f <- stats::as.formula(paste0("`", o, "` ~ ", paste(rhs_terms, collapse = " + "), " | ", fe_rhs))
      m <- fixest::feols(f, data = do, weights = ~.wt, cluster = cl_var, notes = FALSE, warn = FALSE)
      est <- .bv_lincomb(m, w)
      est$survey <- s
      est$outcome <- o
      if (multi_exp) {
        est$exposure <- est$group
        est$group <- "all"
        est$n <- rep(as.integer(stats::nobs(m)), nrow(est))
      } else {
        est$n <- .bv_group_n(m, do, by, est$group)
      }
      est$fixed_effects <- fe_label
      rows[[paste(s, o)]] <- est
    }
  }
  cols_out <- c(
    "survey", "outcome", if (multi_exp) "exposure", "group", "estimate",
    "conf_low", "conf_high", "p_value", "n", "fixed_effects"
  )
  if (!length(rows)) {
    empty <- tibble::tibble(
      survey = character(), outcome = character(), exposure = character(), group = character(),
      estimate = numeric(), conf_low = numeric(), conf_high = numeric(),
      p_value = numeric(), n = integer(), fixed_effects = character()
    )
    return(empty[cols_out])
  }
  out <- dplyr::bind_rows(rows)
  out[cols_out]
}

.bv_group_n <- function(m, d, by, groups) {
  tot <- as.integer(stats::nobs(m))
  if (is.null(by)) {
    return(rep(tot, length(groups)))
  }
  used <- d[fixest::obs(m), , drop = FALSE]
  vals <- as.character(used[[by]])
  vapply(groups, function(g) if (startsWith(g, "difference:")) tot else sum(vals == g), integer(1), USE.NAMES = FALSE)
}

# exposure per group, plus exposure x centred adjust dummies
.bv_slope_terms <- function(d, by, adjust) {
  cols <- list()
  if (is.null(by)) {
    cols$.e_all <- d$.exposure
    groups <- "all"
  } else {
    groups <- sort(unique(d[[by]]))
    for (g in seq_along(groups)) cols[[paste0(".e_g", g)]] <- d$.exposure * (d[[by]] == groups[g])
  }
  for (a in adjust) {
    for (l in sort(unique(d[[a]]))[-1]) {
      ind <- as.numeric(d[[a]] == l)
      cols[[make.names(paste0(".e_", a, "_", l))]] <- d$.exposure * (ind - stats::weighted.mean(ind, d$.wt))
    }
  }
  k <- length(groups)
  w <- diag(k)
  rownames(w) <- as.character(groups)
  if (k > 1) {
    diffs <- cbind(-1, diag(k - 1))
    rownames(diffs) <- paste("difference:", groups[-1], "-", groups[1])
    w <- rbind(w, diffs)
  }
  colnames(w) <- names(cols)[seq_len(k)]
  list(cols = cols, contrasts = w)
}

.bv_lincomb <- function(m, w) {
  b <- stats::coef(m)[colnames(w)]
  v <- stats::vcov(m)[colnames(w), colnames(w), drop = FALSE]
  est <- as.vector(w %*% b)
  se <- sqrt(pmax(diag(w %*% v %*% t(w)), 0))
  df <- fixest::degrees_freedom(m, "t")
  tibble::tibble(
    group = rownames(w), estimate = est,
    conf_low = est - stats::qt(0.975, df) * se, conf_high = est + stats::qt(0.975, df) * se,
    p_value = 2 * stats::pt(-abs(est / se), df)
  )
}

#' Scatter of place-month means against the weather
#'
#' Averages each outcome over respondents in the same survey, state, year and
#' month (survey-weighted), then plots those cells against the weather with a
#' straight-line fit for each survey. This is the raw, between-place picture;
#' [weather_effects()] gives the within-place slopes.
#'
#' @param x Output of [add_weather()].
#' @param outcomes Outcome columns.
#' @param exposure Weather column (default `"tmax_c"`).
#' @param min_n Drop cells with fewer respondents than this.
#' @return A ggplot, one panel per outcome; point size is the cell's
#'   respondent count. The cells are in `$data`.
#' @export
#' @examples
#' \dontrun{
#' plot_weather_cells(add_weather(biomarkers(), "tmax"), c("systolic_bp", "hemoglobin"))
#' }
plot_weather_cells <- function(x, outcomes, exposure = "tmax_c", min_n = 20) {
  .bv_need("ggplot2")
  miss <- setdiff(c("survey", "state", "year", "month", exposure, outcomes), names(x))
  if (length(miss)) .bv_abort("{.arg x} needs column{?s} {.val {miss}}.")
  if (!"wt" %in% names(x)) x$wt <- 1
  cells <- dplyr::bind_rows(lapply(outcomes, function(o) {
    d <- x[!is.na(x[[o]]) & !is.na(x[[exposure]]) & !is.na(x$wt) & x$wt > 0, ]
    dplyr::summarise(
      d,
      outcome = o, exposure = mean(.data[[exposure]]),
      value = stats::weighted.mean(.data[[o]], .data$wt), n = dplyr::n(),
      .by = c("survey", "state", "year", "month")
    )
  }))
  cells <- cells[cells$n >= min_n, ]
  rm(x) # the plot keeps this environment, microdata included
  ggplot2::ggplot(cells, ggplot2::aes(.data$exposure, .data$value, colour = .data$survey)) +
    ggplot2::geom_point(ggplot2::aes(size = .data$n), alpha = 0.3, stroke = 0) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 0.8) +
    ggplot2::facet_wrap(~outcome, scales = "free_y", ncol = 2, labeller = ggplot2::as_labeller(bv_label)) +
    ggplot2::scale_size_area(max_size = 3.5, guide = "none") +
    ggplot2::labs(x = bv_label(exposure), y = "State-month mean") +
    scale_colour_bv(cells$survey) +
    theme_bv()
}
