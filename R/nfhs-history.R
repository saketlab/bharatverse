.bv_evolution_row <- function(k, name, ...) {
  row <- list(
    round = paste0("NFHS-", k), round_num = k, survey_year = .BV_NFHS_YEARS[k],
    pkg = paste0("nfhs", k), installed = TRUE, available = FALSE, indicator = NA_integer_,
    name = name, topic = NA_character_, label = NA_character_, recode = NA_character_,
    variables = NA_character_, rule = NA_character_, population = NA_character_,
    status = NA_character_, note = NA_character_
  )
  tibble::as_tibble(utils::modifyList(row, list(...)))
}

#' Trace how an indicator changed across NFHS-1 to NFHS-5
#'
#' With `indicator = NULL`, returns which installed rounds field each fact
#' sheet indicator and demographic rate. With an indicator name, returns its
#' variables and definition in each round. With `cons`, also computes the
#' estimate of each round, `change_from_prev` and `change_from_first`.
#'
#' `nfhs_history()` covers per-round fact sheet indicators and demographic
#' rates. For harmonised indicators from [harmonised_indicators()] (shown with
#' `source == "harmonised"` in [find_indicator()]), use [crosswalk()] for
#' definitions and [compare_indicator()] for estimates.
#'
#' @param indicator Fact sheet indicator name (such as `"stunting"`) or rate
#'   name (`"tfr"`, `"adolescent_fertility"`, `"nnmr"`, `"pnnmr"`, `"imr"`,
#'   `"cmr"`, `"u5mr"`), or `NULL`.
#' @param cons Optional connections from [connect_nfhs()].
#' @param level `"national"` or `"state"`. Used with `cons`.
#' @param era Border era. See [compare_nfhs()].
#' @param residence `"total"`, `"urban"`, `"rural"` or `"all"`. Used with
#'   `cons` for fact sheet indicators.
#' @param rounds Rounds to include. Default `1:5`.
#' @return A tibble. With an indicator, it has class `"nfhs_history"`.
#' @seealso [compare_indicator()] and [crosswalk()] for harmonised indicators.
#' @export
#' @examples
#' \dontrun{
#' nfhs_history()
#' nfhs_history("unmet_need")
#' }
nfhs_history <- function(indicator = NULL, cons = NULL,
                         level = c("national", "state"),
                         era = .BV_NFHS_ERAS,
                         residence = c("total", "urban", "rural", "all"),
                         rounds = 1:5) {
  level <- match.arg(level)
  era <- match.arg(era)
  residence <- match.arg(residence)
  rounds <- .bv_check_rounds(rounds)
  pkgs <- paste0("nfhs", rounds)
  pkgs <- pkgs[vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  is_rate <- !is.null(indicator) && tolower(indicator) %in% .BV_NFHS_RATES$name
  catalogs <- if (!is_rate) {
    stats::setNames(lapply(pkgs, function(p) .bv_nfhs_fn(p, "factsheet_indicators")()), pkgs)
  }

  if (is.null(indicator)) {
    return(.bv_evolution_matrix(catalogs))
  }
  if (!is.character(indicator) || length(indicator) != 1L) {
    cli::cli_abort("{.arg indicator} must be a single string.")
  }
  key <- if (is_rate) tolower(indicator) else indicator
  known <- c(unlist(lapply(catalogs, `[[`, "name"), use.names = FALSE), .BV_NFHS_RATES$name)
  if (!key %in% known) {
    if (key %in% .bv_estimable()) {
      hr <- .bv_harmonised_nfhs_rounds(key)
      rounds_hint <- if (length(hr)) {
        sprintf("Available as a harmonised indicator in %s.", paste(.bv_fmt_round_labels(hr), collapse = ", "))
      } else {
        "Available as a harmonised indicator in non-NFHS surveys (see {.fn crosswalk})."
      }
      call_str <- .bv_compare_indicator_call(key, surveys = if (length(hr)) "nfhs" else NULL)
      fs_alias <- unname(.bv_hc_fs_aliases()[key])
      alias_hint <- if (fs_alias %in% known) {
        c("i" = sprintf('For the NFHS fact sheet indicator, try {.code nfhs_history("%s")}.', fs_alias))
      }
      cli::cli_abort(c(
        "x" = "{.val {indicator}} is a harmonised indicator, not an NFHS fact sheet indicator.",
        "i" = "{.fn nfhs_history} tracks per-round fact sheet indicators and demographic rates.",
        "i" = rounds_hint,
        "i" = "Use {.code {call_str}} to estimate it, or {.code crosswalk(\"{key}\")} to see how each survey defines it.",
        alias_hint
      ))
    }
    suggest <- if (length(known)) {
      c("i" = "Did you mean {.val {known[which.min(utils::adist(key, known))]}}?")
    }
    cli::cli_abort(c(
      "x" = "Unknown indicator {.val {indicator}}.",
      suggest,
      "i" = "See {.fn nfhs_history} for fact sheet indicators or {.fn harmonised_indicators} for {.fn compare_indicator}."
    ))
  }
  rr <- .BV_NFHS_RATES[.BV_NFHS_RATES$name == key, , drop = FALSE]
  harm_rounds <- if (!is_rate) .bv_harmonised_nfhs_rounds(key) else character()

  out <- dplyr::bind_rows(lapply(rounds, function(k) {
    pkg <- paste0("nfhs", k)
    if (!pkg %in% pkgs) {
      return(.bv_evolution_row(k, key, installed = FALSE, available = NA, note = sprintf("Package %s is not installed.", pkg)))
    }
    if (is_rate) {
      pop <- if (rr$rate_type == "fertility") "Women age 15-49 (36 months before interview)" else "Live births (60 months before interview)"
      return(.bv_evolution_row(k, key,
        available = TRUE, topic = rr$topic, label = rr$label, recode = rr$recode,
        variables = rr$variables, rule = rr$rule, population = pop, status = "reproduces"
      ))
    }
    hit <- catalogs[[pkg]][catalogs[[pkg]]$name == key, , drop = FALSE]
    if (!nrow(hit)) {
      note <- if (pkg %in% harm_rounds) {
        "Not in this round's fact sheet; available as a harmonised indicator via compare_indicator()."
      } else {
        "Not fielded or not defined in this round."
      }
      return(.bv_evolution_row(k, key, note = note))
    }
    ex <- .bv_nfhs_fn(pkg, "explain")(key)
    def <- get(paste0(".", pkg, "_fs_defs"), envir = asNamespace(pkg))()[[as.character(hit$indicator[1])]]
    .bv_evolution_row(k, key,
      available = TRUE, indicator = as.integer(hit$indicator[1]),
      topic = hit$topic[1], label = hit$label[1], recode = hit$recode[1],
      variables = paste(sort(unique(c(all.vars(def$value), all.vars(def$pop)))), collapse = ", "),
      rule = paste(ex$yes, collapse = if (identical(ex$yes_op, "any")) " OR " else " AND "),
      population = if (nrow(ex$steps)) paste(ex$steps$rule, collapse = "; ") else "All respondents in recode",
      status = hit$status[1], note = hit$note[1]
    )
  }))

  avail <- which(out$available %in% TRUE)
  missing_harm <- out$pkg[out$installed %in% TRUE & !(out$available %in% TRUE) & out$pkg %in% harm_rounds]
  if (length(missing_harm)) {
    missing_lbl <- .bv_fmt_round_labels(missing_harm)
    harm_lbl <- .bv_fmt_round_labels(harm_rounds)
    call_str <- .bv_compare_indicator_call(key, surveys = "nfhs")
    cli::cli_warn(c(
      "!" = "{.val {key}} is not a fact sheet indicator in {.val {missing_lbl}}, but is available as a harmonised indicator across {.val {harm_lbl}}.",
      "i" = "Use {.code {call_str}} to estimate it across all available rounds."
    ))
  }
  attrs <- list(
    indicator = key,
    topic = if (length(avail)) out$topic[max(avail)] else NA_character_,
    label = if (length(avail)) out$label[max(avail)] else NA_character_,
    harmonised_rounds = if (length(missing_harm)) harm_rounds else character()
  )
  if (!is.null(cons)) {
    out <- .bv_evolution_estimates(out, cons, key, rr, level, era, residence)
  }
  do.call(structure, c(list(out, class = c("nfhs_history", class(out)), has_estimates = !is.null(cons)), attrs))
}

.bv_evolution_matrix <- function(catalogs) {
  rows <- dplyr::bind_rows(lapply(names(catalogs), function(p) {
    d <- catalogs[[p]]
    tibble::tibble(
      name = c(d$name, .BV_NFHS_RATES$name), topic = c(d$topic, .BV_NFHS_RATES$topic),
      label = c(d$label, .BV_NFHS_RATES$label), pkg = p
    )
  }))
  rows <- rows[order(rows$pkg, decreasing = TRUE), , drop = FALSE]
  out <- rows[!duplicated(rows$name), c("name", "topic", "label"), drop = FALSE]
  for (p in paste0("nfhs", 1:5)) {
    out[[p]] <- if (p %in% names(catalogs)) out$name %in% rows$name[rows$pkg == p] else NA
  }
  out$n_rounds <- as.integer(rowSums(as.matrix(out[paste0("nfhs", 1:5)]), na.rm = TRUE))
  out <- out[order(-out$n_rounds, out$topic, out$name), , drop = FALSE]
  names(out)[names(out) == "label"] <- "latest_label"
  tibble::as_tibble(out[c("name", "topic", paste0("nfhs", 1:5), "n_rounds", "latest_label")])
}

.bv_evolution_estimates <- function(out, cons, key, rr, level, era, residence) {
  .bv_check_cons(cons)
  names(cons) <- .bv_cons_pkgs(cons)
  est <- list()
  for (i in which(out$available %in% TRUE & out$pkg %in% names(cons))) {
    con <- cons[[out$pkg[i]]]
    if (nrow(rr)) {
      raw <- .bv_nfhs_fetch(con, rr$rate_type, level, era, pkg = out$pkg[i])
      raw <- raw[raw[[if (rr$rate_type == "fertility") "age_group" else "measure"]] == rr$rate_key, , drop = FALSE]
      raw$residence <- "total"
      raw$value <- raw$rate
      raw$n <- NA_integer_
    } else {
      raw <- .bv_nfhs_fetch(con, "factsheet", level, era, indicators = key, pkg = out$pkg[i])
      if (residence != "all") raw <- raw[raw$residence == residence, , drop = FALSE]
    }
    if (!nrow(raw)) next
    est[[length(est) + 1L]] <- tibble::tibble(
      round_num = out$round_num[i], state = raw$state, residence = raw$residence,
      value = as.numeric(raw$value), n = as.integer(raw$n)
    )
  }
  if (!length(est)) {
    hr <- .bv_harmonised_nfhs_rounds(key)
    if (length(hr)) {
      hr_lbl <- .bv_fmt_round_labels(hr)
      call_str <- .bv_compare_indicator_call(key, surveys = "nfhs")
      cli::cli_abort(c(
        "x" = "No fact sheet estimates for {.val {key}} from the given connections.",
        "i" = "{.val {key}} is available as a harmonised indicator across {.val {hr_lbl}}.",
        "i" = "Use {.code {call_str}} instead."
      ))
    }
    cli::cli_abort("No estimates for {.val {key}} from the given connections.")
  }
  est <- dplyr::bind_rows(est)
  merged <- if (level == "state") {
    dplyr::left_join(est, out, by = "round_num")
  } else {
    m <- dplyr::left_join(out, est, by = "round_num")
    m$state[is.na(m$state)] <- "India"
    m$residence[is.na(m$residence)] <- if (residence == "all") "total" else residence
    m
  }
  merged <- merged[order(merged$state, merged$residence, merged$round_num), , drop = FALSE]
  merged <- dplyr::mutate(merged,
    change_from_prev = .bv_diff_prev(.data$value),
    change_from_first = .data$value - .data$value[which(!is.na(.data$value))[1]],
    .by = c("state", "residence")
  )
  cols <- c(
    "round", "round_num", "survey_year", "state", "residence", "available",
    "value", "change_from_prev", "change_from_first", "n",
    "indicator", "name", "topic", "label", "recode", "variables", "rule",
    "population", "status", "note", "pkg", "installed"
  )
  tibble::as_tibble(merged[intersect(cols, names(merged))])
}

.bv_diff_prev <- function(v) {
  out <- rep(NA_real_, length(v))
  idx <- which(!is.na(v))
  if (length(idx) >= 2L) out[idx[-1L]] <- diff(v[idx])
  out
}

#' @export
print.nfhs_history <- function(x, ...) {
  cat(sprintf("<nfhs_history: %s>\n", attr(x, "indicator")))
  lbl <- attr(x, "label")
  if (!is.null(lbl) && !is.na(lbl)) cat(" ", lbl, "\n")
  has_est <- isTRUE(attr(x, "has_estimates"))
  for (i in seq_len(min(nrow(x), 15L))) {
    head <- sprintf("  %s (%s)", x$round[i], x$survey_year[i])
    if (!isTRUE(x$available[i])) {
      cat(sprintf("%s: n/a (%s)\n", head, x$note[i]))
    } else if (has_est && !is.na(x$value[i])) {
      chg <- if (!is.na(x$change_from_prev[i])) sprintf(" (%+.1f)", x$change_from_prev[i]) else ""
      cat(sprintf("%s: %s %s %.1f%s [vars: %s]\n", head, x$state[i], x$residence[i], x$value[i], chg, x$variables[i]))
    } else {
      cat(sprintf("%s: [%s] vars: %s\n", head, x$recode[i], x$variables[i]))
    }
  }
  if (nrow(x) > 15L) cat(sprintf("  ... %d more rows\n", nrow(x) - 15L))
  hr <- attr(x, "harmonised_rounds")
  if (length(hr)) {
    cat(sprintf(
      "  Tip: %s is a harmonised indicator across %s; use %s.\n",
      attr(x, "indicator"),
      paste(.bv_fmt_round_labels(hr), collapse = ", "),
      .bv_compare_indicator_call(attr(x, "indicator"), surveys = "nfhs")
    ))
  }
  invisible(x)
}

`%|NA|%` <- function(x, y) ifelse(is.na(x), y, x)

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Plot an indicator across NFHS rounds
#'
#' Works with the output of [nfhs_history()],
#' [compare_nfhs()], or `nfhs5_svyby()` on pooled data. Columns
#' `<value>_low` and `<value>_high`, when present, are drawn as intervals.
#'
#' @param df Data frame with a `round` column (and optionally `round_num`
#'   and `survey_year`).
#' @param value Numeric column to plot (bare name).
#' @param group Optional grouping column (bare name), one line per group.
#' @param labels If `TRUE` and `group` is `NULL`, print the values.
#' @return A ggplot object.
#' @export
#' @examples
#' df <- data.frame(
#'   round = paste0("NFHS-", 1:5), round_num = 1:5,
#'   value = c(52.0, 45.5, 48.0, 38.4, 35.5)
#' )
#' if (requireNamespace("ggplot2", quietly = TRUE)) plot_nfhs_history(df)
plot_nfhs_history <- function(df, value = value, group = NULL, labels = TRUE) {
  rlang::check_installed("ggplot2")
  v <- rlang::as_name(rlang::enquo(value))
  if (!all(c("round", v) %in% names(df))) {
    cli::cli_abort("{.arg df} must have the columns {.val round} and {.val {v}}.")
  }
  d <- as.data.frame(df)
  d <- d[order(if ("round_num" %in% names(d)) d$round_num else d$round), , drop = FALSE]
  lbl <- if ("survey_year" %in% names(d)) paste0(d$round, "\n(", d$survey_year, ")") else as.character(d$round)
  d$.round <- factor(lbl, levels = unique(lbl))
  d <- d[!is.na(d[[v]]), , drop = FALSE]
  ci <- all(paste0(v, c("_low", "_high")) %in% names(d))
  grp <- rlang::enquo(group)
  aes_grp <- if (rlang::quo_is_null(grp)) ggplot2::aes(group = 1) else ggplot2::aes(group = {{ group }}, colour = {{ group }})

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$.round, y = .data[[v]])) + aes_grp
  if (ci) {
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[[paste0(v, "_low")]], ymax = .data[[paste0(v, "_high")]]), width = 0.12)
  }
  p <- p + ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 2.6)
  if (isTRUE(labels) && rlang::quo_is_null(grp)) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", .data[[v]])), vjust = -1, size = 3)
  }
  title <- if ("label" %in% names(df)) stats::na.omit(df$label)[1] else NULL
  p + ggplot2::labs(title = title, x = NULL, y = NULL, colour = NULL) + ggplot2::theme_minimal(base_size = 11)
}
