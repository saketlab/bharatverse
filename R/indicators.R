.bv_survey_indicators <- function(survey) {
  spec <- .bv_spec(survey)
  if (!.bv_installed(spec$package)) {
    return(NULL)
  }
  if (grepl("^nfhs", survey) || survey == "lasi") {
    fs <- getExportedValue(spec$package, paste0(spec$package, "_factsheet_indicators"))()
    return(tibble::tibble(
      survey = survey, indicator = fs$name, label = fs$label,
      topic = .bv_topic(fs$topic), source = "fact sheet"
    ))
  }
  if (survey == "tus") {
    # ICATUS 2016 divisions (TUS 2019 and 2024); estimate with timeusesurveyindia::tus_time_spent()
    a <- timeusesurveyindia::tus_activity_codes(era = "icatus2016")
    a <- a[!duplicated(a$division), ]
    return(tibble::tibble(
      survey = survey, indicator = paste0("time_", a$division),
      label = paste("Time spent on", tolower(a$division_label)),
      topic = "Time use", source = "activity classification"
    ))
  }
  if (survey == "nhts") {
    ids <- unique(householdtravelsurveyindia::pib_factsheet()$indicator)
    return(tibble::tibble(
      survey = survey, indicator = ids, label = gsub("_", " ", ids),
      topic = "Travel", source = "fact sheet"
    ))
  }
  NULL
}

#' List the indicators each survey provides
#'
#' Combines the harmonised indicators (comparable across surveys) with each
#' survey's own fact sheet indicators. The fact sheet lists come from the
#' member packages, so they appear only for packages you have installed. Works
#' without any survey data.
#'
#' Rows with `source == "harmonised"` come from [harmonised_indicators()] and
#' are estimated across surveys or rounds with [compare_indicator()] (when
#' `can_estimate = TRUE`). Rows with `source == "fact sheet"` are per-round
#' fact sheet definitions used by [compare_nfhs()] and [nfhs_history()].
#'
#' @param survey Optional survey ids from [list_surveys()].
#' @param topic Optional text to match in `topic`.
#' @return A tibble with `survey`, `indicator`, `label`, `topic`, `source`
#'   (`"harmonised"`, `"fact sheet"` or, for `tus`, `"activity classification"`) and `harmonised` (`TRUE` when the
#'   indicator also appears in [harmonised_indicators()]).
#' @seealso [find_indicator()] to search this list.
#' @export
#' @examples
#' list_indicators("hces")
#' list_indicators(topic = "vaccination")
list_indicators <- function(survey = NULL, topic = NULL) {
  ids <- .bv_survey_ids(survey)
  xw <- .bv_crosswalk_long()
  xw <- xw[xw$kind == "indicator" & xw$survey %in% ids, , drop = FALSE]
  harm <- tibble::tibble(
    survey = xw$survey, indicator = xw$indicator,
    label = xw$label, topic = xw$topic, source = "harmonised"
  )
  harm <- harm[!duplicated(harm[c("survey", "indicator")]), ]
  own <- dplyr::bind_rows(lapply(ids, .bv_survey_indicators))
  if (nrow(own)) own <- own[!paste(own$survey, own$indicator) %in% paste(harm$survey, harm$indicator), , drop = FALSE]
  out <- dplyr::bind_rows(harm, own)
  out$harmonised <- out$indicator %in% xw$indicator
  if (!is.null(topic)) out <- out[grepl(topic, out$topic, ignore.case = TRUE), , drop = FALSE]
  out[order(match(out$survey, .BV_SURVEYS$survey), out$topic, out$indicator), ]
}

.bv_check_fuzzy <- function(fuzzy, fuzzy_threshold, call = rlang::caller_env()) {
  if (!is.logical(fuzzy) || length(fuzzy) != 1L || is.na(fuzzy)) {
    .bv_abort("{.arg fuzzy} must be TRUE or FALSE.", call = call)
  }
  if (!is.numeric(fuzzy_threshold) || length(fuzzy_threshold) != 1L ||
    is.na(fuzzy_threshold) || !is.finite(fuzzy_threshold) ||
    fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    .bv_abort("{.arg fuzzy_threshold} must be a single finite number between 0 and 1.", call = call)
  }
  invisible(TRUE)
}

.bv_tokenize <- function(s) {
  toks <- unique(strsplit(gsub("[^a-z0-9]+", " ", tolower(s)), " +")[[1]])
  toks[nzchar(toks)]
}

.bv_jw_sim <- function(s1, s2, p = 0.1) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) {
    return(1.0)
  }
  if (n1 == 0L || n2 == 0L) {
    return(0.0)
  }
  if (identical(s1, s2)) {
    return(1.0)
  }
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  win <- max(0L, floor(max(n1, n2) / 2) - 1L)
  m1 <- logical(n1)
  m2 <- logical(n2)
  matches <- 0L
  for (i in seq_len(n1)) {
    lo <- max(1L, i - win)
    hi <- min(n2, i + win)
    if (lo > hi) next
    for (j in lo:hi) {
      if (!m2[j] && c1[i] == c2[j]) {
        m1[i] <- TRUE
        m2[j] <- TRUE
        matches <- matches + 1L
        break
      }
    }
  }
  if (matches == 0L) {
    return(0.0)
  }
  trans <- sum(c1[m1] != c2[m2]) / 2
  jaro <- (matches / n1 + matches / n2 + (matches - trans) / matches) / 3
  pref <- 0L
  for (k in seq_len(min(4L, n1, n2))) {
    if (c1[k] == c2[k]) pref <- pref + 1L else break
  }
  jaro + pref * p * (1 - jaro)
}

.bv_osa_sim <- function(s1, s2) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) {
    return(1.0)
  }
  if (n1 == 0L || n2 == 0L) {
    return(0.0)
  }
  if (identical(s1, s2)) {
    return(1.0)
  }
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  d <- matrix(0L, nrow = n1 + 1L, ncol = n2 + 1L)
  d[, 1L] <- 0:n1
  d[1L, ] <- 0:n2
  for (i in seq_len(n1)) {
    for (j in seq_len(n2)) {
      cost <- if (c1[i] == c2[j]) 0L else 1L
      val <- min(d[i, j + 1L] + 1L, d[i + 1L, j] + 1L, d[i, j] + cost)
      if (i > 1L && j > 1L && c1[i] == c2[j - 1L] && c1[i - 1L] == c2[j]) {
        val <- min(val, d[i - 1L, j - 1L] + 1L)
      }
      d[i + 1L, j + 1L] <- val
    }
  }
  1.0 - d[n1 + 1L, n2 + 1L] / max(n1, n2)
}

.bv_token_sim <- function(a, b) {
  if (identical(a, b)) {
    return(1.0)
  }
  na <- nchar(a)
  nb <- nchar(b)
  if (na >= 4L && nb >= na && startsWith(b, a)) {
    return(0.95)
  }
  if (nb >= 4L && na > nb && nb / na >= 0.7 && startsWith(a, b)) {
    return(0.92)
  }
  if (min(na, nb) / max(na, nb) < 0.45) {
    return(0.0)
  }
  0.5 * .bv_jw_sim(a, b) + 0.5 * .bv_osa_sim(a, b)
}

.bv_fuzzy_score <- function(query, names_vec, labels_vec, topics_vec) {
  n <- length(names_vec)
  q <- tolower(trimws(query))
  q_toks <- .bv_tokenize(q)
  if (!n || !length(q_toks)) {
    return(numeric(n))
  }
  joined_q <- if (length(q_toks) > 1L) paste(q_toks, collapse = "") else NULL

  nm_l <- tolower(ifelse(is.na(names_vec), "", names_vec))
  lb_l <- tolower(ifelse(is.na(labels_vec), "", labels_vec))
  tp_l <- tolower(ifelse(is.na(topics_vec), "", topics_vec))

  prim_list <- lapply(seq_len(n), function(i) unique(c(.bv_tokenize(nm_l[i]), .bv_tokenize(lb_l[i]))))
  tp_list <- lapply(seq_len(n), function(i) setdiff(.bv_tokenize(tp_l[i]), prim_list[[i]]))
  vocab <- unique(c(unlist(prim_list, use.names = FALSE), unlist(tp_list, use.names = FALSE)))

  all_q <- c(q_toks, joined_q)
  sim_map <- stats::setNames(lapply(all_q, function(qt) {
    if (!length(vocab)) {
      return(numeric(0))
    }
    stats::setNames(vapply(vocab, .bv_token_sim, numeric(1), a = qt), vocab)
  }), all_q)

  out <- numeric(n)
  for (i in seq_len(n)) {
    if (grepl(q, nm_l[i], fixed = TRUE) || grepl(q, lb_l[i], fixed = TRUE)) {
      out[i] <- 1.0
      next
    }
    if (grepl(q, tp_l[i], fixed = TRUE)) {
      out[i] <- 0.96
      next
    }
    pt <- prim_list[[i]]
    tt <- tp_list[[i]]
    best_for <- function(qt) {
      sm <- sim_map[[qt]]
      b1 <- if (length(pt)) max(sm[pt]) else 0.0
      b2 <- if (length(tt)) 0.94 * max(sm[tt]) else 0.0
      max(b1, b2)
    }
    scores <- vapply(q_toks, best_for, numeric(1))
    out[i] <- if (length(q_toks) == 1L) {
      scores[1]
    } else {
      combo <- if (min(scores) < 0.70) min(scores) else mean(scores)
      max(combo, best_for(joined_q))
    }
  }
  out
}

#' Search indicators by keyword
#'
#' Looks for `pattern` in indicator ids, labels and topics across the surveys.
#' Set `fuzzy = TRUE` to match typos, spelling variants (such as `"anemia"` vs.
#' `"anaemia"`, `"cesarean"` vs. `"caesarean"`, `"diarrhea"` vs. `"diarrhoea"`)
#' and multi-word phrases using token-level string similarity.
#'
#' @param pattern Text to look for, case-insensitive (a regular expression when
#'   `fuzzy = FALSE`, or plain text when `fuzzy = TRUE`).
#' @inheritParams list_indicators
#' @param fuzzy If `TRUE`, use fuzzy string matching instead of regular
#'   expression matching. Adds a `similarity` column (0 to 1) and sorts matches
#'   from highest to lowest similarity.
#' @param fuzzy_threshold Minimum similarity score to return when `fuzzy = TRUE`
#'   (between 0 and 1, default `0.75`). Higher values return fewer, closer
#'   matches.
#' @return The matching rows of [list_indicators()] (with an extra `similarity`
#'   column when `fuzzy = TRUE`).
#' @seealso [find_variable()] to search raw survey variables.
#' @export
#' @examples
#' find_indicator("anaemia|anemia")
#' find_indicator("anemia", fuzzy = TRUE)
#' find_indicator("measels", fuzzy = TRUE)
#' find_indicator("internet")
find_indicator <- function(pattern, survey = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  if (!is.character(pattern) || length(pattern) != 1L || is.na(pattern) || !nzchar(pattern)) {
    .bv_abort("{.arg pattern} must be a single non-empty string.")
  }
  .bv_check_fuzzy(fuzzy, fuzzy_threshold)
  x <- list_indicators(survey)
  if (isTRUE(fuzzy)) {
    sim <- .bv_fuzzy_score(pattern, x$indicator, x$label, x$topic)
    keep <- which(sim >= fuzzy_threshold)
    out <- x[keep, , drop = FALSE]
    out$similarity <- sim[keep]
    ord <- order(-out$similarity, match(out$survey, .BV_SURVEYS$survey), out$topic, out$indicator)
    return(out[ord, , drop = FALSE])
  }
  hit <- grepl(pattern, x$indicator, ignore.case = TRUE) |
    grepl(pattern, x$label, ignore.case = TRUE) |
    grepl(pattern, x$topic, ignore.case = TRUE)
  x[hit, , drop = FALSE]
}
