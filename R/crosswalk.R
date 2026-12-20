# sources of the long crosswalk (one row per indicator x survey x round):
#   health_crosswalk.csv   indicators across NFHS, LASI and HCES (estimable)
#   nfhs_lasi_crosswalk.csv NFHS fact sheet indicators and their LASI matches
#   .BV_NFHS_CROSSWALK / .BV_NFHS_RATES (nfhs.R)  variables and rates across NFHS rounds

.BV_COMPARABILITY <- c(
  direct = "direct", comparable_with_caveat = "with_caveats",
  partial = "with_caveats", conceptual = "conceptual"
)

# one topic vocabulary across the crosswalks and fact sheets
.BV_TOPICS <- c(
  "Behavioural risk factors" = "Tobacco and alcohol",
  "Older-adult chronic disease" = "Chronic diseases",
  "Household environment" = "Household",
  "Digital and social determinants" = "Digital access",
  "Household consumption and diet" = "Consumption",
  "Demography & fertility" = "Marriage and fertility",
  "Health & nutrition" = "Nutrition",
  "Adult nutrition" = "Nutrition",
  "Child feeding and nutrition" = "Nutrition",
  "Geography" = "Survey design",
  "Tables" = "Survey design",
  "Demographics" = "Population"
)

.bv_topic <- function(x) ifelse(x %in% names(.BV_TOPICS), unname(.BV_TOPICS[x]), x)

.bv_read_extdata <- function(file) {
  path <- system.file("extdata", file, package = "bharatverse", mustWork = TRUE)
  utils::read.csv(path, colClasses = "character", na.strings = "")
}

.bv_split <- function(x) trimws(strsplit(x, ",", fixed = TRUE)[[1]])

.bv_xw_rows <- function(indicator, label, topic, kind, comparability, survey, round, measured_as, note) {
  tibble::tibble(
    indicator = indicator, label = label, topic = .bv_topic(topic), kind = kind,
    comparability = comparability, survey = survey, round = round,
    measured_as = measured_as, note = note
  )
}

.bv_xw_health <- function() {
  h <- .bv_read_extdata("health_crosswalk.csv")
  dplyr::bind_rows(lapply(seq_len(nrow(h)), function(i) {
    r <- h[i, ]
    cmp <- .BV_COMPARABILITY[[r$comparability]]
    row <- function(survey, round, as) .bv_xw_rows(r$indicator, r$label, r$topic, "indicator", cmp, survey, round, as, r$methodological_note)
    dplyr::bind_rows(
      if (!is.na(r$nfhs_rounds)) lapply(.bv_split(r$nfhs_rounds), function(s) row(s, NA, r$nfhs_indicator %||% NA)),
      if (!is.na(r$lasi_indicator)) row("lasi", "Wave 1", r$lasi_indicator),
      if (!is.na(r$ics_rounds)) lapply(.bv_split(r$ics_rounds), function(s) row("hces", s, r$ics_indicator))
    )
  }))
}

.bv_xw_nfhs_lasi <- function(skip_nfhs) {
  b <- .bv_read_extdata("nfhs_lasi_crosswalk.csv")
  dplyr::bind_rows(lapply(seq_len(nrow(b)), function(i) {
    r <- b[i, ]
    cmp <- .BV_COMPARABILITY[[r$comparability]]
    row <- function(survey, round, as, label = r$nfhs_label) {
      .bv_xw_rows(r$nfhs_name, label, r$nfhs_topic, "indicator", cmp, survey, round, as, r$harmonization_notes)
    }
    lasi_as <- if (!is.na(r$lasi_name)) r$lasi_name else r$lasi_source
    first <- match(r$nfhs_name, b$nfhs_name) == i
    dplyr::bind_rows(
      if (first && !r$nfhs_name %in% skip_nfhs) lapply(.bv_split(r$nfhs_rounds), function(k) row(paste0("nfhs", k), NA, r$nfhs_name)),
      if (!is.na(lasi_as)) row("lasi", "Wave 1", lasi_as, r$lasi_label %|NA|% r$nfhs_label)
    )
  }))
}

.bv_xw_nfhs_rounds <- function() {
  v <- .BV_NFHS_CROSSWALK
  vars <- dplyr::bind_rows(lapply(paste0("nfhs", 1:5), function(s) {
    keep <- !is.na(v[[s]])
    .bv_xw_rows(
      v$concept[keep], gsub("_", " ", v$concept[keep]), v$category[keep], "variable",
      "direct", s, NA, v[[s]][keep], v$notes[keep]
    )
  }))
  r <- .BV_NFHS_RATES
  rates <- dplyr::bind_rows(lapply(paste0("nfhs", 1:5), function(s) {
    .bv_xw_rows(
      r$name, r$label, r$topic, "indicator", "direct", s, NA,
      paste0(s, "_", r$rate_type, "() ", r$rate_key), r$rule
    )
  }))
  dplyr::bind_rows(vars, rates)
}

.bv_crosswalk_long <- function() {
  if (is.null(.bv_cache$crosswalk)) {
    health <- .bv_xw_health()
    out <- dplyr::bind_rows(health, .bv_xw_nfhs_lasi(skip_nfhs = unique(health$indicator)), .bv_xw_nfhs_rounds())
    out <- out[!duplicated(out[c("indicator", "kind", "survey", "round", "measured_as")]), ]
    out$survey_order <- match(out$survey, .BV_SURVEYS$survey)
    out <- out[order(out$indicator, out$survey_order, out$round), setdiff(names(out), "survey_order")]
    .bv_cache$crosswalk <- out
  }
  .bv_cache$crosswalk
}

.bv_estimable <- function() .bv_read_extdata("health_crosswalk.csv")$indicator

# surveys compare_indicator() can estimate each indicator on
.bv_hc_supported_surveys <- function() {
  h <- .bv_read_extdata("health_crosswalk.csv")
  stats::setNames(lapply(seq_len(nrow(h)), function(i) {
    r <- h[i, ]
    unique(c(
      if (!is.na(r$nfhs_rounds)) .bv_split(r$nfhs_rounds),
      if (!is.na(r$lasi_indicator)) "lasi",
      if (!is.na(r$ics_rounds)) "hces"
    ))
  }), h$indicator)
}

# health_crosswalk ids whose NFHS fact sheet name differs
.bv_hc_fs_aliases <- function() {
  h <- .bv_read_extdata("health_crosswalk.csv")
  out <- character()
  for (i in seq_len(nrow(h))) {
    ref <- h$nfhs_indicator[i]
    if (is.na(ref) || !nzchar(ref)) next
    alias <- sub("\\s*\\(.*$", "", trimws(ref))
    if (grepl("^[a-z0-9_]+$", alias) && !identical(alias, h$indicator[i])) {
      out[[h$indicator[i]]] <- alias
    }
  }
  out
}

#' Indicators that can be compared across surveys
#'
#' The catalogue of harmonised indicators: things measured the same way (or
#' nearly so) in more than one survey or survey round. Each row says which
#' surveys cover the indicator, how comparable they are, and whether
#' [compare_indicator()] can compute it from your data. Works offline.
#'
#' `comparability` is `"direct"` (same question and denominator),
#' `"with_caveats"` (small differences in recall period, age range or
#' denominator, explained in `note`) or `"conceptual"` (same idea, measured
#' differently). `kind` is `"indicator"` (an estimate such as a percentage or
#' rate) or `"variable"` (a raw variable, such as the survey weight, that has
#' different names in different NFHS rounds).
#'
#' @param topic Optional topic, such as `"Maternal care"`. See [list_topics()].
#' @param survey Optional survey ids: keep indicators covered by any (`match = "any"`)
#'   or all (`match = "all"`) of them. `"nfhs"` expands to all five NFHS rounds.
#' @param comparability Optional subset of `c("direct", "with_caveats",
#'   "conceptual")`.
#' @param kind `"indicator"` (default), `"variable"` or `"all"`.
#' @param match How to match multiple `survey` values: `"any"` (default, union)
#'   keeps indicators present in at least one listed survey; `"all"`
#'   (intersection) keeps only indicators present in every listed survey.
#' @return A tibble with one row per indicator: `indicator`, `label`, `topic`,
#'   `kind`, `comparability`, `surveys` (comma-separated), `n_surveys`,
#'   `can_estimate` and `note`.
#' @seealso [common_indicators()] to intersect across surveys including NFHS
#'   fact sheet catalogues, [crosswalk()] for how each survey measures one
#'   indicator.
#' @export
#' @examples
#' harmonised_indicators()
#' harmonised_indicators(survey = c("lasi", "hces"))
#' harmonised_indicators(survey = c("nfhs", "lasi"), match = "all")
#' harmonised_indicators(topic = "Household", comparability = "direct")
harmonised_indicators <- function(topic = NULL, survey = NULL, comparability = NULL,
                                  kind = c("indicator", "variable", "all"),
                                  match = c("any", "all")) {
  kind <- match.arg(kind)
  match <- match.arg(match)
  x <- .bv_crosswalk_filter(.bv_crosswalk_long(), topic, survey, kind, match)
  if (!nrow(x)) {
    return(tibble::tibble(
      indicator = character(), label = character(), topic = character(),
      kind = character(), comparability = character(), surveys = character(),
      n_surveys = integer(), can_estimate = logical(), note = character()
    ))
  }
  rank <- c(direct = 1L, with_caveats = 2L, conceptual = 3L)
  out <- dplyr::summarise(
    dplyr::group_by(x, .data$indicator, .data$kind),
    label = .data$label[1], topic = .data$topic[1],
    comparability = names(rank)[max(rank[.data$comparability])],
    surveys = paste(unique(.data$survey), collapse = ", "),
    n_surveys = length(unique(.data$survey)),
    note = .data$note[1],
    .groups = "drop"
  )
  out$can_estimate <- out$indicator %in% .bv_estimable()
  if (!is.null(comparability)) {
    comparability <- match.arg(comparability, c("direct", "with_caveats", "conceptual"), several.ok = TRUE)
    out <- out[out$comparability %in% comparability, , drop = FALSE]
  }
  out[order(out$topic, out$indicator), c(
    "indicator", "label", "topic", "kind", "comparability",
    "surveys", "n_surveys", "can_estimate", "note"
  )]
}

.bv_crosswalk_filter <- function(x, topic, survey, kind = "all", match = "any") {
  if (kind != "all") x <- x[x$kind == kind, , drop = FALSE]
  if (!is.null(topic)) x <- x[tolower(x$topic) %in% tolower(topic), , drop = FALSE]
  if (!is.null(survey)) {
    ids <- .bv_survey_ids(survey)
    key <- paste(x$indicator, x$kind, sep = "\r")
    if (identical(match, "all")) {
      has_all <- tapply(x$survey, key, function(s) all(ids %in% s))
      keep_keys <- names(has_all)[as.logical(has_all)]
    } else {
      keep_keys <- unique(key[x$survey %in% ids])
    }
    x <- x[key %in% keep_keys, , drop = FALSE]
  }
  x
}

.bv_empty_common_indicators <- function() {
  tibble::tibble(
    indicator = character(), label = character(), topic = character(),
    kind = character(), comparability = character(), surveys = character(),
    n_surveys = integer(), source = character(), can_estimate = logical(),
    estimate_with = character(), note = character()
  )
}

#' Indicators shared across a set of surveys
#'
#' Returns the intersection of indicators available in **every** survey listed
#' in `surveys`. Combines the built-in harmonised crosswalks (which work
#' offline without member packages installed) with the per-round NFHS fact
#' sheet catalogues when all requested surveys are NFHS rounds and their
#' packages are installed.
#'
#' `estimate_with` names the function that can compute the indicator across
#' every requested survey (`"compare_indicator"`, `"compare_nfhs"`, or `NA`
#' when microdata must be pulled directly with [connect_survey()],
#' [pool_nfhs()] or [biomarkers()]).
#'
#' @param surveys Two or more survey ids (or `"nfhs"`, which expands to all
#'   five NFHS rounds). Accepts any alias understood by [list_surveys()].
#' @param topic Optional topic filter (case-insensitive). See [list_topics()].
#' @param comparability Optional subset of `c("direct", "with_caveats",
#'   "conceptual")`.
#' @param source `"all"` (default) combines harmonised crosswalk indicators
#'   with shared NFHS fact sheet indicators (deduplicating aliases such as
#'   `dpt_3` / `penta_or_dpt_3`). Use `"harmonised"` for crosswalk entries
#'   only, or `"factsheet"` for NFHS fact sheet intersections only.
#' @param kind `"indicator"` (default), `"variable"` or `"all"`.
#' @return A tibble with `indicator`, `label`, `topic`, `kind`,
#'   `comparability`, `surveys`, `n_surveys`, `source`, `can_estimate`,
#'   `estimate_with` and `note`. If an NFHS round package is not installed,
#'   the fact sheet intersection is skipped and recorded in [skipped()].
#' @seealso [harmonised_indicators()], [nfhs_history()], [crosswalk()],
#'   [compare_indicator()], [compare_nfhs()].
#' @export
#' @examples
#' common_indicators("nfhs")
#' common_indicators(c("nfhs", "lasi"))
#' common_indicators(c("nfhs3", "nfhs4", "nfhs5", "lasi"))
#' common_indicators(c("nfhs", "hces"))
common_indicators <- function(surveys = "nfhs", topic = NULL, comparability = NULL,
                              source = c("all", "harmonised", "factsheet"),
                              kind = c("indicator", "variable", "all")) {
  source <- match.arg(source)
  kind <- match.arg(kind)
  if (!is.null(comparability)) {
    comparability <- match.arg(comparability, c("direct", "with_caveats", "conceptual"), several.ok = TRUE)
  }
  ids <- .bv_survey_ids(surveys)
  if (length(ids) < 2L) {
    .bv_abort(c(
      "x" = "Give at least two surveys to find common indicators (got {.val {ids}}).",
      "i" = 'Try {.code common_indicators("nfhs")}, {.code common_indicators(c("nfhs5", "lasi"))}, or {.fn list_indicators} for one survey.'
    ))
  }

  nfhs_all <- paste0("nfhs", 1:5)
  only_nfhs <- all(ids %in% nfhs_all)
  audits <- list()

  # works offline
  harm <- if (source %in% c("all", "harmonised")) {
    h <- harmonised_indicators(
      topic = topic, survey = ids, comparability = comparability,
      kind = kind, match = "all"
    )
    h$source <- rep("harmonised", nrow(h))
    h
  } else {
    NULL
  }

  fs_common <- character()
  fs_rows <- NULL
  if (only_nfhs && kind != "variable") {
    inst_req <- ids[vapply(ids, .bv_installed, logical(1))]
    miss_req <- setdiff(ids, inst_req)
    if (length(miss_req)) {
      audits <- lapply(miss_req, function(p) {
        .bv_audit_row(
          p, "package_missing", 0L,
          sprintf("Package %s is not installed; NFHS fact sheet intersection skipped.", p),
          .bv_install_cmd(p)
        )
      })
    } else {
      inst_all <- nfhs_all[vapply(nfhs_all, .bv_installed, logical(1))]
      cats <- stats::setNames(
        lapply(inst_all, function(p) .bv_nfhs_fn(p, "factsheet_indicators")()),
        inst_all
      )
      fs_common <- Reduce(intersect, lapply(ids, function(p) cats[[p]]$name))

      if (source %in% c("all", "factsheet") && length(fs_common)) {
        drop_names <- character()
        if (source == "all" && !is.null(harm) && nrow(harm)) {
          harm_inds <- harm$indicator[harm$kind == "indicator"]
          aliases <- .bv_hc_fs_aliases()
          drop_names <- unique(c(harm_inds, unname(aliases[intersect(harm_inds, names(aliases))])))
        }
        keep_fs <- setdiff(fs_common, drop_names)
        if (length(keep_fs)) {
          latest_pkg <- ids[which.max(.bv_round_num(ids))]
          meta_tbl <- cats[[latest_pkg]]
          meta_hit <- meta_tbl[match(keep_fs, meta_tbl$name), , drop = FALSE]
          present <- lapply(keep_fs, function(nm) {
            inst_all[vapply(cats, function(d) nm %in% d$name, logical(1))]
          })
          fs_rows <- tibble::tibble(
            indicator = keep_fs,
            label = meta_hit$label,
            topic = .bv_topic(meta_hit$topic),
            kind = "indicator",
            comparability = "direct",
            surveys = vapply(present, paste, character(1), collapse = ", "),
            n_surveys = lengths(present),
            source = "fact sheet",
            note = "NFHS fact sheet indicator; inspect round-by-round definitions with nfhs_history()."
          )
          if (!is.null(topic)) {
            fs_rows <- fs_rows[tolower(fs_rows$topic) %in% tolower(topic), , drop = FALSE]
          }
          if (!is.null(comparability) && !"direct" %in% comparability) {
            fs_rows <- fs_rows[0, , drop = FALSE]
          }
        }
      }
    }
  }

  out <- dplyr::bind_rows(harm, fs_rows)
  if (!nrow(out)) {
    res <- .bv_empty_common_indicators()
    if (length(audits)) attr(res, "bv_audit") <- dplyr::bind_rows(audits)
    return(res)
  }

  # estimable only if every requested survey is
  hc_sup <- .bv_hc_supported_surveys()
  out$estimate_with <- vapply(seq_len(nrow(out)), function(i) {
    if (!identical(out$kind[i], "indicator")) {
      return(NA_character_)
    }
    ind <- out$indicator[i]
    if (ind %in% names(hc_sup) && all(ids %in% hc_sup[[ind]])) {
      return("compare_indicator")
    }
    if (only_nfhs && (ind %in% .BV_NFHS_RATES$name || ind %in% fs_common)) {
      return("compare_nfhs")
    }
    NA_character_
  }, character(1))
  out$can_estimate <- !is.na(out$estimate_with)

  out <- out[order(out$topic, out$indicator, out$kind), c(
    "indicator", "label", "topic", "kind", "comparability",
    "surveys", "n_surveys", "source", "can_estimate", "estimate_with", "note"
  )]
  if (length(audits)) attr(out, "bv_audit") <- dplyr::bind_rows(audits)
  out
}

#' How each survey measures an indicator
#'
#' The crosswalk: for one or more harmonised indicators, one row per survey
#' (and round) with the exact source variable or indicator and notes on what
#' differs between surveys.
#'
#' @param indicator Optional indicator ids from [harmonised_indicators()]. A
#'   single string that is not an id is searched for (plain text, any case)
#'   in ids and labels.
#' @param survey Optional survey ids to keep.
#' @param fuzzy If `TRUE` and `indicator` is a single search string, match
#'   indicators using fuzzy string similarity instead of exact substring
#'   matching. Adds a `similarity` column sorted from highest to lowest.
#' @param fuzzy_threshold Minimum similarity score to keep when `fuzzy = TRUE`
#'   (between 0 and 1, default `0.75`).
#' @return A tibble: `indicator`, `label`, `topic`, `kind`, `comparability`,
#'   `survey`, `round`, `measured_as` and `note` (plus `similarity` when
#'   `fuzzy = TRUE`).
#' @export
#' @examples
#' crosswalk("electricity")
#' crosswalk("hypertension")
#' crosswalk("anemia", fuzzy = TRUE)
#' crosswalk(survey = "lasi")
crosswalk <- function(indicator = NULL, survey = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .bv_check_fuzzy(fuzzy, fuzzy_threshold)
  x <- .bv_crosswalk_long()
  if (!is.null(indicator)) {
    if (length(indicator) == 1L && !indicator %in% x$indicator) {
      if (isTRUE(fuzzy)) {
        sim <- .bv_fuzzy_score(indicator, x$indicator, x$label, x$topic)
        best <- tapply(sim, x$indicator, max)
        matched <- names(best)[best >= fuzzy_threshold]
        if (!length(matched)) {
          .bv_abort(c(
            "x" = "No harmonised indicator matches {.val {indicator}} at {.arg fuzzy_threshold} = {fuzzy_threshold}.",
            "i" = "Lower {.arg fuzzy_threshold} or see {.fn harmonised_indicators} or {.fn find_indicator}."
          ))
        }
        x <- x[x$indicator %in% matched, , drop = FALSE]
        x$similarity <- unname(as.numeric(best[x$indicator]))
        x <- x[order(-x$similarity, x$indicator, match(x$survey, .BV_SURVEYS$survey), x$round), , drop = FALSE]
      } else {
        key <- tolower(indicator)
        hit <- grepl(key, tolower(x$indicator), fixed = TRUE) | grepl(key, tolower(x$label), fixed = TRUE)
        if (!any(hit)) {
          .bv_abort(c(
            "x" = "No harmonised indicator matches {.val {indicator}}.",
            "i" = "Try {.code fuzzy = TRUE}, or see {.fn harmonised_indicators} or {.fn find_indicator}."
          ))
        }
        x <- x[x$indicator %in% x$indicator[hit], , drop = FALSE]
      }
    } else {
      bad <- setdiff(indicator, x$indicator)
      if (length(bad)) .bv_abort("Unknown indicator{?s}: {.val {bad}}. See {.fn harmonised_indicators}.")
      x <- x[x$indicator %in% indicator, , drop = FALSE]
      if (isTRUE(fuzzy)) x$similarity <- rep(1.0, nrow(x))
    }
  } else if (isTRUE(fuzzy)) {
    x$similarity <- rep(1.0, nrow(x))
  }
  if (!is.null(survey)) x <- x[x$survey %in% .bv_survey_ids(survey), , drop = FALSE]
  x
}

#' Topics of the harmonised indicators
#'
#' @return A tibble of `topic` and `n_indicators`.
#' @export
#' @examples
#' list_topics()
list_topics <- function() {
  x <- harmonised_indicators(kind = "all")
  out <- dplyr::count(x, .data$topic, name = "n_indicators")
  out[order(-out$n_indicators), ]
}
