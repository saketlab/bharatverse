# cross-round NFHS code over the per-round contract in the nfhs packages' R/interop.R

.BV_NFHS_YEARS <- c("1992-93", "1998-99", "2005-06", "2015-16", "2019-21")
.BV_NFHS_ERAS <- c("current", "nfhs5", "nfhs4", "nfhs3", "nfhs2", "nfhs1")

.BV_NFHS_CROSSWALK <- tibble::tribble(
  ~concept, ~category, ~nfhs1, ~nfhs2, ~nfhs3, ~nfhs4, ~nfhs5, ~notes,
  "woman_weight", "Survey design", "v005", "v005", "v005", "v005", "v005", "Divide by 1e6 to get probability weight.",
  "state_weight", "Survey design", "sweight", "sweight", "v005s", "v005", "sweight", "State-level weight for individual recode.",
  "psu", "Survey design", "v021", "v021", "s021", "v021", "v021", "NFHS-3 stores PSU in s021 (v021 is empty).",
  "strata", "Survey design", "v022", "v022", "v022", "v022", "v022", "Nest PSUs inside strata (nest = TRUE).",
  "state", "Geography", "v024", "v024", "v024", "v024", "v024", "Numeric codes differ across rounds; use nfhsX_state_label() and match_state_borders().",
  "district", "Geography", "shdist (household)", "ssdist / sdist", NA_character_, "sdistri", "sdist", "NFHS-1/2 district codes are numbered within state; NFHS-3 has no district code.",
  "residence", "Geography", "v025", "v025", "v025", "v025", "v025", "1 = Urban, 2 = Rural across all rounds.",
  "household_weight", "Survey design", "hv005", "hv005", "hv005", "hv005", "hv005", "Divide by 1e6.",
  "household_psu", "Survey design", "hv021", "hv021", "hv021", "hv021", "hv021", "Cluster ID in household / household_member.",
  "household_strata", "Survey design", "hv022", "hv022", "hv022", "hv022", "hv022", "Sampling stratum in household / household_member.",
  "men_recode", "Tables", NA_character_, NA_character_, "men (IAMR52)", "men (IAMR74)", "men (IAMR7E)", "Men's interview introduced in NFHS-3; PSU is sm021 in NFHS-3.",
  "couples_recode", "Tables", NA_character_, NA_character_, "couples (IACR52)", "couples (IACR74)", "couples (IACR7E)", "Introduced in NFHS-3.",
  "domestic_violence_weight", "Survey design", NA_character_, NA_character_, "d005", "d005", "d005", "Use weight = 'd005' in nfhsX_svydesign() for DV indicators.",
  "wealth_quintile", "Socioeconomic", "wealth$wlthind5", "wealth$wlthind5", "v190 / hv270", "v190 / hv270", "v190 / hv270", "Separate wealth table joined on hhid in NFHS-1/2; built into recodes from NFHS-3.",
  "wealth_score", "Socioeconomic", "wealth$wlthindf", "wealth$wlthindf", "v191 / hv271", "v191 / hv271", "v191 / hv271", "Continuous PCA factor score.",
  "education_level", "Socioeconomic", "v106", "v106", "v106", "v106", "v106", "0=No education, 1=Primary, 2=Secondary, 3=Higher.",
  "schooling_years", "Socioeconomic", "v133", "v133", "v133", "v133", "v133", "Completed single years of schooling.",
  "women_anemia", "Health & nutrition", NA_character_, "s902 (Hb g/dL)", "v457", "v457", "v457", "NFHS-1 had no Hb module; NFHS-2 stores raw Hb in s902 (x10); NFHS-3..5 use v457 (1-3 anemic, 4 not).",
  "child_anemia", "Health & nutrition", NA_character_, "s907 (Hb g/dL)", "hc57", "hc57", "hc57", "NFHS-2 child Hb is in children$s907; NFHS-3..5 use household_member$hc57.",
  "women_bmi", "Health & nutrition", NA_character_, "v445", "v445", "v445", "v445", "BMI x100 (divide by 100); not collected in NFHS-1.",
  "child_stunting_who", "Health & nutrition", "heights_weights$hc70", "heights_weights$hc70", "hw70 / hc70", "hw70 / hc70", "hw70 / hc70", "WHO 2006 height-for-age z-score x100 (< -200 = stunted). NFHS-1/2 also have NCHS hw5 in children.",
  "child_underweight_who", "Health & nutrition", "heights_weights$hc71", "heights_weights$hc71", "hw71 / hc71", "hw71 / hc71", "hw71 / hc71", "WHO 2006 weight-for-age z-score x100 (< -200 = underweight).",
  "child_wasting_who", "Health & nutrition", "heights_weights$hc72", "heights_weights$hc72", "hw72 / hc72", "hw72 / hc72", "hw72 / hc72", "WHO 2006 weight-for-height z-score x100 (< -200 = wasted).",
  "contraceptive_method", "Demography & fertility", "v312 / v313", "v312 / v313", "v312 / v313", "v312 / v313", "v312 / v313", "v313 == 3 indicates modern method across all rounds.",
  "unmet_need", "Demography & fertility", "v626", "v626", "v626", "v626a", "v626a", "NFHS-1..3 use v626 (codes 1,2); NFHS-4..5 use revised v626a (codes 1,2).",
  "age_first_cohabitation", "Demography & fertility", "v511", "v511", "v511", "v511", "v511", "Age in completed years at first marriage/cohabitation.",
  "electricity", "Household", "hv206", "hv206", "hv206", "hv206", "hv206", "1 = Yes, 0 = No across all rounds.",
  "drinking_water", "Household", "hv201", "hv201", "hv201", "hv201", "hv201", "Codebook values expanded in NFHS-3..5.",
  "toilet_facility", "Household", "hv205", "hv205", "hv205", "hv205", "hv205", "Codebook values expanded in NFHS-3..5."
)

.BV_NFHS_RATES <- tibble::tribble(
  ~name, ~topic, ~label, ~rate_type, ~rate_key, ~recode, ~variables, ~rule,
  "tfr", "Marriage and fertility", "Total fertility rate (children per woman)", "fertility", "TFR", "ir", "v005, v008, v011, b3_01..b3_20", "5 * sum(age-specific fertility rates, ages 15-49, 36-month period)",
  "adolescent_fertility", "Marriage and fertility", "Adolescent fertility rate (births per 1,000 women age 15-19)", "fertility", "15-19", "ir", "v005, v008, v011, b3_01..b3_20", "Births per 1,000 woman-years of exposure for ages 15-19 (36-month period)",
  "nnmr", "Child mortality", "Neonatal mortality rate (deaths per 1,000 live births)", "mortality", "NNMR", "br", "v005, v008, b3, b5, b7", "Synthetic-cohort probability of dying in month 0 (60-month period)",
  "pnnmr", "Child mortality", "Postneonatal mortality rate (deaths per 1,000 live births)", "mortality", "PNNMR", "br", "v005, v008, b3, b5, b7", "IMR minus NNMR (deaths between months 1 and 11, 60-month period)",
  "imr", "Child mortality", "Infant mortality rate (deaths per 1,000 live births)", "mortality", "IMR", "br", "v005, v008, b3, b5, b7", "Synthetic-cohort probability of dying before age 12 months (60-month period)",
  "cmr", "Child mortality", "Child mortality rate (deaths per 1,000 live births)", "mortality", "CMR", "br", "v005, v008, b3, b5, b7", "Synthetic-cohort probability of dying between ages 12 and 59 months (60-month period)",
  "u5mr", "Child mortality", "Under-five mortality rate (deaths per 1,000 live births)", "mortality", "U5MR", "br", "v005, v008, b3, b5, b7", "Synthetic-cohort probability of dying before age 60 months (60-month period)"
)

.bv_check_rounds <- function(rounds) {
  rounds <- sort(unique(as.integer(rounds)))
  if (!length(rounds) || any(is.na(rounds) | rounds < 1L | rounds > 5L)) {
    cli::cli_abort("{.arg rounds} must contain integers between 1 and 5.", call = rlang::caller_env())
  }
  rounds
}

.bv_check_cons <- function(cons) {
  if (!is.list(cons) || !length(cons)) {
    cli::cli_abort("{.arg cons} must be a non-empty list of NFHS connections.", call = rlang::caller_env())
  }
  invisible(cons)
}

.bv_nfhs_pkg <- function(con, fallback = NULL) {
  pkg <- attr(con, "nfhs_pkg")
  if (is.character(pkg) && length(pkg) == 1L && grepl("^nfhs[1-5]$", pkg)) {
    return(pkg)
  }
  bv <- attr(con, "bv_survey")
  if (is.character(bv) && length(bv) == 1L && grepl("^nfhs[1-5]$", bv)) {
    return(bv)
  }
  # older nfhs1..5 builds set nfhsX_* attributes instead of nfhs_pkg
  anames <- names(attributes(con))
  if (length(anames)) {
    pat <- "^(nfhs[1-5])_(partition|parquet|labels|fields|data_dir)$"
    hits <- unique(sub(pat, "\\1", grep(pat, anames, value = TRUE)))
    if (length(hits) == 1L) {
      return(hits)
    }
  }
  if (is.character(fallback) && length(fallback) == 1L && grepl("^nfhs[1-5]$", fallback)) {
    return(fallback)
  }
  cli::cli_abort(c(
    "x" = "Cannot tell which NFHS package opened this connection.",
    "i" = "Open connections with {.fn connect_nfhs} or {.fn nfhs1_connect} through {.fn nfhs5_connect} (reinstall the round package if it is outdated)."
  ))
}

.bv_cons_pkgs <- function(cons) {
  nms <- names(cons) %||% rep("", length(cons))
  vapply(seq_along(cons), function(i) .bv_nfhs_pkg(cons[[i]], fallback = nms[[i]]), character(1))
}

.bv_harmonised_nfhs_rounds <- function(indicator) {
  grep("^nfhs", .bv_hc_supported_surveys()[[indicator]], value = TRUE)
}

.bv_fmt_round_labels <- function(pkgs) {
  paste0("NFHS-", .bv_round_num(pkgs))
}

.bv_compare_indicator_call <- function(indicators, surveys = "nfhs") {
  arg <- if (length(indicators) == 1L) {
    sprintf('"%s"', indicators)
  } else {
    sprintf("c(%s)", paste(sprintf('"%s"', indicators), collapse = ", "))
  }
  if (is.null(surveys)) {
    sprintf("compare_indicator(%s)", arg)
  } else {
    sprintf('compare_indicator(%s, surveys = "%s")', arg, surveys)
  }
}

.bv_nfhs_fn <- function(pkg, name) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cli::cli_abort("Package {.pkg {pkg}} is needed for this NFHS round. Install it with {.code {(.bv_install_cmd(pkg))}}.")
  }
  getExportedValue(pkg, paste0(pkg, "_", name))
}

.bv_round_num <- function(pkg) as.integer(sub("^nfhs", "", pkg))

#' Put state names on the borders of one NFHS era
#'
#' Normalizes spelling with [standardise_state()], then rolls newer
#' states back into their parent states so that rounds compare on the same
#' borders. Dadra & Nagar Haveli and Daman & Diu are always merged.
#'
#' * `"current"` / `"nfhs5"`: current borders.
#' * `"nfhs4"`: Ladakh into Jammu & Kashmir (pre-2019).
#' * `"nfhs3"`: also Telangana into Andhra Pradesh (pre-2014).
#' * `"nfhs1"` / `"nfhs2"`: also Jharkhand into Bihar, Chhattisgarh into
#'   Madhya Pradesh and Uttarakhand into Uttar Pradesh (pre-2000).
#'
#' @param state Character vector of state names. `"India"` is kept as is.
#' @param era Target border era.
#' @return Character vector of state names.
#' @export
#' @examples
#' match_state_borders(c("Telangana", "Jharkhand", "Orissa"), era = "nfhs1")
match_state_borders <- function(state, era = .BV_NFHS_ERAS) {
  era <- match.arg(era)
  u <- unique(state)
  # NFHS-3 labels carry a "[XX] " prefix
  clean <- trimws(sub("^\\[[A-Za-z0-9]+\\]\\s*", "", u))
  is_name <- !is.na(clean) & clean != "India"
  out <- clean
  out[is_name] <- standardise_state(clean[is_name])
  map <- c(
    if (era != "current" && era != "nfhs5") c("Ladakh" = "Jammu & Kashmir"),
    if (era %in% c("nfhs3", "nfhs2", "nfhs1")) c("Telangana" = "Andhra Pradesh"),
    if (era %in% c("nfhs2", "nfhs1")) {
      c("Jharkhand" = "Bihar", "Chhattisgarh" = "Madhya Pradesh", "Uttarakhand" = "Uttar Pradesh")
    }
  )
  hit <- out %in% names(map)
  out[hit] <- unname(map[out[hit]])
  out[match(state, u)]
}

#' Connect to several NFHS rounds
#'
#' Opens one connection per round with that round's package
#' (`nfhs1_connect()` to `nfhs5_connect()`).
#'
#' @param dirs Optional named vector or list from round (`"nfhs1"` to
#'   `"nfhs5"`, or `"1"` to `"5"`) to built data directory.
#' @param base_dir Optional parent directory with `nfhs1/` to `nfhs5/`
#'   subdirectories. Used when `dirs` is `NULL`. Otherwise each round uses
#'   `getOption("nfhsX.data_dir")`.
#' @param rounds Rounds to connect. Default `1:5`.
#' @param ... Passed to each `nfhsX_connect()`.
#' @return A named list of connections with class `"nfhs_connections"`.
#' @export
#' @examples
#' \dontrun{
#' cons <- connect_nfhs()
#' disconnect_nfhs(cons)
#' }
connect_nfhs <- function(dirs = NULL, base_dir = NULL, rounds = 1:5, ...) {
  rounds <- .bv_check_rounds(rounds)
  found <- .bv_round_dirs(dirs, base_dir, rounds)
  cons <- list()
  ok <- FALSE
  on.exit(if (!ok) disconnect_nfhs(cons), add = TRUE)
  skipped <- character()
  for (pkg in names(found)) {
    if (is.null(found[[pkg]])) next
    if (!requireNamespace(pkg, quietly = TRUE)) {
      skipped <- c(skipped, pkg)
      next
    }
    con <- .bv_nfhs_fn(pkg, "connect")(found[[pkg]], ...)
    if (is.null(attr(con, "nfhs_pkg"))) attr(con, "nfhs_pkg") <- pkg
    if (is.null(attr(con, "nfhs_data_dir"))) attr(con, "nfhs_data_dir") <- found[[pkg]]
    cons[[pkg]] <- con
  }
  if (!length(cons)) {
    cli::cli_abort(c(
      "x" = "No NFHS data directory could be connected.",
      "i" = "Give {.arg dirs} or {.arg base_dir}, or run {.code set_data_dir()}."
    ))
  }
  if (length(skipped)) cli::cli_warn("Package not installed, skipped: {.pkg {skipped}}.")
  ok <- TRUE
  cli::cli_inform("Connected {length(cons)} NFHS round{?s}: {.val {names(cons)}}.")
  structure(cons, class = c("nfhs_connections", "list"))
}

.bv_round_dirs <- function(dirs, base_dir, rounds) {
  out <- stats::setNames(vector("list", length(rounds)), paste0("nfhs", rounds))
  if (!is.null(dirs)) {
    nms <- tolower(gsub("[^A-Za-z0-9]", "", names(dirs) %||% ""))
    if (!length(nms) || any(!nzchar(nms))) {
      cli::cli_abort("{.arg dirs} must be named, for example {.code c(nfhs4 = \"...\", nfhs5 = \"...\")}.", call = rlang::caller_env())
    }
    nms <- ifelse(grepl("^[1-5]$", nms), paste0("nfhs", nms), nms)
    keep <- nms %in% names(out)
    out[nms[keep]] <- as.list(dirs)[keep]
    return(out)
  }
  for (nm in names(out)) {
    d <- if (!is.null(base_dir)) file.path(base_dir, nm) else survey_data_path(nm, must_exist = FALSE)
    if (!is.null(d) && dir.exists(d) &&
      (file.exists(file.path(d, "labels.duckdb")) || length(list.files(d, pattern = "\\.parquet$")))) {
      out[[nm]] <- d
    }
  }
  out
}

#' Close connections from `connect_nfhs()`
#'
#' @param cons List of NFHS connections.
#' @return Invisible `NULL`.
#' @export
disconnect_nfhs <- function(cons) {
  nms <- names(cons) %||% rep("", length(cons))
  for (i in seq_along(cons)) {
    con <- cons[[i]]
    if (is.null(con)) next
    pkg <- tryCatch(.bv_nfhs_pkg(con, fallback = nms[[i]]), error = function(e) NULL)
    if (!is.null(pkg) && requireNamespace(pkg, quietly = TRUE)) {
      .bv_nfhs_fn(pkg, "disconnect")(con)
    } else if (requireNamespace("DBI", quietly = TRUE) && DBI::dbIsValid(con)) {
      DBI::dbDisconnect(con, shutdown = TRUE)
    }
  }
  invisible(NULL)
}

#' @export
print.nfhs_connections <- function(x, ...) {
  cat(sprintf("<nfhs_connections: %d round%s>\n", length(x), if (length(x) == 1L) "" else "s"))
  for (nm in names(x)) {
    open <- tryCatch(DBI::dbIsValid(x[[nm]]), error = function(e) FALSE)
    cat(sprintf("  - %s (%s): %s\n", nm, if (open) "open" else "closed", attr(x[[nm]], "nfhs_data_dir") %||% ""))
  }
  invisible(x)
}

#' Pool harmonized microdata across NFHS rounds
#'
#' Calls each round's `nfhsX_harmonize()`, puts the states on the borders of
#' `era`, makes PSU and strata identifiers unique across rounds
#' (`psu_pooled`, `strata_pooled`) and scales the weights. Give the result to
#' `nfhs5::nfhs5_svydesign()`.
#'
#' @param cons Connections from [connect_nfhs()].
#' @param domain One of `"nutrition"`, `"anemia"`, `"education"`, `"wealth"`,
#'   `"reproductive_health"`, `"marriage"`, `"births"`, `"household"`.
#' @param era Border era passed to [match_state_borders()]. Use `"nfhs1"`
#'   when NFHS-1 or NFHS-2 is in the pool.
#' @param weight_scale `"equal_round"` (default) divides the weights of each
#'   round by their mean. `"raw"` keeps `v005 / 1e6`.
#' @return Tibble of class `"nfhs_pooled"`. `weight` is already divided by
#'   `1e6`.
#' @export
#' @examples
#' \dontrun{
#' cons <- connect_nfhs(rounds = 4:5)
#' pooled <- pool_nfhs(cons, "anemia", era = "nfhs4")
#' nfhs5::nfhs5_svyby(nfhs5::nfhs5_svydesign(pooled), ~anemic, ~round)
#' disconnect_nfhs(cons)
#' }
pool_nfhs <- function(cons, domain, era = .BV_NFHS_ERAS,
                      weight_scale = c("equal_round", "raw")) {
  era <- match.arg(era)
  weight_scale <- match.arg(weight_scale)
  .bv_check_cons(cons)
  pkgs <- .bv_cons_pkgs(cons)
  parts <- list()
  for (i in order(.bv_round_num(pkgs))) {
    df <- .bv_nfhs_fn(pkgs[[i]], "harmonize")(cons[[i]], domain = domain)
    if (!nrow(df)) next
    if (weight_scale == "equal_round") {
      wmean <- mean(df$weight, na.rm = TRUE)
      if (!is.na(wmean) && wmean > 0) df$weight <- df$weight / wmean
    }
    # numeric keys; strings for every row cost more
    df$psu_pooled <- df$round_num * 1e7 + as.numeric(df$psu)
    df$strata_pooled <- df$round_num * 1e7 + as.numeric(df$strata)
    parts[[length(parts) + 1L]] <- df
  }
  if (!length(parts)) {
    cli::cli_abort("No rows for domain {.val {domain}} in the given connections.")
  }
  out <- dplyr::bind_rows(parts)
  out$state <- match_state_borders(out$state, era)
  structure(out,
    class = unique(c("nfhs_pooled", class(out))),
    nfhs_rounds = unique(out$round), nfhs_era = era, nfhs_weight_scale = weight_scale
  )
}

.bv_nfhs_fetch <- function(con, type, level, era, indicators = NULL, pkg = NULL, ...) {
  pkg <- .bv_nfhs_pkg(con, fallback = pkg)
  by <- if (level == "state") "state" else "national"
  res <- switch(type,
    factsheet = {
      r <- .bv_nfhs_fn(pkg, "factsheet")(con, level = "state", indicators = indicators, ...)
      r[is.na(r$v024) == (level == "national"), , drop = FALSE]
    },
    fertility = .bv_nfhs_fn(pkg, "fertility")(con, by = by, ...),
    mortality = .bv_nfhs_fn(pkg, "child_mortality")(con, by = by, ...)
  )
  if (!"state" %in% names(res)) {
    res$state <- if ("v024" %in% names(res)) {
      ifelse(is.na(res$v024), "India", .bv_nfhs_fn(pkg, "state_label")(res$v024))
    } else {
      rep("India", nrow(res))
    }
  }
  raw <- res$state
  res$state <- match_state_borders(raw, era)
  drop <- .bv_era_clash(raw, era)
  if (length(drop)) {
    cli::cli_inform(c(
      "i" = "Dropped published estimates of {.val {drop}}: they cannot be merged into {.val {era}} borders.",
      "i" = "Use {.fn pool_nfhs} for estimates on those borders."
    ), .frequency = "once", .frequency_id = paste("bv_era_clash", era, paste(drop, collapse = ",")))
    res <- res[!raw %in% drop, , drop = FALSE]
  }
  res
}

# labels sharing an era name; only the parent state (newer, smaller area) keeps its row
.bv_era_clash <- function(raw, era) {
  u <- unique(raw)
  grp <- split(u, match_state_borders(u, era))
  unlist(lapply(names(grp)[lengths(grp) > 1L], function(s) {
    r <- grp[[s]]
    own <- match_state_borders(r, "current") == s
    if (sum(own) == 1L) r[!own] else r
  }), use.names = FALSE)
}

#' Compare indicators, fertility or child mortality across NFHS rounds
#'
#' Runs `nfhsX_factsheet()`, `nfhsX_fertility()` or `nfhsX_child_mortality()`
#' on each connection and stacks the results.
#'
#' `compare_nfhs()` computes each round's own fact sheet indicators. For
#' harmonised indicators from [harmonised_indicators()] (shown with
#' `source == "harmonised"` in [find_indicator()]), use [compare_indicator()],
#' which computes directly from microdata across rounds even when an indicator
#' is not in a round's fact sheet catalogue.
#'
#' @param cons Connections from [connect_nfhs()].
#' @param indicators Fact sheet indicator names, or `NULL` for all. Used only
#'   when `type = "factsheet"`.
#' @param level `"national"` or `"state"`.
#' @param type `"factsheet"`, `"fertility"` or `"mortality"`.
#' @param era Border era passed to [match_state_borders()]. Published
#'   estimates cannot be merged, so a state carved out after `era` is dropped
#'   and its parent keeps its newer, smaller area. Use
#'   [pool_nfhs()] for estimates on the `era` borders.
#' @param ... Passed to the round function.
#' @return Tibble with `round`, `round_num`, `survey_year`, `state` and the
#'   result columns of each round.
#' @seealso [compare_indicator()] for harmonised indicators across NFHS and
#'   other surveys, [nfhs_history()] for fact sheet definitions by round.
#' @export
#' @examples
#' \dontrun{
#' cons <- connect_nfhs()
#' compare_nfhs(cons, indicators = c("stunting", "institutional_births"))
#' disconnect_nfhs(cons)
#' }
compare_nfhs <- function(cons, indicators = NULL,
                         level = c("national", "state"),
                         type = c("factsheet", "fertility", "mortality"),
                         era = .BV_NFHS_ERAS, ...) {
  level <- match.arg(level)
  type <- match.arg(type)
  era <- match.arg(era)
  .bv_check_cons(cons)
  pkgs <- .bv_cons_pkgs(cons)
  parts <- list()
  missing_by_ind <- list()
  for (i in order(.bv_round_num(pkgs))) {
    pkg <- pkgs[[i]]
    k <- .bv_round_num(pkg)
    use <- indicators
    if (type == "factsheet") {
      meta <- .bv_nfhs_fn(pkg, "factsheet_indicators")()
      if (!is.null(indicators)) {
        use <- intersect(indicators, meta$name)
        gone <- setdiff(indicators, use)
        if (length(gone)) {
          cli::cli_inform("NFHS-{k}: no fact sheet {cli::qty(gone)}indicator{?s} {.val {gone}}.")
          for (g in gone) missing_by_ind[[g]] <- c(missing_by_ind[[g]], pkg)
        }
        if (!length(use)) next
      }
    }
    res <- .bv_nfhs_fetch(cons[[i]], type, level, era, indicators = use, pkg = pkg, ...)
    if (type == "factsheet" && !"name" %in% names(res)) {
      res$name <- meta$name[match(res$indicator, meta$indicator)]
    }
    parts[[length(parts) + 1L]] <- dplyr::bind_cols(
      tibble::tibble(round = paste0("NFHS-", k), round_num = k, survey_year = .BV_NFHS_YEARS[k]),
      tibble::as_tibble(res)
    )
  }
  if (!length(parts)) {
    if (type == "factsheet" && !is.null(indicators)) {
      estimable <- .bv_estimable()
      harm_hits <- intersect(indicators, estimable)
      if (length(harm_hits)) {
        call_str <- .bv_compare_indicator_call(harm_hits, surveys = "nfhs")
        cli::cli_abort(c(
          "x" = "None of {.val {indicators}} is a fact sheet indicator in the connected NFHS rounds.",
          "i" = "{.fn compare_nfhs} computes per-round fact sheet indicators, while {.val {harm_hits}} {?is a/are} harmonised indicator{?s}.",
          "i" = "Use {.code {call_str}} instead."
        ))
      }
      rate_hits <- intersect(tolower(indicators), .BV_NFHS_RATES$name)
      if (length(rate_hits)) {
        cli::cli_abort(c(
          "x" = "{.val {rate_hits}} {?is a/are} demographic rate{?s}, not fact sheet indicator{?s}.",
          "i" = "Use {.code type = \"fertility\"} or {.code type = \"mortality\"} in {.fn compare_nfhs}, or use {.fn nfhs_history}."
        ))
      }
    }
    cli::cli_abort(c(
      "x" = "No results from the given connections.",
      "i" = "See {.fn nfhs_history} for fact sheet indicator availability by round, or {.fn harmonised_indicators} for {.fn compare_indicator}."
    ))
  }
  if (type == "factsheet" && length(missing_by_ind)) {
    for (ind in names(missing_by_ind)) {
      hr <- .bv_harmonised_nfhs_rounds(ind)
      extra <- intersect(hr, missing_by_ind[[ind]])
      if (length(extra)) {
        extra_lbl <- .bv_fmt_round_labels(extra)
        hr_lbl <- .bv_fmt_round_labels(hr)
        call_str <- .bv_compare_indicator_call(ind, surveys = "nfhs")
        cli::cli_warn(c(
          "!" = "{.val {ind}} is not a fact sheet indicator in {.val {extra_lbl}}, so {.fn compare_nfhs} skipped {?that round/those rounds}.",
          "i" = "{.val {ind}} is available as a harmonised indicator across {.val {hr_lbl}}.",
          "i" = "Use {.code {call_str}} to estimate it across all available rounds."
        ))
      }
    }
  }
  dplyr::bind_rows(parts)
}
