.BV_BIOMARKER_NFHS <- list(
  nfhs2 = list(
    table = "individual", hb = "s902", preg = "v213", bmi = "v445", height = "v438",
    children = list(table = "children", hb = "s907", age_m = "hw1", sex = "b4")
  ),
  nfhs3 = list(table = "household_member", day = "hv016", male_wt = "hv028"),
  nfhs4 = list(
    table = "household_member", district = "shdistri", district_geo = "sdistri",
    day = "hv016", male_wt = "hv028", ac_cooler = "sh37q",
    sys = c("shb16s", "shb23s", "shb27s"), dia = c("shb16d", "shb23d", "shb27d"),
    bp_med = "shb19", glucose = "shb70", meal = "shb51", drink = "shb52"
  ),
  nfhs5 = list(
    table = "household_member", district = "shdist", district_geo = "sdist",
    year = "hv807y", month = "hv807m", day = "hv807d", ac_cooler = "sh50q",
    sys = c("shb18s", "shb25s", "shb29s"), dia = c("shb18d", "shb25d", "shb29d"),
    bp_med = "shb21", glucose = "shb74", diab_med = "shb57", meal = "shb53", drink = "shb54"
  )
)
.BV_BIOMARKER_SURVEYS <- c(names(.BV_BIOMARKER_NFHS), "lasi")
.BV_BIOMARKER_GROUPS <- c("women", "men", "children")

# NFHS-2 writes the year with two digits
.bv_year4 <- function(y) {
  y <- as.integer(y)
  ifelse(y < 100L, y + ifelse(y >= 50L, 1900L, 2000L), y)
}

# out-of-range values are "not measured" codes
.bv_clip <- function(x, lo, hi) ifelse(x >= lo & x <= hi, x, NA_real_)

# DHS / LASI standard: mean of readings 2 and 3, else reading 1
.bv_bp_mean <- function(raw, cols, lo, hi) {
  if (is.null(cols)) {
    return(rep(NA_real_, nrow(raw)))
  }
  r1 <- .bv_clip(raw[[cols[[1]]]], lo, hi)
  r2 <- .bv_clip(raw[[cols[[2]]]], lo, hi)
  r3 <- .bv_clip(raw[[cols[[3]]]], lo, hi)
  m23 <- rowMeans(cbind(r2, r3), na.rm = TRUE)
  ifelse(is.nan(m23), r1, m23)
}

# WHO / DHS cutoffs (g/dL), on a 0/100 scale
.bv_anemia <- function(hb, group, pregnant = FALSE) {
  cut <- ifelse(group == "children", 11, ifelse(group == "men", 13, ifelse(pregnant, 11, 12)))
  ifelse(is.na(hb), NA_real_, ifelse(hb < cut, 100, 0))
}

# WHO / DHS threshold (mmHg), on a 0/100 scale
.bv_hypertension <- function(sbp, dbp) {
  ifelse(is.na(sbp) | is.na(dbp), NA_real_, ifelse(sbp >= 140 | dbp >= 90, 100, 0))
}

# HRS/SHARE convention: best valid trial (1-90 kg) of either hand
.bv_grip_max <- function(x, cols = c("bm028", "bm029", "bm030", "bm031")) {
  vals <- lapply(cols, function(v) .bv_clip(x[[v]], 1, 90))
  out <- do.call(pmax, c(vals, list(na.rm = TRUE)))
  ifelse(is.finite(out), out, NA_real_)
}

# skip pattern: never diagnosed (2) counts as untreated
.bv_lasi_med <- function(ever_diag, med1, med2 = med1) {
  dplyr::case_when(
    ever_diag == 2 ~ 0L,
    med1 == 1 | med2 == 1 ~ 1L,
    med1 == 2 & med2 == 2 ~ 0L,
    .default = NA_integer_
  )
}

# the schema; each reader returns only the columns its survey measured
.bv_empty_biomarkers <- function() {
  tibble::tibble(
    survey = character(), group = character(), sex = character(), age = integer(),
    pregnant = integer(), state = character(), district = integer(), psu = integer(),
    year = integer(), month = integer(), day = integer(),
    wt = numeric(), wt_dbs = numeric(), wt_spiro = numeric(),
    ac_cooler = integer(), wealth = integer(), urban = integer(),
    systolic_bp = numeric(), diastolic_bp = numeric(), hypertension = numeric(),
    pulse = numeric(), bp_med = integer(), hemoglobin = numeric(), anemia = numeric(),
    glucose = numeric(), fasting = integer(), diab_med = integer(),
    hba1c = numeric(), fev1 = numeric(), fvc = numeric(), grip_strength = numeric(),
    bmi = numeric(), height = numeric()
  )
}

#' Biomarkers for each respondent, across surveys
#'
#' Blood pressure, measured hypertension, resting pulse, haemoglobin, anaemia,
#' glucose, HbA1c, ATS/ERS-acceptable spirometry (FEV1/FVC), handgrip strength,
#' BMI and adult height for each measured respondent of NFHS-2 to NFHS-5
#' (women, men and children, where measured) and LASI Wave 1 (women and men
#' aged 45+), in one schema. NFHS-2 measured haemoglobin in women (15-49) and
#' children (6-35 months) and anthropometry in women; NFHS-3 added men (15-54)
#' and extended children to 6-59 months; NFHS-4 and NFHS-5 added blood
#' pressure, blood glucose and district codes (all adults 15+ in NFHS-5).
#' Values outside a plausible range become `NA`.
#'
#' @param surveys Any of `"nfhs2"`, `"nfhs3"`, `"nfhs4"`, `"nfhs5"`, `"lasi"`.
#' @param groups Which population groups to include: any of `"women"`, `"men"`,
#'   `"children"`. Default: all three.
#' @return A tibble, one row per measured respondent: `survey`, `group`
#'   (`"women"`, `"men"`, `"children"`), `sex` (`"female"`/`"male"`), `age`
#'   (years; DHS "don't know" code 98 set to `NA`), `pregnant` (0/1 for women
#'   in NFHS-2..5, `NA` elsewhere), `state`, `district` (the round's own
#'   district code; `NA` for NFHS-2, NFHS-3 and LASI), `psu` (primary sampling
#'   unit in NFHS; `NA` in LASI), `year`, `month`, `day` (biomarker visit date
#'   in NFHS-5, interview date in NFHS-2..4, `NA` in LASI where public data
#'   mask calendar day), `wt` (respondent weight: `v005 / 1e6` in NFHS-2;
#'   male-subsample weight `hv028 / 1e6` for men in NFHS-3 and NFHS-4 and
#'   `hv005 / 1e6` otherwise; `indiaindividualweight` in LASI), `wt_dbs` (LASI
#'   DBS weight for `hemoglobin`, `anemia` and `hba1c`; `NA` elsewhere),
#'   `wt_spiro` (LASI spirometry weight for `fev1` and `fvc`; `NA` elsewhere),
#'   `ac_cooler` (household has an air conditioner or cooler, 0/1; NFHS-4 and
#'   NFHS-5), `wealth` (quintile 1-5; `NA` in NFHS-2), `urban` (0/1),
#'   `systolic_bp`, `diastolic_bp` (mmHg, mean of readings 2 and 3 falling back
#'   to reading 1 in NFHS-4/5; LASI's pre-computed average of readings 2 and 3
#'   `bm017`/`bm018`), `hypertension` (measured-only 0 or 100 for `>= 140/90`
#'   mmHg), `pulse` (resting pulse in bpm, LASI `bm019` average of last 2
#'   readings), `bp_med` (taking prescribed BP medication, 0/1; NFHS-4, NFHS-5
#'   and LASI with diagnosis skip pattern), `hemoglobin` (g/dL), `anemia` (0 or
#'   100 using WHO cutoffs: `< 11` g/dL for children and pregnant women, `< 12`
#'   for non-pregnant women, `< 13` for men), `glucose` (mg/dL, NFHS-4/5),
#'   `fasting` (`>= 8` hours since both last eating and last drinking anything
#'   other than plain water, 0/1; NFHS-4/5), `diab_med` (taking diabetes
#'   medication or insulin, 0/1; NFHS-5 and LASI), `hba1c` (%, LASI), `fev1`,
#'   `fvc` (ATS/ERS-acceptable spirometry litres with `fev1 <= fvc`, LASI),
#'   `grip_strength` (maximum valid handgrip trial in kg across both hands,
#'   LASI), `bmi` (kg/m2; pregnant women set to `NA` per DHS convention),
#'   `height` (adult height in cm).
#' @export
#' @examples
#' \dontrun{
#' biomarkers(c("nfhs5", "lasi"))
#' biomarkers("nfhs5", groups = c("women", "children"))
#' }
biomarkers <- function(surveys = c("nfhs4", "nfhs5", "lasi"),
                       groups = c("women", "men", "children")) {
  surveys <- .bv_survey_ids(surveys)
  bad <- setdiff(surveys, .BV_BIOMARKER_SURVEYS)
  if (length(bad)) .bv_abort("No biomarkers for {.val {bad}}; use {.val {(.BV_BIOMARKER_SURVEYS)}}.")
  bad_g <- setdiff(groups, .BV_BIOMARKER_GROUPS)
  if (!length(groups) || length(bad_g)) {
    .bv_abort("{.arg groups} must be in {.val {(.BV_BIOMARKER_GROUPS)}}.")
  }
  dplyr::bind_rows(.bv_empty_biomarkers(), lapply(surveys, function(s) {
    if (s == "lasi") {
      .bv_biomarkers_lasi(groups)
    } else if (.BV_BIOMARKER_NFHS[[s]]$table == "household_member") {
      .bv_biomarkers_nfhs_hm(s, groups)
    } else {
      .bv_biomarkers_nfhs2(groups)
    }
  }))
}

.bv_biomarkers_nfhs2 <- function(groups) {
  m <- .BV_BIOMARKER_NFHS$nfhs2
  con <- connect_survey("nfhs2")
  on.exit(disconnect_survey(con))
  parts <- list()
  if ("women" %in% groups) {
    raw <- dplyr::collect(dplyr::filter(
      dplyr::select(
        survey_table(con, m$table),
        "v001", "v005", "v006", "v007", "v012", "v016", "v024", "v025",
        m$preg, m$bmi, m$height, m$hb
      ),
      !is.na(.data[[m$hb]]) | !is.na(.data[[m$bmi]]) | !is.na(.data[[m$height]])
    ))
    hb <- .bv_clip(raw[[m$hb]], 30, 250) / 10
    preg <- !is.na(raw[[m$preg]]) & raw[[m$preg]] == 1
    bmi <- ifelse(preg, NA_real_, .bv_clip(raw[[m$bmi]], 1200, 6000) / 100)
    ht <- .bv_clip(raw[[m$height]], 1100, 2100) / 10
    keep <- !is.na(hb) | !is.na(bmi) | !is.na(ht)
    raw <- raw[keep, , drop = FALSE]
    hb <- hb[keep]
    preg <- preg[keep]
    bmi <- bmi[keep]
    ht <- ht[keep]
    parts$women <- tibble::tibble(
      survey = "nfhs2", group = "women", sex = "female", age = as.integer(raw$v012),
      pregnant = as.integer(preg),
      state = suppressWarnings(standardise_state(.bv_nfhs_fn("nfhs2", "state_label")(raw$v024))),
      psu = as.integer(raw$v001),
      year = .bv_year4(raw$v007), month = as.integer(raw$v006), day = as.integer(raw$v016),
      wt = raw$v005 / 1e6, urban = as.integer(raw$v025 == 1), hemoglobin = hb,
      anemia = .bv_anemia(hb, "women", preg),
      bmi = bmi, height = ht
    )
  }
  if ("children" %in% groups) {
    ch <- m$children
    raw <- dplyr::collect(dplyr::filter(
      dplyr::select(
        survey_table(con, ch$table),
        "v001", "v005", "v006", "v007", "v016", "v024", "v025", ch$sex, ch$age_m, ch$hb
      ),
      !is.na(.data[[ch$hb]]), .data[[ch$age_m]] >= 6, .data[[ch$age_m]] <= 35
    ))
    hb <- .bv_clip(raw[[ch$hb]], 30, 250) / 10
    keep <- !is.na(hb)
    raw <- raw[keep, , drop = FALSE]
    hb <- hb[keep]
    parts$children <- tibble::tibble(
      survey = "nfhs2", group = "children",
      sex = ifelse(raw[[ch$sex]] == 2, "female", ifelse(raw[[ch$sex]] == 1, "male", NA_character_)),
      age = as.integer(floor(raw[[ch$age_m]] / 12)),
      state = suppressWarnings(standardise_state(.bv_nfhs_fn("nfhs2", "state_label")(raw$v024))),
      psu = as.integer(raw$v001),
      year = .bv_year4(raw$v007), month = as.integer(raw$v006), day = as.integer(raw$v016),
      wt = raw$v005 / 1e6, urban = as.integer(raw$v025 == 1), hemoglobin = hb,
      anemia = .bv_anemia(hb, "children")
    )
  }
  dplyr::bind_rows(parts)
}

.bv_biomarkers_nfhs_hm <- function(round, groups) {
  m <- utils::modifyList(list(year = "hv007", month = "hv006"), .BV_BIOMARKER_NFHS[[round]])
  con <- connect_survey(round)
  on.exit(disconnect_survey(con))
  cols <- unique(c(
    "hv001", "hv005", m$male_wt, m$year, m$month, m$day, "hv024", "hv025", "hv270", "hv104", "hv105",
    "ha3", "ha40", "ha54", "ha56", "hb3", "hb40", "hb56", "hc1", "hc56",
    m$district, m$ac_cooler, m$sys, m$dia, m$bp_med, m$glucose, m$diab_med, m$meal, m$drink
  ))
  in_group <- list(
    women = quote(.data$hv104 == 2), men = quote(.data$hv104 == 1),
    children = quote(.data$hc1 >= 6 & .data$hc1 <= 59)
  )[unique(groups)]
  q <- dplyr::filter(
    dplyr::select(survey_table(con, m$table), dplyr::all_of(cols)),
    !!Reduce(function(a, b) call("|", a, b), in_group)
  )
  has_bio <- quote(
    (!is.na(.data$ha56) & .data$ha56 < 300) | (!is.na(.data$hb56) & .data$hb56 < 300) |
      (!is.na(.data$hc56) & .data$hc56 < 300) | (!is.na(.data$ha40) & .data$ha40 < 9000) |
      (!is.na(.data$hb40) & .data$hb40 < 9000) | (!is.na(.data$ha3) & .data$ha3 < 9000) |
      (!is.na(.data$hb3) & .data$hb3 < 9000)
  )
  if (!is.null(m$sys)) {
    s1 <- m$sys[[1]]
    s2 <- m$sys[[2]]
    g1 <- m$glucose
    raw <- dplyr::collect(dplyr::filter(
      q, !!has_bio |
        (!is.na(.data[[s1]]) & .data[[s1]] < 300) |
        (!is.na(.data[[s2]]) & .data[[s2]] < 300) |
        (!is.na(.data[[g1]]) & .data[[g1]] < 500)
    ))
  } else {
    raw <- dplyr::collect(dplyr::filter(q, !!has_bio))
  }
  is_child <- !is.na(raw$hc1) & raw$hc1 >= 6 & raw$hc1 <= 59
  adult_age <- !is.na(raw$hv105) & raw$hv105 >= 15 & raw$hv105 < 98
  grp <- ifelse(
    is_child, "children",
    ifelse(raw$hv104 == 2 & adult_age, "women",
      ifelse(raw$hv104 == 1 & adult_age, "men", NA_character_)
    )
  )
  keep <- !is.na(grp) & grp %in% groups
  raw <- raw[keep, , drop = FALSE]
  grp <- grp[keep]
  if (!nrow(raw)) {
    return(NULL)
  }

  na <- rep(NA_real_, nrow(raw))
  na_int <- rep(NA_integer_, nrow(raw))
  col <- function(v) if (is.null(v)) na else raw[[v]]
  sbp <- .bv_bp_mean(raw, m$sys, 60, 250)
  dbp <- .bv_bp_mean(raw, m$dia, 30, 150)
  hb_raw <- ifelse(grp == "children", raw$hc56, ifelse(grp == "women", raw$ha56, raw$hb56))
  hb <- .bv_clip(hb_raw, 30, 250) / 10
  preg <- grp == "women" & !is.na(raw$ha54) & raw$ha54 == 1
  bmi_raw <- ifelse(grp == "women" & !preg, raw$ha40, ifelse(grp == "men", raw$hb40, NA_real_))
  ht_raw <- ifelse(grp == "women", raw$ha3, ifelse(grp == "men", raw$hb3, NA_real_))
  bp_med <- if (is.null(m$bp_med)) na_int else ifelse(is.na(sbp), NA_integer_, as.integer(!is.na(raw[[m$bp_med]]) & raw[[m$bp_med]] == 1))
  glu <- .bv_clip(col(m$glucose), 30, 500)
  diab_med <- if (is.null(m$diab_med)) na_int else ifelse(is.na(glu), NA_integer_, as.integer(!is.na(raw[[m$diab_med]]) & raw[[m$diab_med]] == 1))
  if (is.null(m$meal)) {
    fasting <- na_int
  } else {
    ate_ok <- !is.na(raw[[m$meal]]) & raw[[m$meal]] >= 0 & raw[[m$meal]] <= 48
    drk_ok <- !is.na(raw[[m$drink]]) & raw[[m$drink]] >= 0 & raw[[m$drink]] <= 48
    fasting <- ifelse(ate_ok & drk_ok, as.integer(raw[[m$meal]] >= 8 & raw[[m$drink]] >= 8), NA_integer_)
  }
  ac_raw <- col(m$ac_cooler)
  ac <- ifelse(ac_raw %in% 0:1, as.integer(ac_raw), NA_integer_)
  # NFHS-3 and NFHS-4 measured men only in the male subsample (hv028)
  wt <- if (!is.null(m$male_wt)) {
    mw <- raw[[m$male_wt]]
    ifelse(grp == "men" & !is.na(mw) & mw > 0, mw / 1e6, raw$hv005 / 1e6)
  } else {
    raw$hv005 / 1e6
  }

  tibble::tibble(
    survey = round,
    group = grp,
    sex = ifelse(raw$hv104 == 2, "female", ifelse(raw$hv104 == 1, "male", NA_character_)),
    age = as.integer(ifelse(grp == "children", floor(raw$hc1 / 12), raw$hv105)),
    pregnant = ifelse(grp == "women", as.integer(preg), NA_integer_),
    state = suppressWarnings(standardise_state(.bv_nfhs_fn(round, "state_label")(raw$hv024))),
    district = as.integer(col(m$district)),
    psu = as.integer(raw$hv001),
    year = as.integer(raw[[m$year]]),
    month = as.integer(raw[[m$month]]),
    day = as.integer(col(m$day)),
    wt = wt,
    ac_cooler = ac,
    wealth = as.integer(raw$hv270),
    urban = as.integer(raw$hv025 == 1),
    systolic_bp = sbp,
    diastolic_bp = dbp,
    hypertension = .bv_hypertension(sbp, dbp),
    bp_med = bp_med,
    hemoglobin = hb,
    anemia = .bv_anemia(hb, grp, preg),
    glucose = glu,
    fasting = fasting,
    diab_med = diab_med,
    bmi = .bv_clip(bmi_raw, 1200, 6000) / 100,
    height = .bv_clip(ht_raw, 1100, 2100) / 10
  )
}

.bv_biomarkers_lasi <- function(groups) {
  keep_g <- intersect(groups, c("women", "men"))
  if (!length(keep_g)) {
    return(NULL)
  }
  con <- connect_survey("lasi")
  on.exit(disconnect_survey(con))
  bp <- dplyr::collect(dplyr::select(
    survey_table(con, "biomarker"),
    "prim_key", "state", "bm017", "bm018", "bm019",
    "bm028", "bm029", "bm030", "bm031", "bm067", "bm071", "interview_date"
  ))
  dbs <- dplyr::collect(dplyr::select(
    survey_table(con, "dbs"),
    "prim_key", "hb", "hba1c", "indiadbsweight"
  ))
  ind <- dplyr::collect(dplyr::select(
    survey_table(con, "individual"),
    "prim_key", "dm003", "dm005", "residence", "mpce_quintile",
    "ht002", "ht002c", "ht003", "ht003c", "ht003d", "indiaindividualweight",
    ind_date = "interview_date"
  ))
  sp <- dplyr::collect(dplyr::select(
    survey_table(con, "spirometry"),
    "prim_key", "fev1", "fvc", "acceptable", "indiaspiroweight"
  ))
  x <- dplyr::left_join(
    dplyr::left_join(dplyr::left_join(bp, dbs, by = "prim_key"), ind, by = "prim_key"),
    sp,
    by = "prim_key"
  )
  grp <- ifelse(x$dm003 == 2, "women", ifelse(x$dm003 == 1, "men", NA_character_))
  keep <- !is.na(grp) & grp %in% keep_g & !is.na(x$dm005) & x$dm005 >= 45
  x <- x[keep, , drop = FALSE]
  grp <- grp[keep]
  if (!nrow(x)) {
    return(NULL)
  }

  d1 <- as.character(x$interview_date)
  d2 <- as.character(x$ind_date)
  idate <- ifelse(!is.na(d1) & nzchar(d1), d1, d2)
  sbp <- .bv_clip(x$bm017, 60, 250)
  dbp <- .bv_clip(x$bm018, 30, 150)
  hb <- .bv_clip(x$hb, 3, 25)
  ht <- .bv_clip(x$bm067, 110, 210)
  fev1_raw <- .bv_clip(x$fev1, 0.3, 6.5)
  fvc_raw <- .bv_clip(x$fvc, 0.4, 8.0)
  sp_ok <- !is.na(x$acceptable) & x$acceptable == 1 & !is.na(fev1_raw) & !is.na(fvc_raw) & fev1_raw <= fvc_raw
  wt_ind <- as.numeric(x$indiaindividualweight)
  wt_dbs <- as.numeric(x$indiadbsweight)
  wt_sp <- as.numeric(x$indiaspiroweight)
  tibble::tibble(
    survey = "lasi",
    group = grp,
    sex = ifelse(grp == "women", "female", "male"),
    age = as.integer(x$dm005),
    state = suppressWarnings(standardise_state(x$state)),
    year = as.integer(substr(idate, 1, 4)),
    month = as.integer(substr(idate, 6, 7)),
    wt = ifelse(!is.na(wt_ind) & wt_ind > 0, wt_ind, NA_real_),
    wt_dbs = ifelse(!is.na(wt_dbs) & wt_dbs > 0, wt_dbs, NA_real_),
    wt_spiro = ifelse(!is.na(wt_sp) & wt_sp > 0, wt_sp, NA_real_),
    wealth = as.integer(x$mpce_quintile),
    urban = as.integer(x$residence == 2),
    systolic_bp = sbp,
    diastolic_bp = dbp,
    hypertension = .bv_hypertension(sbp, dbp),
    pulse = .bv_clip(x$bm019, 30, 180),
    bp_med = .bv_lasi_med(x$ht002, x$ht002c),
    hemoglobin = hb,
    anemia = .bv_anemia(hb, grp),
    diab_med = .bv_lasi_med(x$ht003, x$ht003c, x$ht003d),
    hba1c = .bv_clip(x$hba1c, 3, 20),
    fev1 = ifelse(sp_ok, fev1_raw, NA_real_),
    fvc = ifelse(sp_ok, fvc_raw, NA_real_),
    grip_strength = .bv_grip_max(x),
    bmi = .bv_clip(x$bm071 / (ht / 100)^2, 12, 60),
    height = ht
  )
}

#' A survey's own district boundaries
#'
#' NFHS-4 (640 districts) and NFHS-5 (707) used different district borders.
#' These are each round's own polygons, keyed by the district code in its
#' microdata, so they can be passed to `weather(by = )` without matching
#' district names.
#'
#' @param survey `"nfhs4"` or `"nfhs5"`.
#' @return An sf data frame with one column, `district`.
#' @export
#' @examples
#' \dontrun{
#' weather(years = 2019, variable = "tmax", by = survey_districts("nfhs5"))
#' }
survey_districts <- function(survey) {
  survey <- .bv_survey_ids(survey)
  if (length(survey) != 1 || !survey %in% names(.BV_BIOMARKER_NFHS) || is.null(.BV_BIOMARKER_NFHS[[survey]]$district_geo)) {
    .bv_abort("{.arg survey} must be {.val nfhs4} or {.val nfhs5}.")
  }
  .bv_need(c("sf", survey))
  key <- .BV_BIOMARKER_NFHS[[survey]]$district_geo
  codes <- stats::setNames(data.frame(NA_integer_), key)
  g <- suppressMessages(.bv_nfhs_fn(survey, "attach_geometry")(codes, "district"))
  g <- g[!is.na(g[[key]]), key]
  names(g)[names(g) == key] <- "district"
  g$district <- as.integer(g$district)
  g
}
