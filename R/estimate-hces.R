# ---- NSS Consumption (consumptionsurveyindia / HCES) backend ----------------

.BV_HCES_SCHEMAS <- list(
  "HCES-2022-23" = list(
    l02 = "HCES-2022-23_LEVEL___02__Section_3_",
    l03 = "HCES-2022-23_LEVEL___03",
    l14 = "HCES-2022-23_LEVEL___14__Section_A1_B1_C1_",
    hh_key = "concat_ws('_', CAST(fsu AS INT), CAST(b1q1pt7 AS INT), coalesce(CAST(b1q1pt10 AS VARCHAR), ''), CAST(b1q1pt11 AS INT), CAST(b1q1pt12 AS INT))",
    state = "state", sector = "sector", mult = "mult",
    sz = "b2q2pt1", cook = "b4q4pt21", light = "b4q4pt22",
    gender = "b3q4", age = "b3q5", internet = "b3q9",
    item = "ba1b1c1_2", val = "ba1b1c1_3"
  ),
  "HCES-2023-24" = list(
    l02 = "HCES-2023-24_LEVEL___02__Section_3_",
    l03 = "HCES-2023-24_LEVEL___03",
    l14 = "HCES-2023-24_LEVEL___14__Section__A1_B1__C1_",
    hh_key = "concat_ws('_', CAST(FSU_Serial_No AS INT), CAST(Sample_SU_No AS INT), coalesce(CAST(Sample_Sub_Division_No AS VARCHAR), ''), CAST(Second_Stage_Stratum_No AS INT), CAST(Sample_Household_No AS INT))",
    state = "State", sector = "Sector", mult = "Multiplier",
    sz = "HH_Size_FDQ", cook = "Energy_Source_Cooking", light = "Energy_Source_Lighting",
    gender = "Gender", age = "Age", internet = "Used_Internet_Last_30_Days",
    item = "ITEM_CODE", val = "VALUE_RS"
  )
)

.bv_hces_state_name <- function(codes) {
  lkp <- consumptionsurveyindia::ICS_STATE_CODES
  raw <- unname(lkp[as.character(as.integer(codes))])
  suppressWarnings(standardise_state(raw))
}

# MPCE and household monthly expenditure by state and residence
.bv_hces_mpce_table <- function(con, round, by) {
  sc <- .BV_HCES_SCHEMAS[[round]]
  tabs <- DBI::dbListTables(con)
  if (!all(c(sc$l03, sc$l14) %in% tabs)) {
    return(NULL)
  }

  st_sel <- if (by == "state") sprintf("CAST(h.%s AS INT) AS st_code", sc$state) else "NULL AS st_code"
  res_sel <- if (by == "residence") {
    sprintf("CASE CAST(h.%s AS INT) WHEN 1 THEN 'Rural' WHEN 2 THEN 'Urban' END AS residence", sc$sector)
  } else {
    "'Total' AS residence"
  }

  sql <- sprintf(
    "
    WITH s14 AS (
      SELECT %s AS hhid,
        sum(CASE
          WHEN CAST(%s AS INT) = 539 THEN 0.0
          WHEN CAST(%s AS INT) IN (169,219,239,249,199,189,269,279,289,299,309,319,329) THEN CAST(%s AS DOUBLE) * 30.0 / 7.0
          WHEN CAST(%s AS INT) IN (409,419,379,389,399,99,559,569,579,599,609,619,629,639,649) THEN CAST(%s AS DOUBLE) * 30.0 / 365.0
          ELSE CAST(%s AS DOUBLE)
        END) AS hh_m_exp,
        sum(CASE
          WHEN CAST(%s AS INT) = 419 THEN CAST(%s AS DOUBLE) * 30.0 / 365.0
          WHEN CAST(%s AS INT) = 429 THEN CAST(%s AS DOUBLE)
          ELSE 0.0
        END) AS hh_med_m
      FROM \"%s\"
      GROUP BY 1
    ),
    hh AS (
      SELECT %s AS hhid, %s, %s, CAST(%s AS DOUBLE) AS sz, CAST(%s AS DOUBLE) AS mult
      FROM \"%s\"
      WHERE %s IS NOT NULL AND CAST(%s AS DOUBLE) > 0
    )
    SELECT %s, %s,
      sum(s.hh_m_exp * h.mult) AS tot_exp_w,
      sum(s.hh_med_m * h.mult) AS med_exp_w,
      sum(h.sz * h.mult) AS pop_w,
      sum(h.mult) AS hh_w,
      count(*) AS n
    FROM hh h
    JOIN s14 s USING (hhid)
    GROUP BY 1, 2
  ",
    sc$hh_key, sc$item, sc$item, sc$val, sc$item, sc$val, sc$val,
    sc$item, sc$val, sc$item, sc$val, sc$l14,
    sc$hh_key, sc$state, sc$sector, sc$sz, sc$mult, sc$l03, sc$mult, sc$sz,
    st_sel, res_sel
  )
  d <- DBI::dbGetQuery(con, sql)
  if (nrow(d) == 0) {
    return(NULL)
  }
  d$state <- if (by == "state") .bv_hces_state_name(d$st_code) else "All India"
  if (by == "residence") {
    d <- d[d$residence %in% c("Rural", "Urban"), , drop = FALSE]
    if (nrow(d) > 0) {
      tot <- data.frame(
        st_code = NA_integer_,
        residence = "Total",
        tot_exp_w = sum(d$tot_exp_w, na.rm = TRUE),
        med_exp_w = sum(d$med_exp_w, na.rm = TRUE),
        pop_w = sum(d$pop_w, na.rm = TRUE),
        hh_w = sum(d$hh_w, na.rm = TRUE),
        n = as.integer(sum(d$n, na.rm = TRUE)),
        state = "All India",
        stringsAsFactors = FALSE
      )
      d <- rbind(d, tot)
    }
  }
  d <- d[!is.na(d$state) & !is.na(d$residence), , drop = FALSE]
  dplyr::summarise(
    dplyr::group_by(d, .data$state, .data$residence),
    tot_exp_w = sum(.data$tot_exp_w, na.rm = TRUE),
    med_exp_w = sum(.data$med_exp_w, na.rm = TRUE),
    pop_w = sum(.data$pop_w, na.rm = TRUE),
    hh_w = sum(.data$hh_w, na.rm = TRUE),
    n = as.integer(sum(.data$n, na.rm = TRUE)),
    .groups = "drop"
  )
}

.bv_hc_ics_one_round <- function(con, round, ind, by, meta_row, mpce_cache) {
  sc <- .BV_HCES_SCHEMAS[[round]]
  info <- .BV_ICS_META[[round]]
  tabs <- DBI::dbListTables(con)

  if (ind %in% c("mpce", "health_budget_share")) {
    m <- mpce_cache[[round]]
    if (is.null(m) || nrow(m) == 0) {
      return(.bv_empty_health_series())
    }
    out <- tibble::tibble(
      state = m$state,
      residence = m$residence,
      value = if (ind == "mpce") m$tot_exp_w / m$pop_w else 100 * m$med_exp_w / m$tot_exp_w,
      n = m$n
    )
    return(.bv_hc_format_rows(out, "hces", "NSS HCES", info$round, info$year, meta_row))
  }

  if (ind == "nova4_food_share") {
    nova_by <- switch(by,
      national = "round",
      residence = "sector",
      state = "state"
    )
    nv <- consumptionsurveyindia::ics_consumption_by_nova(con, round = round, by = nova_by)
    if (is.null(nv) || nrow(nv) == 0) {
      return(.bv_empty_health_series())
    }
    if (by == "state") {
      nv$state <- suppressWarnings(standardise_state(nv$state_name))
      nv$residence <- "Total"
    } else if (by == "residence") {
      nv$state <- "All India"
      nv$residence <- as.character(nv$sector_label)
      nv <- nv[nv$residence %in% c("Rural", "Urban"), , drop = FALSE]
    } else {
      nv$state <- "All India"
      nv$residence <- "Total"
    }
    nv <- nv[!is.na(nv$state) & !is.na(nv$residence), , drop = FALSE]
    agg <- dplyr::summarise(
      dplyr::group_by(nv, .data$state, .data$residence),
      num = sum(ifelse(.data$nova_group == 4, .data$weighted_spending, 0), na.rm = TRUE),
      den = sum(.data$weighted_spending, na.rm = TRUE),
      n = as.integer(sum(.data$n, na.rm = TRUE)),
      .groups = "drop"
    )
    if (by == "residence" && nrow(agg) > 0) {
      tot <- tibble::tibble(
        state = "All India", residence = "Total",
        num = sum(agg$num), den = sum(agg$den), n = as.integer(sum(agg$n))
      )
      agg <- dplyr::bind_rows(agg, tot)
    }
    agg$value <- 100 * agg$num / agg$den
    return(.bv_hc_format_rows(
      agg[, c("state", "residence", "value", "n"), drop = FALSE],
      "hces", "NSS HCES", info$round, info$year, meta_row
    ))
  }

  # Household amenities (LEVEL 03) or individual internet (LEVEL 02)
  tbl <- if (ind %in% c("clean_cooking_fuel", "electricity")) sc$l03 else sc$l02
  if (!tbl %in% tabs) {
    return(.bv_empty_health_series())
  }

  cond_where <- switch(ind,
    clean_cooking_fuel = list(
      cond = sprintf("CAST(%s AS INT) IN (2, 3, 6, 7)", sc$cook),
      where = sprintf("%s IS NOT NULL", sc$cook)
    ),
    electricity = list(
      cond = sprintf("CAST(%s AS INT) = 1", sc$light),
      where = sprintf("%s IS NOT NULL", sc$light)
    ),
    women_internet = list(
      cond = sprintf("CAST(%s AS INT) = 1", sc$internet),
      where = sprintf(
        "CAST(%s AS INT) = 2 AND CAST(%s AS INT) BETWEEN 15 AND 49 AND CAST(%s AS INT) IN (1, 2)",
        sc$gender, sc$age, sc$internet
      )
    ),
    men_internet = list(
      cond = sprintf("CAST(%s AS INT) = 1", sc$internet),
      where = sprintf(
        "CAST(%s AS INT) = 1 AND CAST(%s AS INT) BETWEEN 15 AND 49 AND CAST(%s AS INT) IN (1, 2)",
        sc$gender, sc$age, sc$internet
      )
    ),
    NULL
  )
  if (is.null(cond_where)) {
    return(.bv_empty_health_series())
  }

  st_sel <- if (by == "state") sprintf("CAST(%s AS INT) AS st_code", sc$state) else "NULL AS st_code"
  res_sel <- if (by == "residence") {
    sprintf("CASE CAST(%s AS INT) WHEN 1 THEN 'Rural' WHEN 2 THEN 'Urban' END AS residence", sc$sector)
  } else {
    "'Total' AS residence"
  }

  sql <- sprintf(
    "SELECT %s, %s,
            sum(CASE WHEN (%s) THEN CAST(%s AS DOUBLE) ELSE 0.0 END) AS num,
            sum(CAST(%s AS DOUBLE)) AS den,
            count(*) AS n
     FROM \"%s\"
     WHERE %s IS NOT NULL AND (%s)
     GROUP BY 1, 2",
    st_sel, res_sel, cond_where$cond, sc$mult, sc$mult, tbl, sc$mult, cond_where$where
  )
  d <- DBI::dbGetQuery(con, sql)
  if (nrow(d) == 0) {
    return(.bv_empty_health_series())
  }
  d$state <- if (by == "state") .bv_hces_state_name(d$st_code) else "All India"
  if (by == "residence") {
    d <- d[d$residence %in% c("Rural", "Urban"), , drop = FALSE]
    if (nrow(d) > 0) {
      tot <- data.frame(
        st_code = NA_integer_, residence = "Total",
        num = sum(d$num, na.rm = TRUE), den = sum(d$den, na.rm = TRUE),
        n = as.integer(sum(d$n, na.rm = TRUE)), state = "All India",
        stringsAsFactors = FALSE
      )
      d <- rbind(d, tot)
    }
  }
  agg <- .bv_hc_collapse_states(d, scale = 100)
  .bv_hc_format_rows(agg, "hces", "NSS HCES", info$round, info$year, meta_row)
}

.bv_hc_fetch_ics <- function(indicators, by, ics_rounds, xwalk) {
  if (!requireNamespace("consumptionsurveyindia", quietly = TRUE)) {
    return(list(
      data = .bv_empty_health_series(),
      audit = .bv_audit_row(
        "hces", "package_missing", 0L,
        "Package 'consumptionsurveyindia' is not installed",
        "pak::pak(\"saketlab/consumptionsurveyindia\")"
      )
    ))
  }
  avail <- indicators[!is.na(xwalk$ics_rounds[match(indicators, xwalk$indicator)])]
  if (length(avail) == 0) {
    return(list(
      data = .bv_empty_health_series(),
      audit = .bv_audit_row(
        "hces", "unsupported", 0L,
        "None of requested indicators measured in HCES"
      )
    ))
  }

  err_audit <- NULL
  df <- tryCatch(
    .bv_with_connection("hces", function(con) {
      mpce_cache <- list()
      if (any(avail %in% c("mpce", "health_budget_share"))) {
        for (r in ics_rounds) {
          mpce_cache[[r]] <- tryCatch(.bv_hces_mpce_table(con, r, by), error = function(e) NULL)
        }
      }

      parts <- list()
      for (ind in avail) {
        meta_row <- xwalk[xwalk$indicator == ind, , drop = FALSE][1, ]
        for (r in ics_rounds) {
          parts[[paste(ind, r, sep = "_")]] <- tryCatch(
            .bv_hc_ics_one_round(con, r, ind, by, meta_row, mpce_cache),
            error = function(e) {
              cli::cli_inform("Skipping {.val {ind}} ({.val {r}}) in {.val consumptionsurveyindia}: {conditionMessage(e)}")
              .bv_empty_health_series()
            }
          )
        }
      }
      dplyr::bind_rows(parts)
    }),
    error = function(e) {
      cli::cli_inform("Skipping {.val consumptionsurveyindia}: {conditionMessage(e)}")
      err_audit <<- .bv_connect_error_audit("hces", e)
      .bv_empty_health_series()
    }
  )
  aud <- if (!is.null(err_audit)) err_audit else .bv_audit_row("hces", if (nrow(df) > 0L) "ok" else "empty", nrow(df))
  list(data = df, audit = aud)
}
