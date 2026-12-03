# ---- NFHS backend -----------------------------------------------------------

.bv_hc_nfhs_spec <- function(ind, pkg) {
  age_m <- if (pkg == "nfhs5") "b19" else "(v008 - b3)"
  vax_codes <- if (pkg == "nfhs5") "(1, 2, 3, 4)" else "(1, 2, 3)"
  dpt3_cond <- if (pkg == "nfhs5") {
    paste0(
      "((CAST(coalesce(h3 IN ", vax_codes, ", FALSE) AS INT) + ",
      "CAST(coalesce(h5 IN ", vax_codes, ", FALSE) AS INT) + ",
      "CAST(coalesce(h7 IN ", vax_codes, ", FALSE) AS INT)) >= 3 OR ",
      "(CAST(coalesce(h51 IN ", vax_codes, ", FALSE) AS INT) + ",
      "CAST(coalesce(h52 IN ", vax_codes, ", FALSE) AS INT) + ",
      "CAST(coalesce(h53 IN ", vax_codes, ", FALSE) AS INT)) >= 3)"
    )
  } else {
    paste0("(h3 IN ", vax_codes, " AND h5 IN ", vax_codes, " AND h7 IN ", vax_codes, ")")
  }
  polio3_cond <- paste0("(h4 IN ", vax_codes, " AND h6 IN ", vax_codes, " AND h8 IN ", vax_codes, ")")
  c1223 <- paste0("b5 = 1 AND ", age_m, " BETWEEN 12 AND 23")

  kr <- function(cond, where = "TRUE", scale = 100, is_mean = FALSE) {
    list(
      table = "children", w = "v005", st = "v024", res = "v025",
      expr = cond, where = where, scale = scale, is_mean = is_mean
    )
  }
  hr <- function(cond, where = "TRUE", scale = 100) {
    list(
      table = "household", w = "hv005", st = "hv024", res = "hv025",
      expr = cond, where = where, scale = scale, is_mean = FALSE
    )
  }
  pr <- function(cond, where = "TRUE", scale = 100) {
    list(
      table = "household_member", w = "hv005", st = "hv024", res = "hv025",
      expr = cond, where = where, scale = scale, is_mean = FALSE
    )
  }

  switch(ind,
    institutional_births = kr("m15 BETWEEN 20 AND 39", "m15 IS NOT NULL"),
    institutional_births_public = kr("m15 BETWEEN 20 AND 29", "m15 IS NOT NULL"),
    institutional_births_private = kr("m15 BETWEEN 30 AND 39", "m15 IS NOT NULL"),
    caesarean = kr("coalesce(m17 = 1, FALSE)", if (pkg %in% c("nfhs1", "nfhs2")) "TRUE" else "m17 IS NOT NULL"),
    caesarean_public = kr("coalesce(m17 = 1, FALSE)", "m15 BETWEEN 20 AND 29"),
    caesarean_private = kr("coalesce(m17 = 1, FALSE)", "m15 BETWEEN 30 AND 39"),
    anc_any = kr("coalesce(m14 > 0 AND m14 < 98, FALSE)", "bidx = 1"),
    anc_4_visits = kr("coalesce(m14 >= 4 AND m14 < 98, FALSE)", "bidx = 1"),
    ifa_100_days = if (pkg %in% c("nfhs3", "nfhs4", "nfhs5")) {
      kr("coalesce(m46 >= 100 AND m46 < 998, FALSE)", "bidx = 1")
    },
    postnatal_care_mother = if (pkg == "nfhs5") {
      kr(
        "((coalesce(m62 = 1, FALSE) AND ((m63 BETWEEN 100 AND 147) OR (m63 BETWEEN 200 AND 202)) AND m64 IN (11, 12, 13)) OR
          (coalesce(m66 = 1, FALSE) AND ((m67 BETWEEN 100 AND 147) OR (m67 BETWEEN 200 AND 202)) AND m68 IN (11, 12, 13)))",
        "bidx = 1"
      )
    },
    delivery_cost_public = if (pkg == "nfhs4") {
      kr(
        "(CASE WHEN s448aa < 99998 THEN s448aa ELSE 0 END + CASE WHEN s448ba < 99998 THEN s448ba ELSE 0 END +
          CASE WHEN s448bb < 99998 THEN s448bb ELSE 0 END + CASE WHEN s448bc < 99998 THEN s448bc ELSE 0 END +
          CASE WHEN s448bd < 99998 THEN s448bd ELSE 0 END)",
        "bidx = 1 AND m15 BETWEEN 20 AND 27 AND s448aa IS NOT NULL AND NOT (s448aa >= 99998 OR s448ba >= 99998 OR s448bb >= 99998 OR s448bc >= 99998 OR s448bd >= 99998)",
        scale = 1, is_mean = TRUE
      )
    } else if (pkg == "nfhs5") {
      kr(
        "(CASE WHEN s451 < 99998 THEN s451 ELSE 0 END + CASE WHEN s452a < 99998 THEN s452a ELSE 0 END +
          CASE WHEN s452b < 99998 THEN s452b ELSE 0 END + CASE WHEN s452c < 99998 THEN s452c ELSE 0 END +
          CASE WHEN s452d < 99998 THEN s452d ELSE 0 END)",
        "bidx = 1 AND m15 BETWEEN 20 AND 27 AND s451 IS NOT NULL AND NOT (s451 >= 99998 OR s452a >= 99998 OR s452b >= 99998 OR s452c >= 99998 OR s452d >= 99998)",
        scale = 1, is_mean = TRUE
      )
    },
    delivery_cost_private = if (pkg == "nfhs4") {
      kr(
        "(CASE WHEN s448aa < 99998 THEN s448aa ELSE 0 END + CASE WHEN s448ba < 99998 THEN s448ba ELSE 0 END +
          CASE WHEN s448bb < 99998 THEN s448bb ELSE 0 END + CASE WHEN s448bc < 99998 THEN s448bc ELSE 0 END +
          CASE WHEN s448bd < 99998 THEN s448bd ELSE 0 END)",
        "bidx = 1 AND m15 BETWEEN 30 AND 33 AND s448aa IS NOT NULL AND NOT (s448aa >= 99998 OR s448ba >= 99998 OR s448bb >= 99998 OR s448bc >= 99998 OR s448bd >= 99998)",
        scale = 1, is_mean = TRUE
      )
    } else if (pkg == "nfhs5") {
      kr(
        "(CASE WHEN s451 < 99998 THEN s451 ELSE 0 END + CASE WHEN s452a < 99998 THEN s452a ELSE 0 END +
          CASE WHEN s452b < 99998 THEN s452b ELSE 0 END + CASE WHEN s452c < 99998 THEN s452c ELSE 0 END +
          CASE WHEN s452d < 99998 THEN s452d ELSE 0 END)",
        "bidx = 1 AND m15 BETWEEN 30 AND 33 AND s451 IS NOT NULL AND NOT (s451 >= 99998 OR s452a >= 99998 OR s452b >= 99998 OR s452c >= 99998 OR s452d >= 99998)",
        scale = 1, is_mean = TRUE
      )
    },
    fully_vaccinated = kr(paste0("coalesce(h2 IN ", vax_codes, " AND h9 IN ", vax_codes, " AND ", polio3_cond, " AND ", dpt3_cond, ", FALSE)"), c1223),
    bcg = kr(paste0("coalesce(h2 IN ", vax_codes, ", FALSE)"), c1223),
    dpt_3 = kr(paste0("coalesce(", dpt3_cond, ", FALSE)"), c1223),
    polio_3 = kr(paste0("coalesce(", polio3_cond, ", FALSE)"), c1223),
    measles_1 = kr(paste0("coalesce(h9 IN ", vax_codes, ", FALSE)"), c1223),
    health_insurance_hh = if (pkg == "nfhs3") {
      hr("sh64 = 1", "sh64 IS NOT NULL")
    } else if (pkg == "nfhs4") {
      hr("sh54 = 1", "sh54 IS NOT NULL")
    } else if (pkg == "nfhs5") {
      hr("sh71 = 1", "sh71 IS NOT NULL")
    },
    clean_cooking_fuel = if (pkg %in% c("nfhs3", "nfhs4", "nfhs5")) {
      hr("hv226 IN (1, 2, 3, 4)", "hv226 IS NOT NULL")
    },
    electricity = if (pkg == "nfhs5") {
      pr("hv206 = 1", "hv102 = 1 AND hv206 IN (0, 1)")
    } else {
      hr("hv206 = 1", "hv206 IN (0, 1)")
    },
    improved_water = if (pkg %in% c("nfhs3", "nfhs4")) {
      pr("hv201 IN (11, 12, 13, 14, 21, 31, 41, 51, 72, 92)", "hv102 = 1 AND hv201 IS NOT NULL")
    } else if (pkg == "nfhs5") {
      pr("hv201 IN (11, 12, 13, 14, 21, 31, 41, 51, 61, 62, 71, 92)", "hv102 = 1 AND hv201 IS NOT NULL")
    },
    improved_sanitation = if (pkg %in% c("nfhs3", "nfhs4", "nfhs5")) {
      pr("hv205 IN (11, 12, 13, 15, 21, 22, 41) AND coalesce(hv225 = 0, FALSE)", "hv102 = 1 AND hv205 IS NOT NULL")
    },
    women_internet = if (pkg == "nfhs5") {
      list(
        table = "individual", w = "v005", st = "v024", res = "v025",
        expr = "v171a IN (1, 2, 3)", where = "v171a IS NOT NULL", scale = 100, is_mean = FALSE
      )
    },
    men_internet = if (pkg == "nfhs5") {
      list(
        table = "men", w = "mv005", st = "mv024", res = "mv025",
        expr = "mv171a IN (1, 2, 3)", where = "mv012 < 50 AND mv171a IS NOT NULL", scale = 100, is_mean = FALSE
      )
    },
    tobacco_women = if (pkg %in% c("nfhs3", "nfhs4")) {
      list(
        table = "individual", w = "v005", st = "v024", res = "v025",
        expr = "v463z = 0", where = "v463z IS NOT NULL", scale = 100, is_mean = FALSE
      )
    } else if (pkg == "nfhs5") {
      pr("sh25 = 1", "hv104 = 2 AND hv105 >= 15 AND hv105 != 98 AND sh25 IS NOT NULL")
    },
    tobacco_men = if (pkg %in% c("nfhs3", "nfhs4")) {
      list(
        table = "men", w = "mv005", st = "mv024", res = "mv025",
        expr = "mv463z = 0", where = "mv012 < 50 AND mv463z IS NOT NULL", scale = 100, is_mean = FALSE
      )
    } else if (pkg == "nfhs5") {
      pr("sh25 = 1", "hv104 = 1 AND hv105 >= 15 AND hv105 != 98 AND sh25 IS NOT NULL")
    },
    hypertension_60plus = if (pkg == "nfhs5") {
      sbp <- "CASE WHEN shb25s BETWEEN 20 AND 989 AND shb29s BETWEEN 20 AND 989 THEN (shb25s + shb29s) / 2.0 WHEN shb18s BETWEEN 20 AND 989 AND shb25s BETWEEN 20 AND 989 THEN (shb18s + shb25s) / 2.0 WHEN shb25s BETWEEN 20 AND 989 THEN shb25s WHEN shb18s BETWEEN 20 AND 989 THEN shb18s END"
      dbp <- "CASE WHEN shb25d BETWEEN 20 AND 989 AND shb29d BETWEEN 20 AND 989 THEN (shb25d + shb29d) / 2.0 WHEN shb18d BETWEEN 20 AND 989 AND shb25d BETWEEN 20 AND 989 THEN (shb18d + shb25d) / 2.0 WHEN shb25d BETWEEN 20 AND 989 THEN shb25d WHEN shb18d BETWEEN 20 AND 989 THEN shb18d END"
      pr(
        paste0("((", sbp, ") >= 140 OR (", dbp, ") >= 90 OR coalesce(shb21 = 1, FALSE))"),
        paste0("hv105 >= 60 AND hv105 < 98 AND (", sbp, ") IS NOT NULL AND (", dbp, ") IS NOT NULL")
      )
    },
    diabetes_60plus = if (pkg == "nfhs5") {
      pr(
        "(shb74 > 140 OR coalesce(shb57 = 1, FALSE))",
        "hv105 >= 60 AND hv105 < 98 AND shb74 >= 20 AND shb74 < 500"
      )
    },
    NULL
  )
}

.bv_hc_query_nfhs_one <- function(con, pkg, ind, by, state_map, meta_row) {
  spec <- .bv_hc_nfhs_spec(ind, pkg)
  if (is.null(spec)) {
    return(.bv_empty_health_series())
  }

  val_sql <- if (isTRUE(spec$is_mean)) {
    sprintf("CAST((%s) AS DOUBLE)", spec$expr)
  } else {
    sprintf("CASE WHEN (%s) THEN 1.0 ELSE 0.0 END", spec$expr)
  }

  st_sel <- if (by == "state") sprintf("%s AS st_code", spec$st) else "NULL AS st_code"
  res_sel <- if (by == "residence") {
    sprintf("CASE %s WHEN 1 THEN 'Urban' WHEN 2 THEN 'Rural' END AS residence", spec$res)
  } else {
    "'Total' AS residence"
  }
  grp <- if (by %in% c("state", "residence")) "1, 2" else NULL

  sql <- sprintf(
    "SELECT %s, %s, sum((%s) * CAST(%s AS DOUBLE)) AS num, sum(CAST(%s AS DOUBLE)) AS den, count(*) AS n
     FROM %s
     WHERE %s IS NOT NULL AND (%s)%s",
    st_sel, res_sel, val_sql, spec$w, spec$w, spec$table, spec$w, spec$where,
    if (!is.null(grp)) paste(" GROUP BY", grp) else ""
  )

  d <- DBI::dbGetQuery(con, sql)
  if (nrow(d) == 0) {
    return(.bv_empty_health_series())
  }

  if (by == "residence") {
    tot <- data.frame(
      st_code = NA,
      residence = "Total",
      num = sum(d$num, na.rm = TRUE),
      den = sum(d$den, na.rm = TRUE),
      n = sum(d$n, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
    d <- rbind(d, tot)
  }

  if (by == "state") {
    d$state <- state_map$label[match(d$st_code, state_map$value)]
  } else {
    d$state <- "All India"
  }

  agg <- .bv_hc_collapse_states(d, scale = spec$scale)
  info <- .BV_NFHS_META[[pkg]]
  .bv_hc_format_rows(agg, pkg, "NFHS", info$round, info$year, meta_row)
}

.bv_hc_fetch_nfhs <- function(indicators, by, nfhs_rounds, xwalk) {
  out <- list()
  audits <- list()
  for (pkg in nfhs_rounds) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      audits[[pkg]] <- .bv_audit_row(
        pkg, "package_missing", 0L,
        sprintf("Package '%s' is not installed", pkg),
        sprintf("pak::pak(\"saketlab/%s\")", pkg)
      )
      next
    }
    specs_avail <- vapply(indicators, function(ind) !is.null(.bv_hc_nfhs_spec(ind, pkg)), logical(1))
    if (!any(specs_avail)) {
      audits[[pkg]] <- .bv_audit_row(pkg, "unsupported", 0L, "None of requested indicators measured in this round")
      next
    }

    err_audit <- NULL
    res_pkg <- tryCatch(
      .bv_with_connection(pkg, function(con) {
        val_fn <- getExportedValue(pkg, paste0(pkg, "_val_labels"))
        state_map <- if (by == "state") val_fn(con, "v024", table = "individual") else NULL
        dplyr::bind_rows(lapply(indicators[specs_avail], function(ind) {
          meta_row <- xwalk[xwalk$indicator == ind, , drop = FALSE][1, ]
          .bv_hc_query_nfhs_one(con, pkg, ind, by, state_map, meta_row)
        }))
      }),
      error = function(e) {
        cli::cli_inform("Skipping {.val {pkg}}: {conditionMessage(e)}")
        err_audit <<- .bv_connect_error_audit(pkg, e)
        .bv_empty_health_series()
      }
    )
    out[[pkg]] <- res_pkg
    audits[[pkg]] <- if (!is.null(err_audit)) {
      err_audit
    } else {
      .bv_audit_row(pkg, if (nrow(res_pkg) > 0L) "ok" else "empty", nrow(res_pkg))
    }
  }
  list(data = dplyr::bind_rows(out), audit = dplyr::bind_rows(audits))
}
