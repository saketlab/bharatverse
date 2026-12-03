# ---- LASI backend -----------------------------------------------------------

.bv_hc_lasi_map <- list(
  health_insurance_ind = list(lasi_name = "health_insurance_ind", age60_only = FALSE),
  hospitalized_12m_45plus = list(lasi_name = "hospitalized_12m", age60_only = FALSE),
  hypertension_60plus = list(lasi_name = "hypertension_diagnosed", age60_only = TRUE),
  diabetes_60plus = list(lasi_name = "diabetes_diagnosed", age60_only = TRUE)
)

.bv_hc_fetch_lasi <- function(indicators, by, xwalk) {
  if (!requireNamespace("lasi", quietly = TRUE)) {
    return(list(
      data = .bv_empty_health_series(),
      audit = .bv_audit_row(
        "lasi", "package_missing", 0L,
        "Package 'lasi' is not installed",
        "pak::pak(\"saketlab/lasi\")"
      )
    ))
  }
  avail <- intersect(indicators, names(.bv_hc_lasi_map))
  if (length(avail) == 0) {
    return(list(
      data = .bv_empty_health_series(),
      audit = .bv_audit_row(
        "lasi", "unsupported", 0L,
        "None of requested indicators measured in LASI"
      )
    ))
  }

  err_audit <- NULL
  df <- tryCatch(
    .bv_with_connection("lasi", function(con) {
      lasi_inds <- unique(vapply(avail, function(k) .bv_hc_lasi_map[[k]]$lasi_name, character(1)))
      fs_level <- if (by == "state") "state" else "india"
      fs <- lasi::lasi_factsheet(con, indicators = lasi_inds, level = fs_level)

      state_map <- if (by == "state") {
        vl <- lasi::lasi_val_labels(con, "stateid", table = "individual")
        vl$clean <- standardise_state(sub("^[0-9]+\\s+", "", vl$label))
        vl
      } else {
        NULL
      }

      dplyr::bind_rows(lapply(avail, function(ind) {
        spec <- .bv_hc_lasi_map[[ind]]
        meta_row <- xwalk[xwalk$indicator == ind, , drop = FALSE][1, ]
        sub_fs <- fs[fs$name == spec$lasi_name, , drop = FALSE]
        if (nrow(sub_fs) == 0) {
          return(.bv_empty_health_series())
        }

        if (spec$age60_only) {
          if (by == "residence") {
            col <- if (ind == "hypertension_60plus") "ht002" else "ht003"
            d <- DBI::dbGetQuery(con, sprintf(
              "SELECT CASE residence WHEN 1 THEN 'Rural' WHEN 2 THEN 'Urban' END AS residence,
                      sum(CASE WHEN %s = 1 THEN indiaindividualweight ELSE 0 END) AS num,
                      sum(indiaindividualweight) AS den, count(*) AS n
               FROM individual
               WHERE dm005 >= 60 AND %s IN (1, 2) AND indiaindividualweight IS NOT NULL
               GROUP BY 1", col, col
            ))
            if (nrow(d) == 0) {
              return(.bv_empty_health_series())
            }
            d$state <- "All India"
            tot <- data.frame(
              residence = "Total", state = "All India",
              num = sum(d$num), den = sum(d$den), n = sum(d$n),
              stringsAsFactors = FALSE
            )
            agg <- .bv_hc_collapse_states(rbind(d, tot), scale = 100)
            return(.bv_hc_format_rows(agg, "lasi", "LASI", "LASI Wave 1 (2017-21)", 2018.5, meta_row))
          }
          sub_fs <- sub_fs[sub_fs$by == "age_group" & sub_fs$group == "60+", , drop = FALSE]
          sub_fs$residence <- "Total"
        } else if (by == "residence") {
          sub_fs <- sub_fs[sub_fs$by %in% c("residence", "total"), , drop = FALSE]
          sub_fs$residence <- sub_fs$group
        } else {
          sub_fs <- sub_fs[sub_fs$by == "total", , drop = FALSE]
          sub_fs$residence <- "Total"
        }

        if (nrow(sub_fs) == 0) {
          return(.bv_empty_health_series())
        }
        sub_fs$state <- if (by == "state") {
          state_map$clean[match(sub_fs$stateid, state_map$value)]
        } else {
          "All India"
        }
        sub_fs <- sub_fs[!is.na(sub_fs$state) & !is.na(sub_fs$value), , drop = FALSE]
        agg <- dplyr::summarise(
          dplyr::group_by(sub_fs, .data$state, .data$residence),
          value = stats::weighted.mean(.data$value, w = pmax(.data$n, 1L)),
          n = as.integer(sum(.data$n, na.rm = TRUE)),
          .groups = "drop"
        )
        .bv_hc_format_rows(agg, "lasi", "LASI", "LASI Wave 1 (2017-21)", 2018.5, meta_row)
      }))
    }),
    error = function(e) {
      cli::cli_inform("Skipping {.val lasi}: {conditionMessage(e)}")
      err_audit <<- .bv_connect_error_audit("lasi", e)
      .bv_empty_health_series()
    }
  )
  aud <- if (!is.null(err_audit)) err_audit else .bv_audit_row("lasi", if (nrow(df) > 0L) "ok" else "empty", nrow(df))
  list(data = df, audit = aud)
}
