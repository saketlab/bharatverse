# context sources share one long shape so add_context() can join them

# output column of each variable in add_context() and add_weather()
.BV_CONTEXT_COLS <- c(
  population = "population", rainfall = "rainfall_mm", tmax = "tmax_c", tmin = "tmin_c", pm25 = "pm25_ugm3"
)

.bv_need <- function(pkgs, call = rlang::caller_env()) {
  miss <- pkgs[!.bv_installed(pkgs)]
  if (length(miss)) {
    .bv_abort(
      c(
        "x" = "Needs package{?s} {.pkg {miss}}.",
        "i" = "{.code install.packages(c({paste0('\"', miss, '\"', collapse = ', ')}))}"
      ),
      class = "bharatverse_package_missing", call = call
    )
  }
}

# current 36 states/UTs; the census "lgd" layer reuses 2011 shapes
.bv_state_shapes <- function() {
  if (is.null(.bv_cache$states)) {
    .bv_need(c("sf", "varunayan"))
    g <- varunayan::load_india_boundaries("state")
    g$state <- suppressWarnings(standardise_state(g$state_name))
    .bv_cache$states <- g[, "state"]
  }
  .bv_cache$states
}

.bv_check_states <- function(state, call = rlang::caller_env()) {
  if (is.null(state)) {
    return(.BV_CANONICAL_STATES)
  }
  out <- suppressWarnings(standardise_state(state))
  bad <- state[!out %in% .BV_CANONICAL_STATES]
  if (length(bad)) .bv_abort("Unknown state{?s}: {.val {bad}}.", call = call)
  unique(out)
}

.bv_check_years <- function(years, call = rlang::caller_env()) {
  if (!is.numeric(years) || !length(years) || anyNA(years) || any(years != floor(years))) .bv_abort("{.arg years} must be numbers such as {.code 2015:2020}.", call = call)
  sort(unique(as.integer(years)))
}

.bv_quietly <- function(expr) {
  out <- NULL
  utils::capture.output(out <- suppressMessages(expr), type = "output")
  out
}

#' Population of each state, from the Census and its projections
#'
#' Census counts and official projections for every state and UT, harmonised
#' to current borders, for use as denominators or as context for survey
#' estimates. Downloads on demand through \pkg{censusindia}.
#'
#' @param years Years, 2011 to 2041.
#' @param state Optional state names (any spelling).
#' @return A tibble: `state`, `year`, `population`, `males`, `females` and
#'   `estimate` (`"published"`, `"interpolated"` or `"extrapolated"`, as
#'   \pkg{censusindia} labels it). `state` is `"All India"` for the national row.
#' @export
#' @examples
#' \dontrun{
#' population(2019:2021, state = c("Kerala", "Bihar"))
#' }
population <- function(years, state = NULL) {
  .bv_need("censusindia")
  years <- .bv_check_years(years)
  x <- .bv_quietly(censusindia::get_population(year = years, geography = "state", boundary = "lgd"))
  raw <- x$state_name_harmonized
  x$state <- ifelse(x$geography == "india", "All India", suppressWarnings(standardise_state(raw)))
  # DNH and Daman & Diu come both separate and merged; keep the merged row
  x <- x[!raw %in% c("Dadra & Nagar Haveli", "Daman & Diu"), ]
  if (!is.null(state)) x <- x[x$state %in% .bv_check_states(state), ]
  tibble::tibble(
    state = x$state, year = as.integer(x$year), population = x$population,
    males = x$males, females = x$females, estimate = x$estimate
  )
}

#' Monthly rainfall and temperature for each state
#'
#' Averages the India Meteorological Department's gridded daily data over each
#' state's area, by month. Rainfall is the monthly total (mm); temperatures
#' are monthly means of the daily maximum or minimum (degrees C). Downloads on
#' demand through \pkg{varunayan} and caches the grids.
#'
#' IMD temperature is on a 1-degree grid and rainfall on a 0.25-degree grid.
#' For each variable and year, the all-India IMD grid is read once and averaged
#' over the grid cells inside each polygon. A polygon with no cell inside it
#' (such as Delhi, Goa, Chandigarh or small districts) gets the nearest cell, so
#' every state, UT and district is covered.
#'
#' @param state State names (any spelling). `NULL` means every state.
#'   Must be `NULL` when `by` is an sf object.
#' @param years Years, such as `2015:2020`.
#' @param variable One or more of `"rainfall"`, `"tmax"`, `"tmin"`.
#' @param by `"state"`, `"district"` (current LGD districts, from
#'   [varunayan::load_india_boundaries()]) or an sf data frame of polygons,
#'   such as a survey's own district boundaries. Its non-geometry columns
#'   identify each polygon in the result.
#' @param daily `TRUE` for one row per day instead of per month.
#' @return A tibble: the place columns (`state`; `state`, `district`,
#'   `district_code`; or your polygons' columns), then `year`, `month`
#'   (and `date` when `daily = TRUE`), `variable`, `value`, `unit`. Monthly
#'   rainfall is the month's total; monthly temperature is the mean of the
#'   daily values.
#' @seealso [add_context()] to attach yearly values to survey estimates.
#' @export
#' @examples
#' \dontrun{
#' weather("Kerala", 2019, c("rainfall", "tmax"))
#' weather("Kerala", 2019, "tmax", by = "district", daily = TRUE)
#' }
weather <- function(state = NULL, years, variable = c("rainfall", "tmax", "tmin"),
                    by = "state", daily = FALSE) {
  .bv_need(c("sf", "varunayan"))
  variable <- match.arg(variable, several.ok = TRUE)
  years <- .bv_check_years(years)
  if (!isTRUE(daily) && !isFALSE(daily)) .bv_abort("{.arg daily} must be {.code TRUE} or {.code FALSE}.")
  if (inherits(by, "sf")) {
    if (!is.null(state)) .bv_abort("Use {.arg state} or polygons in {.arg by}, not both.")
    return(.bv_weather_grid(by, years, variable, daily))
  }
  by <- rlang::arg_match0(by, c("state", "district"))
  states <- .bv_check_states(state)
  if (by == "district") {
    return(.bv_weather_grid(.bv_district_shapes(states), years, variable, daily))
  }
  shapes <- .bv_state_shapes()
  .bv_weather_grid(shapes[shapes$state %in% states, ], years, variable, daily)
}

# ponytail: reads all-India grids even for one small polygon; fine since IMD files are per year and cached
.bv_district_shapes <- function(states) {
  if (is.null(.bv_cache$districts)) {
    g <- varunayan::load_india_boundaries("district")
    g$state <- suppressWarnings(standardise_state(g$state_name))
    g$district <- g$district_name
    .bv_cache$districts <- g[, c("state", "district", "district_code")]
  }
  d <- .bv_cache$districts
  d[d$state %in% states, ]
}

.bv_weather_grid <- function(polys, years, variable, daily) {
  ids <- setdiff(names(polys), attr(polys, "sf_column"))
  if (!length(ids)) .bv_abort("{.arg by} needs at least one column naming each polygon.")
  if (!sf::st_is_longlat(polys)) polys <- sf::st_transform(polys, 4326)
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  runs <- list()
  for (v in variable) {
    for (y in years) {
      what <- paste(v, y)
      col <- if (v == "rainfall") "rainfall" else "temperature"
      df <- tryCatch(.bv_quietly(suppressWarnings({
        grid <- if (v == "rainfall") {
          varunayan::read_imd_rainfall(varunayan::download_imd_rainfall(y, y)[[1]], 0.25, y)
        } else {
          varunayan::read_imd_temperature(varunayan::download_imd_temperature(y, y, var_type = v)[[1]], v, y)
        }
        varunayan::aggregate_to_polygons(grid, polys, col,
          method = "point_in_polygon",
          polygon_id_cols = ids, by = "date", fill_empty = TRUE
        )
      })), error = function(e) e)
      if (inherits(df, "error")) {
        runs[[what]] <- list(audit = .bv_audit_row(what, "error", 0L, conditionMessage(df)))
        next
      }
      d <- as.Date(df$date)
      out <- tibble::as_tibble(df[ids])
      out$year <- as.integer(format(d, "%Y"))
      out$month <- as.integer(format(d, "%m"))
      if (daily) out$date <- d
      out$value <- df[[col]]
      if (!daily) out <- .bv_monthly(out, ids, v)
      out$variable <- v
      out$unit <- if (v == "rainfall") "mm" else "degrees C"
      runs[[what]] <- list(data = out, audit = .bv_audit_row(what, "ok", nrow(out), paste(nrow(polys), "polygons")))
    }
  }
  out <- dplyr::bind_rows(lapply(runs, `[[`, "data"))
  attr(out, "bv_audit") <- dplyr::bind_rows(lapply(runs, `[[`, "audit"))
  out
}

# daily values to months: rainfall sums, temperature averages, all-missing stays NA
.bv_monthly <- function(d, ids, variable) {
  total <- if (variable == "rainfall") sum else mean
  dplyr::summarise(
    dplyr::group_by(d, dplyr::across(dplyr::all_of(c(ids, "year", "month")))),
    value = if (all(is.na(.data$value))) NA_real_ else total(.data$value, na.rm = TRUE),
    .groups = "drop"
  )
}

.bv_bind_runs <- function(runs) {
  out <- dplyr::bind_rows(c(
    list(tibble::tibble(
      state = character(), year = integer(), month = integer(),
      variable = character(), value = numeric(), unit = character()
    )),
    lapply(runs, `[[`, "data")
  ))
  attr(out, "bv_audit") <- dplyr::bind_rows(lapply(runs, `[[`, "audit"))
  out
}

#' Monthly fine particulate matter (PM2.5) for each state
#'
#' Mean satellite-derived surface PM2.5 over each state's area, by month,
#' from the Washington University V6GL03 estimates. Downloads on demand
#' through \pkg{vayuayan}; each month is one global file (large on first
#' use, cached after).
#'
#' @param state State names (any spelling).
#' @param years Years, 1998 onwards.
#' @param months Months, default all twelve.
#' @return A tibble: `state`, `year`, `month`, `variable` (`"pm25"`),
#'   `value` and `unit` (`"ug/m3"`).
#' @export
#' @examples
#' \dontrun{
#' air_quality(c("Delhi", "Kerala"), 2019, months = 1)
#' }
air_quality <- function(state, years, months = 1:12) {
  .bv_need(c("sf", "varunayan", "vayuayan"))
  states <- .bv_check_states(state)
  years <- .bv_check_years(years)
  shapes <- .bv_state_shapes()
  tmp <- tempfile(fileext = ".geojson")
  on.exit(unlink(tmp), add = TRUE)
  sf::st_write(shapes[shapes$state %in% states, ], tmp, quiet = TRUE)
  runs <- lapply(setdiff(states, shapes$state), function(st) list(audit = .bv_audit_row(st, "no_coverage", 0L, "No boundary")))
  for (y in years) {
    for (m in months) {
      s <- tryCatch(.bv_quietly(vayuayan::pm25_get_stats_by_polygon(tmp, year = y, month = m, id_field = "state")),
        error = function(e) e
      )
      key <- paste(y, m)
      if (inherits(s, "error")) {
        runs[[key]] <- list(audit = .bv_audit_row(paste(y, m, sep = "-"), "error", 0L, conditionMessage(s)))
        next
      }
      out <- tibble::tibble(
        state = s$state, year = y, month = as.integer(m), variable = "pm25",
        value = as.numeric(s$mean), unit = "ug/m3"
      )
      runs[[key]] <- list(data = out, audit = .bv_audit_row(paste(y, m, sep = "-"), "ok", nrow(out)))
    }
  }
  .bv_bind_runs(runs)
}

#' Add population, weather and air quality to survey estimates
#'
#' Joins yearly state context onto any table with `state` and `year` columns,
#' such as the output of [compare_indicator()] with `by = "state"`. Each row is
#' matched to the calendar year its fieldwork started: the first year in its
#' `round` label when there is one ("NFHS-5 (2019-21)" uses 2019), otherwise
#' `floor(year)`. Yearly values are the total of the monthly rainfall and the
#' mean of the monthly temperatures and PM2.5, and are `NA` unless all 12
#' months are available. Rows for `"All India"`, or for years a source does not
#' cover, get `NA`; [skipped()] lists what failed.
#'
#' @param x A data frame with `state` and `year` columns.
#' @param variables Any of `"population"`, `"rainfall"`, `"tmax"`, `"tmin"`
#'   and `"pm25"`.
#' @return `x` with one column per variable (replaced if already there):
#'   `population`, `rainfall_mm`, `tmax_c`, `tmin_c` and `pm25_ugm3`.
#' @export
#' @examples
#' \dontrun{
#' est <- compare_indicator("clean_cooking_fuel", by = "state")
#' add_context(est, c("population", "pm25"))
#' }
add_context <- function(x, variables = c("population", "rainfall", "tmax", "tmin", "pm25")) {
  variables <- match.arg(variables, several.ok = TRUE)
  miss <- setdiff(c("state", "year"), names(x))
  if (length(miss)) .bv_abort("{.arg x} needs column{?s} {.val {miss}}.")
  if (!is.numeric(x$year)) .bv_abort("{.arg x$year} must be numeric.")
  cols <- .BV_CONTEXT_COLS
  out <- tibble::as_tibble(x)
  out[intersect(unname(cols[variables]), names(out))] <- NULL
  out$.year <- .bv_start_year(out)
  want <- unique(out[out$state %in% .BV_CANONICAL_STATES & !is.na(out$.year), c("state", ".year")])
  if (!nrow(want)) cli::cli_warn("No state rows to add context to (national rows get {.val NA}).")
  states <- unique(want$state)
  years <- unique(want$.year)
  ctx <- list()
  audits <- list()
  if ("population" %in% variables && nrow(want)) {
    yrs <- years[years >= 2011 & years <= 2041]
    if (length(yrs)) {
      p <- population(yrs, states)
      ctx$population <- tibble::tibble(state = p$state, .year = p$year, population = p$population)
    }
  }
  wv <- intersect(variables, c("rainfall", "tmax", "tmin"))
  if (length(wv) && nrow(want)) {
    w <- weather(states, years, wv)
    audits$weather <- attr(w, "bv_audit")
    ctx$weather <- .bv_yearly(w)
  }
  if ("pm25" %in% variables && nrow(want)) {
    a <- air_quality(states, years)
    audits$air <- attr(a, "bv_audit")
    ctx$pm25 <- .bv_yearly(a)
  }
  for (c in Filter(Negate(is.null), ctx)) out <- dplyr::left_join(out, c, by = c("state", ".year"))
  for (v in variables) if (!cols[[v]] %in% names(out)) out[[cols[[v]]]] <- NA_real_
  out$.year <- NULL
  attr(out, "bv_audit") <- dplyr::bind_rows(audits)
  out
}

# fieldwork start year: first 4-digit year in round, else floor(year)
.bv_start_year <- function(x) {
  y <- as.integer(floor(x$year))
  if (!"round" %in% names(x)) {
    return(y)
  }
  m <- regexpr("(19|20)[0-9]{2}", x$round)
  y[!is.na(m) & m > 0] <- as.integer(regmatches(x$round, m))
  y
}

# NA unless all 12 months present; a partial year would pass as real
.bv_yearly <- function(m) {
  if (!nrow(m)) {
    return(NULL)
  }
  agg <- dplyr::summarise(
    dplyr::group_by(m, .data$state, .year = .data$year, .data$variable),
    value = if (sum(!is.na(.data$value)) < 12L) {
      NA_real_
    } else if (.data$variable[1] == "rainfall") sum(.data$value) else mean(.data$value),
    .groups = "drop"
  )
  agg$variable <- .BV_CONTEXT_COLS[agg$variable]
  by_var <- split(agg, agg$variable)
  Reduce(
    function(a, b) dplyr::full_join(a, b, by = c("state", ".year")),
    lapply(names(by_var), function(v) {
      stats::setNames(by_var[[v]][c("state", ".year", "value")], c("state", ".year", v))
    })
  )
}
