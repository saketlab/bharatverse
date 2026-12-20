# bharatverse <img src="man/figures/logo.png" align="right" height="139" alt="bharatverse logo" />

bharatverse is an ecossytem of packages but combined into one to find, compare and combine unit-level data from Indian household
surveys.

## Install

```r
install.packages("bharatverse", repos = c("https://saketlab.r-universe.dev", getOption("repos")))
```

Install the package of each survey you want to use the same way.

## 1. What exists?

```r
library(bharatverse)

list_surveys()                     # every survey: years, who, what it measures, your setup
list_surveys(topic = "nutrition")
describe_survey("lasi")            # one survey in detail, with how to get its data
```

## 2. What can be compared?

```r
list_topics()
harmonised_indicators()                                   # one row per comparable indicator
harmonised_indicators(survey = c("lasi", "hces"))
harmonised_indicators(topic = "Household", comparability = "direct")
crosswalk("electricity")                                  # how each survey measures it
```

`comparability` is `direct` (same question and denominator), `with_caveats`
(small differences, explained in `note`) or `conceptual` (same idea, measured
differently).

## 3. Search

```r
find_indicator("internet")          # harmonised and fact sheet indicators
list_indicators("nfhs5")
find_variable("diabetes")           # raw variables in every survey you have data for
```

## 4. Estimate from your data


```r
set_data_dir("~/data")              # or BHARATVERSE_DATA_DIR in ~/.Renviron

x <- compare_indicator(c("electricity", "clean_cooking_fuel"), by = "residence")
skipped(x)                          # surveys left out, and how to fix each

con <- connect_survey("lasi")       # any survey, through its own package
survey_tables(con)
survey_table(con, "individual")
disconnect_survey(con)
```

## 5. Add population, weather and air quality

```r
population(2019:2021, state = "Bihar")
weather("Kerala", 2019, c("rainfall", "tmax"))      # monthly, state means of IMD grids
air_quality(c("Delhi", "Kerala"), 2019, months = 1) # monthly satellite PM2.5

est <- compare_indicator("clean_cooking_fuel", surveys = "nfhs5", by = "state")
add_context(est, c("population", "rainfall", "pm25"))  # yearly values joined by state and year
```

PM2.5 downloads one global file per month the first time (cached after), so
start with a few months.

## 6. NFHS across rounds

```r
nfhs_history("stunting")            # definition and variables in each round
cons <- connect_nfhs()
compare_nfhs(cons, indicators = c("stunting", "institutional_births"))
pooled <- pool_nfhs(cons, "anemia", era = "nfhs4")   # microdata on common state borders
disconnect_nfhs(cons)
```
