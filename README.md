# bharatverse <img src="man/figures/logo.png" align="right" height="139" alt="bharatverse logo" />

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-bharatverse.saketlab.org-blue)](https://bharatverse.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

bharatverse finds, compares and combines unit-level data from Indian household
surveys. Each survey has its own R package. bharatverse is the one place that tells
you what each survey measures, which indicators are comparable, and how they change
between surveys and rounds.

| Survey | Years | Package |
|---|---|---|
| National Family Health Surveys 1 to 5 | 1992-93 to 2019-21 | [nfhs1](https://nfhs1.saketlab.org), [nfhs2](https://nfhs2.saketlab.org), [nfhs3](https://nfhs3.saketlab.org), [nfhs4](https://nfhs4.saketlab.org), [nfhs5](https://nfhs5.saketlab.org) |
| Longitudinal Ageing Study in India, Wave 1 | 2017-18 | [lasi](https://lasi.saketlab.org) |
| NSS Household Consumption Expenditure Surveys | 1983 to 2023-24 | [consumptionsurveyindia](https://consumptionsurveyindia.saketlab.org) |
| NSS Comprehensive Modular Survey: Education | 2025 | [educationsurveyindia](https://esi.saketlab.org) |
| National Household Travel Survey | 2025-26 | [householdtravelsurveyindia](https://householdtravelsurveyindia.saketlab.org) |
| Time Use Surveys | 1998, 2019, 2024 | timeusesurveyindia |

Population, weather and air quality come from
[censusindia](https://censusindia.saketlab.org),
[varunayan](https://varunayan.saketlab.org) and
[vayuayan](https://vayuayan.saketlab.org).

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/bharatverse")

# Then the package of each survey that you want to use
pak::pak(c("saketlab/nfhs5", "saketlab/lasi"))
```

The lists, the search and the crosswalks work without the microdata. Estimates need
the data of each survey on your computer. `describe_survey()` tells you how to get it.

## What exists?

```r
library(bharatverse)

list_surveys()                     # every survey: years, who, what it measures, your setup
list_surveys(topic = "nutrition")
describe_survey("lasi")            # one survey in detail, with how to get its data
```

## What can be compared?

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

## Search

```r
find_indicator("internet")          # harmonised and fact sheet indicators
list_indicators("nfhs5")
find_variable("diabetes")           # raw variables in every survey you have data for
```

## Estimate from your data

```r
set_data_dir("~/data")              # or BHARATVERSE_DATA_DIR in ~/.Renviron
download_survey("nfhs5")            # prebuilt data from the private saketlab/bharatverse-data (needs gh and access)

x <- compare_indicator(c("electricity", "clean_cooking_fuel"), by = "residence")
skipped(x)                          # surveys left out, and how to fix each

con <- connect_survey("lasi")       # any survey, through its own package
survey_tables(con)
survey_table(con, "individual")
disconnect_survey(con)
```

## Add population, weather and air quality

```r
population(2019:2021, state = "Bihar")
weather("Kerala", 2019, c("rainfall", "tmax"))      # monthly, state means of IMD grids
air_quality(c("Delhi", "Kerala"), 2019, months = 1) # monthly satellite PM2.5

est <- compare_indicator("clean_cooking_fuel", surveys = "nfhs5", by = "state")
add_context(est, c("population", "rainfall", "pm25"))  # yearly values joined by state and year
```

PM2.5 downloads one global file per month the first time (cached after), so
start with a few months.

## NFHS across rounds

```r
nfhs_history("stunting")            # definition and variables in each round
cons <- connect_nfhs()
compare_nfhs(cons, indicators = c("stunting", "institutional_births"))
pooled <- pool_nfhs(cons, "anemia", era = "nfhs4")   # microdata on common state borders
disconnect_nfhs(cons)
```
