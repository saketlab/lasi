# lasi

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-lasi.saketlab.org-blue)](https://lasi.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

R package for querying [LASI](https://lasi-india.org) (Longitudinal Ageing Study in India) Wave 1 unit-level microdata. Converts Stata/SPSS files to Parquet, queries them through DuckDB with variable labels and survey weights built in.

## Installation

```r
# install.packages("devtools")
devtools::install_github("saketlab/lasi")
```

## Usage

### Build the Parquet files (once)

`lasi_build()` reads the Stata `.dta` or SPSS `.sav` files distributed by IIPS, writes one Parquet file per table, and stores variable/value labels in a DuckDB sidecar.

```r
library(lasi)
lasi_build(
  dta_root   = "path/to/LASI_data",
  output_dir = "~/data/lasi"
)
```

### Connect and query

```r
con <- lasi_connect("~/data/lasi")

# Search variables by keyword (substring, regex, or fuzzy)
lasi_find(con, "diabetes")

# Pull a curated domain (lazy DuckDB query)
chronic <- lasi_domain(con, "chronic_conditions")

# Survey-weighted prevalence of diagnosed hypertension
design <- lasi_svydesign(chronic, weight_level = "india")
survey::svymean(~I(ht002 == 1), design, na.rm = TRUE)

lasi_disconnect(con)
```

Queries are lazy until you call `collect()`. 
Labels are decoded automatically when `decode = TRUE` (the default in `lasi_domain()`).

### Pre-joined views

`lasi_connect()` registers these SQL views automatically:

| View | Tables joined |
|------|---------------|
| `individual_biomarker` | individual + biomarker |
| `individual_household` | individual + household |
| `individual_hh_roster` | individual + hh_roster |
| `individual_dbs` | individual + dbs |
| `individual_spirometry` | individual + spirometry |
| `household_community` | household + community |
| `hh_roster_cv_member` | hh_roster + cv_memberfile |

```r
lasi_table(con, "individual_biomarker")
```

## Domains
You can pull a named variable group with survey design 
columns (`ssuid`, `stateid`, `residence`, weights) attached:
using `lasi_domain()`:

| Domain | What's in it |
|--------|--------------|
| `demographics` | Age, education, religion, caste, MPCE quintile |
| `chronic_conditions` | Hypertension, diabetes, cancer, heart disease, stroke, arthritis |
| `physical_health` | ADL/IADL limitations, mobility, self-rated health |
| `cognitive_health` | Memory, orientation, numeracy |
| `mental_health` | CES-D depression scale |
| `reproductive_health` | Births, pregnancy losses |
| `biomarkers` | Height, weight, waist/hip, BP (3 readings + average), grip strength (L/R x 2) |
| `dbs` | Haemoglobin, HbA1c, CRP (dried blood spot) |
| `spirometry` | FVC, FEV1, FEV1/FVC, GLI z-scores |
| `healthcare_utilization` | Hospital visits, insurance, out-of-pocket spending |
| `work_retirement` | Employment status, retirement |

## Survey weights

LASI uses stratified two-stage cluster sampling. `lasi_svydesign()` wraps `survey::svydesign()` with the right IDs, strata, and `nest = TRUE`. It also sets `survey.lonely.psu = "adjust"` for single-PSU strata. Weight columns vary by table:

| Level | State weight | India weight |
|-------|-------------|--------------|
| Individual | `stateindividualweight` | `indiaindividualweight` |
| Household | `statehhweight` | `indiahhweight` |
| DBS | `statedbsweight` | `indiadbsweight` |
| Spirometry | `statespiroweight` | `indiaspiroweight` |
| CV | `cv_stateweight` | `cv_indiaweight` |

## About LASI

The [Longitudinal Ageing Study in India](https://lasi-india.org) is a nationally representative panel survey of adults aged 45 and their spouses, conducted by the International Institute for Population Sciences (IIPS) with support from the National Institute on Aging (NIA). Wave 1 (2017-18) interviewed 73,396 individuals across 35 states and union territories. The unit-level data is available from [IIPS](https://iipsindia.ac.in/content/lasi-wave-i) and [Gateway to Global Aging Data](https://g2aging.org).
