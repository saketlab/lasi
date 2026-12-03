# lasi <img src="man/figures/logo.png" align="right" height="139" alt="lasi logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/lasi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/lasi/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-lasi.saketlab.org-blue)](https://lasi.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

R package for querying [LASI](https://www.iipsindia.ac.in/lasi) (Longitudinal Ageing Study in India) Wave 1 (2017-18) unit-level microdata, designed so **all builds and analyses run safely on standard laptops with `<8GB RAM` without blowing up memory**. Downloads approved microdata archives and official public IIPS fact sheets/questionnaires directly inside R, streams Stata/SPSS files in bounded memory chunks to Parquet, queries them out-of-core through DuckDB with variable labels and survey weights built in, maps comparable indicators to NFHS-1 through NFHS-5, and reproduces the LASI Wave 1 India Fact Sheet.

## Installation

```r
# install.packages("devtools")
devtools::install_github("saketlab/lasi")
```

## Get the data & official fact sheets

IIPS distributes LASI Wave 1 microdata free of charge to registered researchers via [IIPS](https://www.iipsindia.ac.in/content/LASI-data) and [Gateway to Global Aging Data](https://g2aging.org). After approval, download, unpack, and build inside R:

```r
library(lasi)

# One-step download/unpack + build to Parquet and labels.duckdb
lasi_setup(
  dta_dir    = "~/data/lasi_dta",
  output_dir = "~/data/lasi",
  urls       = "https://.../LASI_Wave1_Stata.zip"  # or local .zip path
)

# Or build from Stata/SPSS files already extracted on disk:
lasi_build(dta_root = "path/to/LASI_data", output_dir = "~/data/lasi")

# Inspect built tables, row counts, and Parquet sizes
lasi_status("~/data/lasi")

# Download the official public LASI Wave 1 India Fact Sheet & questionnaires (no login needed)
lasi_download_factsheet("~/docs/lasi")
lasi_download_documents("~/docs/lasi")
```

Or run the bundled script to download the official India Fact Sheet PDF:

```sh
Rscript inst/scripts/download_factsheet.R data-raw/factsheet
```

## Quickstart

```r
library(lasi)
library(dplyr)

con <- lasi_connect("~/data/lasi")

# Browse categorized research domains and supported fact sheet indicators
lasi_domain_info()
lasi_factsheet_indicators()

# Search variables by keyword (substring or typo-tolerant fuzzy search)
lasi_find(con, "diabetes")
lasi_find(con, "hypertnsion", fuzzy = TRUE)

# Reproduce the LASI Wave 1 India Fact Sheet in DuckDB
lasi_factsheet(con, indicators = c("hypertension_diagnosed", "diabetes_diagnosed", "measured_hypertension"))
lasi_explain("measured_hypertension", con = con)

# Survey-weighted prevalence with 95% confidence intervals
options(survey.lonely.psu = "adjust")
chronic <- lasi_domain(con, "chronic_conditions", decode = FALSE) |>
  filter(ht002 %in% c(1, 2)) |>
  collect() |>
  mutate(hypertension = as.integer(ht002 == 1))

design <- lasi_svydesign(chronic, weight_level = "india")
lasi_svyby(design, ~hypertension, ~residence) |>
  lasi_decode(con, residence, table = "individual")

lasi_disconnect(con)
```

Read `vignette("getting-started")` and `vignette("reproducing-factsheets")` for full walkthroughs.

## Cross-survey indicator discovery (LASI <-> NFHS)

Find comparable NFHS-1 through NFHS-5 indicators for any LASI Wave 1 indicator,
completely offline (filter on `nfhs_name` to go the other way):

```r
lasi_nfhs_crosswalk()
lasi_nfhs_crosswalk("measured_hypertension")
lasi_nfhs_crosswalk("diabetes")
lasi_nfhs_crosswalk(comparability = "direct")
```

## Memory (<8GB RAM)

Every operation in `lasi` fits in under 8GB RAM:

- **Queries (`lasi_connect()`)**: Run lazily in DuckDB with `memory_limit = "1GB"`
  by default and automatic temporary disk spilling (`temp_directory`), so
  `lasi_factsheet()`, `lasi_weighted_mean()`, and pre-joined views execute
  out-of-core without loading full tables into R memory.
- **Builds (`lasi_build()`)**: Stream wide Stata/SPSS files in bounded memory
  chunks (`chunk_bytes = 1e9`, `max_memory = "6GB"` guard, explicit `gc()`, and
  bounded DuckDB `memory_limit = "512MB"` for label metadata).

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

### Survey weights

LASI uses stratified multistage cluster sampling (`ssuid` nested in `stateid` x `residence`). `lasi_svydesign()` configures `survey::svydesign(..., nest = TRUE)` automatically with the right weight column:

| Level | State weight | India weight |
|-------|-------------|--------------|
| Individual | `stateindividualweight` | `indiaindividualweight` |
| Household | `statehhweight` | `indiahhweight` |
| DBS | `statedbsweight` | `indiadbsweight` |
| Spirometry | `statespiroweight` | `indiaspiroweight` |
| CV | `cv_stateweight` | `cv_indiaweight` |

## About LASI

The [Longitudinal Ageing Study in India](https://www.iipsindia.ac.in/lasi) is a nationally representative panel survey of adults aged 45 and their spouses, conducted by the International Institute for Population Sciences (IIPS) with support from the National Institute on Aging (NIA). Wave 1 (2017-18) interviewed 73,396 individuals across 35 states and union territories.
