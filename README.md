# lasi <img src="man/figures/logo.png" align="right" height="139" alt="lasi logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/lasi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/lasi/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-lasi.saketlab.org-blue)](https://lasi.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

lasi is an R package for analysis of the unit-level data of the
[Longitudinal Ageing Study in India](https://www.iipsindia.ac.in/lasi) (LASI),
Wave 1 (2017-18). LASI interviewed 73,396 adults aged 45 and older and their
spouses in 35 states and union territories. The package finds variables, decodes
value labels, sets up the survey design, reproduces the LASI India Fact Sheet, and
matches LASI indicators to the National Family Health Surveys. Builds and analyses
run on a laptop with 8 GB of RAM.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/lasi")
```

## Get the data

IIPS gives LASI Wave 1 free of charge to registered researchers. Apply at
[IIPS](https://www.iipsindia.ac.in/content/LASI-data) or at the
[Gateway to Global Aging Data](https://g2aging.org). After approval, download,
unpack and build in one step:

```r
library(lasi)

# `urls` is the link that IIPS gives you, or the path of a local .zip file
lasi_setup(
  dta_dir    = "~/data/lasi_dta",
  output_dir = "~/data/lasi",
  urls       = "https://.../LASI_Wave1_Stata.zip"
)

# Or build from Stata or SPSS files that are already extracted
lasi_build(dta_root = "path/to/LASI_data", output_dir = "~/data/lasi")

# Show what is built
lasi_status("~/data/lasi")
```

The fact sheet and the questionnaires are public and need no login:

```r
lasi_download_factsheet("~/docs/lasi")
lasi_download_documents("~/docs/lasi")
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

## Command line

Install the `lasi` command one time from R. The directory must be on your `PATH`:

```r
lasi::lasi_install_cli("~/.local/bin")
```

```bash
# Search. These commands need no microdata
lasi indicators hypertnsion --fuzzy
lasi explain measured_hypertension
lasi crosswalk diabetes

# Unpack and build the archives that IIPS gives you
lasi setup ~/data/lasi_dta ~/data/lasi --urls=LASI_Wave1_Stata.zip
lasi status

# Estimate from ~/data/lasi, $LASI_DATA_DIR or --data-dir
lasi estimate measured_hypertension --by age_group
lasi estimate measured_hypertension --level state --sort desc --top 10
lasi summary biomarkers bm006 --by dm003 --weighted

# Export to CSV, TSV, JSON, Parquet or DuckDB
lasi estimate measured_hypertension --level state --out hypertension.csv
```

`lasi help` gives all commands and options.

## LASI and other surveys

The crosswalk gives the comparable NFHS-1 to NFHS-5 indicators of a LASI
indicator, without the microdata:

```r
lasi_nfhs_crosswalk("measured_hypertension")
lasi_nfhs_crosswalk(comparability = "direct")
```

[bharatverse](https://bharatverse.saketlab.org) joins lasi with `nfhs1` to `nfhs5` and
the National Sample Surveys, and estimates comparable indicators from your data.

## Memory

- **Queries (`lasi_connect()`)** run lazily in DuckDB with `memory_limit = "1GB"`
  and spill to `temp_directory`.
- **Builds (`lasi_build()`)** read the files in chunks (`chunk_bytes = 1e9`) and
  stop if the estimate exceeds `max_memory = "6GB"`.

## Reference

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
