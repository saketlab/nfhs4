# nfhs4 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs4 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs4/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs4/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs4.saketlab.org-blue)](https://nfhs4.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs4 is an R package for analysis of the unit-level data of the fourth
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-355.cfm)
of India (NFHS-4, 2015-16). The survey covers all 29 states, 7 union territories and 640 districts.
The package finds variables, decodes value labels, sets up the survey design,
reproduces the official NFHS-4 Fact Sheet, and maps results by state. Builds and
analyses run on a laptop with 8 GB of RAM.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs4")
```

## Get the data

The DHS Program gives NFHS-4 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 2015-16 datasets. Then download and build in one step:

```r
library(nfhs4)

# One time: save the DHS login. nfhs1 to nfhs5 share it
setup_dhsrc()

# Download the Stata files, then build the Parquet files and labels.duckdb
nfhs4_setup("~/data/nfhs4_dta", "~/data/nfhs4")

# Or build from Stata files that you already have
nfhs4_build(dta_root = "~/data/NFHS4", output_dir = "~/data/nfhs4")

# Show what is built
nfhs4_status("~/data/nfhs4")
```

The questionnaires and the fact sheet are public. They need no login:

```r
nfhs4_download_questionnaires("~/docs/nfhs4")
nfhs4_download_factsheet("~/docs/nfhs4")
```

## Quickstart

Women with secondary or higher education by state, with survey weights, 95%
confidence intervals and a map:

```r
library(nfhs4)
library(dplyr)

con <- nfhs4_connect("~/data/nfhs4")

options(survey.lonely.psu = "adjust")
design <- nfhs4_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2)) |>
  nfhs4_svydesign()

by_state <- nfhs4_svyby(design, ~secondary_plus, ~v024) |>
  nfhs4_decode(con, v024, table = "individual")

nfhs4_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs4_plot_map(by_state, secondary_plus, name = "% secondary+")

nfhs4_disconnect(con)
```

## Find variables and indicators

```r
nfhs4_find(con, "education")                       # variable names and labels
nfhs4_find(con, "eduction", fuzzy = TRUE)          # accepts misspellings
nfhs4_questions("drinking water")                  # full questionnaire wording
nfhs4_domain_info()                                # ready-made sets of variables
nfhs4_factsheet_indicators(search = "stunting")    # fact sheet indicators
nfhs4_explain("stunting")                          # definition of an indicator
```

## Command line

Install the `nfhs4` command one time from R. The directory must be on your `PATH`:

```r
nfhs4::nfhs4_install_cli("~/.local/bin")
```

```bash
# Search. These commands need no microdata
nfhs4 indicators stuntng --fuzzy
nfhs4 explain stunting
nfhs4 questions "drinking water" --limit 5

# Download and build
nfhs4 setup ~/data/nfhs4_dta ~/data/nfhs4
nfhs4 status

# Estimate from ~/data/nfhs4, $NFHS4_DATA_DIR or --data-dir
nfhs4 estimate stunting --sort desc --top 10
nfhs4 estimate stunting --level district --state Bihar --top 10
nfhs4 fertility --by state --tfr-only --sort desc --top 10
nfhs4 mortality --by residence --measure IMR,U5MR

# Export to CSV, TSV, JSON, Parquet or DuckDB
nfhs4 estimate stunting --out stunting_states.csv
```

`nfhs4 help` gives all commands and options.

## Other rounds and surveys

[bharatverse](https://bharatverse.saketlab.org) joins nfhs4 with `nfhs1`, `nfhs2`, `nfhs3` and `nfhs5`,
the Longitudinal Ageing Study in India and the National Sample Surveys. It tells you which
indicators are comparable. It also pools the NFHS rounds on common state borders:

```r
library(bharatverse)

cons <- connect_nfhs(base_dir = "~/data")
compare_nfhs(cons, indicators = "stunting")

pooled <- pool_nfhs(cons, "nutrition", era = "nfhs1")
nfhs4_svyby(nfhs4_svydesign(pooled), ~stunted, ~round)
disconnect_nfhs(cons)
```

## Memory

- **Queries (`nfhs4_connect()`)** run lazily in DuckDB with
  `memory_limit = "1GB"` and spill to `temp_directory`. Results stay in DuckDB
  until you call `collect()`.
- **Builds (`nfhs4_build()`)** read the Stata files in chunks
  (`chunk_bytes = 1e9`) and stop if the estimate exceeds `max_memory = "6GB"`.

## Learn more

- `vignette("getting-started")`: the sample design and survey weights.
- `vignette("data-preparation")`: download and build the data.
- `vignette("reproducing-factsheets")`: reproduce the official fact sheet.
