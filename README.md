# nfhs4

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-nfhs4.saketlab.org-blue)](https://nfhs4.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

Query [NFHS-4](https://rchiips.org/nfhs/nfhs4.shtml) (National Family Health Survey, Round 4) unit-level microdata from R using DuckDB and Parquet.

NFHS-4 covers 601,509 households across 36 states/UTs and 640 districts (2015-16). Raw Stata DTA files from the DHS Program are converted to Parquet with variable and value labels stored in a DuckDB metadata database. Same architecture as the nfhs5 package, with 7 tables (no fieldworker table).

## Installation

```r
# install.packages("remotes")
remotes::install_github("saketlab/nfhs4")
```

## Data setup

Download the NFHS-4 DTA files from [DHS Program](https://dhsprogram.com/data/dataset_admin/index.cfm) (free registration required), then build the Parquet backend once:

```r
library(nfhs4)

nfhs4_build(
  dta_root   = "~/data/NFHS4",       # folder containing Births/, Children/, etc.
  output_dir = "~/data/nfhs4"
)
```

This writes one Parquet file per table plus `labels.duckdb` to `output_dir`. Set the default data directory so callers can omit it:

```r
options(nfhs4.data_dir = "~/data/nfhs4")
```

## Quick start

```r
library(nfhs4)
library(dplyr)

con <- nfhs4_connect("~/data/nfhs4")

# What tables are available?
nfhs4_tables(con)

# Pull the individual recode as a lazy tbl
nfhs4_table(con, "individual")

# Search variables across all tables
nfhs4_find(con, "anemia")

# Fuzzy search (handles typos)
nfhs4_find(con, "anemea", fuzzy = TRUE)

# Use a curated analytical domain
nfhs4_domain(con, "nutrition") # lazy; aggregate before collect()

# Group by state or district
nfhs4_domain(con, "nutrition", decode = FALSE) |>
  nfhs4_by_state() |>
  summarise(pct_stunted = mean(hw5 < -200L, na.rm = TRUE) * 100, n = n()) |>
  collect()

# Browse the full codebook
nfhs4_codebook(con)

nfhs4_disconnect(con)
```

## Core concepts

Tables are the 7 NFHS-4 recodes (individual, births, children, couples, household, household_member, men). Each is a Parquet file registered as a DuckDB view, so queries run lazily until you call `collect()`.

Pre-joined views combine commonly analysed tables. Five are registered at connect time:

| View | Tables joined |
|---|---|
| `mother_child` | individual + children |
| `mother_birth` | individual + births |
| `mother_couple` | individual + couples |
| `hh_individual` | household + individual |
| `hh_member` | household + household_member |

**Domains** are curated variable sets within a view. Call `nfhs4_domains()` to list them, then `nfhs4_domain(con, "nutrition")` to get a lazy, ready-to-query tbl.

## Memory

Queries run in well under 2GB. `nfhs4_connect()` caps DuckDB with
`memory_limit = "1GB"`, gives it a `temp_directory` to spill to, and bounds
`threads`. Filters, joins, `nfhs4_domain()` and every grouped summary therefore
run in a few hundred MB regardless of table size: scanning every table and
every pre-joined view peaks at ~530 MB on the full data.

`nfhs4_build()` sizes each chunk it reads by *cells* rather than rows
(`chunk_bytes`), because the recodes vary enormously in width, and writes
Parquet through **Arrow rather than DuckDB**. DuckDB's Parquet writer allocates
per-column state outside its buffer manager, so on a wide recode it overruns
`memory_limit` no matter how the row group is sized — on NFHS-3's
4347-column recode that COPY peaked at 2.0–2.4GB versus ~0.8GB for Arrow.

Measured build peak: **~2.1 GB**, 33 min (full 7-table build). The 5265-column
`household` and 4796-column `individual` recodes are what dominate both.

Smaller row groups are the cost of the bounded writer: on this round's widest
recodes the Parquet output grows (roughly 165/203 MB -> 251/285 MB) because each row
group compresses independently. Raise `chunk_bytes` to trade memory back for
file size.

`chunk_bytes` (default `300e6`) is the knob: lower it for less memory and a
larger output file, raise it for the reverse. On the widest recode here
(`household`, 5265 columns) `100e6` roughly halves peak memory while roughly
doubling the file.

The one thing no setting can bound is a result you pull into R. `collect()`
materialises into R's heap, and `household` is 601,509 x 5265 — 3,166,944,885 cells, so
collecting it in full needs several GB. Aggregate in DuckDB, or `select()`
the columns you need first:

```r
nfhs4_table(con, "household") |> collect()                 # several GB
nfhs4_table(con, "household") |> nfhs4_by_state() |>
  dplyr::summarise(n = dplyr::n()) |> collect()     # a few hundred MB
```

