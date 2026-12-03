#' nfhs4: Query NFHS-4 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a light, memory-safe interface to NFHS-4 (2015-16) unit-level
#' microdata. [nfhs4_harmonize()] gives rows that the `bharatversh` package
#' pools with the other NFHS rounds.
#'
#' **Usual workflow:**
#'
#' ```r
#' # 1. One time only: download and build the Parquet files and labels.duckdb
#' nfhs4_setup(dta_dir = "~/data/nfhs4_dta", output_dir = "~/data/nfhs4")
#'
#' # Or build from Stata DTA files you already downloaded:
#' nfhs4_build(dta_root = "~/data/NFHS4", output_dir = "~/data/nfhs4")
#'
#' # 2. In each session: connect
#' con <- nfhs4_connect("~/data/nfhs4")
#'
#' # 3. Search variables, inspect domains, and run survey-weighted estimates
#' nfhs4_find(con, "stunting")
#' nfhs4_domain_info()
#' nfhs4_questions("drinking water")
#'
#' # 4. Disconnect
#' nfhs4_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

# Column names for NSE contexts (dplyr::select, dplyr::rename, and more)
utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "populated", "v024_label", "pct", "n", "value"
))
