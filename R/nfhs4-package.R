#' nfhs4: Query NFHS-4 microdata via DuckDB and Parquet
#'
#' @description
#' Provides a lightweight interface to NFHS-4 unit-level microdata.
#'
#' **Typical workflow:**
#'
#' ```r
#' # 1. One-time: convert DTA files to Parquet + labels.duckdb
#' nfhs4_build(
#'   dta_root   = "/path/to/NFHS4",   # contains Births/, Individual/, etc.
#'   output_dir = "~/data/nfhs4"
#' )
#'
#' # 2. Every session: connect
#' con <- nfhs4_connect("~/data/nfhs4")
#'
#' # 3. Query lazily with dplyr
#' library(dplyr)
#' nfhs4_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106, v190) |>
#'   collect()
#'
#' # 4. Look up variable meanings
#' nfhs4_search_vars(con, "wealth")
#' nfhs4_var_label(con, "v190")
#' nfhs4_val_labels(con, "v190", as_vector = TRUE)
#'
#' # 5. Decode coded columns after collect()
#' df |> nfhs4_decode(con, v190, table = "individual")
#'
#' # 6. Disconnect
#' nfhs4_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "state_join", "table_name", "variable", "variable_label", "topic",
  "caseid", "v024", "sdistri", "v025", "bord", "sex", "b4",
  "parity", "sequence", "n", "similarity", "value", "label"
))
