#' Connect to the NFHS-4 data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view, then attaches `labels.duckdb` as a read-only schema named `labels`.
#'
#' @param data_dir Directory containing `*.parquet` files and `labels.duckdb`.
#'   Settable globally via `options(nfhs4.data_dir = "...")`.
#' @param read_only Passed to `DBI::dbConnect()`. Default `TRUE`.
#' @param memory_limit DuckDB memory cap. Default `"1GB"`, leaving headroom for
#'   R and Arrow within a 2 GB process budget.
#' @param temp_directory Spill directory used once `memory_limit` is reached.
#'   Without a writable one DuckDB aborts rather than spilling.
#' @param threads DuckDB thread count, or `NULL` for its default. Each thread
#'   holds its own row-group buffer, and the recodes are wide, so `4` bounds
#'   peak memory on many-core machines.
#'
#' @return A `DBIConnection` object. Pass to all other `nfhs4_*` functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' nfhs4_table(con, "individual")
#' nfhs4_disconnect(con)
#' }
nfhs4_connect <- function(data_dir = getOption("nfhs4.data_dir"), read_only = TRUE,
                          memory_limit = "1GB",
                          temp_directory = file.path(tempdir(), "nfhs4-duckdb"),
                          threads = 4L) {
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs4.data_dir = '/path/to/nfhs4')}"
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(parquet_files) == 0) {
    cli::cli_abort("No .parquet files found in {data_dir}. Run {.fn nfhs4_build} first.")
  }

  memory_limit <- .check_memory_limit(memory_limit)
  threads <- .check_count(threads, "threads", allow_null = TRUE)

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", read_only = read_only)
  .duckdb_tune(con, memory_limit, temp_directory, threads)

  tbl_names <- character(length(parquet_files))
  for (i in seq_along(parquet_files)) {
    tbl_names[[i]] <- tools::file_path_sans_ext(basename(parquet_files[[i]]))

    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]), .sql_str(parquet_files[[i]])
    ))
  }

  labels_db <- file.path(data_dir, "labels.duckdb")
  tryCatch(
    DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", .sql_str(labels_db))),
    error = function(e) {
      cli::cli_warn(
        "Could not attach labels.duckdb. Label functions will not work. {conditionMessage(e)}"
      )
    }
  )

  .register_views(con)
  .register_cmc_macros(con)

  attr(con, "nfhs4_data_dir") <- data_dir
  attr(con, "nfhs4_partition") <- .nfhs4_partition_tbls(con)
  cli::cli_alert_success(
    "Connected. {length(parquet_files)} table(s): {paste(tbl_names, collapse = ', ')}"
  )
  con
}

.register_cmc_macros <- function(con) {
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_year(cmc) AS
     1900 + CAST(FLOOR((cmc - 1) / 12) AS INTEGER)"
  )
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_month(cmc) AS
     CAST(((CAST(cmc AS INTEGER) - 1) % 12) + 1 AS INTEGER)"
  )
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE MACRO cmc_date(cmc) AS
     MAKE_DATE(cmc_year(cmc), cmc_month(cmc), 1)"
  )
}

#' Disconnect from NFHS-4
#'
#' @param con Connection returned by [nfhs4_connect()].
#' @return Invisibly `NULL`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' nfhs4_disconnect(con)
#' }
nfhs4_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}
