#' Build NFHS-4 Parquet files and labels database from Stata DTA sources
#'
#' Reads each DTA file with `haven::read_dta()`, writes a Parquet file per
#' table via `arrow::write_parquet()`, and stores all variable/value labels in
#' a small `labels.duckdb`.
#'
#' @param dta_root Path to the NFHS-4 data root directory (the folder that
#'   contains `Births/`, `Children/`, etc.).
#' @param output_dir Directory where Parquet files and `labels.duckdb` will be
#'   written. Created if it does not exist.
#' @param compression Parquet compression codec. `"zstd"` gives the best ratio;
#'   `"snappy"` is faster to read. Default `"zstd"`.
#' @param tables Character vector of table names to build. Defaults to all 7.
#'
#' @return Invisibly returns `output_dir`.
#' @export
#'
#' @examples
#' \donttest{
#' nfhs4_build(
#'   dta_root   = "/path/to/NFHS4",
#'   output_dir = "~/data/nfhs4"
#' )
#' }
nfhs4_build <- function(
  dta_root,
  output_dir,
  compression = "zstd",
  tables = c(
    "births", "children", "couples",
    "household", "household_member", "individual", "men"
  )
) {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))

  dta_files <- list(
    births           = file.path(dta_root, "Births", "IABR74FL.DTA"),
    children         = file.path(dta_root, "Children", "IAKR74FL.DTA"),
    couples          = file.path(dta_root, "Couples", "IACR74FL.DTA"),
    household        = file.path(dta_root, "Household", "IAHR74FL.DTA"),
    household_member = file.path(dta_root, "HouseholdMember", "IAPR74FL.DTA"),
    individual       = file.path(dta_root, "Individual", "IAIR74FL.DTA"),
    men              = file.path(dta_root, "Men", "IAMR74FL.DTA")
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  labels_db <- file.path(output_dir, "labels.duckdb")

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_variable_labels (
      table_name    VARCHAR,
      variable      VARCHAR,
      variable_label VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_value_labels (
      table_name VARCHAR,
      variable   VARCHAR,
      value      DOUBLE,
      label      VARCHAR
    )
  ")

  for (tbl in tables) {
    path <- dta_files[[tbl]]
    out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
    cli::cli_progress_step("Reading {tbl} from {basename(path)}")

    df <- tryCatch(
      haven::read_dta(path),
      error = function(e) {
        cli::cli_warn("Skipping {tbl}: {e$message}")
        NULL
      }
    )
    if (is.null(df)) next

    lower_names <- tolower(names(df))

    var_labels <- tibble::tibble(
      table_name = tbl,
      variable = lower_names,
      variable_label = vapply(df, function(col) {
        lbl <- attr(col, "label")
        if (is.null(lbl)) "" else as.character(lbl)
      }, character(1))
    )
    DBI::dbAppendTable(con, "meta_variable_labels", var_labels)

    val_rows <- dplyr::bind_rows(lapply(seq_along(df), function(i) {
      lbls <- attr(df[[i]], "labels")
      if (is.null(lbls) || length(lbls) == 0) {
        return(NULL)
      }
      tibble::tibble(
        table_name = tbl,
        variable   = lower_names[[i]],
        value      = as.double(lbls),
        label      = names(lbls)
      )
    }))
    if (nrow(val_rows) > 0) {
      DBI::dbAppendTable(con, "meta_value_labels", val_rows)
    }

    names(df) <- lower_names
    df <- haven::zap_label(haven::zap_labels(df))

    cli::cli_progress_step("Writing {tbl}.parquet ({nrow(df)} rows, {ncol(df)} cols)")
    arrow::write_parquet(df, out_parquet, compression = compression)
    cli::cli_progress_done()
    rm(df)
    gc(verbose = FALSE)
  }

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_var_labels ON meta_variable_labels(variable, table_name)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_val_labels ON meta_value_labels(variable, table_name)")

  cli::cli_alert_success("Done. Output in {output_dir}")
  invisible(output_dir)
}
