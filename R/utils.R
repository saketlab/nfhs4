.sql_str <- function(x) gsub("'", "''", x, fixed = TRUE)


.check_count <- function(x, arg, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  if (length(x) != 1L || is.na(x) || x < 1) {
    cli::cli_abort("{.arg {arg}} must be a positive integer{if (allow_null) ' or NULL' else ''}.")
  }
  as.integer(x)
}


.parse_bytes <- function(memory_limit) {
  unit <- sub("^[0-9.]+", "", memory_limit)
  as.numeric(sub("(KB|MB|GB|TB)$", "", memory_limit)) *
    c(KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12)[[unit]]
}


.check_memory_limit <- function(memory_limit) {
  if (length(memory_limit) != 1L || is.na(memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit <- toupper(memory_limit)
  if (!grepl("^[0-9.]+(KB|MB|GB|TB)$", memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must look like {.val 512MB} or {.val 1GB}.")
  }
  memory_limit
}


.duckdb_tune <- function(con, memory_limit, temp_directory, threads) {
  dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, sprintf("SET memory_limit = '%s'", memory_limit))
  DBI::dbExecute(con, sprintf(
    "SET temp_directory = '%s'", .sql_str(normalizePath(temp_directory))
  ))
  if (!is.null(threads)) {
    DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  }
  invisible(con)
}


.rows_per_chunk <- function(n_cols, chunk_size, chunk_bytes) {
  max(1000L, min(chunk_size, as.integer(chunk_bytes / (max(n_cols, 1L) * 8))))
}


#' Extract calendar year from a DHS century-month code
#'
#' DHS stores dates as "century-month codes" (CMC): months elapsed since
#' January 1900. Example CMC variables: `v508` (first cohabitation), `v509`
#' (marriage), `b3` (child's date of birth).
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of calendar years.
#' @export
#'
#' @examples
#' nfhs4_cmc_year(1404) # => 2016
#' nfhs4_cmc_year(NA) # => NA
nfhs4_cmc_year <- function(cmc) {
  1900L + as.integer((cmc - 1L) %/% 12L)
}


#' Extract calendar month from a DHS century-month code
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return Integer vector of months (1 = January, 12 = December).
#' @export
#'
#' @examples
#' nfhs4_cmc_month(1404) # => 12 (December)
#' nfhs4_cmc_month(1405) # => 1  (January)
nfhs4_cmc_month <- function(cmc) {
  ((as.integer(cmc) - 1L) %% 12L) + 1L
}


#' Convert a DHS century-month code to a Date
#'
#' @param cmc Integer or numeric vector of CMC values.
#' @return `Date` vector, set to the first of each month.
#' @export
#'
#' @examples
#' nfhs4_cmc_date(1404) # => "2016-12-01"
nfhs4_cmc_date <- function(cmc) {
  as.Date(paste(nfhs4_cmc_year(cmc), nfhs4_cmc_month(cmc), "01", sep = "-"))
}


#' Group a tbl by state
#'
#' Adds `v024` to the grouping of a lazy or in-memory tbl. Call
#' `nfhs4_decode(con, v024, table = "individual")` after `collect()` to add
#' state name labels.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `v024` added to the grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' nfhs4_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs4_by_state() |>
#'   dplyr::summarise(
#'     pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs4_decode(con, v024, table = "individual")
#' }
nfhs4_by_state <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024"))))
}


#' Group a tbl by district (within state)
#'
#' Adds `v024` and `sdistri` to the grouping. `sdistri` values are district
#' codes in NFHS-4 (note: NFHS-5 uses `sdist`).
#'
#' After `collect()`, decode both:
#' ```r
#' |> nfhs4_decode(con, v024,    table = "individual")
#' |> nfhs4_decode(con, sdistri, table = "individual")
#' ```
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `v024` and `sdistri` added to the grouping.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' nfhs4_domain(con, "education", decode = FALSE) |>
#'   nfhs4_by_district() |>
#'   dplyr::summarise(
#'     mean_schooling = mean(v133, na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect() |>
#'   nfhs4_decode(con, v024, table = "individual") |>
#'   nfhs4_decode(con, sdistri, table = "individual")
#' }
nfhs4_by_district <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "v024", "sdistri"))))
}


#' Tabulate child gender sequences by parity
#'
#' Collapses each mother's birth history, ordered by `bord`, into a string of
#' `"M"`/`"F"` (so `"MMF"` is two boys then a girl), then counts those strings
#' within parity groups.
#'
#' @param con Connection from [nfhs4_connect()].
#' @param by `NULL` (national), `"state"`, or `"district"`. Use
#'   [nfhs4_decode()] afterwards to add label columns.
#' @param max_parity Drop longer sequences. Default `8`; `Inf` keeps all.
#'
#' @return Tibble with columns `parity`, `sequence`, `n` (plus `v024`/`sdistri`
#'   when `by` is set). Sorted by parity, then descending count.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#'
#' # National gender sequences - all parities
#' nfhs4_birth_sequences(con)
#'
#' # Parity-2 only: MM vs MF vs FM vs FF
#' nfhs4_birth_sequences(con) |>
#'   dplyr::filter(parity == 2)
#'
#' # State breakdown for parity 1 and 2
#' nfhs4_birth_sequences(con, by = "state") |>
#'   dplyr::filter(parity <= 2) |>
#'   nfhs4_decode(con, v024, table = "individual")
#' }
nfhs4_birth_sequences <- function(con, by = NULL, max_parity = 8L) {
  if (!is.null(by)) by <- match.arg(by, c("state", "district"))

  births <- nfhs4_table(con, "births") |>
    dplyr::filter(!is.na(.data$b4)) |>
    dplyr::mutate(sex = dplyr::if_else(.data$b4 == 1L, "M", "F")) |>
    dplyr::select("caseid", "bord", "sex")

  geo_cols <- switch(by %||% "none",
    state    = "v024",
    district = c("v024", "sdistri"),
    "none"   = character(0)
  )
  if (length(geo_cols) > 0) {
    geo <- nfhs4_table(con, "individual") |>
      dplyr::select(dplyr::all_of(c("caseid", geo_cols)))
    births <- dplyr::left_join(births, geo, by = "caseid")
  }

  mother_group <- c(geo_cols, "caseid")

  seqs <- births |>
    dplyr::group_by(dplyr::across(dplyr::all_of(mother_group))) |>
    dplyr::summarise(
      parity   = dplyr::n(),
      sequence = dplyr::sql("STRING_AGG(sex, '' ORDER BY bord)"),
      .groups  = "drop"
    )

  if (is.finite(max_parity)) {
    seqs <- dplyr::filter(seqs, .data$parity <= max_parity)
  }

  count_group <- c(geo_cols, "parity", "sequence")

  seqs |>
    dplyr::group_by(dplyr::across(dplyr::all_of(count_group))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(.data$parity, dplyr::desc(.data$n)) |>
    dplyr::collect()
}
