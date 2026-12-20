#' NFHS-4 fact sheet indicators available in nfhs4_factsheet()
#'
#' Lists the harmonized indicators that [nfhs4_factsheet()] calculates for
#' NFHS-4 (2015-16). Indicator `name` and `topic` values match
#' `nfhs5_factsheet_indicators()`. Thus, the `bharatverse` package can
#' compare them across rounds. Fertility and child mortality rates come from
#' [nfhs4_fertility()] and [nfhs4_child_mortality()].
#'
#' @param topic Optional topic name (case-insensitive) to filter by, for
#'   example `"Family planning"` or `"Child feeding and nutrition"`. Default `NULL` returns
#'   all topics.
#' @param search Optional keyword (case-insensitive) to search in `name`,
#'   `topic`, and `label`. Default `NULL` returns all indicators.
#' @param fuzzy If `TRUE`, `search` also matches typos and spelling variants
#'   (such as `"anemia"` for `"anaemia"`, or `"measels"` for `"measles"`).
#'   The result has a `similarity` column, and the rows are sorted by it
#'   from high to low.
#' @param fuzzy_threshold Minimum similarity score to return when `fuzzy = TRUE`
#'   (between 0 and 1). Default `0.75`.
#' @return A tibble with `indicator`, `name`, `topic`, `label`, `recode`,
#'   `status`, and `note` (plus `similarity` when `fuzzy = TRUE` and `search` is
#'   given).
#' @export
#' @seealso [nfhs4_factsheet()], [nfhs4_explain()]
#'
#' @examples
#' nfhs4_factsheet_indicators()
#' nfhs4_factsheet_indicators(search = "stunting")
#' nfhs4_factsheet_indicators(search = "anemia", fuzzy = TRUE)
nfhs4_factsheet_indicators <- function(topic = NULL, search = NULL,
                                       fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .check_fuzzy(fuzzy)
  .check_fuzzy_threshold(fuzzy_threshold)
  defs <- .nfhs4_fs_defs()
  meta <- .nfhs4_fs_meta()
  meta <- meta[meta$indicator %in% as.numeric(names(defs)), ]
  out <- tibble::tibble(
    indicator = as.integer(meta$indicator), name = meta$name, topic = meta$topic, label = meta$label,
    recode = unname(vapply(defs[as.character(meta$indicator)], `[[`, character(1), "recode")),
    status = meta$status, note = meta$note
  )
  if (!is.null(topic)) {
    .check_scalar_string(topic, "topic")
    topics <- unique(out$topic)
    hit <- tolower(topics) == tolower(topic)
    if (!any(hit)) {
      cli::cli_abort(c(
        "x" = "Unknown topic {.val {topic}}.",
        "i" = "Available topics: {.val {topics}}"
      ))
    }
    out <- out[tolower(out$topic) == tolower(topic), , drop = FALSE]
  }
  if (!is.null(search)) {
    .check_scalar_string(search, "search")
    if (isTRUE(fuzzy)) {
      sim <- .nfhs4_fs_fuzzy_score(search, out$name, out$label, out$topic)
      keep <- which(sim >= fuzzy_threshold)
      out <- out[keep, , drop = FALSE]
      out$similarity <- sim[keep]
      out <- out[order(-out$similarity, out$indicator), , drop = FALSE]
    } else {
      hay <- paste(out$name, out$topic, out$label)
      out <- out[grepl(tolower(search), tolower(hay), fixed = TRUE), , drop = FALSE]
    }
  }
  out
}


#' Calculate harmonized NFHS-4 fact sheet indicators
#'
#' Calculates survey-weighted fact sheet indicators for NFHS-4 (2015-16)
#' in DuckDB, returning total, urban, and rural estimates for India and every
#' state (or district when level = "district").
#'
#' @param con Connection from [nfhs4_connect()].
#' @param level `"state"` (India and each state) or `"district"` (NFHS-4 only).
#' @param indicators Indicator names (such as `"stunting"`) or numbers, or
#'   `NULL` for all of [nfhs4_factsheet_indicators()].
#' @param topic Optional topic name (case-insensitive) from
#'   [nfhs4_factsheet_indicators()]. Ignored if `indicators` is given.
#' @return A tibble with `indicator`, `name`, `topic`, `label`, `v024`
#'   (`NA` for India), `sdistri` (district level only),
#'   `residence` (`"total"`, `"urban"`, `"rural"`), `value`, and `n`.
#' @export
#' @seealso [nfhs4_factsheet_indicators()], [nfhs4_explain()]
#'
#' @examplesIf !is.null(getOption("nfhs4.data_dir"))
#' con <- nfhs4_connect()
#' nfhs4_factsheet(con, indicators = c("stunting", "contraception_modern"))
#' nfhs4_disconnect(con)
nfhs4_factsheet <- function(con, level = c("state", "district"), indicators = NULL, topic = NULL) {
  level <- match.arg(level)

  if (is.null(indicators) && !is.null(topic)) {
    indicators <- nfhs4_factsheet_indicators(topic = topic)$indicator
  }
  defs <- .nfhs4_fs_select(indicators)
  .nfhs4_check_con(con)
  tables <- vapply(defs, function(d) .NFHS4_FS_RECODES[[d$recode]][["table"]], character(1))
  res <- dplyr::bind_rows(lapply(split(defs, tables), .nfhs4_fs_compute, con = con, level = level))
  res$name <- .nfhs4_fs_lookup(res$indicator, "name")
  res$topic <- .nfhs4_fs_lookup(res$indicator, "topic")
  res$label <- .nfhs4_fs_lookup(res$indicator, "label")
  tibble::as_tibble(dplyr::relocate(res, "indicator", "name", "topic", "label"))
}


.nfhs4_fs_compute <- function(defs, con, level) {
  recodes <- unique(vapply(defs, `[[`, character(1), "recode"))
  r <- .NFHS4_FS_RECODES[[recodes[[1]]]]
  table <- r[["table"]]
  src_tbl <- .nfhs4_fs_source(con, table)
  avail <- colnames(src_tbl)
  area <- if (level == "state") "v024" else "sdistri"
  keys <- c(if (level == "district") "v024", area, "res")
  src <- dbplyr::sql_render(src_tbl, con)
  sql <- .nfhs4_fs_sql(defs, con, level, keys, src, avail)
  cells <- DBI::dbGetQuery(con, sql)

  estimate <- function(prefix, by) {
    cols <- grep(paste0("^", prefix, "(num|den|n)_"), names(cells), value = TRUE)
    agg <- dplyr::summarise(cells, dplyr::across(dplyr::all_of(cols), sum), .by = dplyr::all_of(by))
    dplyr::bind_rows(lapply(defs, function(d) {
      id <- as.character(d$id)
      out <- agg[by]
      out$indicator <- as.integer(d$id)
      out$value <- .NFHS4_FS_SCALE[[d$type]] * agg[[paste0(prefix, "num_", id)]] / agg[[paste0(prefix, "den_", id)]]
      out$n <- as.integer(agg[[paste0(prefix, "n_", id)]])
      out[out$n > 0, , drop = FALSE]
    }))
  }
  total <- function(d) dplyr::mutate(d, residence = "total")
  by_res <- function(d) {
    d$residence <- ifelse(d$res == 1, "urban", "rural")
    d$res <- NULL
    d
  }

  out <- list(total(estimate("a", setdiff(keys, "res"))), by_res(estimate("a", keys)))
  if (level == "state") {
    out <- c(list(total(estimate("n", character())), by_res(estimate("n", "res"))), out)
  }
  out <- dplyr::bind_rows(out)
  cols <- c("indicator", "v024", if (level == "district") "sdistri", "residence", "value", "n")
  out[, cols]
}


.nfhs4_fs_sql <- function(defs, con, level, keys, src, avail) {
  recodes <- unique(vapply(defs, `[[`, character(1), "recode"))
  r <- .NFHS4_FS_RECODES[[recodes[[1]]]]
  in_pop <- function(d, e) rlang::expr(ifelse(!!d$pop, as.integer(!!e), NA))
  national <- lapply(defs, function(d) in_pop(d, d$value))
  names(national) <- sprintf("n%s", names(defs))

  weights <- list()
  for (rc in recodes) {
    rc_spec <- .NFHS4_FS_RECODES[[rc]]
    w_col <- rc_spec[["w"]]
    ws_col <- if (rc_spec[["ws"]] %in% avail) rc_spec[["ws"]] else w_col
    weights[[paste0("w_", rc)]] <- rlang::expr(!!rlang::sym(w_col) / !!.NFHS4_WT_SCALE)
    weights[[paste0("ws_", rc)]] <- rlang::expr(!!rlang::sym(ws_col) / !!.NFHS4_WT_SCALE)
  }

  stats <- list()
  for (id in names(defs)) {
    d <- defs[[id]]
    v <- rlang::sym(paste0("n", id))
    # a uses the state weight, n the national weight; districts only need a
    for (k in c("a", if (level == "state") "n")) {
      w <- rlang::sym(paste0(c(a = "ws", n = "w")[[k]], "_", d$recode))
      nd <- .nfhs4_fs_num_den(v, w, d$type)
      stats[[paste0(k, "num_", id)]] <- nd$num
      stats[[paste0(k, "den_", id)]] <- nd$den
      stats[[paste0(k, "n_", id)]] <- rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0L, 1L), na.rm = TRUE))
    }
  }
  geo <- c(v024 = r[["st"]], sdistri = if (level == "district") r[["dist"]], res = r[["res"]])
  cols <- c(rlang::syms(geo), weights, national)
  sel <- function(exprs) {
    paste(dbplyr::translate_sql_(unname(exprs), con, window = FALSE), "AS",
      DBI::dbQuoteIdentifier(con, names(exprs)),
      collapse = ",\n"
    )
  }
  sprintf(
    "SELECT %1$s, %2$s FROM (SELECT %3$s FROM (%4$s) src) q GROUP BY %1$s",
    paste(keys, collapse = ", "), sel(stats), sel(cols), src
  )
}

.nfhs4_fs_source <- function(con, table) {
  if (identical(table, "men_measured")) {
    men_avail <- .nfhs4_fields(con, "men")
    w_cols <- intersect(unique(unname(.NFHS4_FS_RECODES$menb[c("w", "ws")])), men_avail)
    men <- nfhs4_table(con, "men") |>
      dplyr::transmute(
        hv001 = .data$mv001, hv002 = .data$mv002, hvidx = .data$mv003,
        !!!rlang::syms(w_cols), .data$mv012
      )
    return(dplyr::inner_join(nfhs4_table(con, "household_member"), men, by = c("hv001", "hv002", "hvidx")))
  }
  nfhs4_table(con, table)
}
