.add_join_hint_col <- function(res) {
  res$join_hint <- vapply(res$table, function(tbl_name) {
    hints <- Filter(function(v) {
      spec <- NFHS4_JOINS[[v]]
      tbl_name %in% c(spec$left, spec$right)
    }, NFHS4_VIEW_NAMES)
    if (length(hints) == 0) tbl_name else paste(hints, collapse = ", ")
  }, character(1))
  res
}


.find_fuzzy <- function(con, keyword, table = NULL, threshold = 0.75,
                        include_empty = FALSE) {
  table_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  params <- if (!is.null(table)) list(keyword, keyword, table) else list(keyword, keyword)

  q <- sprintf(
    "SELECT * FROM (
       SELECT table_name AS \"table\", variable, variable_label,
              GREATEST(
                jaro_winkler_similarity(lower(variable_label), lower(?)),
                jaro_winkler_similarity(lower(variable),       lower(?))
              ) AS similarity
       FROM labels.meta_variable_labels
       %s%s
     ) WHERE similarity >= %.2f
     ORDER BY similarity DESC, \"table\", variable",
    table_filter,
    if (include_empty) "" else paste0(if (nzchar(table_filter)) " AND " else "WHERE ", NA_SLOT_SQL),
    threshold
  )

  res <- tryCatch(
    tibble::as_tibble(DBI::dbGetQuery(con, q, params = params)),
    error = function(e) {
      cli::cli_warn("labels.duckdb not available - run nfhs4_build() first.")
      tibble::tibble(
        table = character(), variable = character(),
        variable_label = character(), similarity = numeric()
      )
    }
  )

  res <- .add_join_hint_col(res)
  res[, c("variable", "table", "variable_label", "similarity", "join_hint")]
}


.resolve_view <- function(con, variables) {
  if (length(variables) == 0) {
    return(NULL)
  }

  vars_lower <- unique(tolower(variables))
  n_vars <- length(vars_lower)
  placeholders <- paste(rep("?", n_vars), collapse = ", ")

  q <- sprintf(
    "SELECT variable, table_name
     FROM labels.meta_variable_labels
     WHERE variable IN (%s)", placeholders
  )
  rows <- tryCatch(
    DBI::dbGetQuery(con, q, params = as.list(vars_lower)),
    error = function(e) NULL
  )
  if (is.null(rows) || nrow(rows) == 0) {
    return(NULL)
  }

  var_tables <- split(rows$table_name, rows$variable)

  common <- Reduce(intersect, var_tables)
  if (length(common) >= 1) {
    return(common[1])
  }

  for (view_name in NFHS4_VIEW_NAMES) {
    spec <- NFHS4_JOINS[[view_name]]
    covers <- c(spec$left, spec$right)
    if (all(vapply(var_tables, function(tbls) any(tbls %in% covers), logical(1)))) {
      return(view_name)
    }
  }
  NULL
}


#' Search for variables by keyword
#'
#' Searches variable labels and names, reporting each hit's table and the
#' pre-joined view that covers it (`join_hint`). Prints a domain tip when the
#' keyword matches a known topic.
#'
#' @param con Connection from [nfhs4_connect()].
#' @param keyword Case-insensitive string to search.
#' @param table Table name to restrict the search.
#' @param fuzzy Match by Jaro-Winkler similarity instead of substring, so
#'   `"anemea"` still finds `"anemia level"`. Adds a `similarity` column and
#'   sorts by it.
#' @param fuzzy_threshold Minimum similarity to return (0-1). Default `0.75`.
#' @param include_empty Include DHS recode slots India did not field
#'   (labels beginning `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `variable`, `table`, `variable_label`,
#'   `join_hint` (plus `similarity` when `fuzzy = TRUE`).
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' nfhs4_find(con, "anemia")
#' nfhs4_find(con, "anemea", fuzzy = TRUE) # typo still works
#' nfhs4_find(con, "stuntng", fuzzy = TRUE)
#' }
nfhs4_find <- function(con, keyword, table = NULL,
                       fuzzy = FALSE, fuzzy_threshold = 0.75,
                       include_empty = FALSE) {
  if (fuzzy) {
    return(.find_fuzzy(con, keyword, table, fuzzy_threshold, include_empty))
  }

  res <- tryCatch(
    nfhs4_search_vars(con, keyword, table = table, include_empty = include_empty),
    error = function(e) {
      cli::cli_warn("labels.duckdb not available - run nfhs4_build() first.")
      tibble::tibble(table_name = character(), variable = character(), variable_label = character())
    }
  )
  res <- dplyr::rename(res, table = table_name)

  res <- .add_join_hint_col(res)
  res <- res[, c("variable", "table", "variable_label", "join_hint")]

  if (!include_empty) {
    all_hits <- nfhs4_search_vars(con, keyword, table = table, include_empty = TRUE)
    .warn_hidden(nrow(all_hits) - nrow(res), "nfhs4_find")
  }

  matched_domains <- names(NFHS4_DOMAINS)[vapply(names(NFHS4_DOMAINS), function(d) {
    grepl(keyword, d, ignore.case = TRUE)
  }, logical(1))]
  if (length(matched_domains) == 0) {
    for (d in names(NFHS4_DOMAINS)) {
      if (grepl(keyword, paste(NFHS4_DOMAINS[[d]]$vars, collapse = " "), ignore.case = TRUE)) {
        matched_domains <- d
        break
      }
    }
  }
  if (length(matched_domains) > 0) {
    cli::cli_alert_info(
      "Tip: try {.code nfhs4_domain(con, {.val {matched_domains[1]}})} for a ready-to-analyse tbl."
    )
  }

  res
}


#' Cross-table lazy tbl from variable names
#'
#' Looks up which tables the requested variables live in, picks the pre-joined
#' view covering them, and selects those columns.
#'
#' @param con Connection from [nfhs4_connect()].
#' @param variables Character vector of variable names (case-insensitive).
#' @param extra_vars Variables always selected, whatever the lookup returns.
#'
#' @return Lazy `tbl_dbi` selecting the requested columns.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#'
#' # Child stunting + mother anemia, auto-joined via mother_child
#' nfhs4_cross(con, c("hw5", "v457")) |>
#'   dplyr::filter(!is.na(hw5), !is.na(v457)) |>
#'   dplyr::collect()
#'
#' # Add state + residence to the same query
#' nfhs4_cross(con, c("hw5", "v457", "v024", "v025")) |>
#'   dplyr::collect()
#' }
nfhs4_cross <- function(con, variables, extra_vars = c("caseid", "v024", "v025")) {
  all_vars <- unique(c(extra_vars, tolower(variables)))
  view_name <- .resolve_view(con, variables)

  if (is.null(view_name)) {
    cli::cli_abort(c(
      "x" = "Could not find a single view or table covering all variables: {.val {variables}}",
      "i" = "Use {.fn nfhs4_find} to check which tables those variables live in."
    ))
  }

  lazy <- dplyr::tbl(con, view_name)

  available_cols <- colnames(lazy)
  select_cols <- all_vars[all_vars %in% available_cols]
  missing <- all_vars[!all_vars %in% available_cols]
  if (length(missing) > 0) {
    cli::cli_warn("Variables not found in view {.val {view_name}}: {.val {missing}}")
  }

  dplyr::select(lazy, dplyr::all_of(select_cols))
}
