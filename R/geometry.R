# one download per GeoJSON per session
.nfhs4_geo_cache <- new.env(parent = emptyenv())

.warn_if_dup <- function(x, message) {
  if (anyDuplicated(x)) cli::cli_warn(message)
}

.nfhs4_geo_paths <- function(bharatviz_dir = NULL, data_dir = NULL) {
  if (!is.null(data_dir)) {
    dd <- normalizePath(data_dir, mustWork = TRUE)
    return(list(
      state = file.path(dd, "nfhs4_states.geojson"),
      district = file.path(dd, "nfhs4_districts.geojson"),
      local_custom = TRUE
    ))
  }
  bharatviz_dir <- bharatviz_dir %||% getOption("nfhs4.bharatviz_dir")
  files <- c(state = "India_NFHS4_states_simplified.geojson", district = "India_NFHS4_districts_simplified.geojson")
  local <- !is.null(bharatviz_dir)
  dir <- if (local) file.path(normalizePath(bharatviz_dir, mustWork = TRUE), "public") else "https://geo.bharatviz.org/geojsons/districts"
  paths <- stats::setNames(as.list(file.path(dir, files)), names(files))
  if (local) {
    missing <- Filter(Negate(file.exists), paths)
    if (length(missing)) {
      cli::cli_abort(c(
        "x" = "GeoJSON not found: {.path {missing[[1]]}}",
        "i" = "Make sure that {.arg bharatviz_dir} is a bharatviz clone with a {.file public/} directory."
      ), call = rlang::caller_env())
    }
  }
  paths$local_custom <- FALSE
  paths
}

.nfhs4_state_geo <- function(path) {
  cached <- .nfhs4_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  if (!"v024" %in% names(geo)) {
    nm_col <- intersect(c("state_name", "ST_NM", "NAME_1"), names(geo))[1]
    geo$v024 <- .NFHS4_STATES$code[match(nfhs4_state_label(geo[[nm_col]]), .NFHS4_STATES$name)]
  }
  .nfhs4_geo_cache[[path]] <- geo
  geo
}

.nfhs4_dist_geo <- function(path) {
  cached <- .nfhs4_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  if (!"sdistri" %in% names(geo)) {
    code_col <- intersect(c("REGCODE", "reg_code", "sdistri"), names(geo))[1]
    geo$sdistri <- as.integer(geo[[code_col]])
  }
  .nfhs4_geo_cache[[path]] <- geo
  geo
}


#' Attach NFHS-4 geometry to a summarized data frame
#'
#' Joins NFHS-4 state or district boundaries from
#' [bharatviz](https://bharatviz.org) (or a local GeoJSON directory) to a
#' summarized data frame from [nfhs4_by_state()] or [nfhs4_by_district()].
#'
#' * State level joins on `v024` (36 states and UTs).
#' * District level joins on `sdistri` (640 districts).
#'
#' @param df Data frame with `v024` (state) or `sdistri` (district).
#' @param level `"state"` or `"district"`.
#' @param bharatviz_dir Optional path to a local bharatviz clone. Defaults to
#'   `getOption("nfhs4.bharatviz_dir")`, or downloads from
#'   `https://geo.bharatviz.org/geojsons/districts/`.
#' @param data_dir Optional local directory containing `nfhs4_states.geojson` /
#'   `nfhs4_districts.geojson`.
#' @return An `sf` data frame with all map features and joined columns from `df`.
#' @export
nfhs4_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL, data_dir = NULL) {
  rlang::check_installed("sf", "to attach geometry.")
  level <- match.arg(level)
  paths <- .nfhs4_geo_paths(bharatviz_dir = bharatviz_dir, data_dir = data_dir)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} is not in {.arg df}.",
        "i" = "For state-level geometry, {.arg df} must have a numeric {.code v024} column."
      ))
    }
    if (isTRUE(paths$local_custom) && !file.exists(paths$state)) {
      cli::cli_abort("GeoJSON not found: {.path {paths$state}}")
    }
    state_geo <- .nfhs4_state_geo(paths$state)
    .warn_if_dup(df$v024, "{.arg df} has more than one row for a {.code v024}.")
    result <- dplyr::left_join(state_geo, df, by = "v024")
    join_key <- "v024"
  } else {
    if (!"sdistri" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code sdistri} is not in {.arg df}.",
        "i" = "For district-level geometry, {.arg df} must have an {.code sdistri} column."
      ))
    }
    if (isTRUE(paths$local_custom) && !file.exists(paths$district)) {
      cli::cli_abort("GeoJSON not found: {.path {paths$district}}")
    }
    dist_geo <- .nfhs4_dist_geo(paths$district)
    .warn_if_dup(df$sdistri, "{.arg df} has more than one row for an {.code sdistri}.")
    result <- dplyr::left_join(dist_geo, df, by = "sdistri")
    join_key <- "sdistri"
  }

  n_matched <- length(intersect(unique(df[[join_key]]), unique(result[[join_key]])))
  cli::cli_alert_success(
    "Attached geometry: {nrow(result)} {level} feature(s). {n_matched} distinct {.code {join_key}} value(s) have data."
  )
  result
}
