#' Create a survey design from NFHS-4 data
#'
#' Wraps [survey::svydesign()] for NFHS-4's stratified two-stage cluster
#' design. `nest = TRUE` because PSU IDs restart within each stratum.
#'
#' ## Design variables
#'
#' * `v005`: sample weight (divide by 1e6 for the probability weight).
#' * `v021`: primary sampling unit (PSU/cluster).
#' * `v022`: stratum (state crossed with urban/rural).
#'
#' ## Lonely PSUs
#'
#' Some strata (small states and UTs) hold a single PSU, which `survey` errors
#' on by default. This function sets `options(survey.lonely.psu = "adjust")`,
#' contributing nothing to those strata's variance.
#'
#' @param df A collected data frame with `v005`, `v021` and `v022`, typically
#'   [nfhs4_domain()] or [nfhs4_table()] piped through [dplyr::collect()].
#'
#' @return A [survey::svydesign] object, for [survey::svymean()],
#'   [survey::svyby()], [survey::svyglm()] and friends.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs4_connect("~/data/nfhs4")
#' anemia <- nfhs4_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = as.integer(v457 < 4L))
#'
#' design <- nfhs4_svydesign(anemia)
#'
#' # Weighted national prevalence with design-based SE
#' survey::svymean(~anemic, design)
#'
#' # By urban/rural
#' survey::svyby(~anemic, ~v025, design, survey::svymean)
#'
#' # Survey-weighted logistic regression
#' fit <- survey::svyglm(
#'   anemic ~ v025 + v190,
#'   design = design,
#'   family = quasibinomial()
#' )
#' }
nfhs4_svydesign <- function(df) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")

  needed <- c("v005", "v021", "v022")
  missing_cols <- needed[!needed %in% names(df)]
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} not found in {.arg df}: {.val {missing_cols}}.",
      "i" = "All {.fn nfhs4_domain} results include these columns.",
      "i" = "For {.fn nfhs4_table} queries, add {.code select(..., v005, v021, v022)}."
    ))
  }

  # Not restored on exit: svymean/svyby read this at estimation time.
  current <- getOption("survey.lonely.psu")
  if (is.null(current) || identical(current, "fail")) {
    options(survey.lonely.psu = "adjust")
    cli::cli_inform(
      "Set {.code options(survey.lonely.psu = \"adjust\")}: NFHS-4 has single-PSU strata."
    )
  }

  survey::svydesign(
    ids     = ~v021,
    strata  = ~v022,
    weights = ~ I(v005 / 1e6),
    data    = df,
    nest    = TRUE
  )
}
