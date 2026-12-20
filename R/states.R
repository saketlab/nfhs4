# v024 codes to bharatverse names and the six NFHS regions
.NFHS4_STATES <- data.frame(
  code = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36),
  name = c(
    "Andaman & Nicobar Islands",
    "Andhra Pradesh",
    "Arunachal Pradesh",
    "Assam",
    "Bihar",
    "Chandigarh",
    "Chhattisgarh",
    "Dadra & Nagar Haveli",
    "Daman & Diu",
    "Goa",
    "Gujarat",
    "Haryana",
    "Himachal Pradesh",
    "Jammu & Kashmir",
    "Jharkhand",
    "Karnataka",
    "Kerala",
    "Lakshadweep",
    "Madhya Pradesh",
    "Maharashtra",
    "Manipur",
    "Meghalaya",
    "Mizoram",
    "Nagaland",
    "Delhi",
    "Odisha",
    "Puducherry",
    "Punjab",
    "Rajasthan",
    "Sikkim",
    "Tamil Nadu",
    "Tripura",
    "Uttar Pradesh",
    "Uttarakhand",
    "West Bengal",
    "Telangana"
  ),
  region = c(
    "South",
    "South",
    "Northeast",
    "Northeast",
    "East",
    "North",
    "Central",
    "West",
    "West",
    "West",
    "West",
    "North",
    "North",
    "North",
    "East",
    "South",
    "South",
    "South",
    "Central",
    "West",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "North",
    "East",
    "South",
    "North",
    "North",
    "Northeast",
    "South",
    "Northeast",
    "Central",
    "Central",
    "East",
    "South"
  ),
  stringsAsFactors = FALSE
)

# names from other rounds with no NFHS-4 code
.NFHS4_OTHER_STATE_NAMES <- c("India", "Dadra & Nagar Haveli & Daman & Diu", "Ladakh")

.NFHS4_STATE_ALIASES <- c(
  "nct of delhi" = "Delhi",
  "nct delhi" = "Delhi",
  "new delhi" = "Delhi",
  "jammu" = "Jammu & Kashmir",
  "orissa" = "Odisha",
  "pondicherry" = "Puducherry",
  "uttaranchal" = "Uttarakhand",
  "arunachalpradesh" = "Arunachal Pradesh",
  "a and n islands" = "Andaman & Nicobar Islands",
  "andaman and nicobar" = "Andaman & Nicobar Islands"
)

# agencies mix & and and; NFHS-3 labels carry [XX] prefixes
.nfhs4_state_key <- function(x) {
  x <- sub("^\\[[A-Za-z0-9]+\\]\\s*", "", as.character(x))
  trimws(gsub("[^a-z0-9]+", " ", gsub("&", "and", tolower(x), fixed = TRUE)))
}


#' Harmonized state and union territory names for NFHS-4
#'
#' Converts NFHS-4 state codes (`v024`, `hv024`, `mv024`)
#' or variant spellings ("New Delhi", "Orissa", "Uttaranchal", "\[OR\] Orissa")
#' to the canonical names shared across `nfhs1` through `nfhs5`.
#' [nfhs4_decode()] applies this mapping to state columns automatically.
#'
#' @param x State codes (numeric) or names (character).
#' @return Character vector with the same length as `x`. Keeps unknown names as
#'   they are and gives a warning.
#' @export
#' @seealso [nfhs4_region()]
#'
#' @examples
#' nfhs4_state_label(c(2, 4))
#' nfhs4_state_label(c("New Delhi", "Orissa"))
nfhs4_state_label <- function(x) {
  if (is.numeric(x)) {
    return(.NFHS4_STATES$name[match(x, .NFHS4_STATES$code)])
  }
  keys <- .nfhs4_state_key(x)
  canon <- c(.NFHS4_STATES$name, .NFHS4_OTHER_STATE_NAMES)
  out <- canon[match(keys, .nfhs4_state_key(canon))]
  alias <- unname(.NFHS4_STATE_ALIASES[match(keys, names(.NFHS4_STATE_ALIASES))])
  out <- ifelse(is.na(out), alias, out)
  missing <- is.na(out) & !is.na(x)
  if (any(missing)) {
    cli::cli_warn("Cannot harmonize state name{?s} {.val {unique(x[missing])}}. The output keeps the original text.")
    out[missing] <- x[missing]
  }
  out
}


#' NFHS-4 region of a state
#'
#' Puts the 36 NFHS-4 states/UTs into the six regions used in
#' NFHS national reports: North, Central, East, Northeast, West and South.
#'
#' @param v024 State code (`v024`, `hv024`, or `mv024`).
#' @return A factor with levels in that order. Unknown codes give `NA`.
#' @export
#' @seealso [nfhs4_state_label()]
#'
#' @examples
#' nfhs4_region(c(2, 4))
nfhs4_region <- function(v024) {
  factor(.NFHS4_STATES$region[match(v024, .NFHS4_STATES$code)],
    levels = c("North", "Central", "East", "Northeast", "West", "South")
  )
}
