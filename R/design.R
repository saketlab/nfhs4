# weights are integers scaled by .NFHS4_WT_SCALE
.NFHS4_DESIGN <- list(
  individual = c(
    weight = "v005", psu = "v021", strata = "v022", state = "v024", dist = "sdistri",
    res = "v025", sweight = "v005"
  ),
  men = c(
    weight = "mv005", psu = "mv021", strata = "mv022", state = "mv024", dist = "smdistri",
    res = "mv025", sweight = "mv005s"
  ),
  household = c(
    weight = "hv005", psu = "hv021", strata = "hv022", state = "hv024", dist = "shdistri",
    res = "hv025", sweight = "hv005"
  )
)

.NFHS4_WT_SCALE <- 1e6

.NFHS4_STATE_VARS <- unname(vapply(.NFHS4_DESIGN, `[[`, character(1), "state"))
