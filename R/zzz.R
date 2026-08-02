.onLoad <- function(libname, pkgname) {
  op <- options()
  op_nfhs4 <- list(
    nfhs4.data_dir = NULL
  )
  to_set <- !(names(op_nfhs4) %in% names(op))
  if (any(to_set)) options(op_nfhs4[to_set])
  invisible()
}
