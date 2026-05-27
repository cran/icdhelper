utils::globalVariables(c("ICD_desc", "LHS_desc", "RHS_desc"))

.onLoad <- function(libname, pkgname) {
  options(icdhelper.safe = TRUE)
}
