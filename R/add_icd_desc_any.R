#' Add ICD-10 descriptions to a vector of codes
#'
#' @param x A character vector of ICD codes.
#'
#' @return A character vector of descriptions.
#' @export
#'
#' @examples
#' add_icd_desc_any(c("A00", "B01"))
add_icd_desc_any <- function(x) {

  if (is.null(x)) return(character(0))

  vapply(x, function(code) {
    if (is.na(code)) return(NA_character_)
    icd_desc(code)
  }, character(1))
}
