#' Add procedure descriptions to a vector of codes
#'
#' @param x A character vector of procedure codes.
#'
#' @return A character vector of descriptions.
#' @export
#'
#' @examples
#' add_proc_desc_any(c("001", "002"))
add_proc_desc_any <- function(x) {

  if (is.null(x)) return(character(0))

  vapply(x, function(code) {
    if (is.na(code)) return(NA_character_)
    proc_desc(code)
  }, character(1))
}
