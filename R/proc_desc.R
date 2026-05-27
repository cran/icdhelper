#' Get ICD-10-PCS description for a procedure code
#'
#' Looks up the description for one or more ICD-10-PCS procedure codes using
#' the package procedure dictionary.
#'
#' @param code Procedure code(s)
#'
#' @return A character vector of descriptions (NA if not found)
#' @export
#'
#' @examples
#' proc_desc("001")
#' proc_desc(c("001", "002"))
proc_desc <- function(code) {

  dict <- load_proc_dictionary()

  if (is.null(dict) || !all(c("code", "description") %in% names(dict))) {
    stop("Procedure dictionary is missing or invalid.")
  }

  # safety: handle NULL / empty input
  if (is.null(code) || length(code) == 0) {
    return(character(0))
  }

  norm <- function(x) toupper(gsub("[^A-Z0-9]", "", as.character(x)))

  code_chr <- as.character(code)

  # remove NA early
  code_chr[is.na(code_chr)] <- NA_character_

  code2 <- norm(code_chr)
  dict_codes <- norm(dict$code)

  idx <- match(code2, dict_codes)

  result <- dict$description[idx]
  result[is.na(idx)] <- NA_character_

  result
}
