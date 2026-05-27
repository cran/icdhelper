#' Get ICD-10 description for a code
#'
#' Looks up the description for one or more ICD-10 codes using the package dictionary.
#'
#' @param code ICD-10 code(s), quoted or unquoted.
#'
#' @return A character vector of descriptions (NA if not found).
#' @export
#'
#' @examples
#' icd_desc("I10")
#' icd_desc(c("I10", "E11"))
icd_desc <- function(code) {

  dict <- load_icd_dictionary()

  if (is.null(dict) || !all(c("code", "description") %in% names(dict))) {
    stop("ICD dictionary is missing or invalid.")
  }

  # safety: handle NULL / empty input
  if (is.null(code) || length(code) == 0) {
    return(character(0))
  }

  norm <- function(x) toupper(gsub("[^A-Z0-9]", "", as.character(x)))

  code_chr <- as.character(code)

  # safety: handle NA input safely
  code_chr[is.na(code_chr)] <- NA_character_

  code2 <- norm(code_chr)
  dict_codes <- norm(dict$code)

  idx <- match(code2, dict_codes)

  result <- dict$description[idx]
  result[is.na(idx)] <- NA_character_

  result
}
