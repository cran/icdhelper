#' Load ICD-10 dictionary
#'
#' Reads the ICD-10 code dictionary bundled inside the package.
#'
#' @return A data frame with ICD-10 codes and descriptions.
#' @export
#' @importFrom readxl read_xlsx
#'
#' @examples
#' load_icd_dictionary()
#'
#' @references
#' World Health Organization (WHO) (2019).
#' International Classification of Diseases (ICD-10).
#' <https://www.who.int/standards/classifications/classification-of-diseases>
load_icd_dictionary <- function() {

  xlsx_file <- system.file("extdata", "icd10_unique_codes.xlsx", package = "icdhelper")

  if (!file.exists(xlsx_file)) {
    stop("ICD dictionary missing inside package.")
  }

  dict <- readxl::read_xlsx(xlsx_file)

  names(dict) <- tolower(names(dict))

  names(dict)[names(dict) %in% c("icd_code", "icd10_code", "code")] <- "code"
  names(dict)[names(dict) %in% c("desc", "label")] <- "description"

  dict <- dict[, c("code", "description"), drop = FALSE]

  dict$code <- trimws(as.character(dict$code))
  dict$description <- as.character(dict$description)

  dict <- dict[!is.na(dict$code) & dict$code != "", ]

  dict
}
