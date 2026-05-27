#' Load ICD-10-PCS procedure dictionary
#'
#' Reads the procedure code dictionary bundled inside the package.
#'
#' @return A data frame with procedure codes and descriptions.
#' @export
#' @importFrom readxl read_xlsx
#'
#' @examples
#' load_proc_dictionary()
#'
#' @references
#' World Health Organization (WHO) (2019).
#' International Classification of Diseases (ICD-10-PCS).
#' <https://www.who.int/standards/classifications/classification-of-diseases>
load_proc_dictionary <- function() {

  xlsx_file <- system.file("extdata", "procedure_list.xlsx", package = "icdhelper")

  if (!file.exists(xlsx_file)) {
    stop("Procedure dictionary missing inside package.")
  }

  dict <- readxl::read_xlsx(xlsx_file)

  names(dict) <- tolower(names(dict))

  names(dict)[names(dict) %in% c("desc", "label")] <- "description"
  names(dict)[names(dict) %in% c("procedure_code", "proc_code", "code")] <- "code"

  if (!all(c("code", "description") %in% names(dict))) {
    stop("Procedure dictionary must contain code and description columns.")
  }

  dict <- dict[, c("code", "description"), drop = FALSE]

  dict$code <- trimws(as.character(dict$code))
  dict$description <- as.character(dict$description)

  dict <- dict[!is.na(dict$code) & dict$code != "", ]

  dict
}
