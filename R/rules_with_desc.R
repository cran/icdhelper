#' Add ICD descriptions to association rules
#'
#' @param rules An object of class rules from 'arules'.
#'
#' @return A data.frame with descriptions placed next to lhs and rhs.
#' @export
#'
#' @examples
#' \donttest{
#' library(arules)
#' data("Adult")
#' rules <- apriori(Adult, parameter = list(supp = 0.5, conf = 0.9, maxlen = 2))
#' rules_with_desc(rules)
#' }
rules_with_desc <- function(rules) {

  if (!inherits(rules, "rules")) {
    stop("Input must be an object of class 'rules'.")
  }

  lhs_txt <- labels(lhs(rules))
  rhs_txt <- labels(rhs(rules))

  code_to_desc <- function(x) {

    x <- gsub("[\\{\\}]", "", x)

    if (is.na(x) || x == "") return(NA_character_)

    parts <- unlist(strsplit(x, ","))

    desc <- vapply(parts, function(p) {
      if (is.na(p)) return(NA_character_)
      icd_desc(p)
    }, character(1))

    paste(desc, collapse = " + ")
  }

  q <- quality(rules)

  data.frame(
    lhs = lhs_txt,
    lhs_desc = vapply(lhs_txt, code_to_desc, character(1)),
    rhs = rhs_txt,
    rhs_desc = vapply(rhs_txt, code_to_desc, character(1)),
    support = q$support,
    confidence = q$confidence,
    coverage = q$coverage,
    lift = q$lift,
    count = q$count,
    stringsAsFactors = FALSE
  )
}
