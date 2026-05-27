#' Add procedure descriptions to association rules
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
#' proc_rules_with_desc(rules)
#' }
proc_rules_with_desc <- function(rules) {

  if (!inherits(rules, "rules")) {
    stop("Input must be an object of class 'rules'.")
  }

  lhs_txt <- labels(lhs(rules))
  rhs_txt <- labels(rhs(rules))

  code_to_desc <- function(x) {

    x <- gsub("[\\{\\}]", "", x)

    if (length(x) == 0 || is.na(x) || x == "") return(NA_character_)

    parts <- unlist(strsplit(x, ","))

    desc <- vapply(parts, function(p) {
      if (length(p) == 0 || is.na(p)) return(NA_character_)
      proc_desc(p)
    }, character(1))

    paste(desc, collapse = " + ")
  }

  q <- quality(rules)

  data.frame(
    lhs = lhs_txt,
    lhs_desc = vapply(lhs_txt, function(z) {
      if (is.na(z)) return(NA_character_)
      code_to_desc(z)
    }, character(1)),

    rhs = rhs_txt,
    rhs_desc = vapply(rhs_txt, function(z) {
      if (is.na(z)) return(NA_character_)
      code_to_desc(z)
    }, character(1)),

    support = q$support,
    confidence = q$confidence,
    coverage = q$coverage,
    lift = q$lift,
    count = q$count,
    stringsAsFactors = FALSE
  )
}
