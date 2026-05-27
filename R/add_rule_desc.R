#' Add descriptions to rule table codes
#'
#' @param rules_df A data frame with LHS and RHS columns.
#'
#' @return The same data frame with LHS_desc and RHS_desc added.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   LHS = c("{A00}", "{B01}"),
#'   RHS = c("{C02}", "{D03}")
#' )
#' add_rule_desc(df)
add_rule_desc <- function(rules_df) {

  if (!is.data.frame(rules_df)) {
    stop("rules_df must be a data frame.")
  }

  if (!all(c("LHS", "RHS") %in% names(rules_df))) {
    stop("rules_df must contain LHS and RHS columns.")
  }

  norm_rule <- function(x) gsub("[\\{\\}]", "", x)

  lhs_clean <- norm_rule(rules_df$LHS)
  rhs_clean <- norm_rule(rules_df$RHS)

  rules_df$LHS_desc <- vapply(lhs_clean, function(x) {
    if (is.na(x)) return(NA_character_)
    icd_desc(x)
  }, character(1))

  rules_df$RHS_desc <- vapply(rhs_clean, function(x) {
    if (is.na(x)) return(NA_character_)
    icd_desc(x)
  }, character(1))

  rules_df
}
