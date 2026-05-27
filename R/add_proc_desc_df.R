#' Add ICD-10-PCS descriptions to a data frame
#'
#' Takes a data frame with a procedure code column and inserts a description
#' column immediately after it.
#'
#' @param df A data frame.
#' @param proc_col Column name containing procedure codes.
#' @param desc_col Name of the new description column.
#'
#' @return The input data frame with description column inserted after proc_col.
#' @export
#'
#' @examples
#' df <- data.frame(proc = c("001", "002"))
#' add_proc_desc_df(df)
add_proc_desc_df <- function(df, proc_col = "proc", desc_col = "desc") {

  if (!is.data.frame(df)) stop("df must be a data frame.")
  if (!proc_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in df.", proc_col))
  }

  pos <- match(proc_col, names(df))

  desc <- proc_desc(df[[proc_col]])

  df[[desc_col]] <- desc

  # safe reorder
  other_cols <- setdiff(names(df), desc_col)
  df <- df[, append(other_cols, desc_col, after = pos), drop = FALSE]

  df
}
