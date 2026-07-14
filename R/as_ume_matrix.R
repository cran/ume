#' Convert molecular formula data to a feature matrix
#'
#' @description
#' Converts long molecular formula data into a wide sample-by-feature matrix
#' for multivariate statistics.
#'
#' Rows are defined by `grp`, columns by `feature_col`, and values by
#' `value_col`. Duplicate group-feature combinations are aggregated.
#'
#' @inheritParams main_docu
#' @param feature_col Character. Column defining features. Default is `"mf"`.
#' @param value_col Character. Column defining values. Default is `"norm_int"`.
#' @param fun.aggregate Function used for duplicate combinations. Default is `mean`.
#' @param fill Value used for missing combinations. Default is `0`.
#' @param as_matrix Logical. If `TRUE`, return a numeric matrix. If `FALSE`,
#'   return a data.frame with row names.
#'
#' @return A numeric matrix or data.frame with groups as rows and features as columns.
#'
#' @examples
#' mat <- as_ume_matrix(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   value_col = "norm_int"
#' )
#'
#' @import data.table
#' @export
as_ume_matrix <- function(mfd,
                          grp = "file_id",
                          feature_col = "mf",
                          value_col = "norm_int",
                          fun.aggregate = mean,
                          fill = 0,
                          as_matrix = TRUE) {

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  } else {
    mfd <- data.table::copy(mfd)
  }

  args <- c(grp, feature_col, value_col)

  if (!all(vapply(args, function(x) is.character(x) && length(x) == 1L &&
                  !is.na(x) && nzchar(x), logical(1)))) {
    stop("'grp', 'feature_col', and 'value_col' must be single column names.",
         call. = FALSE)
  }

  missing_cols <- setdiff(args, names(mfd))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s): ",
      paste0("'", missing_cols, "'", collapse = ", "),
      call. = FALSE
    )
  }

  formula <- stats::as.formula(paste0(grp, " ~ ", feature_col))

  wide <- data.table::dcast(
    data = mfd,
    formula = formula,
    value.var = value_col,
    fun.aggregate = fun.aggregate,
    fill = fill
  )

  row_ids <- wide[[grp]]

  wide <- as.data.frame(wide)
  rownames(wide) <- as.character(row_ids)
  wide[[grp]] <- NULL

  # ensure numeric matrix-compatible columns
  non_numeric <- !vapply(wide, is.numeric, logical(1))

  if (any(non_numeric)) {
    stop(
      "All feature columns must be numeric after casting. Non-numeric columns: ",
      paste(names(wide)[non_numeric], collapse = ", "),
      call. = FALSE
    )
  }

  if (as_matrix) {
    return(as.matrix(wide))
  }

  wide
}
