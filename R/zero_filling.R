#' Replace zeros in compositional feature matrices
#'
#' @title zero_filling
#' @name zero_filling
#' @description
#' Replaces zero values in a numeric sample-by-feature matrix before
#' log-ratio analysis or other multivariate statistics.
#'
#' @details
#' The input is expected to contain samples in rows and features, such as
#' molecular formulas, in columns. This is the same structure as returned by
#' [as_ume_matrix()].
#'
#' Zero values are problematic for log-ratio analysis because logarithms of
#' zero are undefined. This function provides simple UME-internal zero
#' replacement methods as well as optional access to methods from the
#' `zCompositions` package.
#'
#' The default method `"min"` replaces zeros in each feature column by
#' `factor` times the smallest positive value observed in that feature.
#' With the default `factor = 0.65`, zeros are replaced by 65 percent of the
#' feature-specific minimum detected value.
#'
#' Method `"median"` replaces zeros in each feature column by the
#' feature-specific median of positive values.
#'
#' Methods `"CZM"` and `"GBM"` use `zCompositions::cmultRepl()` and require
#' the suggested package `zCompositions`.
#'
#' If `reclose = TRUE`, rows are normalized to unit sum after zero replacement.
#' This is usually appropriate for compositional data analysis.
#'
#' @param x Numeric matrix or data.frame. Rows are samples and columns are
#'   features.
#' @param method Character. Zero-replacement method. One of `"min"`,
#'   `"median"`, `"CZM"`, `"GBM"`, or `"none"`.
#' @param factor Numeric. Multiplication factor for method `"min"`.
#'   Default is `0.65`.
#' @param reclose Logical. If `TRUE`, rows are normalized to unit sum after
#'   zero replacement. Default is `TRUE`.
#' @param remove_empty Logical. If `TRUE`, columns containing only zeros are
#'   removed before zero replacement. Default is `TRUE`.
#' @param z_warning Numeric. Passed to `zCompositions::cmultRepl()` as
#'   `z.warning`. Default is `1`.
#'
#' @return
#' A numeric matrix with zero values replaced. Removed feature names are stored
#' in the attribute `"removed_features"`. The chosen zero-replacement method is
#' stored in the attribute `"zero_method"`.
#'
#' @examples
#' mat <- as_ume_matrix(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   value_col = "i_magnitude"
#' )
#'
#' mat_filled <- zero_filling(mat, method = "min")
#'
#' @import data.table
#' @export
zero_filling <- function(x,
                         method = c("min", "median", "CZM", "GBM", "none"),
                         factor = 0.65,
                         reclose = TRUE,
                         remove_empty = TRUE,
                         z_warning = 1) {

  method <- match.arg(method)

  if (is.data.frame(x)) {
    x <- as.matrix(x)
  }

  if (!is.matrix(x)) {
    stop("'x' must be a numeric matrix or data.frame.", call. = FALSE)
  }

  if (!is.numeric(x)) {
    stop("'x' must contain numeric values only.", call. = FALSE)
  }

  if (anyNA(x)) {
    stop("'x' must not contain NA values.", call. = FALSE)
  }

  if (any(!is.finite(x))) {
    stop("'x' must contain finite values only.", call. = FALSE)
  }

  if (any(x < 0)) {
    stop("Zero replacement requires non-negative values.", call. = FALSE)
  }

  if (!is.logical(reclose) || length(reclose) != 1L || is.na(reclose)) {
    stop("'reclose' must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.logical(remove_empty) ||
      length(remove_empty) != 1L ||
      is.na(remove_empty)) {
    stop("'remove_empty' must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.numeric(factor) ||
      length(factor) != 1L ||
      is.na(factor) ||
      factor <= 0) {
    stop("'factor' must be a single positive numeric value.", call. = FALSE)
  }

  if (!is.numeric(z_warning) ||
      length(z_warning) != 1L ||
      is.na(z_warning) ||
      z_warning < 0 ||
      z_warning > 1) {
    stop("'z_warning' must be a single numeric value between 0 and 1.",
         call. = FALSE)
  }

  removed_features <- character(0)

  empty_cols <- colSums(x > 0) == 0

  if (any(empty_cols)) {
    removed_features <- colnames(x)[empty_cols]

    if (!remove_empty) {
      stop(
        "Some feature columns contain only zeros. Set remove_empty = TRUE ",
        "or remove these columns before zero filling.",
        call. = FALSE
      )
    }

    x <- x[, !empty_cols, drop = FALSE]
  }

  if (ncol(x) < 1L) {
    stop("No non-empty feature columns remain after filtering.",
         call. = FALSE)
  }

  if (method == "none") {

    if (any(x == 0)) {
      stop(
        "Zero values are present. Choose a zero-replacement method or ",
        "remove zeros before using method = 'none'.",
        call. = FALSE
      )
    }

    x_filled <- x
  }

  if (method %in% c("min", "median")) {

    x_filled <- x

    for (j in seq_len(ncol(x_filled))) {

      positive_values <- x_filled[x_filled[, j] > 0, j]

      replacement_value <- switch(
        method,
        min = factor * min(positive_values),
        median = stats::median(positive_values)
      )

      x_filled[x_filled[, j] == 0, j] <- replacement_value
    }
  }

  if (method %in% c("CZM", "GBM")) {

    if (!requireNamespace("zCompositions", quietly = TRUE)) {
      stop(
        "Package 'zCompositions' is required for method = '",
        method,
        "'. Install it or use method = 'min' or method = 'median'.",
        call. = FALSE
      )
    }

    x_filled <- zCompositions::cmultRepl(
      X = x,
      method = method,
      label = 0,
      z.warning = z_warning
    )

    x_filled <- as.matrix(x_filled)
  }

  if (reclose) {

    row_sums <- rowSums(x_filled)

    if (any(row_sums <= 0)) {
      stop("Rows with zero or negative sums cannot be reclosed.",
           call. = FALSE)
    }

    x_filled <- x_filled / row_sums
  }

  attr(x_filled, "zero_method") <- method
  attr(x_filled, "zero_factor") <- factor
  attr(x_filled, "reclosed") <- reclose
  attr(x_filled, "removed_features") <- removed_features

  x_filled
}
