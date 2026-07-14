#' Calculate log-ratio values for molecular formula data
#'
#' @title calc_logratio
#' @name calc_logratio
#' @description
#' Calculates log-ratio transformed values for compositional molecular formula
#' data and returns either the original long table with added log-ratio columns
#' or a complete group-feature table.
#'
#' @details
#' The input must be a molecular formula table in long format. Internally, the
#' data are converted to a sample-by-feature matrix using [as_ume_matrix()],
#' zero-filled using [zero_filling()], log-ratio transformed using
#' `vegan::decostand()`, and then converted back to long format.
#'
#' If `complete = FALSE`, the original `mfd` is returned with two additional
#' columns: `logratio_type` and `logratio_value`.
#'
#' If `complete = TRUE`, the returned table contains all group-feature
#' combinations present in the transformed matrix. This is useful for PCA and
#' clustering based on `logratio_value`.
#'
#' @inheritParams main_docu
#' @param grp Character. Column defining samples or groups. Default is
#'   `"file_id"`.
#' @param feature_col Character. Column defining features. Default is `"mf"`.
#' @param value_col Character. Column defining values. Default is
#'   `"i_magnitude"`.
#' @param method Character. Log-ratio method. One of `"clr"`, `"alr"`, or
#'   `"rclr"`.
#' @param zero Character. Zero-replacement method passed to [zero_filling()].
#'   One of `"min"`, `"median"`, `"CZM"`, `"GBM"`, or `"none"`.
#' @param zero_factor Numeric. Multiplication factor for `zero = "min"`.
#'   Default is `0.65`.
#' @param reference Character or integer. Reference feature for ALR. If `NULL`,
#'   the feature with the lowest log-variance after zero replacement is used.
#' @param reclose Logical. If `TRUE`, rows are normalized to unit sum after
#'   zero replacement. Passed to [zero_filling()]. Default is `TRUE`.
#' @param remove_empty Logical. If `TRUE`, columns containing only zeros are
#'   removed before zero replacement. Passed to [zero_filling()]. Default is
#'   `TRUE`.
#' @param z_warning Numeric. Passed to [zero_filling()] and then to
#'   `zCompositions::cmultRepl()` if `zero` is `"CZM"` or `"GBM"`.
#' @param fun.aggregate Function used for duplicate group-feature combinations.
#'   Default is `mean`.
#' @param complete Logical. If `TRUE`, return the complete group-feature table
#'   generated from the log-ratio matrix. If `FALSE`, return the original `mfd`
#'   with added log-ratio columns. Default is `FALSE`.
#'
#' @return
#' A `data.table` with the columns `logratio_type` and `logratio_value`.
#' If `complete = FALSE`, all original `mfd` columns are retained. If
#' `complete = TRUE`, the output contains `grp`, `feature_col`,
#' `logratio_type`, and `logratio_value`.
#'
#' @examples
#' mfd_lr <- calc_logratio(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   feature_col = "mf",
#'   value_col = "i_magnitude",
#'   method = "clr",
#'   zero = "min"
#' )
#'
#' \dontrun{
#' mfd_lr_complete <- calc_logratio(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   feature_col = "mf",
#'   value_col = "i_magnitude",
#'   method = "clr",
#'   zero = "min",
#'   complete = TRUE
#' )
#'
#' res_pca <- uplot_pca(
#'   mfd = mfd_lr_complete,
#'   grp = "file_id",
#'   int_col = "logratio_value"
#' )
#' }
#'
#' @import data.table
#' @importFrom stats var
#' @importFrom vegan decostand
#' @export
calc_logratio <- function(mfd,
                          grp = "file_id",
                          feature_col = "mf",
                          value_col = "i_magnitude",
                          method = c("clr", "alr", "rclr"),
                          zero = c("min", "median", "CZM", "GBM", "none"),
                          zero_factor = 0.65,
                          reference = NULL,
                          reclose = TRUE,
                          remove_empty = TRUE,
                          z_warning = 1,
                          fun.aggregate = mean,
                          complete = FALSE) {

  method <- match.arg(method)
  zero <- match.arg(zero)

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  } else {
    mfd <- data.table::copy(mfd)
  }

  args <- c(grp, feature_col, value_col)

  if (!all(vapply(args, function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }, logical(1)))) {
    stop("'grp', 'feature_col', and 'value_col' must be single column names.",
         call. = FALSE)
  }

  if (!is.logical(complete) || length(complete) != 1L || is.na(complete)) {
    stop("'complete' must be TRUE or FALSE.", call. = FALSE)
  }

  missing_cols <- setdiff(args, names(mfd))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s): ",
      paste0("'", missing_cols, "'", collapse = ", "),
      call. = FALSE
    )
  }

  mat <- as_ume_matrix(
    mfd = mfd,
    grp = grp,
    feature_col = feature_col,
    value_col = value_col,
    fun.aggregate = fun.aggregate,
    fill = 0,
    as_matrix = TRUE
  )

  if (method %in% c("clr", "alr")) {

    mat_repl <- zero_filling(
      x = mat,
      method = zero,
      factor = zero_factor,
      reclose = reclose,
      remove_empty = remove_empty,
      z_warning = z_warning
    )
  }

  if (method == "rclr") {

    if (zero != "none") {
      warning(
        "method = 'rclr' is intended for sparse data and does not require ",
        "zero replacement. The argument 'zero' is ignored.",
        call. = FALSE
      )
    }

    mat_repl <- mat

    empty_cols <- colSums(mat_repl > 0) == 0

    if (any(empty_cols)) {

      if (!remove_empty) {
        stop(
          "Some feature columns contain only zeros. Set remove_empty = TRUE ",
          "or remove these columns before using method = 'rclr'.",
          call. = FALSE
        )
      }

      mat_repl <- mat_repl[, !empty_cols, drop = FALSE]
    }
  }

  if (ncol(mat_repl) < 2L) {
    stop("At least two feature columns are required for log-ratio analysis.",
         call. = FALSE)
  }

  ref_name <- NULL

  if (method == "clr") {

    mat_lr <- vegan::decostand(
      x = mat_repl,
      method = "clr",
      MARGIN = 1
    )
  }

  if (method == "rclr") {

    mat_lr <- vegan::decostand(
      x = mat_repl,
      method = "rclr",
      MARGIN = 1
    )
  }

  if (method == "alr") {

    if (is.null(reference)) {
      log_var <- apply(log(mat_repl), 2L, stats::var)
      reference <- which.min(log_var)
    }

    if (is.character(reference)) {

      if (length(reference) != 1L ||
          is.na(reference) ||
          !nzchar(reference)) {
        stop("'reference' must be a single non-empty feature name.",
             call. = FALSE)
      }

      if (!reference %in% colnames(mat_repl)) {
        stop("'reference' was not found in feature names.", call. = FALSE)
      }

      ref_name <- reference

    } else if (is.numeric(reference) && length(reference) == 1L) {

      if (is.na(reference) ||
          reference < 1L ||
          reference > ncol(mat_repl)) {
        stop("'reference' is outside the feature range.", call. = FALSE)
      }

      ref_name <- colnames(mat_repl)[as.integer(reference)]

    } else {
      stop(
        "'reference' must be NULL, a feature name, or a feature index.",
        call. = FALSE
      )
    }

    mat_lr <- vegan::decostand(
      x = mat_repl,
      method = "alr",
      MARGIN = 1,
      reference = ref_name
    )
  }

  mat_lr <- as.matrix(mat_lr)

  lr_dt <- data.table::as.data.table(
    mat_lr,
    keep.rownames = grp
  )

  lr_dt <- data.table::melt(
    data = lr_dt,
    id.vars = grp,
    variable.name = feature_col,
    value.name = "logratio_value"
  )

  lr_dt[, (grp) := as.character(get(grp))]
  lr_dt[, (feature_col) := as.character(get(feature_col))]

  mfd[, (grp) := as.character(get(grp))]
  mfd[, (feature_col) := as.character(get(feature_col))]

  logratio_type <- paste0(
    method,
    "; zero=", zero,
    if (zero == "min") paste0("; zero_factor=", zero_factor) else "",
    if (method == "alr") paste0("; reference=", ref_name) else "",
    if (reclose && method %in% c("clr", "alr")) "; reclosed" else ""
  )

  lr_dt[, logratio_type := logratio_type]

  if (complete) {

    meta_cols <- setdiff(
      names(mfd),
      c(grp, feature_col, value_col)
    )

    mf_meta <- unique(
      mfd[, c(feature_col, meta_cols), with = FALSE],
      by = feature_col
    )

    mfd_out <- mf_meta[
      lr_dt,
      on = feature_col
    ]

  } else {

    mfd_out <- lr_dt[
      mfd,
      on = c(grp, feature_col)
    ]
  }

  mfd_out
}
