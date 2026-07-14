#' Principal Component Analysis (PCA) Plotting
#'
#' @title Plot PCA Results
#' @name uplot_pca
#' @family uplots
#'
#' @description
#' Performs Principal Component Analysis (PCA) on molecular formula intensity
#' or log-ratio data and visualizes the results as a PCA score plot and a
#' Van Krevelen plot colored by PC1 loadings.
#'
#' @details
#' The PCA is performed on a wide matrix with one row per group defined by
#' `grp` and one column per molecular formula (`mf`). Values are aggregated
#' using the mean if multiple values occur for the same combination of `grp`
#' and `mf`.
#'
#' Columns with zero variance are removed before PCA because they cannot be
#' scaled. If `int_col = "logratio_value"`, PCA scaling is disabled by default
#' because CLR/ALR values are already log-ratio transformed.
#'
#' @inheritParams main_docu
#' @param grp Character. Name of the column used to define rows/samples in the
#'   PCA matrix.
#' @param int_col Character. Name of the value column used for PCA
#'   (default = `"norm_int"`).
#' @param scale_pca Logical or `NULL`. If `NULL`, PCA scaling is disabled for
#'   `int_col = "logratio_value"` and enabled otherwise.
#' @param fill Numeric or `NULL`. Fill value used when converting to a wide
#'   matrix. If `NULL`, missing combinations are filled with `NA` for
#'   `int_col = "logratio_value"` and with `0` otherwise.
#' @param palname Character. Name of the color palette passed to `uplot_vk()`
#'   (default = `"viridis"`).
#' @param col_bar Logical. If `TRUE`, show the color bar in the Van Krevelen
#'   plot.
#' @param ... Additional arguments passed to `uplot_vk()`.
#'
#' @return
#' A list containing:
#' \describe{
#'   \item{pca}{The PCA model object returned by [stats::prcomp()].}
#'   \item{t_score}{A `data.table` with PCA scores for each group.}
#'   \item{fig_vk}{A Van Krevelen plot colored by PC1 loadings.}
#'   \item{fig_pca}{A PCA score plot of PC1 versus PC2.}
#'   \item{mfd}{The input molecular formula data augmented with PC1/PC2 scores
#'   and PC1/PC2 loadings.}
#' }
#'
#' @examples
#' res <- uplot_pca(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   int_col = "norm_int"
#' )
#'
#' res$fig_pca
#' res$fig_vk
#'
#' \dontrun{
#' mfd_lr <- calc_logratio(
#'   mfd = mf_data_demo,
#'   method = "clr",
#'   zero = "min"
#' )
#'
#' res_lr <- uplot_pca(
#'   mfd = mfd_lr,
#'   grp = "file_id",
#'   int_col = "logratio_value"
#' )
#' }
#'
#' @note
#' For `logratio_value`, `scale_pca = FALSE` is used by default. For normalized
#' intensities such as `norm_int`, `scale_pca = TRUE` is used by default.
#'
#' @seealso [uplot_vk()], [calc_logratio()]
#'
#' @import data.table
#' @importFrom stats prcomp var complete.cases
#' @importFrom plotly plot_ly layout
#' @export
uplot_pca <- function(mfd,
                      grp,
                      int_col = "norm_int",
                      scale_pca = NULL,
                      fill = NULL,
                      palname = "viridis",
                      col_bar = TRUE,
                      ...) {

  mf <- PC1 <- PC2 <- pc1_load <- pc2_load <- NULL

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  } else {
    mfd <- data.table::copy(mfd)
  }

  if (!is.character(grp) || length(grp) != 1L || is.na(grp) || !nzchar(grp)) {
    stop("'grp' must be a single column name.", call. = FALSE)
  }

  if (!is.character(int_col) ||
      length(int_col) != 1L ||
      is.na(int_col) ||
      !nzchar(int_col)) {
    stop("'int_col' must be a single column name.", call. = FALSE)
  }

  if (is.null(scale_pca)) {
    scale_pca <- !identical(int_col, "logratio_value")
  }

  if (!is.logical(scale_pca) ||
      length(scale_pca) != 1L ||
      is.na(scale_pca)) {
    stop("'scale_pca' must be TRUE, FALSE, or NULL.", call. = FALSE)
  }

  if (is.null(fill)) {
    fill <- if (identical(int_col, "logratio_value")) NA_real_ else 0
  }

  if (!is.numeric(fill) || length(fill) != 1L) {
    stop(
      "'fill' must be a single numeric value, NA_real_, or NULL.",
      call. = FALSE
    )
  }

  needed_cols <- c("mf", grp, int_col)
  missing_cols <- setdiff(needed_cols, names(mfd))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s): ",
      paste0("'", missing_cols, "'", collapse = ", "),
      call. = FALSE
    )
  }

  df_pivot <- as_ume_matrix(
    mfd = mfd,
    grp = grp,
    feature_col = "mf",
    value_col = int_col,
    fun.aggregate = mean,
    fill = fill,
    as_matrix = FALSE
  )

  if (ncol(df_pivot) < 2L) {
    stop("PCA requires at least two molecular formula columns.", call. = FALSE)
  }

  if (anyNA(df_pivot)) {
    keep_rows <- stats::complete.cases(df_pivot)

    if (!any(keep_rows)) {
      stop(
        "No complete rows remain after removing missing values from the PCA matrix. ",
        "For log-ratio data, consider returning a complete log-ratio table from ",
        "calc_logratio() or use an appropriate fill value.",
        call. = FALSE
      )
    }

    df_pivot <- df_pivot[keep_rows, , drop = FALSE]
  }

  if (nrow(df_pivot) < 3L) {
    stop("PCA requires at least three complete groups.", call. = FALSE)
  }

  zero_var <- vapply(
    df_pivot,
    function(x) {
      stats::var(x, na.rm = TRUE) == 0
    },
    logical(1)
  )

  if (any(zero_var)) {
    df_pivot <- df_pivot[, !zero_var, drop = FALSE]
  }

  if (ncol(df_pivot) < 2L) {
    stop(
      "PCA requires at least two molecular formula columns with non-zero variance.",
      call. = FALSE
    )
  }

  pca <- stats::prcomp(
    df_pivot,
    scale. = scale_pca
  )

  t_score <- data.table::as.data.table(pca$x)
  t_score[, (grp) := rownames(pca$x)]
  data.table::setcolorder(t_score, c(grp, setdiff(names(t_score), grp)))

  pc_var <- pca$sdev^2 / sum(pca$sdev^2) * 100

  xlab <- sprintf("PC1 (%.3g%%)", pc_var[1])
  ylab <- sprintf("PC2 (%.3g%%)", pc_var[2])

  x_min <- min(t_score$PC1, na.rm = TRUE)
  x_max <- max(t_score$PC1, na.rm = TRUE)

  x_pad <- diff(range(t_score$PC1, na.rm = TRUE)) * 0.15
  if (!is.finite(x_pad) || x_pad == 0) x_pad <- 1

  fig_pca <- plotly::plot_ly(
    data = t_score,
    x = ~PC1,
    y = ~PC2,
    type = "scatter",
    mode = "markers+text",
    text = t_score[[grp]],
    textposition = "right",
    textfont = list(color = "black"),
    marker = list(size = 8)
  ) |>
    plotly::layout(
      xaxis = list(title = xlab, range = c(x_min - x_pad, x_max + x_pad)),
      yaxis = list(title = ylab),
      title = ""
    )

  loadings <- data.table::as.data.table(pca$rotation)
  loadings[, mf := rownames(pca$rotation)]

  mfd2 <- merge(
    mfd,
    loadings[, .(mf, pc1_load = PC1, pc2_load = PC2)],
    by = "mf",
    all.x = TRUE
  )

  mfd2 <- mfd2[!is.na(pc1_load)]

  score_cols <- c(grp, "PC1", "PC2")

  if (!identical(class(t_score[[grp]]), class(mfd2[[grp]]))) {
    t_score[, (grp) := as.character(get(grp))]
    mfd2[, (grp) := as.character(get(grp))]
  }

  mfd2 <- t_score[, score_cols, with = FALSE][mfd2, on = grp]

  fig_vk <- uplot_vk(
    mfd = mfd2,
    z_var = "pc1_load",
    palname = palname,
    col_bar = col_bar,
    main = "Van Krevelen Diagram (colored by PC1 loadings)",
    ...
  )

  list(
    pca = pca,
    t_score = t_score,
    fig_vk = fig_vk,
    fig_pca = fig_pca,
    mfd = mfd2
  )
}
