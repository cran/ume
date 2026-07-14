#' Plot Cluster Analysis and Multi-Dimensional Scaling
#'
#' @title uplot_cluster
#' @name uplot_cluster
#' @family uplots
#' @description
#' This function plots the results of a cluster analysis and a multi-dimensional
#' scaling (MDS) plot based on molecular formula data.
#'
#' @details
#' The input data are first converted to a wide sample-by-feature matrix using
#' [as_ume_matrix()]. A dissimilarity matrix is then calculated with
#' `vegan::vegdist()`, followed by hierarchical clustering and non-metric MDS.
#'
#' The default distance method is `"euclidean"`, which is suitable for
#' log-ratio transformed data such as `logratio_value` and also valid for
#' normalized intensities. For non-negative intensity data such as `norm_int`,
#' `"bray"` can be a useful alternative.
#'
#' @inheritParams main_docu
#' @param dist_method Character or NULL. Distance method passed to
#'   `vegan::vegdist()`. If `NULL`, `"euclidean"` is used for
#'   `int_col = "logratio_value"` and `"bray"` otherwise.
#' @param hclust_method Character. Clustering method passed to [stats::hclust()].
#'   Default is `"average"`.
#' @param scale_distance Logical. If `TRUE`, distances are multiplied by 100.
#'   Default is `FALSE`.
#' @param ... Additional arguments passed to `vegan::vegdist()`.
#'
#' @import data.table vegan
#' @importFrom plotly plot_ly layout
#' @return
#' A named list with two elements:
#'
#' \describe{
#'   \item{\code{dendrogram}}{
#'     A \code{recordedplot} object containing the hierarchical clustering
#'     dendrogram.
#'   }
#'
#'   \item{\code{mds}}{
#'     A \code{plotly} object representing the two-dimensional MDS scatter plot.
#'   }
#' }
#'
#' @examples
#' out <- uplot_cluster(
#'   mfd = mf_data_demo,
#'   grp = "file_id",
#'   int_col = "norm_int"
#' )
#'
#' out$dendrogram
#' out$mds
#'
#' \dontrun{
#' mfd_lr <- calc_logratio(
#'   mfd = mf_data_demo,
#'   method = "clr",
#'   zero = "min"
#' )
#'
#' out_lr <- uplot_cluster(
#'   mfd = mfd_lr,
#'   grp = "file_id",
#'   int_col = "logratio_value",
#'   dist_method = "euclidean"
#' )
#' }
#'
#' @note
#' For CLR/ALR-transformed log-ratio values, use `dist_method = "euclidean"`.
#' For non-negative normalized intensities, `dist_method = "bray"` is also
#' commonly used.
#'
#' @export
uplot_cluster <- function(mfd,
                          grp = "file_id",
                          int_col = "norm_int",
                          dist_method = NULL,
                          hclust_method = "average",
                          scale_distance = FALSE,
                          ...) {

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  }

  if (is.null(dist_method)) {

    if (identical(int_col, "logratio_value")) {
      dist_method <- "euclidean"
    } else {
      dist_method <- "bray"
    }
  }

  if (!grp %in% names(mfd)) {
    stop("Data table must contain a column named '", grp, "'.",
         call. = FALSE)
  }

  if (!"mf" %in% names(mfd)) {
    stop("Data table must contain a column named 'mf'.", call. = FALSE)
  }

  if (!int_col %in% names(mfd)) {
    stop("Data table must contain a column named '", int_col, "'.",
         call. = FALSE)
  }

  if (!is.character(dist_method) ||
      length(dist_method) != 1L ||
      is.na(dist_method) ||
      !nzchar(dist_method)) {
    stop("'dist_method' must be a single non-empty character value.",
         call. = FALSE)
  }

  if (!is.character(hclust_method) ||
      length(hclust_method) != 1L ||
      is.na(hclust_method) ||
      !nzchar(hclust_method)) {
    stop("'hclust_method' must be a single non-empty character value.",
         call. = FALSE)
  }

  if (!is.logical(scale_distance) ||
      length(scale_distance) != 1L ||
      is.na(scale_distance)) {
    stop("'scale_distance' must be TRUE or FALSE.", call. = FALSE)
  }

  if (length(unique(mfd[[grp]])) <= 2) {
    stop(
      "Statistical evaluation requires more than 2 unique values in the ",
      "grouping column '", grp, "'.",
      call. = FALSE
    )
  }

  df_pivot <- as_ume_matrix(
    mfd = mfd,
    grp = grp,
    feature_col = "mf",
    value_col = int_col,
    fun.aggregate = mean,
    fill = 0,
    as_matrix = TRUE
  )

  if (anyNA(df_pivot)) {
    stop("The feature matrix contains NA values.", call. = FALSE)
  }

  if (any(!is.finite(df_pivot))) {
    stop("The feature matrix contains non-finite values.", call. = FALSE)
  }

  if (any(df_pivot < 0) && dist_method %in% c("bray", "kulczynski",
                                              "jaccard", "gower",
                                              "altGower", "morisita",
                                              "horn", "mountford",
                                              "raup", "binomial",
                                              "chao", "cao", "mahalanobis")) {
    warning(
      "The selected distance method may be inappropriate for negative values. ",
      "For log-ratio values, use dist_method = 'euclidean'.",
      call. = FALSE
    )
  }

  dist_matrix <- vegan::vegdist(
    x = df_pivot,
    method = dist_method,
    ...
  )

  if (scale_distance) {
    dist_matrix <- dist_matrix * 100
  }

  hclust_result <- stats::hclust(
    d = dist_matrix,
    method = hclust_method
  )

  plot(
    hclust_result,
    main = "",
    xlab = "Samples",
    sub = "",
    cex = 0.8
  )

  dendrogram_plot <- grDevices::recordPlot()

  invisible(
    capture.output(
      mds_result <- vegan::metaMDS(
        dist_matrix,
        k = 2
      ),
      file = NULL
    )
  )

  mds_plot <- plotly::plot_ly(
    type = "scatter",
    mode = "markers",
    x = mds_result$points[, 1],
    y = mds_result$points[, 2],
    text = rownames(df_pivot),
    marker = list(
      color = mds_result$points[, 1],
      colorscale = "Viridis",
      size = 10
    )
  ) |>
    plotly::layout(
      xaxis = list(title = "MDS Axis 1"),
      yaxis = list(title = "MDS Axis 2")
    )

  list(
    dendrogram = dendrogram_plot,
    mds = mds_plot
  )
}
