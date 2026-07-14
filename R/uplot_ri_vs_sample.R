#' Plot Median Relative Intensity per Sample
#'
#' @title Median Relative Intensity per Sample
#' @name uplot_ri_vs_sample
#' @family uplots
#'
#' @description
#' Creates a bar plot showing the median intensity for each sample or spectrum,
#' grouped by the column specified in `grp`.
#'
#' Groups are ordered by their median intensity. The dataset-wide median and
#' standard deviation of the selected intensity variable are included in the
#' plot title.
#'
#' Plot styling, axis-label orientation, branding, and optional Plotly
#' conversion are handled by `uplot_wrapper()`.
#'
#' @inheritParams main_docu
#' @inheritDotParams uplot_wrapper
#'
#' @param int_col Character string specifying the column containing the
#'   intensity values. Default is `"norm_int"`.
#' @param grp Character string specifying the sample or spectrum grouping
#'   column. Default is `"file_id"`.
#' @param col Character string specifying the fill colour of the bars.
#'   Default is `"grey"`.
#' @param width Numeric value specifying the bar width. Default is `0.3`.
#'
#' @return
#' A `ggplot` object, or a `plotly` object when `interactive = TRUE` is passed
#' through `...`.
#'
#' @examples
#' uplot_ri_vs_sample(
#'   mfd = mf_data_demo,
#'   int_col = "norm_int",
#'   grp = "file"
#' )
#'
#' @export
uplot_ri_vs_sample <- function(mfd,
                               int_col = "norm_int",
                               grp = "file_id",
                               col = "grey",
                               width = 0.3,
                               ...) {
  median_int <- grp_plot <- NULL

  # -------------------- Declarative mapping --------------------
  .aes_map <- list(x = grp, y = int_col)

  # -------------------- Validation -----------------------------
  .uplots_require_columns(mfd, required = unique(unlist(.aes_map)), fun_name = "uplot_ri_vs_sample()")

  if (nrow(mfd) == 0L) {
    stop("'mfd' contains no rows.", call. = FALSE)
  }

  if (!is.numeric(mfd[[int_col]])) {
    stop("Column '", int_col, "' must be numeric.", call. = FALSE)
  }

  if (!is.numeric(width) ||
      length(width) != 1L ||
      is.na(width) ||
      !is.finite(width) ||
      width <= 0) {
    stop("'width' must be a single positive numeric value.", call. = FALSE)
  }

  mfd <- data.table::as.data.table(mfd)

  # -------------------- Overall statistics ---------------------
  overall_median <- stats::median(mfd[[int_col]], na.rm = TRUE)

  overall_sd <- stats::sd(mfd[[int_col]], na.rm = TRUE)

  if (!is.finite(overall_median)) {
    stop("No finite values remain in column '", int_col, "'.", call. = FALSE)
  }

  # -------------------- Aggregation ----------------------------
  mfd_plot <- mfd[, .(median_int = stats::median(get(int_col), na.rm = TRUE)), by = grp]

  mfd_plot <- mfd_plot[is.finite(median_int)]

  if (nrow(mfd_plot) == 0L) {
    stop("No finite group medians could be calculated.", call. = FALSE)
  }

  # -------------------- Sort groups by median ------------------
  data.table::setorder(mfd_plot, median_int)

  mfd_plot[, grp_plot := factor(get(grp), levels = get(grp))]

  # -------------------- Plot title -----------------------------
  title_text <- paste0(
    "Median intensity per sample",
    "\nOverall median = ",
    round(overall_median, 3),
    "; SD = ",
    round(overall_sd, 3)
  )

  # -------------------- Base plot ------------------------------
  p <- ggplot2::ggplot(mfd_plot, ggplot2::aes(x = grp_plot, y = median_int)) +
    ggplot2::geom_col(fill = col,
                      colour = "black",
                      width = width)

  # -------------------- Delegate semantics ---------------------
  p <- uplot_wrapper(p,
                     title = title_text,
                     map_labels = .aes_map,
                     fun_label = "Median",
                     ...)

  return(p)
}
