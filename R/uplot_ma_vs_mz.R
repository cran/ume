#' @title Plot Mass Accuracy vs m/z
#' @name uplot_ma_vs_mz
#' @family uplots
#'
#' @description
#' Generates a UME-style scatter plot showing mass accuracy (`ppm`)
#' versus mass-to-charge ratio (`m/z`). Summary statistics (median, 2.5%
#' and 97.5% quantiles) are displayed as horizontal reference lines and
#' an annotation panel.
#'
#' @inheritParams main_docu
#' @inheritDotParams uplot_wrapper
#'
#' @param ma_col Character. Column containing mass accuracy (ppm).
#'
#' @return A ggplot or plotly object.
#'
#' @examples
#' uplot_ma_vs_mz(mf_data_demo, ma_col = "ppm")
#'
#' @export
uplot_ma_vs_mz <- function(
    mfd,
    ma_col = "ppm",
    plotly = FALSE,
    ...
) {

  .aes_map <- list(x = "mz", y = ma_col)

  .uplots_require_columns(
    mfd,
    required = unique(unlist(.aes_map)),
    fun_name = "uplot_ma_vs_mz()"
  )

  mfd_plot <- mfd[is.finite(mz) & is.finite(get(ma_col)), .(mz, ppm = get(ma_col))]

  med_ppm  <- stats::median(mfd_plot$ppm)
  q025_ppm <- stats::quantile(mfd_plot$ppm, 0.025)
  q975_ppm <- stats::quantile(mfd_plot$ppm, 0.975)

  p <- ggplot2::ggplot(mfd_plot, ggplot2::aes(x = mz, y = ppm)) +
    ggplot2::geom_point(alpha = 0.7, size = 1.8, colour = "#0067a5") +
    ggplot2::geom_hline(yintercept = med_ppm,  colour = "red",   linewidth = 0.6) +
    ggplot2::geom_hline(yintercept = q025_ppm, colour = "grey40", linetype = "dashed", linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = q975_ppm, colour = "grey40", linetype = "dashed", linewidth = 0.4) +
    ggplot2::annotate(
      "label",
      x = min(mfd_plot$mz, na.rm = TRUE),
      y = max(mfd_plot$ppm, na.rm = TRUE),
      label = sprintf("Median: %.2f ppm\n2.5%%: %.2f ppm\n97.5%%: %.2f ppm",
                      med_ppm, q025_ppm, q975_ppm),
      hjust = 0, vjust = 1, size = 4,
      fill = "white", alpha = 0.75, linewidth = 0
    )

  p <- uplot_wrapper(
    p,
    title      = "Mass Accuracy vs m/z",
    map_labels = .aes_map,
    plotly     = plotly,
    ...
  )

  return(p)
}
