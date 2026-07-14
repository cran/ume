#' @title H/C vs Molecular Mass Plot
#' @name uplot_hc_vs_m
#' @family uplots
#'
#' @description
#' Creates a scatter plot of the hydrogen-to-carbon ratio (H/C) versus molecular
#' mass (`nm`). Points are color-coded according to a selected intensity or
#' property column (`int_col`). This visualization follows the conceptual design
#' in Schmitt-Kopplin et al. (2010).
#'
#' @inheritParams main_docu
#' @inheritDotParams uplot_wrapper
#'
#' @return A `ggplot2` object, or a `plotly` object if `plotly = TRUE`.
#'
#' @examples
#' uplot_hc_vs_m(mf_data_demo, int_col = "norm_int")
#'
#' @export
uplot_hc_vs_m <- function(
    mfd,
    int_col   = "norm_int",
    palname   = "redblue",
    size_dots = 1.2,
    plotly    = FALSE,
    ...
) {

  zz <- NULL

  # -------------------- Declarative mapping --------------------
  .aes_map <- list(
    x      = "nm",
    y      = "hc",
    colour = int_col
  )

  # -------------------- Validation -----------------------------
  .uplots_require_columns(
    mfd,
    required = unique(unlist(.aes_map)),
    fun_name = "uplot_hc_vs_m()"
  )

  # -------------------- Prepare data ---------------------------
  mfd_plot <- mfd[, .(nm, hc, zz = as.numeric(get(int_col)))]

  # -------------------- Base plot ------------------------------
  p <- ggplot2::ggplot(
    mfd_plot,
    ggplot2::aes(x = nm, y = hc, colour = zz)
  ) +
    ggplot2::geom_point()

  # -------------------- Delegate semantics ---------------------
  p <- uplot_wrapper(
    p,
    title      = "H/C vs Molecular Mass",
    map_labels = .aes_map,
    size_dots  = size_dots,
    palname    = palname,
    plotly     = plotly,   # jetzt sauber unterstützt dank eures Wrapper-Fixes
    ...
  )

  return(p)
}
