#' Create a time-flattened molecular formula data table
#'
#' @name calc_time_flattened_mfd
#'
#' @details
#' `calc_time_flattened_mfd()` collapses chromatographic molecular formula data
#' across the retention time dimension. This creates a
#' pseudo-direct-infusion-like molecular formula data table from LC-MS or other
#' chromatographic MS data.
#'
#' The function checks whether the input contains chromatographic data using
#' `ret_time_col`, which defaults to `"ret_time_min"`. If this column is missing
#' or contains only one distinct non-missing value, the function stops unless
#' `check_chromatographic = FALSE`.
#'
#' Grouping columns should contain discrete values. Default grouping columns are
#' only used if they are present in `mfd`. Numeric measurement columns are then
#' aggregated within each group. By default, `i_magnitude` is summed, while mass
#' accuracy and signal-related columns are averaged.
#'
#' @param mfd A `data.table` containing molecular formula assignment results.
#' @param ret_time_col Character string. Name of the retention time column.
#'   Defaults to `"ret_time_min"`.
#' @param check_chromatographic Logical. If `TRUE`, check whether `mfd` contains
#'   a chromatographic retention time dimension. Defaults to `TRUE`.
#' @param group_cols Character vector with columns used for grouping. Only
#'   columns present in `mfd` are used.
#' @param sum_cols Character vector with columns to sum.
#' @param mean_cols Character vector with columns to average.
#' @param check_discrete Logical. If `TRUE`, grouping columns are checked for
#'   high numbers of unique values. Defaults to `TRUE`.
#' @param max_unique_frac Numeric between `0` and `1`. If a grouping column
#'   contains more unique values than this fraction of all rows, a warning is
#'   issued. Defaults to `0.5`.
#'
#' @return A `data.table` with retention-time-flattened molecular formula data.
#'
#' @import data.table
#'
#' @export
create_time_flattened_mfd <- function(
    mfd,
    ret_time_col = "ret_time_min",
    check_chromatographic = TRUE,
    group_cols = c(
      "mf", "sample_id", "link_rawdata", "bl",
      "CRAM", "IOS", "amino_acids", "ideg_neg", "ideg_pos",
      "iterr2_neg", "iterr2_pos", "iterr_neg", "iterr_pos",
      "marine_dom", "nucleotide", "peptide", "surfactant",
      "vkey", "c", "h", "n", "o", "p", "s",
      "m_cal", "nm", "dbe", "oc", "hc", "nc", "sc", "dbe_o", "ai", "wf",
      "z", "nosc", "delg0_cox",
      "snp_check", "nsp_type", "co_tot", "nsp_tot"
    ),
    sum_cols = c("i_magnitude"),
    mean_cols = c(
      "mz", "res", "m", "ppm", "dev_n_c", "s_n", "kmd", "ppm_filt"
    ),
    check_discrete = TRUE,
    max_unique_frac = 0.5
) {
  # Work on a data.table object.
  data.table::setDT(mfd)

  # Check whether the input has a chromatographic retention time dimension.
  if (isTRUE(check_chromatographic)) {
    if (!ret_time_col %in% names(mfd)) {
      stop(
        "No retention time column found. Expected column: `",
        ret_time_col,
        "`. Set `check_chromatographic = FALSE` to skip this check.",
        call. = FALSE
      )
    }

    n_ret_time <- mfd[
      !is.na(get(ret_time_col)),
      data.table::uniqueN(get(ret_time_col))
    ]

    if (n_ret_time <= 1L) {
      stop(
        "The retention time column `",
        ret_time_col,
        "` contains only one distinct non-missing value. ",
        "The input does not appear to contain chromatographic data.",
        call. = FALSE
      )
    }
  }

  # Keep only requested grouping and aggregation columns that exist in mfd.
  group_cols <- group_cols[group_cols %in% names(mfd)]
  sum_cols   <- sum_cols[sum_cols %in% names(mfd)]
  mean_cols  <- mean_cols[mean_cols %in% names(mfd)]

  # Do not aggregate the same column twice.
  mean_cols <- setdiff(mean_cols, sum_cols)

  if (!length(group_cols)) {
    stop("No valid grouping columns found in `mfd`.", call. = FALSE)
  }

  if (!length(sum_cols) && !length(mean_cols)) {
    stop("No valid aggregation columns found in `mfd`.", call. = FALSE)
  }

  # Warn if grouping columns look continuous rather than discrete.
  if (isTRUE(check_discrete)) {
    n_rows <- nrow(mfd)
    high_unique <- character()

    for (col in group_cols) {
      n_unique <- mfd[, data.table::uniqueN(get(col))]
      unique_frac <- n_unique / n_rows

      if (unique_frac > max_unique_frac) {
        high_unique <- c(high_unique, col)
      }
    }

    if (length(high_unique)) {
      warning(
        "Some grouping columns contain many unique values and may not be ",
        "suitable as discrete grouping variables: ",
        paste(high_unique, collapse = ", "),
        call. = FALSE
      )
    }
  }

  # Build named aggregation expressions without lapply().
  agg_expr <- list(n_occurrence = quote(.N))

  for (col in sum_cols) {
    agg_expr[[col]] <- as.call(
      list(
        as.name("sum"),
        as.name(col),
        na.rm = TRUE
      )
    )
  }

  for (col in mean_cols) {
    agg_expr[[col]] <- as.call(
      list(
        as.name("mean"),
        as.name(col),
        na.rm = TRUE
      )
    )
  }

  # Aggregate over all grouping columns; retention time is intentionally omitted.
  j_expr <- as.call(c(list(as.name(".")), agg_expr))

  res <- mfd[, eval(j_expr), by = group_cols]

  # Put grouping columns first.
  data.table::setcolorder(
    res,
    c(group_cols, setdiff(names(res), group_cols))
  )

  res[]
}
