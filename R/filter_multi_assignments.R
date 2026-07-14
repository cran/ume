#' Filter multiple molecular formula assignments by mass-error medians
#'
#' @description
#' Filters multiple molecular formula assignments for the same mass peak using
#' subgroup-specific mass-error distributions.
#'
#' The function is intended for UME molecular formula data (`mfd`) and applies
#' the false-positive filtering concept of Gao et al. (2024). Multiple
#' assignments are evaluated separately for each mass spectrum, defined by
#' `file_col`. Within each spectrum, assignments belonging to the same peak are
#' compared. The assignment whose subgroup median mass error in mDa is closest
#' to zero is retained.
#'
#' @details
#' The default UME column setup assumes:
#'
#' \itemize{
#'   \item `file_id`: unique mass spectrum identifier
#'   \item `peak_id`: unique peak identifier within a spectrum
#'   \item `mf`: molecular formula
#'   \item `m`: theoretical formula mass
#'   \item `ppm`: relative mass error in ppm
#'   \item `nsp_type`: formula class/group
#'   \item `kmd`: Kendrick mass defect
#' }
#'
#' Mass error in mDa is calculated as:
#'
#' \deqn{Merr_{mDa} = m \times ppm / 1000}
#'
#' Multiple assignments are identified by duplicated combinations of
#' `file_col` and `peak_col`. Median mass errors are calculated by `file_col`
#' and `group_cols`, by default `file_id`, `nsp_type`, and `kmd`.
#'
#' @param mfd A `data.table` or `data.frame` containing molecular formula
#'   assignments.
#' @param file_col Character. Column identifying an individual mass spectrum.
#'   Default is `"file_id"`.
#' @param peak_col Character. Column identifying a mass peak. Default is
#'   `"peak_id"`.
#' @param mf_col Character. Molecular formula column. Default is `"mf"`.
#' @param formula_mass_col Character. Column containing the theoretical formula
#'   mass. Default is `"m"`.
#' @param error_ppm_col Character. Column containing the relative mass error in
#'   ppm. Default is `"ppm"`.
#' @param group_cols Character vector. Columns used to define subgroups for
#'   median mass-error estimation. Default is `c("nsp_type", "kmd")`.
#'   `file_col` is added internally and should not be included manually.
#' @param include_single_assignments Logical. If `TRUE`, formulas without
#'   multiple assignments are returned together with retained multiple
#'   assignments. If `FALSE`, only retained multiple assignments are returned.
#'   Default is `TRUE`.
#' @param median_type Integer. Quantile algorithm passed to
#'   `stats::quantile()`. Default is `8`.
#' @param tie_method Character. How to handle ties when several assignments of
#'   the same peak have identical absolute subgroup median mass errors.
#'   One of `"first"` or `"all"`. Default is `"first"`.
#' @param return Character. Either `"filtered"` or `"annotated"`.
#'   If `"filtered"`, only retained rows are returned.
#'   If `"annotated"`, all rows are returned with additional UME filter columns.
#' @param kmd_col Character. Name of the Kendrick mass defect column.
#'   If the column does not exist, it is created automatically from
#'   `formula_mass_col`. Default is `"kmd"`.
#'
#' @param kmd_digits Integer. Number of digits used when automatically
#'   calculating the Kendrick mass defect. Default is `3`.
#'
#' @param kmd_base_mass Numeric. Exact mass of the Kendrick base unit.
#'   The default is `14.01565`, corresponding to CH2.
#'
#' @return
#' A `data.table`.
#'
#' If `return = "filtered"`, rejected multiple assignments are removed.
#'
#' If `return = "annotated"`, the returned table contains additional columns:
#'
#' \itemize{
#'   \item `ume_multi_assignment`
#'   \item `ume_merr_mda`
#'   \item `ume_median_merr_mda`
#'   \item `ume_abs_median_merr_mda`
#'   \item `ume_assignment_status`
#' }
#'
#' @references
#' Gao, S. et al. (2024). Detection and Exclusion of False-Positive Molecular
#' Formula Assignments via Mass Error Distributions in UHR Mass Spectra of
#' Natural Organic Matter. Analytical Chemistry, 96, 10210-10218.
#'
#' @examples
#' \dontrun{
#' mfd_filtered <- filter_multi_assignments(mfd)
#'
#' mfd_check <- filter_multi_assignments(
#'   mfd,
#'   return = "annotated"
#' )
#'
#' mfd_only_multi <- filter_multi_assignments(
#'   mfd,
#'   include_single_assignments = FALSE
#' )
#' }
#'
#' @export


filter_multi_assignments <- function(
    mfd,
    file_col = "file_id",
    peak_col = "peak_id",
    mf_col = "mf",
    formula_mass_col = "m",
    error_ppm_col = "ppm",
    kmd_col = "kmd",
    kmd_digits = 3,
    kmd_base_mass = 14.01565,
    group_cols = c("nsp_type", "kmd"),
    include_single_assignments = TRUE,
    median_type = 8,
    tie_method = c("first", "all"),
    return = c("filtered", "annotated")
) {

  'ume_abs_median_merr_mda' <- 'ume_assignment_status' <- 'ume_median_merr_mda' <- NULL
  'ume_merr_mda' <- 'ume_multi_assignment' <- NULL

  tie_method <- match.arg(tie_method)
  return <- match.arg(return)

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  } else {
    mfd <- data.table::copy(mfd)
  }

  required_cols <- unique(c(
    file_col,
    peak_col,
    mf_col,
    formula_mass_col,
    error_ppm_col,
    setdiff(group_cols, kmd_col)
  ))

  missing_cols <- setdiff(required_cols, names(mfd))

  if (length(missing_cols) > 0) {
    stop(
      "The following required columns are missing in 'mfd': ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (!kmd_col %in% names(mfd)) {
    mfd[
      ,
      (kmd_col) := round(
        ceiling(get(formula_mass_col) * 14 / kmd_base_mass) -
          get(formula_mass_col) * 14 / kmd_base_mass,
        kmd_digits
      )
    ]
  }

  by_peak <- c(file_col, peak_col)
  by_group <- unique(c(file_col, group_cols))

  mfd[, ume_multi_assignment := .N > 1L, by = by_peak]

  mfd[
    ume_multi_assignment == TRUE,
    ume_merr_mda := get(formula_mass_col) * get(error_ppm_col) / 1000
  ]

  mfd[
    ume_multi_assignment == TRUE,
    ume_median_merr_mda := stats::quantile(
      ume_merr_mda,
      probs = 0.5,
      type = median_type,
      na.rm = TRUE
    ),
    by = by_group
  ]

  mfd[
    ume_multi_assignment == TRUE,
    ume_abs_median_merr_mda := abs(ume_median_merr_mda)
  ]

  mfd[, ume_assignment_status := "single_assignment"]

  mfd[
    ume_multi_assignment == TRUE,
    ume_assignment_status := "rejected_multi_assignment"
  ]

  if (tie_method == "first") {
    keep_idx <- mfd[
      ume_multi_assignment == TRUE &
        !is.na(ume_abs_median_merr_mda),
      .I[which.min(ume_abs_median_merr_mda)],
      by = by_peak
    ]$V1
  } else {
    keep_idx <- mfd[
      ume_multi_assignment == TRUE &
        !is.na(ume_abs_median_merr_mda),
      .I[
        ume_abs_median_merr_mda ==
          min(ume_abs_median_merr_mda, na.rm = TRUE)
      ],
      by = by_peak
    ]$V1
  }

  mfd[keep_idx, ume_assignment_status := "kept_multi_assignment"]

  if (return == "annotated") {
    return(mfd[])
  }

  if (include_single_assignments) {
    return(mfd[ume_assignment_status != "rejected_multi_assignment"][])
  }

  mfd[ume_assignment_status == "kept_multi_assignment"][]
}
