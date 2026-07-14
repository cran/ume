#' Coerce input to UME molecular formula data
#'
#' @title Coerce input to UME molecular formula data
#' @name as_mfd
#' @family check ume objects
#'
#' @description
#' Flexible entry point for molecular formula data in UME.
#'
#' `as_mfd()` normalizes column names using `ume::ume_name_dictionary`,
#' adds missing structural columns where possible, optionally calculates
#' Kendrick mass defect (`kmd`), validates required columns, and returns a
#' standardized `data.table`.
#'
#' @param mfd A `data.frame` or `data.table` containing molecular formula data.
#' @param required_cols Character vector of required UME columns.
#' @param target Character. Target dictionary context. Default is `"mfd"`.
#' @param dictionary Dictionary table used for column-name mapping.
#'   Default is `ume::ume_name_dictionary`.
#' @param add_peak_id Logical. If `TRUE`, add `peak_id` if missing.
#' @param add_kmd Logical. If `TRUE`, add `kmd` if missing and column `m`
#'   is available.
#' @param kmd_digits Integer. Number of digits used for KMD rounding.
#' @param kmd_base_mass Numeric. Kendrick base mass. Default is CH2.
#' @param track_original_names Logical. If `TRUE`, store original column-name
#'   mapping as attribute `"original_colnames"`.
#' @param ... Reserved for future extensions.
#'
#' @return
#' A standardized molecular formula `data.table` with attribute
#' `ume_type = "mfd"`.
#'
#' @export
as_mfd <- function(
    mfd,
    required_cols = c("file_id", "mz", "mf", "m", "ppm"),
    target = "mfd",
    dictionary = ume::ume_name_dictionary,
    add_peak_id = TRUE,
    add_kmd = TRUE,
    kmd_digits = 3,
    kmd_base_mass = 14.01565,
    track_original_names = TRUE,
    ...
) {

  if (!data.table::is.data.table(mfd)) {
    mfd <- data.table::as.data.table(mfd)
  } else {
    mfd <- data.table::copy(mfd)
  }

  # Build alias map from central UME dictionary ----------------------------

  alias_map_mfd <- tryCatch(
    .get_ume_alias_map(
      target = target,
      dictionary = dictionary
    ),
    error = function(e) list()
  )

  alias_map_mfd <- .merge_alias_maps(
    alias_map_mfd,
    .default_mfd_alias_map()
  )

  # Normalize column names -------------------------------------------------

  if (isTRUE(track_original_names)) {
    original_map <- .normalize_column_aliases(
      mfd,
      alias_map_mfd
    )
  } else {
    .normalize_column_aliases(
      mfd,
      alias_map_mfd
    )
    original_map <- NULL
  }

  # Add peak_id if missing -------------------------------------------------
  # In UME, peak_id identifies a peak within a spectrum. If not available,
  # it can be created from file_id + mz order.

  if (isTRUE(add_peak_id) && !"peak_id" %in% names(mfd)) {

    if (all(c("file_id", "mz") %in% names(mfd))) {
      data.table::setorder(mfd, file_id, mz)
      mfd[, peak_id := .GRP, by = .(file_id, mz)]
    } else if ("mz" %in% names(mfd)) {
      data.table::setorder(mfd, mz)
      mfd[, peak_id := .GRP, by = mz]
    }
  }

  # Add KMD if missing -----------------------------------------------------
  # KMD is only calculated if a formula mass column is available.

  if (isTRUE(add_kmd) && !"kmd" %in% names(mfd) && "m" %in% names(mfd)) {
    mfd[
      ,
      kmd := round(
        ceiling(m * 14 / kmd_base_mass) -
          m * 14 / kmd_base_mass,
        kmd_digits
      )
    ]
  }

  # Validate required columns ---------------------------------------------

  missing_cols <- setdiff(required_cols, names(mfd))

  if (length(missing_cols) > 0) {
    stop(
      "The following required columns are missing in 'mfd': ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  # Assign lightweight UME type -------------------------------------------

  data.table::setattr(
    mfd,
    "class",
    c("data.table", "data.frame")
  )

  data.table::setattr(
    mfd,
    "ume_type",
    "mfd"
  )

  if (isTRUE(track_original_names) && length(original_map)) {
    data.table::setattr(
      mfd,
      "original_colnames",
      original_map
    )
  }

  mfd[]
}
