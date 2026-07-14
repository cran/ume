# Add metainformation derived from known_mf ####

#' Add metainformation derived from ume::known_mf
#'
#' @title Add metainformation derived from ume::known_mf
#' @name add_known_mf
#' @family Formula assignment
#'
#' @description
#' Annotate molecular formulas using metadata from `ume::known_mf`.
#'
#' The function joins molecular formulas with predefined molecular formula
#' categories such as:
#'
#' \itemize{
#'   \item `CRAM`
#'   \item `marine_dom`
#'   \item `surfactant`
#'   \item `peptide`
#'   \item `nucleotide`
#' }
#'
#' Categories are controlled through `ume::ume_name_dictionary`
#' using entries with:
#'
#' \preformatted{
#' semantic_type == "formula_category"
#' }
#'
#' This allows centralized management of active categories and labels.
#'
#' The function works with:
#'
#' \itemize{
#'   \item character vectors of molecular formulas,
#'   \item `data.frame`s,
#'   \item and `data.table`s.
#' }
#'
#' @details
#' Molecular formulas are matched against `known_mf`.
#'
#' If `wide = FALSE` (default), matching categories are returned as a
#' comma-separated character column named `categories`.
#'
#' If `wide = TRUE`, one numeric column per category is returned
#' (`CRAM`, `surfactant`, ...).
#'
#' Category selection is dynamically controlled through
#' `ume::ume_name_dictionary`, allowing centralized management of
#' known molecular formula categories.
#'
#' @inheritParams main_docu
#'
#' @param mf_col Character. Name of the molecular formula column if `mfd`
#'   is a table. Default is `"mf"`.
#'
#' @param known_mf A `data.table` containing known molecular formulas and
#'   their assigned categories. Default is `ume::known_mf`.
#'
#' @param category_dictionary A `data.table` containing molecular formula
#'   category definitions. Default is `ume::ume_name_dictionary`.
#'
#' @param wide Logical.
#'
#' If `FALSE` (default), return a single comma-separated `categories` column.
#'
#' If `TRUE`, create one column per category (`CRAM`, `surfactant`, ...).
#'
#' @param ... Reserved for future extensions.
#'
#' @return
#' A `data.table` containing the original input plus additional
#' molecular formula category information.
#'
#' @examples
#'
#' \dontshow{
#' old_threads <- data.table::setDTthreads(1)
#' }
#'
#' # Character vector input
#' add_known_mf(
#'   c("C10H12O5", "C20H30O10")
#' )
#'
#' # Molecular formula table
#' add_known_mf(
#'   mfd = mf_data_demo
#' )
#'
#' # Wide format
#' add_known_mf(
#'   mfd = mf_data_demo,
#'   wide = TRUE
#' )
#'
#' \dontshow{
#' data.table::setDTthreads(old_threads)
#' }
#'
#' @references
#' **CRAM**
#'
#' Hertkorn N., Benner R., Frommberger M., Schmitt-Kopplin P., Witt M.,
#' Kaiser K., Kettrup A., Hedges J.I. (2006).
#' Characterization of a major refractory component of marine dissolved
#' organic matter.
#' *Geochimica et Cosmochimica Acta*, **70**, 2990-3010.
#' \doi{10.1016/j.gca.2006.03.021}
#'
#' **Surfactants**
#'
#' Lechtenfeld O.J., Koch B.P., Gasparovic B., Frka S., Witt M.,
#' Kattner G. (2013).
#' The influence of salinity on the molecular and optical properties of
#' surface microlayers in a karstic estuary.
#' *Marine Chemistry*, **150**, 25-38.
#' \doi{10.1016/j.marchem.2013.01.006}
#'
#' **Ideg**
#'
#' Flerus R., Lechtenfeld O.J., Koch B.P., McCallister S.L.,
#' Schmitt-Kopplin P., Benner R., Kaiser K., Kattner G. (2012).
#' A molecular perspective on the ageing of marine dissolved organic matter.
#' *Biogeosciences*, **9**, 1935-1955.
#' \doi{10.5194/bg-9-1935-2012}
#'
#' **iTerr**
#'
#' Medeiros P.M., Seidel M., Niggemann J., Spencer R.G.M., Hernes P.J.,
#' Yager P.L., Miller W.L., Dittmar T., Hansell D.A. (2016).
#' A novel molecular approach for tracing terrigenous dissolved organic
#' matter into the deep ocean.
#' *Global Biogeochemical Cycles*, **30**, 689-699.
#' \doi{10.1002/2015gb005320}
#'
#' @keywords misc
#' @import data.table
#' @author Boris P. Koch
#' @export

add_known_mf <- function(
    mfd,
    mf_col = "mf",
    known_mf = ume::known_mf,
    category_dictionary = ume::ume_name_dictionary,
    wide = FALSE,
    ...
) {

  categories <- category <- mf <- mf_kf_id <- semantic_type <- NULL

  # Ensure known_mf is a data.table ----------------------------------------

  if (!data.table::is.data.table(known_mf)) {
    known_mf <- data.table::as.data.table(known_mf)
  }

  if (!all(c("mf", "category") %in% names(known_mf))) {
    stop(
      "'known_mf' must contain the columns 'mf' and 'category'.",
      call. = FALSE
    )
  }

  # Handle input -----------------------------------------------------------

  if (is.character(mfd)) {

    dt <- data.table::data.table(mf = mfd)

  } else {

    if (!mf_col %in% names(mfd)) {
      stop(
        "Column '", mf_col, "' not found in input table.",
        call. = FALSE
      )
    }

    dt <- data.table::as.data.table(mfd)

    if (mf_col != "mf") {
      data.table::setnames(dt, mf_col, "mf")
    }
  }

  # Read active formula categories from dictionary -------------------------

  if (!data.table::is.data.table(category_dictionary)) {
    category_dictionary <- data.table::as.data.table(category_dictionary)
  }

  if (!"semantic_type" %in% names(category_dictionary)) {
    stop(
      "'category_dictionary' must contain the column 'semantic_type'.",
      call. = FALSE
    )
  }

  category_name_col <- if ("name_pattern" %in% names(category_dictionary)) {
    "name_pattern"
  } else if ("ume_name" %in% names(category_dictionary)) {
    "ume_name"
  } else if ("label" %in% names(category_dictionary)) {
    "label"
  } else {
    stop(
      "'category_dictionary' must contain one of: ",
      "'name_pattern', 'ume_name', or 'label'.",
      call. = FALSE
    )
  }

  categ <- category_dictionary[
    semantic_type == "formula_category",
    unique(get(category_name_col))
  ]

  # Restrict known_mf to formulas present in the input ---------------------

  unique_mfs <- unique(dt$mf)

  kmf <- known_mf[
    mf %in% unique_mfs &
      category %in% categ
  ]

  # Create comma-separated categories column -------------------------------

  category_map <- kmf[
    ,
    .(
      categories = paste(
        unique(category),
        collapse = ", "
      )
    ),
    by = mf
  ]

  dt <- category_map[dt, on = "mf"]

  # Optional wide output: one column per category --------------------------

  if (isTRUE(wide)) {

    value_var <- if ("mf_kf_id" %in% names(kmf)) {
      "mf_kf_id"
    } else {
      "category"
    }

    kmf_wide <- data.table::dcast(
      kmf,
      mf ~ category,
      fun.aggregate = length,
      fill = 0,
      value.var = value_var
    )

    dt <- kmf_wide[dt, on = "mf"]

    category_cols <- intersect(categ, names(dt))

    for (col in category_cols) {
      data.table::set(
        dt,
        i = which(is.na(dt[[col]])),
        j = col,
        value = 0L
      )
    }
  }

  # Legacy compatibility: surfactant should not contain NA if present -------

  if ("surfactant" %in% names(dt)) {
    dt[is.na(surfactant), surfactant := 0]
  }

  dt[]
}
