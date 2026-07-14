#' Find KEGG pathways for molecular formulas
#'
#' Internal helper to search KEGG compounds by molecular formula and return
#' linked KEGG pathways. The function uses `KEGGREST` only if it is installed,
#' avoiding additional dependencies on UME.
#'
#' @param formulas Character vector of molecular formulas, e.g. `"C6H12O6"`.
#' @param verbose Logical scalar. If `TRUE`, print a short progress message.
#'
#' @return
#' A `data.table` with one row per formula-compound-pathway relation and the
#' columns:
#' \describe{
#'   \item{formula}{Input molecular formula.}
#'   \item{compound_id}{KEGG compound identifier, e.g. `"cpd:C00031"`.}
#'   \item{map_id}{KEGG pathway/map identifier.}
#'   \item{pathway_name}{KEGG pathway name.}
#' }
#'
#' Returns an empty `data.table` if no matches are found.
#' @details
#' Each molecular formula may trigger multiple KEGG REST queries. For large
#' formula lists the function can be slow and should therefore be used
#' selectively.
#'
#' @examples
#' \dontrun{
#' dt <- find_kegg_pathways_by_formula(
#'   formulas = c(
#'     "C6H12O6",
#'     "C5H11NO2",
#'     "C3H7NO2"
#'   )
#' )
#'
#' head(dt)
#' }
#'
#' @keywords internal

find_kegg_pathways_by_formula <- function(formulas,
                                             verbose = TRUE) {
  formula <- compound_id <- map_id <- pathway_name <- NULL

  if (!requireNamespace("KEGGREST", quietly = TRUE)) {
    stop(
      "Package 'KEGGREST' is required for KEGG lookup. ",
      "Install it with BiocManager::install('KEGGREST').",
      call. = FALSE
    )
  }

  formulas <- unique(as.character(formulas))
  formulas <- formulas[!is.na(formulas) & nzchar(formulas)]

  if (length(formulas) == 0L) {
    return(data.table::data.table(
      formula = character(),
      compound_id = character(),
      map_id = character(),
      pathway_name = character()
    ))
  }

  # Search KEGG compounds for one molecular formula.
  find_compounds_by_formula <- function(formula_i) {
    res <- tryCatch(
      KEGGREST::keggFind("compound", formula_i, "formula"),
      error = function(e) character()
    )

    if (length(res) == 0L) {
      return(character())
    }

    names(res)
  }

  # Retrieve linked pathway IDs for one KEGG compound.
  get_pathways_for_compound <- function(compound_id_i) {
    res <- tryCatch(
      KEGGREST::keggLink("pathway", compound_id_i),
      error = function(e) character()
    )

    if (length(res) == 0L) {
      return(character())
    }

    unique(sub("^path:", "", unname(res)))
  }

  result_list <- lapply(formulas, function(formula_i) {
    compound_ids <- find_compounds_by_formula(formula_i)

    if (length(compound_ids) == 0L) {
      return(NULL)
    }

    data.table::rbindlist(
      lapply(compound_ids, function(compound_id_i) {
        pathway_ids <- get_pathways_for_compound(compound_id_i)

        if (length(pathway_ids) == 0L) {
          return(NULL)
        }

        data.table::data.table(
          formula = formula_i,
          compound_id = compound_id_i,
          map_id = pathway_ids
        )
      }),
      use.names = TRUE,
      fill = TRUE
    )
  })

  result_dt <- data.table::rbindlist(
    result_list,
    use.names = TRUE,
    fill = TRUE
  )

  if (nrow(result_dt) == 0L) {
    return(data.table::data.table(
      formula = character(),
      compound_id = character(),
      map_id = character(),
      pathway_name = character()
    ))
  }

  # Fetch pathway names once for all unique pathway IDs.
  pathway_ids <- unique(result_dt$map_id)

  pathway_names <- tryCatch(
    KEGGREST::keggList(pathway_ids),
    error = function(e) character()
  )

  pathway_dt <- data.table::data.table(
    map_id = names(pathway_names),
    pathway_name = as.character(pathway_names)
  )

  result_dt <- pathway_dt[result_dt, on = "map_id"]

  data.table::setcolorder(
    result_dt,
    c("formula", "compound_id", "map_id", "pathway_name")
  )

  if (isTRUE(verbose)) {
    message(
      "Found ",
      nrow(result_dt),
      " formula-compound-pathway relation(s)."
    )
  }

  result_dt[]
}
