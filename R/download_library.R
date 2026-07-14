#' Download and Load a UME Formula Library
#'
#' @description
#' Downloads and loads a UME formula library from Zenodo.
#'
#' The function is designed to be CRAN-compliant:
#'
#' \itemize{
#'   \item It does not write to the user's file system unless `dest` is explicitly
#'     provided.
#'   \item If `dest` is provided and the file already exists, it is loaded
#'     directly and not downloaded again.
#'   \item If `dest = NULL`, the library is downloaded to a temporary file and
#'     loaded into memory only.
#'   \item Downloads are only performed in interactive sessions.
#'   \item Existing local files can also be loaded in non-interactive sessions.
#' }
#'
#' @param library Character. Name of the library file. Currently `"lib_02.rds"`
#'   or `"lib_05.rds"`.
#' @param doi Character. Zenodo DOI.
#' @param dest Character or `NULL`. Optional local file path. If provided, the
#'   library is saved there after explicit confirmation. If the file already
#'   exists, it is loaded directly.
#' @param overwrite Logical. If `TRUE`, an existing file at `dest` can be
#'   replaced after confirmation.
#' @param check_hash Logical. Check SHA-256 hash for known libraries?
#' @param stop_on_hash_mismatch Logical. If `TRUE`, a hash mismatch causes an
#'   error. If `FALSE`, only a warning is issued.
#'
#' @return A `data.table` containing the formula library, or invisible `NULL`
#'   if no download is performed.
#'
#' @export
download_library <- local({

  sha256_known <- c(
    lib_02.rds =
      "85839023b3ecfbecd4ecd9343fc5e8bcf326932cad5abd96aaf287c78043abaf",
    lib_05.rds =
      "8e42df4a5d4c600a2be129ff4cb45981fc8052734460bf29a5b2da8d4790f922"
  )

  sha256_file <- function(path) {
    if (!requireNamespace("openssl", quietly = TRUE)) {
      stop("Package 'openssl' is required for checksum verification.",
           call. = FALSE)
    }

    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)

    raw <- readBin(
      con,
      what = "raw",
      n = file.info(path)$size
    )

    unname(trimws(as.character(openssl::sha256(raw))))
  }

  check_library_hash <- function(path,
                                 library,
                                 check_hash = TRUE,
                                 stop_on_hash_mismatch = FALSE) {

    if (!isTRUE(check_hash)) {
      return(invisible(TRUE))
    }

    expected <- sha256_known[[library]]

    if (is.null(expected) || is.na(expected)) {
      return(invisible(TRUE))
    }

    observed <- sha256_file(path)

    observed <- unname(trimws(sha256_file(path)))
    expected <- unname(trimws(sha256_known[[library]]))

    if (!isTRUE(observed == expected)) {
      msg <- paste0(
        "Checksum mismatch for library file:\n",
        path,
        "\nExpected: ", expected,
        "\nObserved: ", observed
      )

      if (isTRUE(stop_on_hash_mismatch)) {
        stop(msg, call. = FALSE)
      } else {
        warning(msg, call. = FALSE)
      }

      return(invisible(FALSE))
    }

    invisible(TRUE)
  }

  load_rds_library <- function(path) {
    obj <- readRDS(path)
    data.table::as.data.table(obj)
  }

  ask_yes_no <- function(question) {
    ans <- readline(paste0(question, "\nProceed? [y/N]: "))
    tolower(trimws(ans)) %in% c("y", "yes", "j", "ja")
  }

  function(library = "lib_05.rds",
           doi = "10.5281/zenodo.17606457",
           dest = NULL,
           overwrite = FALSE,
           check_hash = TRUE,
           stop_on_hash_mismatch = FALSE) {

    if (!library %in% names(sha256_known)) {
      stop(
        "Unknown library: ", library,
        "\nAvailable libraries: ",
        paste(names(sha256_known), collapse = ", "),
        call. = FALSE
      )
    }

    record_id <- sub(".*zenodo\\.", "", doi)

    url <- sprintf(
      "https://zenodo.org/records/%s/files/%s",
      record_id,
      utils::URLencode(library, reserved = TRUE)
    )

    # ------------------------------------------------------------
    # Case 1: explicit local destination
    # ------------------------------------------------------------

    if (!is.null(dest)) {

      dest <- path.expand(dest)

      if (file.exists(dest) && !isTRUE(overwrite)) {
        message("Using existing local library: ", dest)

        lib <- load_rds_library(dest)

        check_library_hash(
          path = dest,
          library = library,
          check_hash = check_hash,
          stop_on_hash_mismatch = stop_on_hash_mismatch
        )

        return(lib)
      }

      if (!interactive()) {
        message(
          "download_library(): non-interactive session -> ",
          "no download performed."
        )
        return(invisible(NULL))
      }

      question <- paste0(
        "Download UME formula library '", library,
        "' from Zenodo and save to:\n",
        dest
      )

      if (!ask_yes_no(question)) {
        message("Cancelled.")
        return(invisible(NULL))
      }

      dest_dir <- dirname(dest)

      if (!dir.exists(dest_dir)) {
        dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
      }

      utils::download.file(
        url = url,
        destfile = dest,
        mode = "wb",
        quiet = FALSE
      )

      lib <- load_rds_library(dest)

      check_library_hash(
        path = dest,
        library = library,
        check_hash = check_hash,
        stop_on_hash_mismatch = stop_on_hash_mismatch
      )

      return(lib)
    }

    # ------------------------------------------------------------
    # Case 2: no destination -> temporary download only
    # ------------------------------------------------------------

    if (!interactive()) {
      message(
        "download_library(): non-interactive session -> ",
        "no download performed."
      )
      return(invisible(NULL))
    }

    question <- paste0(
      "Download UME formula library '", library,
      "' into memory using a temporary file?"
    )

    if (!ask_yes_no(question)) {
      message("Cancelled.")
      return(invisible(NULL))
    }

    tmp <- tempfile(
      pattern = tools::file_path_sans_ext(library),
      fileext = ".rds"
    )

    on.exit(unlink(tmp), add = TRUE)

    utils::download.file(
      url = url,
      destfile = tmp,
      mode = "wb",
      quiet = FALSE
    )

    lib <- load_rds_library(tmp)

    check_library_hash(
      path = tmp,
      library = library,
      check_hash = check_hash,
      stop_on_hash_mismatch = stop_on_hash_mismatch
    )

    lib
  }
})
