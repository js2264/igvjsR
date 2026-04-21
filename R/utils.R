#' Null-default operator
#' @param x Left-hand value.
#' @param y Default value if `x` is `NULL`.
#' @return `x` if not `NULL`, otherwise `y`.
#' @noRd
`%||%` <- function(x, y) {
    if (is.null(x)) y else x
}

#' Normalise a file path for use with IGV.js
#'
#' If the path is already a remote URL (http, https, ftp, gs, s3), return as-is.
#' Otherwise, treat as a local file, start the file server if needed,
#' register the parent directory, and return the server URL.
#'
#' @param x A file path or URL string.
#' @return A URL string suitable for IGV.js.
#' @keywords internal
normalise_path <- function(x) {
    if (grepl("^(https?|ftp|gs|s3)://", x)) {
        return(x)
    }

    # Resolve to absolute path
    abs_path <- normalizePath(x, mustWork = TRUE)
    dir_path <- dirname(abs_path)

    base_url <- ensure_fileserver_running()
    register_served_dir(dir_path)

    paste0("http://127.0.0.1:", .igv_env$port, "/files", abs_path)
}

#' Extract file path from a Bioconductor file object or character
#'
#' Attempts to use BiocIO::resource() or Rsamtools::path() to extract the
#' underlying file path, falling back to as.character().
#'
#' @param x A file object or character path.
#' @return A character string file path.
#' @keywords internal
extract_path <- function(x) {
    if (is.character(x)) return(x)
    if (methods::is(x, "BiocFile")) {
        return(as.character(BiocGenerics::path(x)))
    }
    as.character(x)
}

#' Remove NULL elements from a list
#' @param x A list.
#' @return The list with NULL elements removed.
#' @keywords internal
compact <- function(x) {
    x[!vapply(x, is.null, logical(1L))]
}

#' Detect an index file for a BAM or VCF file
#'
#' For a BAM file, looks for `.bam.bai` and `.bai` variants.
#' For a VCF file, looks for `.vcf.gz.tbi`, `.vcf.gz.csi`, `.tbi`, `.csi`.
#'
#' @param path Absolute path to the data file.
#' @param type One of `"bam"` or `"vcf"`.
#' @return The path to the index file, or `NULL` with a warning if not found.
#' @keywords internal
detect_index <- function(path, type = c("bam", "vcf")) {
    type <- match.arg(type)
    abs_path <- normalizePath(path, mustWork = FALSE)

    candidates <- switch(type,
        bam = c(
            paste0(abs_path, ".bai"),
            sub("\\.bam$", ".bai", abs_path)
        ),
        vcf = c(
            paste0(abs_path, ".tbi"),
            paste0(abs_path, ".csi"),
            sub("\\.vcf\\.gz$", ".tbi", abs_path),
            sub("\\.vcf\\.gz$", ".csi", abs_path)
        )
    )

    for (cand in candidates) {
        if (file.exists(cand)) return(cand)
    }

    warning("No index file found for ", basename(path),
            ". IGV.js may fail to load this track.", call. = FALSE)
    NULL
}
