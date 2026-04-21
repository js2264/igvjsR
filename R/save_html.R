#' Save an IGV.js session as a standalone HTML file
#'
#' Writes a self-contained HTML file with the IGV.js browser embedded,
#' suitable for sharing with collaborators who don't have R.
#'
#' @param genome An [IgvSession] object, a genome identifier string,
#'   [IgvGenome] object, BSgenome object, or custom list.
#'   When an [IgvSession] is passed, `tracks`, `locus`, and `igvjs_url`
#'   are taken from the session unless explicitly overridden.
#' @param tracks Track data: an [IgvTracks] object, or file paths, Bioconductor
#'   objects, or lists thereof.
#' @param locus Initial locus (optional).
#' @param file Output HTML file path (default `"igv_session.html"`).
#' @param title HTML page title.
#' @param igvjs_url URL for the igv.js CDN bundle. Set to `NULL` to inline
#'   the bundled copy instead.
#'
#' @return Invisibly, the output file path.
#' @export
#'
#' @examples
#' \dontrun{
#' save_igv_html("sacCer3", tracks = "signal.bw", file = "my_session.html")
#'
#' # From an IgvSession
#' session <- IgvSession("hg38", tracks = IgvTracks("chip.bw"))
#' save_igv_html(session, file = "session.html")
#' }
save_igv_html <- function(genome,
                          tracks = NULL,
                          locus = NULL,
                          file = "igv_session.html",
                          title = "IGV.js Browser",
                          igvjs_url = getOption("igvjsR.igvjs_url",
                              "https://cdn.jsdelivr.net/npm/igv@3.1.3/dist/igv.min.js")) {
    # Accept IgvSession as first argument
    if (S7::S7_inherits(genome, IgvSession)) {
        session <- genome
        genome_obj <- session@genome
        if (is.null(tracks) && session@tracks@n > 0L)
            tracks <- session@tracks
        if (is.null(locus))
            locus <- session@locus
        if (missing(igvjs_url) && !is.null(session@igvjs_url))
            igvjs_url <- session@igvjs_url
    } else if (S7::S7_inherits(genome, IgvGenome)) {
        genome_obj <- genome
    } else {
        genome_obj <- IgvGenome(genome)
    }
    config <- igv_genome_config(genome_obj)

    # Process tracks
    if (!is.null(tracks)) {
        flat <- igv_tracks_config(tracks)
        if (length(flat) > 0L) {
            config$tracks <- flat
        }
    }

    if (!is.null(locus)) {
        config$locus <- locus
    }

    config_json <- jsonlite::toJSON(config, auto_unbox = TRUE, null = "null",
                                     pretty = TRUE)

    # Read the template
    template_path <- system.file("templates", "igv_standalone.html",
                                  package = "igvjsR")
    if (!nzchar(template_path)) {
        stop("Cannot find the standalone HTML template. ",
             "Is igvjsR installed correctly?", call. = FALSE)
    }

    template <- paste(readLines(template_path, warn = FALSE), collapse = "\n")

    # Build the igv.js script tag
    if (!is.null(igvjs_url)) {
        igv_script <- paste0('<script src="', igvjs_url, '"></script>')
    } else {
        # Inline the bundled igv.js
        igv_path <- system.file("htmlwidgets", "lib", "igv", "igv.min.js",
                                 package = "igvjsR")
        igv_code <- paste(readLines(igv_path, warn = FALSE), collapse = "\n")
        igv_script <- paste0("<script>\n", igv_code, "\n</script>")
    }

    # Substitute placeholders
    html <- template
    html <- gsub("{{TITLE}}", title, html, fixed = TRUE)
    html <- gsub("{{IGV_SCRIPT}}", igv_script, html, fixed = TRUE)
    html <- gsub("{{IGV_CONFIG}}", config_json, html, fixed = TRUE)

    writeLines(html, file)
    message("Saved IGV session to: ", normalizePath(file, mustWork = FALSE))
    invisible(normalizePath(file, mustWork = FALSE))
}
