#' Save an IGV.js session as a standalone HTML file
#'
#' Writes a self-contained HTML file with the IGV.js browser embedded,
#' suitable for sharing with collaborators who don't have R.
#'
#' @param genome A genome identifier string, BSgenome object, or custom list.
#' @param tracks Track data (same as [igv_session()]).
#' @param locus Initial locus (optional).
#' @param file Output HTML file path (default `"igv_session.html"`).
#' @param title HTML page title.
#' @param igvjs_cdn URL for the igv.js CDN bundle. Set to `NULL` to inline
#'   the bundled copy instead.
#'
#' @return Invisibly, the output file path.
#' @export
#'
#' @examples
#' \dontrun{
#' save_igv_html("sacCer3", tracks = "signal.bw", file = "my_session.html")
#' }
save_igv_html <- function(genome,
                          tracks = NULL,
                          locus = NULL,
                          file = "igv_session.html",
                          title = "IGV.js Browser",
                          igvjs_cdn = "https://cdn.jsdelivr.net/npm/igv@3.1.3/dist/igv.min.js") {
    genome_config <- resolve_genome(genome)

    config <- list()
    if (is.list(genome_config)) {
        config$reference <- genome_config
    } else {
        config$genome <- genome_config
    }

    if (!is.null(tracks)) {
        track_configs <- process_tracks(tracks)
        flat <- flatten_tracks(track_configs)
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
    if (!is.null(igvjs_cdn)) {
        igv_script <- paste0('<script src="', igvjs_cdn, '"></script>')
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
