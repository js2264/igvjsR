#' Create an interactive IGV.js genome browser widget
#'
#' Launches an interactive genome browser powered by IGV.js as an htmlwidget.
#' Works in the RStudio viewer, R Markdown documents, Quarto, and Shiny apps.
#'
#' @param genome A genome identifier string (e.g. `"hg38"`, `"sacCer3"`),
#'   a BSgenome object, or a custom genome list with `id`, `fastaURL`, etc.
#'   Use [igv_supported_genomes()] to see built-in options.
#' @param tracks Track data to display. Can be:
#'   - A `BamFile`, `BigWigFile`, `BedFile`, `VcfFile`, or `GRanges` object
#'   - A character vector of file paths or URLs
#'   - A list combining any of the above
#'   - `NULL` for no tracks (genome-only view)
#' @param locus Initial genomic locus, e.g. `"chr1:1-1000"` or a gene name
#'   like `"BRCA1"`. If `NULL`, IGV.js chooses a default.
#' @param name Optional browser title.
#' @param port Port number for the local httpuv file server. If `NULL`,
#'   uses `getOption("igvjsR.port")` or a random available port.
#' @param height Widget height (CSS string, default `"600px"`).
#' @param width Widget width (CSS string, default `NULL` for full container width).
#' @param elementId Optional htmlwidget element ID.
#' @param ... Additional fields passed to the IGV.js browser configuration
#'   (e.g. `showKaryo = TRUE`, `flanking = 1000`).
#'
#' @return An htmlwidget object.
#'
#' @examples
#' \dontrun{
#' # Simple genome-only view
#' igv_session("sacCer3")
#'
#' # BigWig tracks from URLs
#' igv_session("sacCer3", tracks = c(
#'     "https://example.com/signal.bw",
#'     "https://example.com/peaks.bed"
#' ))
#' }
#'
#' @export
igv_session <- function(genome,
                        tracks = NULL,
                        locus = NULL,
                        name = NULL,
                        port = getOption("igvjsR.port", NULL),
                        height = "600px",
                        width = NULL,
                        elementId = NULL,
                        ...) {
    # Set port option if explicitly provided
    if (!is.null(port)) {
        options(igvjsR.port = as.integer(port))
    }

    # Resolve genome
    genome_config <- resolve_genome(genome)

    # Build the IGV.js config object
    config <- list()
    if (is.list(genome_config)) {
        config$reference <- genome_config
    } else {
        config$genome <- genome_config
    }

    # Process tracks
    if (!is.null(tracks)) {
        track_configs <- process_tracks(tracks)
        flat <- flatten_tracks(track_configs)
        if (length(flat) > 0L) {
            config$tracks <- flat
        }
    }

    # Extra config fields
    extras <- list(...)
    if (length(extras) > 0L) {
        config <- c(config, extras)
    }

    # Widget data
    x <- list(
        config = config,
        locus = locus,
        height = height
    )

    htmlwidgets::createWidget(
        name = "igv_session",
        x = x,
        width = width,
        height = height,
        package = "igvjsR",
        elementId = elementId,
        sizingPolicy = htmlwidgets::sizingPolicy(
            defaultWidth = "100%",
            defaultHeight = height,
            viewer.fill = TRUE,
            browser.fill = TRUE,
            knitr.figure = FALSE,
            knitr.defaultWidth = "100%",
            knitr.defaultHeight = height
        )
    )
}

#' Print method for igv_session widgets
#'
#' Saves the widget as a self-contained HTML page and serves it via the
#' built-in httpuv server, printing the URL to the console. In knitr or
#' Shiny contexts, delegates to the default htmlwidget print method so
#' the widget renders inline.
#'
#' @param x An `igv_session` widget.
#' @param ... Ignored.
#' @return Invisibly, `x`.
#' @export
print.igv_session <- function(x, ...) {
    # In knitr or Shiny, render the widget inline
    if (isTRUE(getOption("knitr.in.progress"))) {
        NextMethod("print")
        return(invisible(x))
    }
    if (requireNamespace("shiny", quietly = TRUE) &&
        !is.null(shiny::getDefaultReactiveDomain())) {
        NextMethod("print")
        return(invisible(x))
    }

    # Save widget HTML and serve via httpuv
    ensure_fileserver_running()
    tmp <- tempfile(pattern = "igv_", fileext = ".html")
    htmlwidgets::saveWidget(x, tmp, selfcontained = TRUE)
    url <- serve_widget(tmp)
    message("Your IGV.js session is available at ", url)

    invisible(x)
}

#' Process track input into IGV.js track configurations
#'
#' Handles character vectors, single file objects, and lists of mixed types.
#'
#' @param tracks The tracks argument from [igv_session()].
#' @return A list of track configuration lists.
#' @keywords internal
process_tracks <- function(tracks) {
    if (is.character(tracks)) {
        return(lapply(tracks, function(t) as_igv_track(t)))
    }

    if (methods::is(tracks, "BamFile") ||
        methods::is(tracks, "BamFileList") ||
        methods::is(tracks, "BigWigFile") ||
        methods::is(tracks, "BigWigFileList") ||
        methods::is(tracks, "BEDFile") ||
        methods::is(tracks, "BEDGraphFile") ||
        methods::is(tracks, "VcfFile") ||
        methods::is(tracks, "GRanges")) {
        return(as_igv_track(tracks))
    }

    if (is.list(tracks)) {
        return(lapply(tracks, function(t) {
            if (is.character(t)) {
                as_igv_track(t)
            } else if (is_track_config(t)) {
                # Already a track config, normalise URLs
                t$url <- normalise_path(t$url)
                if (!is.null(t$indexURL)) {
                    t$indexURL <- normalise_path(t$indexURL)
                }
                t
            } else {
                as_igv_track(t)
            }
        }))
    }

    as_igv_track(tracks)
}

#' Shiny output binding for igv_session
#'
#' @param outputId The output variable name.
#' @param width CSS width.
#' @param height CSS height.
#' @return A Shiny output element.
#' @export
igv_session_output <- function(outputId, width = "100%", height = "600px") {
    htmlwidgets::shinyWidgetOutput(outputId, "igv_session",
                                   width = width, height = height,
                                   package = "igvjsR")
}

#' Shiny render function for igv_session
#'
#' @param expr An expression that produces an igv_session widget.
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Is `expr` a quoted expression?
#' @return A Shiny render function.
#' @export
render_igv_session <- function(expr, env = parent.frame(), quoted = FALSE) {
    if (!quoted) expr <- substitute(expr)
    htmlwidgets::shinyRenderWidget(expr, igv_session_output, env, quoted = TRUE)
}
