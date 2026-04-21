# ---- S7 generics for IgvSession accessors ----

#' Get tracks from an IgvSession
#'
#' @param x An `IgvSession` object.
#' @param ... Not used.
#' @return An `IgvTracks` object.
#' @export
tracks <- S7::new_generic("tracks", "x")

#' Set tracks on an IgvSession
#'
#' @param x An `IgvSession` object.
#' @param value An `IgvTracks` object or input coercible to one.
#' @export
`tracks<-` <- S7::new_generic("tracks<-", "x",
    fun = function(x, value) S7::S7_dispatch())

#' Get the genomic locus from an IgvSession
#'
#' @param x An `IgvSession` object.
#' @param ... Not used.
#' @return A character string locus, or `NULL`.
#' @export
locus <- S7::new_generic("locus", "x")

#' Set the genomic locus on an IgvSession
#'
#' @param x An `IgvSession` object.
#' @param value A character string locus (e.g. `"chr1:1-1000"`).
#' @export
`locus<-` <- S7::new_generic("locus<-", "x",
    fun = function(x, value) S7::S7_dispatch())

# ---- S7 class: IgvSession ----

#' IgvSession S7 class
#'
#' An S7 class representing a complete IGV.js genome browser session.
#' Stores the genome, tracks, locus, and configuration needed to render
#' an interactive browser widget.
#'
#' Use \code{GenomeInfoDb::genome()}, \code{tracks()}, and \code{locus()} to access session components.
#' Use \code{as_widget()} to convert to an htmlwidget for rendering.
#'
#' @param genome A genome specification: character string (e.g. `"hg38"`,
#'   `"sacCer3"`), a path to a FASTA file (e.g. `"genome.fa"`),
#'   an [IgvGenome] object, a BSgenome, TxDb, Seqinfo, or custom list.
#' @param tracks Track data: an [IgvTracks] object, file paths,
#'   Bioconductor file objects, named lists, or nested lists for group
#'   autoscaling. `NULL` for no tracks.
#' @param locus Initial genomic locus (e.g. `"chr1:1-1000"`, `"BRCA1"`).
#'   `NULL` for IGV.js default.
#' @param port Port for the local file server. Defaults to the
#'   `igvjsR.port` option, or a random port via [httpuv::randomPort()].
#' @param igvjs_url URL for the IGV.js JavaScript bundle. Defaults to CDN.
#'   Set to `NULL` to use the bundled local copy.
#' @param ... Additional fields passed to the IGV.js browser configuration
#'   (e.g. `showKaryo = TRUE`, `flanking = 1000`).
#'
#' @return An `IgvSession` object.
#'
#' @examples
#' \dontrun{
#' # Simple genome-only session
#' session <- IgvSession("sacCer3")
#'
#' # With tracks
#' session <- IgvSession("hg38",
#'     tracks = IgvTracks(ChIP = "chip.bw", Input = "input.bw"),
#'     locus = "chr1:1-50000")
#'
#' # From a local FASTA
#' session <- IgvSession("my_assembly.fa")
#'
#' # Getters
#' genome(session)   # IgvGenome
#' tracks(session)   # IgvTracks
#' locus(session)    # character or NULL
#'
#' # Setters
#' tracks(session) <- IgvTracks("new_track.bw")
#' locus(session) <- "chr2:1-5000"
#' }
#'
#' @include class-IgvGenome.R class-IgvTracks.R
#' @export
IgvSession <- S7::new_class("IgvSession",
    properties = list(
        genome       = IgvGenome,
        tracks       = IgvTracks,
        locus        = S7::class_any,
        port         = S7::class_any,
        igvjs_url    = S7::class_any,
        extra_config = S7::class_list
    ),
    constructor = function(
        genome,
        tracks = NULL,
        locus = NULL,
        port = getOption("igvjsR.port", NULL),
        igvjs_url = getOption("igvjsR.igvjs_url",
            "https://cdn.jsdelivr.net/npm/igv@3.1.3/dist/igv.min.js"),
        ...
    ) {

        # Set a random port with httpuv if not provided
        if (is.null(port)) {
            port <- httpuv::randomPort()
            options(igvjsR.port = port)
        } 

        # Coerce genome
        if (!S7::S7_inherits(genome, IgvGenome)) {
            genome <- IgvGenome(genome)
        }

        # Coerce tracks
        if (is.null(tracks)) {
            tracks <- IgvTracks()
        } else if (!S7::S7_inherits(tracks, IgvTracks)) {
            tracks <- IgvTracks(tracks)
        }

        S7::new_object(S7::S7_object(),
            genome       = genome,
            tracks       = tracks,
            locus        = locus,
            port         = as.integer(port),
            igvjs_url    = igvjs_url,
            extra_config = list(...)
        )
    },
    validator = function(self) {
        errs <- character()
        if (!S7::S7_inherits(self@genome, IgvGenome))
            errs <- c(errs, "@genome must be an IgvGenome object")
        if (!S7::S7_inherits(self@tracks, IgvTracks))
            errs <- c(errs, "@tracks must be an IgvTracks object")
        if (length(errs)) errs else NULL
    }
)

# ---- Getter methods ----
# genome() is registered as an S4 method in .onLoad() (see zzz.R)
# because new_external_generic is not compatible with devtools::load_all()

method(tracks, IgvSession) <- function(x) x@tracks
method(locus, IgvSession) <- function(x) x@locus

# ---- Setter methods ----

method(`tracks<-`, IgvSession) <- function(x, value) {
    if (!S7::S7_inherits(value, IgvTracks)) value <- IgvTracks(value)
    x@tracks <- value
    x
}

method(`locus<-`, IgvSession) <- function(x, value) {
    x@locus <- value
    x
}

# ---- Format / Print ----

method(format, IgvSession) <- function(x, ...) {
    gid <- x@genome@id
    gtype <- if (x@genome@is_builtin) "built-in" else "custom"
    nt <- x@tracks@n
    loc <- x@locus %||% "(default)"
    pt <- x@port %||% "(no port)"

    lines <- c(
        "<IgvSession>",
        paste0("  Genome: ", gid, " (", gtype, ")"),
        paste0("  Tracks: ", nt),
        paste0("  Locus:  ", loc),
        paste0("  Port:   ", pt)
    )

    paste(lines, collapse = "\n")
}

method(print, IgvSession) <- function(x, ...) {
    cat(format(x), "\n")

    if (interactive() && !isTRUE(getOption("knitr.in.progress"))) {
        w <- as_widget(x)
        tmp <- tempfile(pattern = "igv_", fileext = ".html")
        htmlwidgets::saveWidget(w, tmp, selfcontained = TRUE)

        viewer <- getOption("viewer")
        if (!is.null(viewer)) {
            # RStudio (or other IDE with viewer pane)
            viewer(tmp)
        } else {
            # Plain R console — serve via httpuv and print URL
            base <- ensure_fileserver_running()
            url <- serve_widget(tmp)
            message("Open IGV session in browser: ", url)
        }
    }

    invisible(x)
}

# ---- Convert to htmlwidget ----

#' Convert an IgvSession to an htmlwidget
#'
#' Renders the session as an interactive IGV.js browser widget suitable
#' for display in RStudio, R Markdown, Quarto, or Shiny.
#'
#' @param x An [IgvSession] object.
#' @param height Widget height (CSS string, default `"600px"`).
#' @param width Widget width (CSS string, default `NULL` for full width).
#' @param elementId Optional htmlwidget element ID.
#' @return An htmlwidget of class `igv_session`.
#' @export
as_widget <- function(x, height = "600px", width = NULL, elementId = NULL) {
    stopifnot(S7::S7_inherits(x, IgvSession))

    config <- igv_genome_config(x@genome)

    # For custom chromosome-only genomes, default to first chromosome.
    locus_out <- x@locus
    if (is.null(locus_out) && !is.null(config$reference$chromosomes) &&
        length(config$reference$chromosomes) > 0L) {
        locus_out <- config$reference$chromosomes[[1]]$name
    }

    if (x@tracks@n > 0L) {
        config$tracks <- igv_tracks_config(x@tracks)
    }

    extras <- x@extra_config
    if (length(extras) > 0L) config <- c(config, extras)

    widget_data <- list(
        config    = config,
        locus     = locus_out,
        height    = height,
        igvjs_url = x@igvjs_url
    )

    htmlwidgets::createWidget(
        name = "igv_session",
        x = widget_data,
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

# ---- Knit print (S3 method for knitr dispatch) ----

#' @export
knit_print.IgvSession <- function(x, ...) {
    w <- as_widget(x)
    knitr::knit_print(w, ...)
}
