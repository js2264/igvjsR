# ---- Session JSON export / import ----------------------------------------

#' Export an IgvSession to JSON
#'
#' Serialises an [IgvSession] to a JSON string in the IGV.js session format.
#' The result can be written to a file (for later use with [import_session()])
#' or returned as a string.
#'
#' @param session An [IgvSession] object.
#' @param file Path to write the JSON file, or `NULL` (default) to return
#'   the JSON string.
#' @return If `file` is `NULL`, the JSON string (invisibly). Otherwise writes
#'   to file and returns the JSON string invisibly.
#' @seealso [import_session()]
#' @export
#' @examples
#' \dontrun{
#' session <- IgvSession("hg38", locus = "chr1:1-100000")
#'
#' # Return as string
#' json <- export_session(session)
#'
#' # Write to file
#' export_session(session, file = "session.json")
#' }
export_session <- function(session, file = NULL) {
    stopifnot(S7::S7_inherits(session, IgvSession))

    config <- igv_genome_config(session@genome)

    if (session@tracks@n > 0L) {
        config$tracks <- igv_tracks_config(session@tracks)
    }

    if (!is.null(session@locus)) {
        config$locus <- session@locus
    }

    if (length(session@extra_config) > 0L) {
        config <- c(config, session@extra_config)
    }

    json <- jsonlite::toJSON(config, auto_unbox = TRUE, pretty = TRUE,
                             null = "null")

    if (is.null(file)) {
        return(invisible(json))
    }

    writeLines(json, file)
    invisible(json)
}

#' Import an IgvSession from JSON
#'
#' Reconstructs an [IgvSession] from a JSON file or string produced by
#' [export_session()] (or any IGV.js-compatible session JSON).
#'
#' @param x A file path to a JSON file or a JSON string.
#' @param port Port for the local file server. Defaults to the
#'   `igvjsR.port` option, or a random port.
#' @param igvjs_url URL for the IGV.js JavaScript bundle. Defaults to CDN.
#'   Set to `NULL` to use the bundled local copy.
#' @param ... Additional arguments forwarded to [IgvSession()].
#' @return An [IgvSession] object.
#' @seealso [export_session()]
#' @export
#' @examples
#' \dontrun{
#' export_session(session, "session.json")
#' session2 <- import_session("session.json")
#'
#' # Round-trip via string
#' json <- export_session(session)
#' session2 <- import_session(json)
#' }
import_session <- function(
    x,
    port = getOption("igvjsR.port", NULL),
    igvjs_url = getOption(
        "igvjsR.igvjs_url",
        "https://cdn.jsdelivr.net/npm/igv@3.1.3/dist/igv.min.js"
    ),
    ...
) {
    if (!is.character(x) || length(x) == 0L) {
        stop("'x' must be a file path or a JSON string.", call. = FALSE)
    }

    # Single string: try as file path first, then as inline JSON
    if (length(x) == 1L && file.exists(x)) {
        cfg <- jsonlite::fromJSON(x, simplifyVector = FALSE)
    } else {
        cfg <- jsonlite::fromJSON(paste(x, collapse = "\n"),
                                  simplifyVector = FALSE)
    }

    # ---- Genome ----
    if (!is.null(cfg$genome)) {
        genome <- IgvGenome(cfg$genome)
    } else if (!is.null(cfg$reference)) {
        genome <- IgvGenome(cfg$reference)
    } else {
        stop(
            "JSON must contain a 'genome' (built-in ID) or 'reference' ",
            "(custom genome object) field.",
            call. = FALSE
        )
    }

    # ---- Tracks ----
    raw_tracks <- cfg$tracks
    if (!is.null(raw_tracks) && length(raw_tracks) > 0L) {
        tracks <- IgvTracks(raw_tracks)
    } else {
        tracks <- IgvTracks()
    }

    # ---- Locus ----
    locus <- cfg$locus

    # ---- Extra top-level config fields ----
    known <- c("genome", "reference", "tracks", "locus")
    extra <- cfg[!names(cfg) %in% known]

    do.call(IgvSession, c(
        list(
            genome    = genome,
            tracks    = tracks,
            locus     = locus,
            port      = port,
            igvjs_url = igvjs_url
        ),
        extra,
        list(...)
    ))
}
