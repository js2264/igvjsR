# ---- S7 class: IgvTracks ----

#' IgvTracks S7 class
#'
#' @include class-IgvTrack.R
#'
#' A container for one or more IGV.js track configurations. Created from
#' file paths, Bioconductor file objects, or nested lists for group
#' autoscaling. Named elements are used as display names in IGV.js.
#' Nested lists trigger group autoscaling: all tracks within the same
#' sub-list share an autoscale group.
#'
#' @param ... Track specifications: character paths/URLs, Bioconductor file
#'   objects, or lists thereof. Named arguments set the track display name.
#'   Nested lists trigger group autoscaling.
#' @return An \code{IgvTracks} object.
#' @export
#' @examples
#' \dontrun{
#' # Simple tracks
#' IgvTracks("signal.bw", "peaks.bed")
#'
#' # Named tracks
#' IgvTracks(H3K4me3 = "chip.bw", Input = "input.bw")
#'
#' # Group autoscale via nested list
#' IgvTracks(
#'   group1 = list("rep1.bw", "rep2.bw"),
#'   group2 = list("rep3.bw", "rep4.bw")
#' )
#' }
IgvTracks <- S7::new_class("IgvTracks",
    properties = list(
        tracks = S7::class_list,     # flat list of track config lists
        n      = S7::class_integer
    ),
    constructor = function(...) {
        args <- list(...)
        if (length(args) == 0L) {
            return(S7::new_object(S7::S7_object(),
                tracks = list(),
                n      = 0L
            ))
        }
        # Unwrap IgvTracks(list(...)) only when the outer wrapper is unnamed
        # (to distinguish from IgvTracks(g = list("a", "b")) which is named)
        if (length(args) == 1L && is.list(args[[1L]]) &&
            !.is_single_file_object(args[[1L]]) &&
            !is_track_config(args[[1L]]) &&
            (is.null(names(args)) || !nzchar(names(args)[1L]))) {
            args <- args[[1L]]
        }
        tracks <- .process_track_args(args)
        S7::new_object(S7::S7_object(),
            tracks = tracks,
            n      = length(tracks)
        )
    }
)

# ---- Internal track processing -------------------------------------------

#' Process the ... arguments into a flat list of track configs
#' @keywords internal
.process_track_args <- function(args) {
    nms <- names(args)
    all_tracks <- list()
    autoscale_group_id <- 0L

    for (i in seq_along(args)) {
        el <- args[[i]]
        el_name <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else NULL

        if (.is_nested_list(el)) {
            # Nested list => group autoscale
            autoscale_group_id <- autoscale_group_id + 1L
            group_name <- paste0("autoscale_group_", autoscale_group_id)
            sub_nms <- names(el)
            for (j in seq_along(el)) {
                sub_el <- el[[j]]
                sub_name <- if (!is.null(sub_nms) && nzchar(sub_nms[j])) {
                    sub_nms[j]
                } else {
                    el_name  # fall back to parent name
                }
                cfgs <- .element_to_configs(sub_el, sub_name)
                cfgs <- lapply(cfgs, function(trk) {
                    if (S7::S7_inherits(trk, IgvTrack)) {
                        trk@autoscaleGroup <- group_name
                    } else {
                        trk$autoscaleGroup <- group_name
                    }
                    trk
                })
                all_tracks <- c(all_tracks, cfgs)
            }
        } else {
            cfgs <- .element_to_configs(el, el_name)
            all_tracks <- c(all_tracks, cfgs)
        }
    }

    all_tracks
}

#' Check if an element is a "nested list" (list of tracks, not a single object)
#' @keywords internal
.is_nested_list <- function(x) {
    if (!is.list(x)) return(FALSE)
    if (.is_single_file_object(x)) return(FALSE)
    if (is_track_config(x)) return(FALSE)
    # Must have at least one element to be a nested list
    if (length(x) == 0L) return(FALSE)
    # Check that elements are track-like (strings, file objects, etc.),
    # not a single config list with unrecognised keys
    TRUE
}

#' Check if an object is a single Bioconductor file or FileList
#' @keywords internal
.is_single_file_object <- function(x) {
    methods::is(x, "BiocFile") ||
    methods::is(x, "BamFileList") ||
    methods::is(x, "BigWigFileList") ||
    methods::is(x, "GRanges") ||
    methods::is(x, "RleList")
}

#' Convert a single element to a list of IgvTrack objects (or track configs)
#' @keywords internal
.element_to_configs <- function(el, name = NULL) {
    if (S7::S7_inherits(el, IgvTrack)) {
        if (!is.null(name)) el@name <- name
        return(list(el))
    }

    if (is_track_config(el)) {
        t <- IgvTrack(el)
        if (!is.null(name)) t@name <- name
        return(list(t))
    }

    if (is.character(el) && length(el) == 1L) {
        t <- IgvTrack(el, name = name)
        return(list(t))
    }

    if (is.character(el) && length(el) > 1L) {
        return(lapply(el, function(e) IgvTrack(e)))
    }

    # Bioconductor file objects
    if (methods::is(el, "BiocFile") ||
        methods::is(el, "GRanges") ||
        methods::is(el, "RleList")) {
        cfg <- as_igv_track(el)
        if (is_track_config(cfg)) {
            t <- IgvTrack(cfg)
            if (!is.null(name)) t@name <- name
            return(list(t))
        }
        # MultiFile results
        if (is.list(cfg)) {
            return(lapply(cfg, function(c) IgvTrack(c)))
        }
        return(list(IgvTrack(cfg)))
    }

    # FileList objects
    if (methods::is(el, "BamFileList") ||
        methods::is(el, "BigWigFileList")) {
        cfgs <- as_igv_track(el)
        if (is_track_config(cfgs)) return(list(IgvTrack(cfgs)))
        return(lapply(cfgs, function(c) IgvTrack(c)))
    }

    # Fallback: try as_igv_track
    cfg <- as_igv_track(el)
    if (is_track_config(cfg)) {
        t <- IgvTrack(cfg)
        if (!is.null(name)) t@name <- name
        return(list(t))
    }
    if (is.list(cfg)) return(lapply(cfg, function(c) IgvTrack(c)))
    list(IgvTrack(cfg))
}

# ---- Print / format methods ----------------------------------------------

method(format, IgvTracks) <- function(x, ...) {
    hdr <- paste0("<IgvTracks> ", x@n, " track",
                  if (x@n != 1L) "s" else "")

    lines <- character(0)
    for (i in seq_along(x@tracks)) {
        t <- x@tracks[[i]]
        if (S7::S7_inherits(t, IgvTrack)) {
            nm  <- t@name %||% "(unnamed)"
            fmt <- t@format %||% "?"
            tp  <- t@type %||% "?"
            grp <- t@autoscaleGroup
        } else {
            nm  <- t$name %||% "(unnamed)"
            fmt <- t$format %||% "?"
            tp  <- t$type %||% "?"
            grp <- t$autoscaleGroup
        }
        tag <- paste0("  [", i, "] ", nm, " (", fmt, "/", tp, ")")
        if (!is.null(grp)) tag <- paste0(tag, " [group: ", grp, "]")
        lines <- c(lines, tag)
    }
    paste(c(hdr, lines), collapse = "\n")
}

method(print, IgvTracks) <- function(x, ...) {
    cat(format(x), "\n")
    invisible(x)
}

#' Extract the flat list of track configs from IgvTracks
#' @param tracks An `IgvTracks` object.
#' @return A list of track config lists.
#' @keywords internal
igv_tracks_config <- function(tracks) {
    lapply(tracks@tracks, function(t) {
        if (S7::S7_inherits(t, IgvTrack)) {
            igv_track_config(t)
        } else {
            t
        }
    })
}

# ---- Subsetting ----------------------------------------------------------

method(`[`, IgvTracks) <- function(x, i) {
    sub <- x@tracks[i]
    .new_igv_tracks_from_configs(sub)
}

method(`[[`, IgvTracks) <- function(x, i) {
    x@tracks[[i]]
}

method(length, IgvTracks) <- function(x) {
    x@n
}

#' Concatenate IgvTracks objects
#' @param ... `IgvTracks` objects or lists of track configs.
#' @return A new `IgvTracks` object.
#' @export
c_tracks <- function(...) {
    args <- list(...)
    all <- list()
    for (a in args) {
        if (S7::S7_inherits(a, IgvTracks)) {
            all <- c(all, a@tracks)
        } else if (is.list(a)) {
            all <- c(all, a)
        }
    }
    .new_igv_tracks_from_configs(all)
}

#' Construct IgvTracks from a pre-built list of track configs
#' @keywords internal
.new_igv_tracks_from_configs <- function(tracks) {
    obj <- IgvTracks()
    obj@tracks <- tracks
    obj@n <- length(tracks)
    obj
}
