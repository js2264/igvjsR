# ---- S4 generic: as_igv_track ----

#' Convert an object to an IGV.js track configuration
#'
#' S4 generic that dispatches on Bioconductor file classes (and plain
#' character paths) to produce a list matching the IGV.js track
#' configuration schema.
#'
#' @param x A file object or path.
#' @param name Display name for the track.
#' @param color Track colour (CSS string or hex).
#' @param height Track height in pixels.
#' @param displayMode Display mode: `"EXPANDED"`, `"SQUISHED"`, or `"COLLAPSED"`.
#' @param autoscale Logical; whether to auto-scale the data range.
#' @param min Minimum data value (for quantitative tracks).
#' @param max Maximum data value (for quantitative tracks).
#' @param visibilityWindow Maximum window size (bp) for which features are loaded.
#' @param ... Additional IGV.js track config fields.
#' @return A list (or list of lists) representing IGV.js track configuration(s).
#' @export
methods::setGeneric("as_igv_track", function(x, name = NULL, color = NULL,
                                              height = NULL,
                                              displayMode = NULL,
                                              autoscale = NULL,
                                              min = NULL, max = NULL,
                                              visibilityWindow = NULL,
                                              ...) {
    methods::standardGeneric("as_igv_track")
})

#' Build common track fields
#' @keywords internal
build_track_config <- function(url, format, type, name = NULL, color = NULL,
                               height = NULL, displayMode = NULL,
                               autoscale = NULL, min = NULL, max = NULL,
                               visibilityWindow = NULL, indexURL = NULL,
                               ...) {
    cfg <- list(
        url = url,
        format = format,
        type = type,
        name = name,
        color = color,
        height = height,
        displayMode = displayMode,
        autoscale = autoscale,
        min = min,
        max = max,
        visibilityWindow = visibilityWindow,
        indexURL = indexURL
    )
    extras <- list(...)
    cfg <- c(cfg, extras)
    compact(cfg)
}

# ---- character method (auto-detect from extension) ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "character", function(x, name = NULL,
                                                          color = NULL,
                                                          height = NULL,
                                                          displayMode = NULL,
                                                          autoscale = NULL,
                                                          min = NULL,
                                                          max = NULL,
                                                          visibilityWindow = NULL,
                                                          ...) {
    if (length(x) > 1L) {
        return(lapply(x, as_igv_track, name = name, color = color,
                      height = height, displayMode = displayMode,
                      autoscale = autoscale, min = min, max = max,
                      visibilityWindow = visibilityWindow, ...))
    }

    info <- detect_format(x)
    url <- normalise_path(x)

    idx_url <- NULL
    if (info$format == "bam") {
        idx <- detect_index(x, "bam")
        if (!is.null(idx)) idx_url <- normalise_path(idx)
    } else if (info$format %in% c("vcf", "vcf.gz")) {
        idx <- detect_index(x, "vcf")
        if (!is.null(idx)) idx_url <- normalise_path(idx)
    }

    track_name <- name %||% basename(x)

    build_track_config(
        url = url, format = info$format, type = info$type,
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow,
        indexURL = idx_url, ...
    )
})

#' Detect IGV.js format and type from a file path
#' @param path File path or URL.
#' @return A list with `format` and `type`.
#' @keywords internal
detect_format <- function(path) {
    lc <- tolower(basename(path))

    if (grepl("\\.bam$", lc))          return(list(format = "bam",       type = "alignment"))
    if (grepl("\\.cram$", lc))         return(list(format = "cram",      type = "alignment"))
    if (grepl("\\.bw$|\\.bigwig$", lc)) return(list(format = "bigwig",   type = "wig"))
    if (grepl("\\.bb$|\\.bigbed$", lc)) return(list(format = "bigbed",   type = "annotation"))
    if (grepl("\\.vcf\\.gz$", lc))     return(list(format = "vcf",       type = "variant"))
    if (grepl("\\.vcf$", lc))          return(list(format = "vcf",       type = "variant"))
    if (grepl("\\.bed\\.gz$", lc))     return(list(format = "bed",       type = "annotation"))
    if (grepl("\\.bed$", lc))          return(list(format = "bed",       type = "annotation"))
    if (grepl("\\.narrowpeak$", lc))   return(list(format = "narrowPeak", type = "annotation"))
    if (grepl("\\.broadpeak$", lc))    return(list(format = "broadPeak", type = "annotation"))
    if (grepl("\\.gff3?$", lc))        return(list(format = "gff3",      type = "annotation"))
    if (grepl("\\.gtf$", lc))          return(list(format = "gtf",       type = "annotation"))
    if (grepl("\\.bedgraph$", lc))     return(list(format = "bedgraph",  type = "wig"))
    if (grepl("\\.wig$", lc))          return(list(format = "wig",       type = "wig"))
    if (grepl("\\.seg$", lc))          return(list(format = "seg",       type = "seg"))

    warning("Cannot detect format from extension of '", basename(path),
            "'. Defaulting to 'bed'.", call. = FALSE)
    list(format = "bed", type = "annotation")
}

# ---- BamFile method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BamFile", function(x, name = NULL,
                                                         color = NULL,
                                                         height = NULL,
                                                         displayMode = NULL,
                                                         autoscale = NULL,
                                                         min = NULL,
                                                         max = NULL,
                                                         visibilityWindow = NULL,
                                                         ...) {
    bam_path <- extract_path(x)
    url <- normalise_path(bam_path)

    idx <- detect_index(bam_path, "bam")
    idx_url <- if (!is.null(idx)) normalise_path(idx) else NULL

    track_name <- name %||% basename(bam_path)

    build_track_config(
        url = url, format = "bam", type = "alignment",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow,
        indexURL = idx_url, ...
    )
})

# ---- BamFileList method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BamFileList", function(x, name = NULL,
                                                             color = NULL,
                                                             height = NULL,
                                                             displayMode = NULL,
                                                             autoscale = NULL,
                                                             min = NULL,
                                                             max = NULL,
                                                             visibilityWindow = NULL,
                                                             ...) {
    nms <- if (!is.null(name) && length(name) == length(x)) name else NULL
    lapply(seq_along(x), function(i) {
        nm <- if (!is.null(nms)) nms[i] else NULL
        as_igv_track(x[[i]], name = nm, color = color, height = height,
                     displayMode = displayMode, autoscale = autoscale,
                     min = min, max = max,
                     visibilityWindow = visibilityWindow, ...)
    })
})

# ---- BigWigFile method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BigWigFile", function(x, name = NULL,
                                                            color = NULL,
                                                            height = NULL,
                                                            displayMode = NULL,
                                                            autoscale = NULL,
                                                            min = NULL,
                                                            max = NULL,
                                                            visibilityWindow = NULL,
                                                            ...) {
    bw_path <- extract_path(x)
    url <- normalise_path(bw_path)
    track_name <- name %||% basename(bw_path)

    build_track_config(
        url = url, format = "bigwig", type = "wig",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow, ...
    )
})

# ---- BigWigFileList method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BigWigFileList", function(x, name = NULL,
                                                                color = NULL,
                                                                height = NULL,
                                                                displayMode = NULL,
                                                                autoscale = NULL,
                                                                min = NULL,
                                                                max = NULL,
                                                                visibilityWindow = NULL,
                                                                ...) {
    nms <- if (!is.null(name) && length(name) == length(x)) name else NULL
    lapply(seq_along(x), function(i) {
        nm <- if (!is.null(nms)) nms[i] else NULL
        as_igv_track(x[[i]], name = nm, color = color, height = height,
                     displayMode = displayMode, autoscale = autoscale,
                     min = min, max = max,
                     visibilityWindow = visibilityWindow, ...)
    })
})

# ---- BedFile method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BEDFile", function(x, name = NULL,
                                                         color = NULL,
                                                         height = NULL,
                                                         displayMode = NULL,
                                                         autoscale = NULL,
                                                         min = NULL,
                                                         max = NULL,
                                                         visibilityWindow = NULL,
                                                         ...) {
    bed_path <- extract_path(x)
    url <- normalise_path(bed_path)
    track_name <- name %||% basename(bed_path)

    build_track_config(
        url = url, format = "bed", type = "annotation",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow, ...
    )
})

# ---- BedGraphFile method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "BEDGraphFile", function(x, name = NULL,
                                                              color = NULL,
                                                              height = NULL,
                                                              displayMode = NULL,
                                                              autoscale = NULL,
                                                              min = NULL,
                                                              max = NULL,
                                                              visibilityWindow = NULL,
                                                              ...) {
    bg_path <- extract_path(x)
    url <- normalise_path(bg_path)
    track_name <- name %||% basename(bg_path)

    build_track_config(
        url = url, format = "bedgraph", type = "wig",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow, ...
    )
})

# ---- VcfFile method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "VcfFile", function(x, name = NULL,
                                                         color = NULL,
                                                         height = NULL,
                                                         displayMode = NULL,
                                                         autoscale = NULL,
                                                         min = NULL,
                                                         max = NULL,
                                                         visibilityWindow = NULL,
                                                         ...) {
    vcf_path <- extract_path(x)
    url <- normalise_path(vcf_path)

    idx <- detect_index(vcf_path, "vcf")
    idx_url <- if (!is.null(idx)) normalise_path(idx) else NULL

    track_name <- name %||% basename(vcf_path)

    build_track_config(
        url = url, format = "vcf", type = "variant",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow,
        indexURL = idx_url, ...
    )
})

# ---- GRanges method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "GRanges", function(x, name = NULL,
                                                         color = NULL,
                                                         height = NULL,
                                                         displayMode = NULL,
                                                         autoscale = NULL,
                                                         min = NULL,
                                                         max = NULL,
                                                         visibilityWindow = NULL,
                                                         ...) {
    tmp <- tempfile(fileext = ".bed")
    rtracklayer::export(x, tmp, format = "bed")
    url <- normalise_path(tmp)
    track_name <- name %||% "GRanges"

    build_track_config(
        url = url, format = "bed", type = "annotation",
        name = track_name, color = color, height = height,
        displayMode = displayMode, autoscale = autoscale,
        min = min, max = max, visibilityWindow = visibilityWindow, ...
    )
})

# ---- list method ----

#' @rdname as_igv_track
#' @export
methods::setMethod("as_igv_track", "list", function(x, name = NULL,
                                                      color = NULL,
                                                      height = NULL,
                                                      displayMode = NULL,
                                                      autoscale = NULL,
                                                      min = NULL,
                                                      max = NULL,
                                                      visibilityWindow = NULL,
                                                      ...) {
    # If the list looks like it's already a track config (has 'url' and 'type'),
    # return it as-is after normalising the URL
    if (!is.null(x$url) && !is.null(x$type)) {
        x$url <- normalise_path(x$url)
        if (!is.null(x$indexURL)) {
            x$indexURL <- normalise_path(x$indexURL)
        }
        return(x)
    }

    # Otherwise, recurse over elements
    lapply(x, function(el) {
        as_igv_track(el, name = name, color = color, height = height,
                     displayMode = displayMode, autoscale = autoscale,
                     min = min, max = max,
                     visibilityWindow = visibilityWindow, ...)
    })
})

#' Flatten a potentially nested list of track configs into a flat list
#'
#' Tracks can be returned individually or as nested lists. This function
#' flattens them into a single list of track config lists.
#'
#' @param tracks A track config list, or a list of track config lists.
#' @return A flat list of track configuration lists.
#' @keywords internal
flatten_tracks <- function(tracks) {
    if (is.null(tracks)) return(list())

    # A single track config: has 'url' and 'type' at top level
    if (is_track_config(tracks)) {
        return(list(tracks))
    }

    # A list of items — could be mix of track configs and nested lists
    result <- list()
    for (item in tracks) {
        if (is_track_config(item)) {
            result <- c(result, list(item))
        } else if (is.list(item)) {
            result <- c(result, flatten_tracks(item))
        }
    }
    result
}

#' Check if a list looks like a single IGV.js track configuration
#' @param x A list.
#' @return Logical.
#' @keywords internal
is_track_config <- function(x) {
    is.list(x) && !is.null(x$url) && !is.null(x$type)
}
