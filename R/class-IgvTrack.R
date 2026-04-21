# ---- S7 class: IgvTrack ----

#' IgvTrack S7 class
#'
#' Represents a single IGV.js track. Properties mirror the IGV.js
#' track configuration schema. An IgvTrack can be created from a URL
#' string, a Bioconductor file object, or a pre-built config list.
#'
#' @param x A track source: character URL/path, Bioconductor file object,
#'   GRanges, RleList, or a list with \code{url} and \code{type}.
#' @param name Display name for the track.
#' @param type IGV.js track type (e.g. \code{"wig"}, \code{"annotation"},
#'   \code{"alignment"}, \code{"variant"}, \code{"interact"}).
#' @param format Data format (e.g. \code{"bigwig"}, \code{"bed"}, \code{"bam"}).
#' @param color Track colour (CSS string or hex).
#' @param height Track height in pixels.
#' @param minHeight Minimum track height.
#' @param maxHeight Maximum track height.
#' @param visibilityWindow Max bp window for feature loading.
#' @param displayMode Display mode: \code{"EXPANDED"}, \code{"SQUISHED"},
#'   or \code{"COLLAPSED"}.
#' @param autoscaleGroup Autoscale group identifier.
#' @param indexURL URL for index file.
#' @param order Track display order.
#' @param ... Additional IGV.js track config fields stored in \code{extra}.
#' @return An \code{IgvTrack} object.
#' @export
#' @examples
#' \dontrun{
#' IgvTrack("https://example.com/data.bw")
#' IgvTrack("peaks.bed", name = "My Peaks", color = "red")
#' }
IgvTrack <- S7::new_class("IgvTrack",
    properties = list(
        url            = S7::class_any,
        type           = S7::class_any,
        format         = S7::class_any,
        name           = S7::class_any,
        color          = S7::class_any,
        height         = S7::class_any,
        minHeight      = S7::class_any,
        maxHeight      = S7::class_any,
        visibilityWindow = S7::class_any,
        displayMode    = S7::class_any,
        autoscaleGroup = S7::class_any,
        indexURL       = S7::class_any,
        order          = S7::class_any,
        extra          = S7::class_list
    ),
    constructor = function(x = S7::class_missing, name = NULL, type = NULL,
                           format = NULL, color = NULL, height = NULL,
                           minHeight = NULL, maxHeight = NULL,
                           visibilityWindow = NULL, displayMode = NULL,
                           autoscaleGroup = NULL, indexURL = NULL,
                           order = NULL, ...) {
        if (missing(x)) {
            return(S7::new_object(S7::S7_object(),
                url = NULL, type = NULL, format = NULL, name = NULL,
                color = NULL, height = NULL, minHeight = NULL,
                maxHeight = NULL, visibilityWindow = NULL,
                displayMode = NULL, autoscaleGroup = NULL,
                indexURL = NULL, order = NULL, extra = list()
            ))
        }

        extra <- list(...)

        # If x is already a track config list, use it directly
        if (is.list(x) && !is.null(x$url) && !is.null(x$type)) {
            return(.igv_track_from_config(x, name = name, type = type,
                format = format, color = color, height = height,
                minHeight = minHeight, maxHeight = maxHeight,
                visibilityWindow = visibilityWindow,
                displayMode = displayMode, autoscaleGroup = autoscaleGroup,
                indexURL = indexURL, order = order, extra = extra))
        }

        # Convert to track config via as_igv_track
        cfg <- as_igv_track(x, name = name, color = color, height = height,
                            displayMode = displayMode,
                            visibilityWindow = visibilityWindow)

        # Merge explicit args on top
        cfg$name   <- name %||% cfg$name
        cfg$type   <- type %||% cfg$type
        cfg$format <- format %||% cfg$format
        cfg$color  <- color %||% cfg$color
        cfg$height <- height %||% cfg$height
        cfg$minHeight <- minHeight %||% cfg$minHeight
        cfg$maxHeight <- maxHeight %||% cfg$maxHeight
        cfg$visibilityWindow <- visibilityWindow %||% cfg$visibilityWindow
        cfg$displayMode <- displayMode %||% cfg$displayMode
        cfg$autoscaleGroup <- autoscaleGroup %||% cfg$autoscaleGroup
        cfg$indexURL <- indexURL %||% cfg$indexURL
        cfg$order <- order %||% cfg$order

        # Anything in cfg not in the known properties goes to extra
        known <- c("url", "type", "format", "name", "color", "height",
                    "minHeight", "maxHeight", "visibilityWindow",
                    "displayMode", "autoscaleGroup", "indexURL", "order")
        extra_from_cfg <- cfg[!names(cfg) %in% known]
        extra <- c(extra, extra_from_cfg)

        S7::new_object(S7::S7_object(),
            url = cfg$url, type = cfg$type, format = cfg$format,
            name = cfg$name, color = cfg$color, height = cfg$height,
            minHeight = cfg$minHeight, maxHeight = cfg$maxHeight,
            visibilityWindow = cfg$visibilityWindow,
            displayMode = cfg$displayMode,
            autoscaleGroup = cfg$autoscaleGroup,
            indexURL = cfg$indexURL, order = cfg$order,
            extra = extra
        )
    }
)

#' Build an IgvTrack from a pre-built config list
#' @keywords internal
.igv_track_from_config <- function(
    cfg, name = NULL, type = NULL,
    format = NULL, color = NULL,
    height = NULL, minHeight = NULL,
    maxHeight = NULL, visibilityWindow = NULL,
    displayMode = NULL, autoscaleGroup = NULL,
    indexURL = NULL, order = NULL,
    extra = list()
) {
    known <- c("url", "type", "format", "name", "color", "height",
                "minHeight", "maxHeight", "visibilityWindow",
                "displayMode", "autoscaleGroup", "indexURL", "order")
    extra_from_cfg <- cfg[!names(cfg) %in% known]
    extra <- c(extra, extra_from_cfg)

    obj <- IgvTrack()
    obj@url <- cfg$url
    obj@type <- type %||% cfg$type
    obj@format <- format %||% cfg$format
    obj@name <- name %||% cfg$name
    obj@color <- color %||% cfg$color
    obj@height <- height %||% cfg$height
    obj@minHeight <- minHeight %||% cfg$minHeight
    obj@maxHeight <- maxHeight %||% cfg$maxHeight
    obj@visibilityWindow <- visibilityWindow %||% cfg$visibilityWindow
    obj@displayMode <- displayMode %||% cfg$displayMode
    obj@autoscaleGroup <- autoscaleGroup %||% cfg$autoscaleGroup
    obj@indexURL <- indexURL %||% cfg$indexURL
    obj@order <- order %||% cfg$order
    obj@extra <- extra
    obj
}

#' Convert an IgvTrack to a plain config list for IGV.js
#' @param track An \code{IgvTrack} object.
#' @return A list suitable for IGV.js JSON config.
#' @keywords internal
igv_track_config <- function(track) {
    cfg <- compact(list(
        url = track@url,
        type = track@type,
        format = track@format,
        name = track@name,
        color = track@color,
        height = track@height,
        minHeight = track@minHeight,
        maxHeight = track@maxHeight,
        visibilityWindow = track@visibilityWindow,
        displayMode = track@displayMode,
        autoscaleGroup = track@autoscaleGroup,
        indexURL = track@indexURL,
        order = track@order
    ))
    c(cfg, track@extra)
}

# ---- Print / format ----

method(format, IgvTrack) <- function(x, ...) {
    nm  <- x@name %||% "(unnamed)"
    fmt <- x@format %||% "?"
    tp  <- x@type %||% "?"
    tag <- paste0("<IgvTrack> ", nm, " (", fmt, "/", tp, ")")
    if (!is.null(x@autoscaleGroup)) {
        tag <- paste0(tag, " [group: ", x@autoscaleGroup, "]")
    }
    # Then print all the config fields
    
    tag
}

method(print, IgvTrack) <- function(x, ...) {
    cat(format(x), "\n")
    invisible(x)
}
