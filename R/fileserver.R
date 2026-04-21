# ---- Package-level environment for singleton state ----
.igv_env <- new.env(parent = emptyenv())
.igv_env$server <- NULL
.igv_env$port <- NULL
.igv_env$host <- NULL
.igv_env$served_dirs <- character(0)
.igv_env$served_widgets <- list()

#' Start the local file server (lazy singleton)
#'
#' Spins up an httpuv server that serves local files with full HTTP Range
#' request support. Called automatically the first time a local file path
#' is encountered.
#'
#' The server port can be set via `options(igvjsR.port = 12345)`. If not
#' set, a random available port is chosen. The bind address can be set via
#' `options(igvjsR.host = "0.0.0.0")` to allow access from remote machines
#' (the default is `"0.0.0.0"`).
#'
#' @return Invisibly, the base URL of the running server.
#' @keywords internal
ensure_fileserver_running <- function() {
    requested_port <- getOption("igvjsR.port", default = NULL)

    # Restart if the server is running on a different port than requested
    if (!is.null(.igv_env$server) && !is.null(requested_port) &&
        .igv_env$port != as.integer(requested_port)) {
        igv_fileserver_stop()
    }

    if (!is.null(.igv_env$server)) {
        return(invisible(server_base_url()))
    }

    host <- getOption("igvjsR.host", default = "0.0.0.0")
    port <- getOption("igvjsR.port", default = NULL)
    if (is.null(port)) {
        port <- httpuv::randomPort(min = 10000L, max = 60000L)
    } else {
        port <- as.integer(port)
    }

    app <- list(
        call = function(req) {
            serve_file_request(req)
        }
    )

    server <- tryCatch(
        httpuv::startServer(host, port, app),
        error = function(e) {
            if (grepl("address already in use", conditionMessage(e),
                      ignore.case = TRUE)) {
                port <<- httpuv::randomPort(min = 10000L, max = 60000L)
                httpuv::startServer(host, port, app)
            } else {
                stop(e)
            }
        }
    )

    .igv_env$server <- server
    .igv_env$host <- host
    .igv_env$port <- port

    invisible(server_base_url())
}

#' Handle an HTTP request for a local file
#'
#' Supports Range requests (206 Partial Content) required by IGV.js for
#' BAM/BigWig streaming. Returns 404 for missing files and 400 for
#' malformed range headers.
#'
#' @param req The httpuv request environment.
#' @return An httpuv response list.
#' @keywords internal
serve_file_request <- function(req) {
    # OPTIONS preflight for CORS
    if (identical(toupper(req$REQUEST_METHOD), "OPTIONS")) {
        return(list(
            status = 200L,
            headers = cors_headers(),
            body = ""
        ))
    }

    path <- httpuv::decodeURIComponent(req$PATH_INFO)

    # Serve widget HTML pages at /widget/<id>.html
    if (grepl("^/widget/", path)) {
        return(serve_widget_request(path))
    }

    # Strip the /files prefix
    if (!grepl("^/files/", path)) {
        return(list(
            status = 404L,
            headers = cors_headers(),
            body = "Not found"
        ))
    }

    file_path <- sub("^/files", "", path)

    # Security: prevent path traversal
    file_path <- normalizePath(file_path, mustWork = FALSE)
    if (!file.exists(file_path)) {
        return(list(
            status = 404L,
            headers = cors_headers(),
            body = paste0("File not found: ", file_path)
        ))
    }

    # Verify the file is under a served directory
    if (!is_served_path(file_path)) {
        return(list(
            status = 403L,
            headers = cors_headers(),
            body = "Forbidden"
        ))
    }

    file_size <- file.info(file_path)$size
    content_type <- mime::guess_type(file_path)

    # Check for Range header
    range_header <- req$HTTP_RANGE
    if (!is.null(range_header) && nzchar(range_header)) {
        return(serve_range_request(file_path, file_size, content_type,
                                   range_header))
    }

    # Full file response
    body <- readBin(file_path, "raw", n = file_size)
    headers <- cors_headers()
    headers[["Content-Type"]] <- content_type
    headers[["Content-Length"]] <- as.character(file_size)
    headers[["Accept-Ranges"]] <- "bytes"

    list(
        status = 200L,
        headers = headers,
        body = body
    )
}

#' Serve a range request (206 Partial Content)
#'
#' @param file_path Absolute path to the file.
#' @param file_size Size of the file in bytes.
#' @param content_type MIME type.
#' @param range_header The raw Range header value.
#' @return An httpuv response list.
#' @keywords internal
serve_range_request <- function(
    file_path, file_size, content_type,
    range_header
) {
    parsed <- parse_range_header(range_header, file_size)
    if (is.null(parsed)) {
        headers <- cors_headers()
        headers[["Content-Range"]] <- paste0("bytes */", file_size)
        return(list(
            status = 416L,
            headers = headers,
            body = "Range not satisfiable"
        ))
    }

    start <- parsed$start
    end <- parsed$end
    length <- end - start + 1L

    con <- file(file_path, "rb")
    on.exit(close(con), add = TRUE)
    if (start > 0L) seek(con, start)
    body <- readBin(con, "raw", n = length)

    headers <- cors_headers()
    headers[["Content-Type"]] <- content_type
    headers[["Content-Length"]] <- as.character(length)
    headers[["Content-Range"]] <- paste0("bytes ", start, "-", end, "/",
                                         file_size)
    headers[["Accept-Ranges"]] <- "bytes"

    list(
        status = 206L,
        headers = headers,
        body = body
    )
}

#' Parse an HTTP Range header
#'
#' Handles "bytes=START-END", "bytes=START-", and "bytes=-SUFFIX" forms.
#'
#' @param range_header The raw header string.
#' @param file_size Total file size.
#' @return A list with `start` and `end`, or `NULL` if not satisfiable.
#' @keywords internal
parse_range_header <- function(range_header, file_size) {
    m <- regmatches(range_header,
                    regexec("^bytes=(\\d*)-(\\d*)$", range_header))[[1L]]
    if (length(m) < 3L) return(NULL)

    start_str <- m[2L]
    end_str <- m[3L]

    if (nzchar(start_str) && nzchar(end_str)) {
        start <- as.numeric(start_str)
        end <- min(as.numeric(end_str), file_size - 1L)
    } else if (nzchar(start_str)) {
        start <- as.numeric(start_str)
        end <- file_size - 1L
    } else if (nzchar(end_str)) {
        suffix <- as.numeric(end_str)
        start <- max(file_size - suffix, 0L)
        end <- file_size - 1L
    } else {
        return(NULL)
    }

    if (start > end || start >= file_size) return(NULL)

    list(start = as.integer(start), end = as.integer(end))
}

#' Build CORS headers
#' @return A named list of CORS headers.
#' @keywords internal
cors_headers <- function() {
    list(
        "Access-Control-Allow-Origin" = "*",
        "Access-Control-Allow-Methods" = "GET, HEAD, OPTIONS",
        "Access-Control-Allow-Headers" = "Range, Content-Type",
        "Access-Control-Expose-Headers" = "Content-Range, Content-Length"
    )
}

#' Register a directory for serving
#'
#' @param dir Absolute path to the directory.
#' @keywords internal
register_served_dir <- function(dir) {
    dir <- normalizePath(dir, mustWork = TRUE)
    if (!dir %in% .igv_env$served_dirs) {
        .igv_env$served_dirs <- c(.igv_env$served_dirs, dir)
    }
    invisible(dir)
}

#' Check if a file path is under a served directory
#'
#' @param path Absolute, normalised file path.
#' @return Logical.
#' @keywords internal
is_served_path <- function(path) {
    any(vapply(.igv_env$served_dirs, function(d) {
        startsWith(path, d)
    }, logical(1L)))
}

#' Check file server status
#'
#' Prints the current state of the local file server: whether it is running,
#' what port it is using, and which directories are being served.
#'
#' @return Invisibly, a list with `running`, `host`, `port`, and `served_dirs`.
#' @export
igv_fileserver_status <- function() {
    running <- !is.null(.igv_env$server)
    info <- list(
        running = running,
        host = .igv_env$host,
        port = .igv_env$port,
        served_dirs = .igv_env$served_dirs
    )
    if (running) {
        message("igvjsR file server running on ", server_base_url())
        if (length(.igv_env$served_dirs) > 0L) {
            message("Serving directories:")
            for (d in .igv_env$served_dirs) message("  ", d)
        }
    } else {
        message("igvjsR file server is not running.")
    }
    invisible(info)
}

#' Stop the file server
#'
#' Manually stops the local httpuv file server.
#'
#' @return Invisibly, `TRUE` if a server was stopped, `FALSE` otherwise.
#' @export
igv_fileserver_stop <- function() {
    if (!is.null(.igv_env$server)) {
        httpuv::stopServer(.igv_env$server)
        .igv_env$server <- NULL
        .igv_env$host <- NULL
        .igv_env$port <- NULL
        .igv_env$served_dirs <- character(0)
        .igv_env$served_widgets <- list()
        TRUE
    } else {
        FALSE
    }
}

#' Build the base URL for the running server
#'
#' Uses the machine hostname (not the bind address) so the URL is
#' reachable from a remote browser when bound to 0.0.0.0.
#'
#' @return A character string like `"http://hostname:port"`.
#' @keywords internal
server_base_url <- function() {
    host_display <- .igv_env$host
    if (identical(host_display, "0.0.0.0")) {
        host_display <- "localhost"
    }
    paste0("http://", host_display, ":", .igv_env$port)
}

#' Serve a widget HTML page
#'
#' Registers a saved widget HTML file so it can be served at
#' `/widget/<id>.html`.
#'
#' @param html_path Absolute path to the HTML file.
#' @return The URL at which the widget is served.
#' @keywords internal
serve_widget <- function(html_path) {
    widget_id <- basename(html_path)
    .igv_env$served_widgets[[widget_id]] <- html_path
    paste0(server_base_url(), "/widget/", widget_id)
}

#' Handle a request for a widget HTML page
#'
#' @param path The decoded request path (e.g. `/widget/abc123.html`).
#' @return An httpuv response list.
#' @keywords internal
serve_widget_request <- function(path) {
    widget_id <- sub("^/widget/", "", path)
    html_path <- .igv_env$served_widgets[[widget_id]]

    if (is.null(html_path) || !file.exists(html_path)) {
        return(list(
            status = 404L,
            headers = cors_headers(),
            body = "Widget not found"
        ))
    }

    body <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
    headers <- cors_headers()
    headers[["Content-Type"]] <- "text/html; charset=utf-8"

    list(
        status = 200L,
        headers = headers,
        body = body
    )
}
