library(igvjsR)

test_that("parse_range_header handles standard ranges", {
    parse <- igvjsR:::parse_range_header

    # Standard range
    r <- parse("bytes=0-99", 1000)
    expect_equal(r$start, 0L)
    expect_equal(r$end, 99L)

    # Open-ended range
    r <- parse("bytes=500-", 1000)
    expect_equal(r$start, 500L)
    expect_equal(r$end, 999L)

    # Suffix range
    r <- parse("bytes=-200", 1000)
    expect_equal(r$start, 800L)
    expect_equal(r$end, 999L)

    # End beyond file size is clamped
    r <- parse("bytes=0-9999", 1000)
    expect_equal(r$start, 0L)
    expect_equal(r$end, 999L)
})

test_that("parse_range_header returns NULL for invalid ranges", {
    parse <- igvjsR:::parse_range_header
    expect_null(parse("invalid", 1000))
    expect_null(parse("bytes=-", 1000))
    expect_null(parse("bytes=1500-2000", 1000))  # start beyond file
})

test_that("cors_headers includes required headers", {
    h <- igvjsR:::cors_headers()
    expect_equal(h[["Access-Control-Allow-Origin"]], "*")
    expect_true(grepl("Range", h[["Access-Control-Allow-Headers"]]))
})

test_that("normalise_path passes through URLs", {
    expect_equal(
        igvjsR:::normalise_path("https://example.com/data.bw"),
        "https://example.com/data.bw"
    )
    expect_equal(
        igvjsR:::normalise_path("s3://bucket/data.bw"),
        "s3://bucket/data.bw"
    )
})

test_that("file server starts and stops", {
    # Start by normalising a local path
    tmp <- tempfile(fileext = ".bed")
    writeLines("chrI\t100\t200\tpeak1", tmp)

    url <- igvjsR:::normalise_path(tmp)
    expect_true(grepl("^http://127\\.0\\.0\\.1:\\d+/files", url))

    status <- igv_fileserver_status()
    expect_true(status$running)

    igv_fileserver_stop()
    status <- igv_fileserver_status()
    expect_false(status$running)

    unlink(tmp)
})
