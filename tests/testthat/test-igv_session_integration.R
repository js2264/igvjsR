library(igvjsR)

# ---- IgvSession with IgvGenome / IgvTracks ----

test_that("IgvSession accepts IgvGenome", {
    s <- IgvSession(IgvGenome("sacCer3"))
    expect_true(S7::S7_inherits(s, IgvSession))
    w <- as_widget(s)
    expect_equal(w$x$config$genome, "sacCer3")
})

test_that("IgvSession accepts IgvTracks", {
    t <- IgvTracks(signal = "https://example.com/data.bw")
    s <- IgvSession("sacCer3", tracks = t)
    w <- as_widget(s)
    expect_equal(length(w$x$config$tracks), 1L)
    expect_equal(w$x$config$tracks[[1]]$name, "signal")
})

test_that("IgvSession accepts both S7 classes", {
    g <- IgvGenome("hg38")
    t <- IgvTracks(
        ChIP = "https://example.com/chip.bw",
        Input = "https://example.com/input.bw"
    )
    s <- IgvSession(g, tracks = t, locus = "chr1:1-1000000")
    w <- as_widget(s)
    expect_equal(w$x$config$genome, "hg38")
    expect_equal(length(w$x$config$tracks), 2L)
    expect_equal(w$x$locus, "chr1:1-1000000")
})

test_that("IgvSession accepts string genome", {
    s <- IgvSession("sacCer3")
    expect_true(S7::S7_inherits(s, IgvSession))
    w <- as_widget(s)
    expect_equal(w$x$config$genome, "sacCer3")
})

test_that("IgvSession accepts character vector tracks", {
    s <- IgvSession("sacCer3", tracks = c(
        "https://example.com/a.bw",
        "https://example.com/b.bed"
    ))
    w <- as_widget(s)
    expect_equal(length(w$x$config$tracks), 2L)
})

# ---- Named list tracks + group autoscale ----

test_that("IgvSession handles named list tracks", {
    s <- IgvSession("sacCer3", tracks = list(
        Signal = "https://example.com/data.bw",
        Peaks  = "https://example.com/peaks.bed"
    ))
    w <- as_widget(s)
    expect_equal(w$x$config$tracks[[1]]$name, "Signal")
    expect_equal(w$x$config$tracks[[2]]$name, "Peaks")
})

test_that("IgvSession handles nested list group autoscale", {
    s <- IgvSession("sacCer3", tracks = list(
        Replicates = list("https://ex.com/r1.bw", "https://ex.com/r2.bw"),
        Control = "https://ex.com/ctrl.bw"
    ))
    w <- as_widget(s)
    tracks <- w$x$config$tracks
    expect_equal(length(tracks), 3L)
    expect_equal(tracks[[1]]$autoscaleGroup, "autoscale_group_1")
    expect_equal(tracks[[2]]$autoscaleGroup, "autoscale_group_1")
    expect_null(tracks[[3]]$autoscaleGroup)
})

# ---- IGV.js URL option ----

test_that("IgvSession passes igvjs_url", {
    s <- IgvSession("sacCer3",
                    igvjs_url = "https://cdn.example.com/igv.min.js")
    w <- as_widget(s)
    expect_equal(w$x$igvjs_url, "https://cdn.example.com/igv.min.js")
})

test_that("IgvSession with NULL igvjs_url", {
    s <- IgvSession("sacCer3", igvjs_url = NULL)
    w <- as_widget(s)
    expect_null(w$x$igvjs_url)
})

# ---- knit_print method exists ----

test_that("knit_print.IgvSession exists", {
    expect_true(is.function(igvjsR:::knit_print.IgvSession))
})
