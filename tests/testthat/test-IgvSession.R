library(igvjsR)

# ---- IgvSession creation ----

test_that("IgvSession from string genome", {
    s <- IgvSession("sacCer3")
    expect_true(S7::S7_inherits(s, IgvSession))
    expect_true(S7::S7_inherits(s@genome, IgvGenome))
    expect_true(S7::S7_inherits(s@tracks, IgvTracks))
    expect_equal(s@genome@id, "sacCer3")
    expect_equal(s@tracks@n, 0L)
    expect_null(s@locus)
})

test_that("IgvSession from IgvGenome", {
    g <- IgvGenome("hg38")
    s <- IgvSession(g)
    expect_equal(s@genome@id, "hg38")
})

test_that("IgvSession with IgvTracks", {
    t <- IgvTracks(ChIP = "https://example.com/chip.bw",
                   Input = "https://example.com/input.bw")
    s <- IgvSession("sacCer3", tracks = t, locus = "chrI:1-5000")
    expect_equal(s@tracks@n, 2L)
    expect_equal(s@locus, "chrI:1-5000")
})

test_that("IgvSession coerces legacy list tracks", {
    s <- IgvSession("sacCer3", tracks = list(
        Signal = "https://example.com/data.bw",
        Peaks  = "https://example.com/peaks.bed"
    ))
    expect_equal(s@tracks@n, 2L)
    expect_equal(s@tracks@tracks[[1]]@name, "Signal")
})

test_that("IgvSession coerces character vector tracks", {
    s <- IgvSession("sacCer3", tracks = c(
        "https://example.com/a.bw",
        "https://example.com/b.bed"
    ))
    expect_equal(s@tracks@n, 2L)
})

test_that("IgvSession coerces nested list (group autoscale)", {
    s <- IgvSession("sacCer3", tracks = list(
        g1 = list("https://ex.com/r1.bw", "https://ex.com/r2.bw"),
        ctrl = "https://ex.com/ctrl.bw"
    ))
    expect_equal(s@tracks@n, 3L)
    expect_equal(s@tracks@tracks[[1]]@autoscaleGroup, "autoscale_group_1")
    expect_null(s@tracks@tracks[[3]]@autoscaleGroup)
})

test_that("IgvSession stores extra config", {
    s <- IgvSession("sacCer3", showKaryo = TRUE, flanking = 1000)
    expect_true(s@extra_config$showKaryo)
    expect_equal(s@extra_config$flanking, 1000)
})

# ---- Getters ----

test_that("genome() getter returns IgvGenome", {
    s <- IgvSession("hg38")
    g <- GenomeInfoDb::genome(s)
    expect_true(S7::S7_inherits(g, IgvGenome))
    expect_equal(g@id, "hg38")
})

test_that("tracks() getter returns IgvTracks", {
    t <- IgvTracks("https://example.com/data.bw")
    s <- IgvSession("sacCer3", tracks = t)
    result <- tracks(s)
    expect_true(S7::S7_inherits(result, IgvTracks))
    expect_equal(result@n, 1L)
})

test_that("locus() getter returns locus or NULL", {
    s1 <- IgvSession("sacCer3", locus = "chrI:1-5000")
    expect_equal(locus(s1), "chrI:1-5000")

    s2 <- IgvSession("sacCer3")
    expect_null(locus(s2))
})

# ---- Setters ----

test_that("tracks<- setter works", {
    s <- IgvSession("sacCer3")
    expect_equal(tracks(s)@n, 0L)
    tracks(s) <- IgvTracks("https://example.com/data.bw")
    expect_equal(tracks(s)@n, 1L)
})

test_that("tracks<- coerces non-IgvTracks input", {
    s <- IgvSession("sacCer3")
    tracks(s) <- list(Signal = "https://example.com/data.bw")
    expect_equal(tracks(s)@n, 1L)
    expect_equal(tracks(s)@tracks[[1]]@name, "Signal")
})

test_that("locus<- setter works", {
    s <- IgvSession("sacCer3")
    locus(s) <- "chrII:100-500"
    expect_equal(locus(s), "chrII:100-500")
})

# ---- Format / Print ----

test_that("IgvSession format shows session info", {
    s <- IgvSession("hg38",
        tracks = IgvTracks(ChIP = "https://example.com/chip.bw"),
        locus = "chr1:1-1000")
    fmt <- format(s)
    expect_match(fmt, "IgvSession")
    expect_match(fmt, "hg38")
    expect_match(fmt, "built-in")
    expect_match(fmt, "1")
    expect_match(fmt, "chr1:1-1000")
})

test_that("IgvSession format shows default locus when NULL", {
    s <- IgvSession("sacCer3")
    fmt <- format(s)
    expect_match(fmt, "\\(default\\)")
})

# ---- as_widget ----

test_that("as_widget produces htmlwidget", {
    s <- IgvSession("sacCer3",
        tracks = IgvTracks(sig = "https://example.com/data.bw"),
        locus = "chrI:1-5000")
    w <- as_widget(s)
    expect_s3_class(w, "igv_session")
    expect_s3_class(w, "htmlwidget")
    expect_equal(w$x$config$genome, "sacCer3")
    expect_equal(length(w$x$config$tracks), 1L)
    expect_equal(w$x$locus, "chrI:1-5000")
})

test_that("as_widget includes extra config", {
    s <- IgvSession("sacCer3", showKaryo = TRUE)
    w <- as_widget(s)
    expect_true(w$x$config$showKaryo)
})

test_that("as_widget passes igvjs_url", {
    s <- IgvSession("sacCer3",
                     igvjs_url = "https://cdn.example.com/igv.min.js")
    w <- as_widget(s)
    expect_equal(w$x$igvjs_url, "https://cdn.example.com/igv.min.js")
})

# ---- igv_session() wrapper ----

test_that("IgvSession() accepts a genome string", {
    s <- IgvSession("sacCer3")
    expect_true(S7::S7_inherits(s, IgvSession))
})

# ---- knit_print method exists ----

test_that("knit_print.IgvSession exists", {
    expect_true(is.function(igvjsR:::knit_print.IgvSession))
})
