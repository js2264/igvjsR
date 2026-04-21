library(igvjsR)

# ---- IgvTracks basic ----

test_that("IgvTracks from character URLs", {
    t <- IgvTracks("https://example.com/data.bw")
    expect_true(S7::S7_inherits(t, IgvTracks))
    expect_equal(t@n, 1L)
    expect_equal(t@tracks[[1]]@format, "bigwig")
})

test_that("IgvTracks from multiple URLs", {
    t <- IgvTracks("https://example.com/a.bw", "https://example.com/b.bed")
    expect_equal(t@n, 2L)
    expect_equal(t@tracks[[1]]@format, "bigwig")
    expect_equal(t@tracks[[2]]@format, "bed")
})

# ---- Named tracks ----

test_that("IgvTracks uses names as track names", {
    t <- IgvTracks(Signal = "https://example.com/data.bw",
                   Peaks  = "https://example.com/peaks.bed")
    expect_equal(t@tracks[[1]]@name, "Signal")
    expect_equal(t@tracks[[2]]@name, "Peaks")
})

# ---- Group autoscale ----

test_that("Nested lists create autoscale groups", {
    t <- IgvTracks(
        group1 = list("https://example.com/a.bw", "https://example.com/b.bw"),
        single = "https://example.com/c.bed"
    )
    expect_equal(t@n, 3L)

    # Group tracks share an autoscaleGroup
    expect_equal(t@tracks[[1]]@autoscaleGroup, "autoscale_group_1")
    expect_equal(t@tracks[[2]]@autoscaleGroup, "autoscale_group_1")

    # Single track has no autoscaleGroup
    expect_null(t@tracks[[3]]@autoscaleGroup)
})

test_that("Multiple autoscale groups work", {
    t <- IgvTracks(
        g1 = list("https://example.com/a.bw", "https://example.com/b.bw"),
        g2 = list("https://example.com/c.bw", "https://example.com/d.bw")
    )
    expect_equal(t@n, 4L)
    expect_equal(t@tracks[[1]]@autoscaleGroup, "autoscale_group_1")
    expect_equal(t@tracks[[2]]@autoscaleGroup, "autoscale_group_1")
    expect_equal(t@tracks[[3]]@autoscaleGroup, "autoscale_group_2")
    expect_equal(t@tracks[[4]]@autoscaleGroup, "autoscale_group_2")
})

# ---- Printing ----

test_that("IgvTracks format shows track info", {
    t <- IgvTracks(
        ChIP = "https://example.com/chip.bw",
        Input = "https://example.com/input.bw"
    )
    fmt <- format(t)
    expect_match(fmt, "2 tracks")
    expect_match(fmt, "ChIP")
    expect_match(fmt, "Input")
    expect_match(fmt, "bigwig")
})

test_that("IgvTracks format shows autoscale groups", {
    t <- IgvTracks(g = list("https://example.com/a.bw", "https://example.com/b.bw"))
    fmt <- format(t)
    expect_match(fmt, "group:")
})

# ---- Subsetting ----

test_that("IgvTracks [ subsetting works", {
    t <- IgvTracks(A = "https://example.com/a.bw",
                   B = "https://example.com/b.bed",
                   C = "https://example.com/c.bw")
    t2 <- t[1:2]
    expect_true(S7::S7_inherits(t2, IgvTracks))
    expect_equal(t2@n, 2L)
})

test_that("IgvTracks [[ extracts single IgvTrack", {
    t <- IgvTracks(A = "https://example.com/a.bw")
    trk <- t[[1]]
    expect_true(S7::S7_inherits(trk, IgvTrack))
    expect_equal(trk@name, "A")
})

test_that("length() works for IgvTracks", {
    t <- IgvTracks("https://example.com/a.bw", "https://example.com/b.bw")
    expect_equal(length(t), 2L)
})

# ---- c_tracks ----

test_that("c_tracks concatenates IgvTracks", {
    t1 <- IgvTracks(A = "https://example.com/a.bw")
    t2 <- IgvTracks(B = "https://example.com/b.bed")
    t3 <- c_tracks(t1, t2)
    expect_equal(length(t3), 2L)
    expect_equal(t3@tracks[[1]]@name, "A")
    expect_equal(t3@tracks[[2]]@name, "B")
})

# ---- IgvTracks with pre-built track configs ----

test_that("IgvTracks accepts pre-built track config lists", {
    cfg <- list(url = "https://example.com/data.bw", type = "wig",
                format = "bigwig", name = "Test")
    t <- IgvTracks(cfg)
    expect_equal(t@n, 1L)
    expect_equal(t@tracks[[1]]@name, "Test")
})

# ---- IgvTrack S7 class ----

test_that("IgvTrack from URL string", {
    trk <- IgvTrack("https://example.com/data.bw")
    expect_true(S7::S7_inherits(trk, IgvTrack))
    expect_equal(trk@format, "bigwig")
    expect_equal(trk@type, "wig")
})

test_that("IgvTrack from URL with overrides", {
    trk <- IgvTrack("https://example.com/data.bw",
                     name = "My Signal", color = "red", height = 100)
    expect_equal(trk@name, "My Signal")
    expect_equal(trk@color, "red")
    expect_equal(trk@height, 100)
})

test_that("IgvTrack from pre-built config list", {
    cfg <- list(url = "https://example.com/data.bw", type = "wig",
                format = "bigwig", name = "Test")
    trk <- IgvTrack(cfg)
    expect_equal(trk@name, "Test")
    expect_equal(trk@type, "wig")
})

test_that("IgvTrack stores extra fields", {
    trk <- IgvTrack("https://example.com/data.bw",
                     name = "Sig", sourceType = "file")
    expect_equal(trk@extra$sourceType, "file")
})

test_that("igv_track_config converts back to plain list", {
    trk <- IgvTrack("https://example.com/data.bw", name = "Sig")
    cfg <- igv_track_config(trk)
    expect_true(is.list(cfg))
    expect_false(S7::S7_inherits(cfg, IgvTrack))
    expect_equal(cfg$name, "Sig")
    expect_equal(cfg$format, "bigwig")
})

test_that("IgvTrack format/print", {
    trk <- IgvTrack("https://example.com/data.bw", name = "Sig")
    fmt <- format(trk)
    expect_match(fmt, "Sig")
    expect_match(fmt, "bigwig")
})

test_that("IgvTracks stores IgvTrack elements", {
    t <- IgvTracks("https://example.com/data.bw")
    expect_true(S7::S7_inherits(t@tracks[[1]], IgvTrack))
})

test_that("IgvTracks with IgvTrack input", {
    trk <- IgvTrack("https://example.com/data.bw", name = "Sig")
    t <- IgvTracks(trk)
    expect_equal(t@n, 1L)
    expect_equal(t@tracks[[1]]@name, "Sig")
})

test_that("IgvTrack bedpe detection", {
    info <- igvjsR:::detect_format("pairs.bedpe")
    expect_equal(info$format, "bedpe")
    expect_equal(info$type, "interact")
})
