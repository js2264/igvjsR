library(igvjsR)

test_that("detect_format identifies common formats", {
    expect_equal(igvjsR:::detect_format("foo.bam")$format, "bam")
    expect_equal(igvjsR:::detect_format("foo.bam")$type, "alignment")
    expect_equal(igvjsR:::detect_format("foo.bw")$format, "bigwig")
    expect_equal(igvjsR:::detect_format("foo.bigwig")$format, "bigwig")
    expect_equal(igvjsR:::detect_format("foo.bed")$format, "bed")
    expect_equal(igvjsR:::detect_format("foo.bed")$type, "annotation")
    expect_equal(igvjsR:::detect_format("foo.vcf.gz")$format, "vcf")
    expect_equal(igvjsR:::detect_format("foo.vcf")$format, "vcf")
    expect_equal(igvjsR:::detect_format("foo.narrowPeak")$format, "narrowPeak")
    expect_equal(igvjsR:::detect_format("foo.bedgraph")$format, "bedgraph")
    expect_equal(igvjsR:::detect_format("foo.gtf")$format, "gtf")
    expect_equal(igvjsR:::detect_format("foo.gff3")$format, "gff3")
})

test_that("detect_format warns on unknown extensions", {
    expect_warning(igvjsR:::detect_format("foo.xyz"), "Cannot detect format")
})

test_that("as_igv_track character method works with URLs", {
    track <- as_igv_track("https://example.com/data.bw", name = "Test BW")
    expect_type(track, "list")
    expect_equal(track$url, "https://example.com/data.bw")
    expect_equal(track$format, "bigwig")
    expect_equal(track$type, "wig")
    expect_equal(track$name, "Test BW")
})

test_that("as_igv_track character vector returns list of tracks", {
    tracks <- as_igv_track(c(
        "https://example.com/data1.bw",
        "https://example.com/data2.bed"
    ))
    expect_type(tracks, "list")
    expect_length(tracks, 2)
    expect_equal(tracks[[1]]$format, "bigwig")
    expect_equal(tracks[[2]]$format, "bed")
})

test_that("flatten_tracks handles nested lists", {
    t1 <- list(url = "a.bw", type = "wig")
    t2 <- list(url = "b.bed", type = "annotation")
    t3 <- list(url = "c.bam", type = "alignment")

    flat <- igvjsR:::flatten_tracks(list(t1, list(t2, t3)))
    expect_length(flat, 3)
    expect_equal(flat[[1]]$url, "a.bw")
    expect_equal(flat[[2]]$url, "b.bed")
    expect_equal(flat[[3]]$url, "c.bam")
})

test_that("flatten_tracks handles single track config", {
    t1 <- list(url = "a.bw", type = "wig")
    flat <- igvjsR:::flatten_tracks(t1)
    expect_length(flat, 1)
    expect_equal(flat[[1]]$url, "a.bw")
})

test_that("flatten_tracks handles NULL", {
    expect_length(igvjsR:::flatten_tracks(NULL), 0)
})
