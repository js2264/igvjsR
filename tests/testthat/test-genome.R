library(igvjsR)

test_that("resolve_genome handles built-in genome strings", {
    expect_equal(igvjsR:::resolve_genome("hg38"), "hg38")
    expect_equal(igvjsR:::resolve_genome("sacCer3"), "sacCer3")
    expect_equal(igvjsR:::resolve_genome("R64-1-1"), "sacCer3")
    expect_equal(igvjsR:::resolve_genome("GRCh38"), "hg38")
    expect_equal(igvjsR:::resolve_genome("mm10"), "mm10")
})

test_that("resolve_genome errors on unknown genomes", {
    expect_error(igvjsR:::resolve_genome("foobar"), "Unknown genome")
})

test_that("resolve_genome passes through custom genome lists", {
    custom <- list(
        id = "myGenome",
        fastaURL = "https://example.com/genome.fa",
        indexURL = "https://example.com/genome.fa.fai"
    )
    result <- igvjsR:::resolve_genome(custom)
    expect_type(result, "list")
    expect_equal(result$id, "myGenome")
    expect_equal(result$fastaURL, "https://example.com/genome.fa")
})

test_that("igv_supported_genomes returns a named character vector", {
    genomes <- igv_supported_genomes()
    expect_type(genomes, "character")
    expect_true(length(genomes) > 0)
    expect_true("sacCer3" %in% names(genomes))
    expect_true("hg38" %in% names(genomes))
})
