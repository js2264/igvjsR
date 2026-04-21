library(igvjsR)

test_that("IgvGenome resolves built-in genome strings", {
    g <- IgvGenome("hg38")
    expect_true(g@is_builtin)
    expect_equal(g@id, "hg38")
    expect_equal(g@config$genome, "hg38")
})

test_that("IgvGenome resolves genome aliases", {
    g <- IgvGenome("R64-1-1")
    expect_true(g@is_builtin)
    expect_equal(g@id, "sacCer3")

    g2 <- IgvGenome("GRCh38")
    expect_equal(g2@id, "hg38")
})

test_that("IgvGenome errors on unknown genome strings", {
    expect_error(IgvGenome("foobar"), "Unknown genome")
})

test_that("IgvGenome accepts custom list with remote fastaURL", {
    custom <- list(
        id = "myGenome",
        fastaURL = "https://example.com/genome.fa",
        indexURL = "https://example.com/genome.fa.fai"
    )
    g <- IgvGenome(custom)
    expect_false(g@is_builtin)
    expect_equal(g@id, "myGenome")
    expect_equal(g@config$reference$fastaURL, "https://example.com/genome.fa")
    expect_equal(g@config$reference$indexURL, "https://example.com/genome.fa.fai")
})

test_that("igv_supported_genomes returns a named character vector", {
    genomes <- igv_supported_genomes()
    expect_type(genomes, "character")
    expect_true(length(genomes) > 0)
    expect_true("sacCer3" %in% names(genomes))
    expect_true("hg38" %in% names(genomes))
})
