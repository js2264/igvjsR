library(igvjsR)

# ---- IgvGenome from string ----

test_that("IgvGenome from built-in genome string", {
    g <- IgvGenome("sacCer3")
    expect_true(S7::S7_inherits(g, IgvGenome))
    expect_equal(g@id, "sacCer3")
    expect_true(g@is_builtin)
    expect_equal(g@config, list(genome = "sacCer3"))
})

test_that("IgvGenome resolves aliases", {
    g <- IgvGenome("R64-1-1")
    expect_equal(g@id, "sacCer3")
    g2 <- IgvGenome("GRCh38")
    expect_equal(g2@id, "hg38")
})

test_that("IgvGenome errors on unknown string", {
    expect_error(IgvGenome("foobar"), "Unknown genome")
})

# ---- IgvGenome from FASTA file path ----

test_that("IgvGenome detects FASTA extensions", {
    expect_true(igvjsR:::.is_fasta_path("genome.fa"))
    expect_true(igvjsR:::.is_fasta_path("genome.fasta"))
    expect_true(igvjsR:::.is_fasta_path("genome.fa.gz"))
    expect_true(igvjsR:::.is_fasta_path("genome.fasta.bgz"))
    expect_true(igvjsR:::.is_fasta_path("genome.fna"))
    expect_true(igvjsR:::.is_fasta_path("/path/to/genome.FA"))
    expect_false(igvjsR:::.is_fasta_path("sacCer3"))
    expect_false(igvjsR:::.is_fasta_path("data.bw"))
})

test_that("IgvGenome from FASTA path creates custom genome", {
    # Use a temporary FASTA file
    tmp <- tempfile(fileext = ".fa")
    writeLines(c(">chrI", "ATCG"), tmp)
    g <- IgvGenome(tmp)
    expect_false(g@is_builtin)
    expect_equal(g@config$reference$id, tools::file_path_sans_ext(basename(tmp)))
    expect_true(grepl("http", g@config$reference$fastaURL))
    expect_false(g@config$reference$wholeGenomeView)
    unlink(tmp)
})

test_that("IgvGenome from FASTA detects .fai index", {
    tmp <- tempfile(fileext = ".fa")
    writeLines(c(">chrI", "ATCG"), tmp)
    fai <- paste0(tmp, ".fai")
    writeLines("chrI\t4\t6\t4\t5", fai)
    g <- IgvGenome(tmp)
    expect_true(!is.null(g@config$reference$indexURL))
    unlink(c(tmp, fai))
})

# ---- IgvGenome from custom list ----

test_that("IgvGenome from custom list", {
    g <- IgvGenome(list(
        id = "myGenome",
        fastaURL = "https://example.com/genome.fa",
        indexURL = "https://example.com/genome.fa.fai"
    ))
    expect_false(g@is_builtin)
    expect_equal(g@id, "myGenome")
    expect_equal(g@config$reference$fastaURL, "https://example.com/genome.fa")
})

test_that("IgvGenome custom list gets default id and disables whole genome view", {
    g <- IgvGenome(list(
        fastaURL = "https://example.com/genome.fa"
    ))
    expect_false(g@is_builtin)
    expect_equal(g@id, "custom")
    expect_equal(g@config$reference$id, "custom")
    expect_false(g@config$reference$wholeGenomeView)
    expect_null(g@config$reference$indexURL)
})

test_that("IgvGenome custom twoBitURL disables whole genome view by default", {
    g <- IgvGenome(list(
        id = "custom2bit",
        twoBitURL = "https://example.com/genome.2bit"
    ))
    expect_false(g@config$reference$wholeGenomeView)
})

# ---- IgvGenome rejects non-sequence-only inputs ----

test_that("IgvGenome errors on Seqinfo input", {
    si <- GenomeInfoDb::Seqinfo(
        seqnames = c("chrI", "chrII"),
        seqlengths = c(230218, 813184),
        genome = "sacCer3"
    )
    expect_error(IgvGenome(si), "sequence data")
})

# ---- IgvGenome printing ----

test_that("IgvGenome format and print", {
    g <- IgvGenome("hg38")
    expect_match(format(g), "hg38")
    expect_match(format(g), "built-in")

    g2 <- IgvGenome(list(id = "custom", fastaURL = "https://x.com/a.fa"))
    expect_match(format(g2), "custom")
})

# ---- New genomes ----

test_that("E. coli genome is available", {
    g <- IgvGenome("ASM584v2")
    expect_equal(g@id, "ASM584v2")
    expect_true(g@is_builtin)
})

test_that("Additional genomes are in supported list", {
    genomes <- igv_supported_genomes()
    expect_true("ASM584v2" %in% names(genomes))
    expect_true("canFam3" %in% names(genomes))
    expect_true("galGal6" %in% names(genomes))
    expect_true("bosTau9" %in% names(genomes))
})

test_that("IgvGenome errors on data.frame input", {
    df <- data.frame(
        chrom = c("chrI", "chrII", "chrIII"),
        size  = c(230218, 813184, 316620)
    )
    expect_error(IgvGenome(df), "sequence data")
})

test_that("IgvGenome custom list supports twoBitURL", {
    g <- IgvGenome(list(
        id = "my2bit",
        twoBitURL = "https://example.com/genome.2bit"
    ))
    expect_false(g@is_builtin)
    expect_equal(g@id, "my2bit")
    expect_equal(g@config$reference$twoBitURL, "https://example.com/genome.2bit")
})

# ---- IgvGenome from TwoBitFile ----

test_that(".twobit_to_genome_props builds correct config", {
    # We can't easily create real TwoBitFile objects in tests,
    # so test the helper via a mock that provides extract_path
    # 2bit file is in inst/extdata
    twobit_path <- system.file("extdata", "sacCer3.2bit", package = "igvjsR")
    tbf <- rtracklayer::TwoBitFile(twobit_path)
    g <- igvjsR:::.twobit_to_genome_props(tbf)
    expect_false(g$is_builtin)
    expect_true(!is.null(g$config$reference$twoBitURL))
    expect_equal(g$config$reference$id,
                 sub("\\.2bit$", "", "sacCer3", ignore.case = TRUE))
    expect_null(g$config$reference$wholeGenomeView)
    unlink(tmp)
})

# ---- seqinfo from IgvGenome (FASTA-backed custom) ----

test_that("seqinfo from local FASTA path with .fai", {
    tmp <- tempfile(fileext = ".fa")
    writeLines(c(">chrI", "ATCG"), tmp)
    fai <- paste0(tmp, ".fai")
    writeLines("chrI\t4\t6\t4\t5", fai)

    g <- IgvGenome(tmp)
    si <- igvjsR:::.seqinfo_from_igv_genome(g)
    expect_s4_class(si, "Seqinfo")
    expect_equal(GenomeInfoDb::seqnames(si), "chrI")
    expect_equal(unname(GenomeInfoDb::seqlengths(si)), 4L)
    expect_match(format(g), "chrI")

    unlink(c(tmp, fai))
})
test_that("seqinfo from FASTA-based custom IgvGenome via indexURL", {
    g <- IgvGenome(list(
        id = "yeast",
        fastaURL = "https://example.com/genome.fa",
        indexURL = paste0(
            "https://raw.githubusercontent.com/js2264/igvjsR/refs/heads/devel/",
            "data/SRR1517818_genome-S288c_FFF5YV_peaks.narrowPeak"
        )
    ))

    # Replace indexURL with a tiny local .fai-like file to avoid network flakiness
    tmp_fai <- tempfile(fileext = ".fa.fai")
    writeLines(c("chrI\t230218\t0\t60\t61", "chrII\t813184\t0\t60\t61"), tmp_fai)
    g@config$reference$indexURL <- tmp_fai

    si <- igvjsR:::.seqinfo_from_igv_genome(g)
    expect_s4_class(si, "Seqinfo")
    expect_equal(GenomeInfoDb::seqnames(si), c("chrI", "chrII"))
    expect_equal(unname(GenomeInfoDb::seqlengths(si)), c(230218L, 813184L))
    unlink(tmp_fai)
})
