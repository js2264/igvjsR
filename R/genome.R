# ---- Built-in genome ID lookup table ----

#' @keywords internal
.igv_builtin_genomes <- c(
    # Human
    "hg38"    = "hg38",
    "hg19"    = "hg19",
    "GRCh38"  = "hg38",
    "GRCh37"  = "hg19",
    # Mouse
    "mm10"    = "mm10",
    "mm39"    = "mm39",
    "GRCm38"  = "mm10",
    "GRCm39"  = "mm39",
    # Zebrafish
    "danRer11" = "danRer11",
    "GRCz11"   = "danRer11",
    # Fly
    "dm6"     = "dm6",
    "BDGP6"   = "dm6",
    # Worm
    "ce11"    = "ce11",
    "WBcel235" = "ce11",
    # Yeast
    "sacCer3" = "sacCer3",
    "R64-1-1" = "sacCer3",
    # Arabidopsis
    "tair10"  = "tair10",
    "TAIR10"  = "tair10",
    # Chimp
    "panTro6" = "panTro6",
    # Rat
    "rn6"     = "rn6",
    "rn7"     = "rn7"
)

#' @keywords internal
.bsgenome_to_igv <- c(
    "BSgenome.Hsapiens.UCSC.hg38"     = "hg38",
    "BSgenome.Hsapiens.UCSC.hg19"     = "hg19",
    "BSgenome.Mmusculus.UCSC.mm10"    = "mm10",
    "BSgenome.Mmusculus.UCSC.mm39"    = "mm39",
    "BSgenome.Drerio.UCSC.danRer11"   = "danRer11",
    "BSgenome.Dmelanogaster.UCSC.dm6" = "dm6",
    "BSgenome.Celegans.UCSC.ce11"     = "ce11",
    "BSgenome.Scerevisiae.UCSC.sacCer3" = "sacCer3",
    "BSgenome.Athaliana.TAIR.TAIR10"  = "tair10"
)

#' Resolve a genome specification for IGV.js
#'
#' Converts a genome string, BSgenome object, or custom list into the
#' appropriate IGV.js genome configuration.
#'
#' @param genome A character string (e.g. `"hg38"`, `"sacCer3"`),
#'   a BSgenome object, or a list with custom genome configuration
#'   (must include `id` and `fastaURL`).
#' @return A character string (IGV.js genome ID) or a list (custom genome spec).
#' @keywords internal
resolve_genome <- function(genome) {
    if (is.list(genome)) {
        # Custom genome spec — pass through, normalising any local paths
        if (!is.null(genome$fastaURL)) {
            genome$fastaURL <- normalise_path(genome$fastaURL)
        }
        if (!is.null(genome$indexURL)) {
            genome$indexURL <- normalise_path(genome$indexURL)
        }
        if (!is.null(genome$cytobandURL)) {
            genome$cytobandURL <- normalise_path(genome$cytobandURL)
        }
        return(genome)
    }

    if (is.character(genome)) {
        genome_str <- genome[1L]
        # Check if it's a known alias (key in the lookup table)
        if (genome_str %in% names(.igv_builtin_genomes)) {
            return(unname(.igv_builtin_genomes[genome_str]))
        }
        # Maybe it IS an IGV id already (a value in the table)
        if (genome_str %in% unname(.igv_builtin_genomes)) {
            return(genome_str)
        }
        stop("Unknown genome: '", genome_str, "'. Use igv_supported_genomes() ",
             "to see available genomes, or pass a custom genome list.",
             call. = FALSE)
    }

    # BSgenome object
    if (methods::is(genome, "BSgenome")) {
        pkg_name <- genome@pkgname
        if (pkg_name %in% names(.bsgenome_to_igv)) {
            return(unname(.bsgenome_to_igv[pkg_name]))
        }
        stop("BSgenome package '", pkg_name, "' is not in the built-in ",
             "lookup table. Pass the IGV genome ID as a string instead.",
             call. = FALSE)
    }

    stop("'genome' must be a character string, BSgenome object, or a list.",
         call. = FALSE)
}

#' List supported built-in genomes
#'
#' Returns a character vector of genome identifiers that can be passed
#' directly to [igv_session()].
#'
#' @return A named character vector mapping aliases to IGV.js genome IDs.
#' @export
#' @examples
#' igv_supported_genomes()
igv_supported_genomes <- function() {
    .igv_builtin_genomes
}
