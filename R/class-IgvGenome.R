# ---- S7 class: IgvGenome ----

#' IgvGenome S7 class
#'
#' Represents a genome specification for IGV.js. Can be created from
#' a character string genome ID (e.g. \code{"hg38"}, \code{"sacCer3"}),
#' a FASTA file path, a TwoBitFile, a BSgenome object, or a custom named
#' list with at least either \code{fastaURL} or \code{twoBitURL}. A list of additional 
#' fields is available at https://igv.org/doc/igvjs/#Reference-Genome/#details. 
#'
#' @param genome A genome specification: character string, BSgenome, FaFile,
#'   TwoBitFile, or a custom list.
#' @return An \code{IgvGenome} object.
#' @export
#' @examples
#' IgvGenome("sacCer3")
#' IgvGenome("hg38")
IgvGenome <- S7::new_class("IgvGenome",
    properties = list(
        id           = S7::class_character,
        is_builtin   = S7::class_logical,
        config       = S7::class_list
    ),
    constructor = function(genome = S7::class_missing) {
        if (missing(genome)) {
            stop("'genome' argument is required.", call. = FALSE)
        }
        result <- .igv_genome_resolve(genome)
        S7::new_object(S7::S7_object(),
            id         = result$id,
            is_builtin = result$is_builtin,
            config     = result$config
        )
    }
)

#' Resolve any genome input to a list(id, is_builtin, config)
#' @keywords internal
.igv_genome_resolve <- function(genome) {

    # Character string: can be either a FASTA file path or a builtin genome ID
    if (is.character(genome)) {
        genome_str <- genome[1L]
        if (genome_str %in% names(.igv_builtin_genomes) || genome_str %in% unname(.igv_builtin_genomes)) {
            igv_id <- .resolve_genome_string(genome_str)
            return(list(id = igv_id, is_builtin = TRUE, config = list(genome = igv_id)))
        } else if (.is_fasta_path(genome_str)) {
            return(.fasta_to_genome_props(genome_str))
        } else {
            stop("Unknown genome string: '", genome_str, "'. Use igv_supported_genomes() ",
                 "to see available genomes, or pass a FASTA file path or custom list.",
                 call. = FALSE)
        }
    }

    if (is.data.frame(genome) || methods::is(genome, "Seqinfo") ||
        methods::is(genome, "TxDb")) {
        stop("This genome input provides chromosome sizes but not sequence data. ",
             "Use a built-in genome ID, FASTA, TwoBitFile, BSgenome, or a custom ",
             "list with 'fastaURL' or 'twoBitURL'.", call. = FALSE)
    }

    # Custom list (possible fields: id, fastaURL, twoBitURL, indexURL, cytobandURL, chromosomes)
    if (is.list(genome)) {
        id <- genome$id %||% "custom"
        cfg <- genome
        cfg$id <- cfg$id %||% id

        if (is.null(cfg$fastaURL) && is.null(cfg$twoBitURL)) {
            stop("Custom genome list must include either 'fastaURL' or ",
                 "'twoBitURL'.", call. = FALSE)
        }

        if (!is.null(cfg$fastaURL))
            cfg$fastaURL <- normalise_path(cfg$fastaURL)
        if (!is.null(cfg$twoBitURL))
            cfg$twoBitURL <- normalise_path(cfg$twoBitURL)
        if (!is.null(cfg$indexURL))
            cfg$indexURL <- normalise_path(cfg$indexURL)
        if (!is.null(cfg$cytobandURL))
            cfg$cytobandURL <- normalise_path(cfg$cytobandURL)
        cfg <- .finalize_custom_reference(cfg)
        return(list(id = id, is_builtin = FALSE,
                    config = list(reference = cfg)))
    }

    # TwoBitFile
    if (methods::is(genome, "TwoBitFile")) {
        return(.twobit_to_genome_props(genome))
    }

    # FaFile
    if (methods::is(genome, "FaFile")) {
        return(.igv_genome_resolve(BiocGenerics::path(genome)))
    }

    # BSgenome — try lookup first, then source_url + <genome>.2bit
    if (methods::is(genome, "BSgenome")) {
        pkg_name <- genome@pkgname
        if (pkg_name %in% names(.bsgenome_to_igv)) {
            igv_id <- unname(.bsgenome_to_igv[pkg_name])
            return(list(id = igv_id, is_builtin = TRUE,
                        config = list(genome = igv_id)))
        }
        return(.bsgenome_to_genome_props(genome))
    }

    # Abort otherwise
    stop("Cannot create IgvGenome from object of class '",
         paste(class(genome), collapse = "/"), "'.", call. = FALSE)
}

#' Convert Seqinfo to genome properties list
#' @keywords internal
.seqinfo_to_genome_props <- function(si) {
    genome_tag <- unique(GenomeInfoDb::genome(si))
    genome_tag <- genome_tag[!is.na(genome_tag)]

    if (length(genome_tag) == 1L &&
        genome_tag %in% names(.igv_builtin_genomes)) {
        igv_id <- unname(.igv_builtin_genomes[genome_tag])
        return(list(id = igv_id, is_builtin = TRUE,
                    config = list(genome = igv_id)))
    }

    chroms <- GenomeInfoDb::seqnames(si)
    sizes  <- GenomeInfoDb::seqlengths(si)
    id_str <- if (length(genome_tag) == 1L) genome_tag else "custom"

    chromosomes <- mapply(function(nm, sz) {
        list(name = nm, size = sz)
    }, chroms, sizes, SIMPLIFY = FALSE, USE.NAMES = FALSE)

    ref <- list(id = id_str, chromosomes = chromosomes)
    list(id = id_str, is_builtin = FALSE,
         config = list(reference = ref))
}

#' Resolve a genome string to an IGV.js ID
#' @keywords internal
.resolve_genome_string <- function(genome_str) {
    if (genome_str %in% names(.igv_builtin_genomes)) {
        return(unname(.igv_builtin_genomes[genome_str]))
    }
    if (genome_str %in% unname(.igv_builtin_genomes)) {
        return(genome_str)
    }
    stop("Unknown genome: '", genome_str, "'. Use igv_supported_genomes() ",
         "to see available genomes, or pass a FASTA file path or custom list.",
         call. = FALSE)
}

#' Check if a string looks like a FASTA file path
#' @keywords internal
.is_fasta_path <- function(x) {
    grepl("\\.(fa|fasta|fna)(\\.(gz|bgz))?$", x, ignore.case = TRUE)
}

#' Build genome properties from a FASTA file path
#' @keywords internal
.fasta_to_genome_props <- function(path) {
    url <- normalise_path(path)
    bn <- basename(path)
    id <- sub("\\.(fa|fasta|fna)(\\.(gz|bgz))?$", "", bn, ignore.case = TRUE)

    # Look for .fai index next to the file
    abs_path <- normalizePath(path, mustWork = FALSE)
    fai_path <- paste0(abs_path, ".fai")
    idx_url <- if (file.exists(fai_path)) normalise_path(fai_path) else NULL

    ref <- list(id = id, fastaURL = url)
    if (!is.null(idx_url)) ref$indexURL <- idx_url
    ref <- .finalize_custom_reference(ref)

    list(id = id, is_builtin = FALSE, config = list(reference = ref))
}

#' Infer FASTA index URL from FASTA URL
#' @keywords internal
.infer_fasta_index_url <- function(fasta_url) {
    if (is.null(fasta_url) || !nzchar(fasta_url)) return(NULL)
    paste0(fasta_url, ".fai")
}

#' Build genome properties from a BSgenome object using source_url
#' @keywords internal
.bsgenome_to_genome_props <- function(x) {
    src <- .bsgenome_metadata_value(x@metadata, "source_url")
    if (is.null(src) || !nzchar(src)) {
        stop("Cannot derive genome sequence URL from BSgenome object: ",
             "missing metadata$source_url.", call. = FALSE)
    }

    si <- GenomeInfoDb::seqinfo(x)
    genome_tag <- unique(GenomeInfoDb::genome(si))
    genome_tag <- genome_tag[!is.na(genome_tag)]
    if (length(genome_tag) != 1L || !nzchar(genome_tag[1L])) {
        stop("Cannot derive 2bit filename from BSgenome object: ",
             "seqinfo(genome) must contain exactly one non-NA genome tag.",
             call. = FALSE)
    }

    id <- as.character(genome_tag[1L])
    src <- sub("/+$", "", as.character(src)[1L])
    two_bit_url <- paste0(src, "/", id, ".2bit")

    list(
        id = id,
        is_builtin = FALSE,
        config = list(reference = list(
            id = id,
            twoBitURL = normalise_path(two_bit_url)
        ))
    )
}

#' Extract a value from BSgenome metadata in common formats
#' @keywords internal
.bsgenome_metadata_value <- function(metadata, key) {
    if (is.null(metadata)) return(NULL)

    if (is.list(metadata) && !is.data.frame(metadata)) {
        val <- metadata[[key]]
        return(if (is.null(val)) NULL else as.character(val)[1L])
    }

    if (is.data.frame(metadata)) {
        nms <- tolower(names(metadata))
        key_col <- which(nms %in% c("name", "field", "key"))
        val_col <- which(nms %in% c("value", "val"))
        if (length(key_col) > 0L && length(val_col) > 0L) {
            idx <- which(as.character(metadata[[key_col[1L]]]) == key)
            if (length(idx) > 0L) {
                return(as.character(metadata[[val_col[1L]]][idx[1L]]))
            }
        }
        if (key %in% names(metadata)) {
            return(as.character(metadata[[key]])[1L])
        }
    }

    if (!is.null(names(metadata)) && key %in% names(metadata)) {
        return(as.character(metadata[[key]])[1L])
    }

    NULL
}

#' Build genome properties from a TwoBitFile
#' @keywords internal
.twobit_to_genome_props <- function(x) {
    twobit_path <- BiocIO::resource(x)
    url <- normalise_path(twobit_path)
    bn <- basename(twobit_path)
    id <- sub("\\.2bit$", "", bn, ignore.case = TRUE)
    tmp <- tempfile(fileext = ".chrom.sizes")
    chroms <- seqnames(seqinfo(x))
    sizes <- seqlengths(seqinfo(x))
    df <- data.frame(chrom = chroms, size = sizes)
    write.table(df, tmp, sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
    ref <- list(id = id, twoBitURL = url, chromSizesURL = normalise_path(tmp))
    ref <- .finalize_custom_reference(ref)
    list(id = id, is_builtin = FALSE, config = list(reference = ref))
}

#' Finalize a custom reference object with safe defaults
#' @keywords internal
.finalize_custom_reference <- function(ref) {
    has_genome_view_support <-
        (!is.null(ref$chromosomes) && length(ref$chromosomes) > 0L) ||
        !is.null(ref$chromSizesURL) ||
        !is.null(ref$cytobandURL) ||
        !is.null(ref$chromosomeOrder)

    if (is.null(ref$wholeGenomeView) && !has_genome_view_support) {
        ref$wholeGenomeView <- FALSE
    }

    ref
}

#' Build genome properties from a chrom.sizes data.frame
#' @keywords internal
.chromsizes_df_to_genome_props <- function(df) {
    if (ncol(df) < 2L) {
        stop("chrom.sizes data.frame must have at least 2 columns ",
             "(name, length).", call. = FALSE)
    }
    chroms <- as.character(df[[1L]])
    sizes  <- as.integer(df[[2L]])
    chromosomes <- mapply(function(nm, sz) {
        list(name = nm, size = sz)
    }, chroms, sizes, SIMPLIFY = FALSE, USE.NAMES = FALSE)
    ref <- list(id = "custom", chromosomes = chromosomes)
    list(id = "custom", is_builtin = FALSE,
         config = list(reference = ref))
}

method(format, IgvGenome) <- function(x, ...) {
    if (x@is_builtin) {
        header <- paste0("<IgvGenome> ", x@id, " (IGV.js built-in)")
    } else {
        ref <- x@config$reference
        detail <- if (!is.null(ref$chromosomes) && length(ref$chromosomes) > 0L) {
            paste0(length(ref$chromosomes), " sequences")
        } else if (!is.null(ref$fastaURL)) {
            "FASTA"
        } else if (!is.null(ref$twoBitURL)) {
            "2bit"
        } else {
            "custom"
        }
        header <- paste0("<IgvGenome> ", x@id, " (", detail, ")")
    }

    # Append seqinfo if available (use cache for builtins to avoid network)
    si <- if (x@is_builtin) {
        if (exists(x@id, envir = .genome_seqinfo_cache)) {
            get(x@id, envir = .genome_seqinfo_cache)
        } else {
            .fetch_builtin_seqinfo(x@id)
            get(x@id, envir = .genome_seqinfo_cache)
        }
    } else {
        .seqinfo_from_igv_genome(x)
    }

    if (!is.null(si)) {
        si_text <- utils::capture.output(show(si))
        header <- paste(c(header, si_text), collapse = "\n")
    }

    header
}

method(print, IgvGenome) <- function(x, ...) {
    cat(format(x), "\n")
    invisible(x)
}

#' Extract the IGV.js config fragment from an IgvGenome
#' @param genome An `IgvGenome` object.
#' @return A list suitable for inclusion in the IGV.js browser config.
#' @keywords internal
igv_genome_config <- function(genome) {
    genome@config
}

# ---- seqinfo support ----

# Cache for downloaded chrom.sizes
.genome_seqinfo_cache <- new.env(parent = emptyenv())

#' Fetch chrom.sizes for a built-in IGV.js genome from UCSC
#'
#' Downloads the genome JSON from igv-data, extracts the \code{chromSizesURL},
#' and parses the resulting chrom.sizes file into a \code{Seqinfo} object.
#' Results are cached in-session.
#'
#' @param genome_id A built-in IGV.js genome ID (e.g. \code{"hg38"}).
#' @return A \code{Seqinfo} object, or \code{NULL} if unavailable.
#' @keywords internal
.fetch_builtin_seqinfo <- function(genome_id) {
    if (exists(genome_id, envir = .genome_seqinfo_cache)) {
        return(get(genome_id, envir = .genome_seqinfo_cache))
    }
    json_url <- paste0(
        "https://raw.githubusercontent.com/igvteam/igv-data/",
        "refs/heads/main/genomes/json/", genome_id, ".json"
    )
    tryCatch({
        json_text <- readLines(json_url, warn = FALSE)
        genome_json <- jsonlite::fromJSON(paste(json_text, collapse = ""),
                                          simplifyVector = FALSE)
        chrom_url <- genome_json$chromSizesURL
        if (is.null(chrom_url)) return(NULL)
        lines <- readLines(chrom_url, warn = FALSE)
        lines <- lines[nzchar(lines)]
        parts <- strsplit(lines, "\t")
        seqnames <- vapply(parts, `[`, character(1), 1L)
        seqlengths <- as.integer(vapply(parts, `[`, character(1), 2L))
        si <- GenomeInfoDb::Seqinfo(
            seqnames = seqnames,
            seqlengths = seqlengths,
            genome = genome_id
        )
        assign(genome_id, si, envir = .genome_seqinfo_cache)
        si
    }, error = function(e) {
        warning("Could not fetch chrom.sizes for '", genome_id, "': ",
                conditionMessage(e), call. = FALSE)
        NULL
    })
}

#' Get Seqinfo from an IgvGenome
#'
#' For built-in genomes, fetches chrom.sizes from UCSC via the IGV.js
#' genome JSON. For custom genomes with a chromosomes list, constructs
#' a \code{Seqinfo} from those. Otherwise returns \code{NULL}.
#'
#' @param genome An \code{IgvGenome} object.
#' @return A \code{Seqinfo} object or \code{NULL}.
#' @keywords internal
.seqinfo_from_igv_genome <- function(genome) {
    if (genome@is_builtin) {
        return(.fetch_builtin_seqinfo(genome@id))
    }
    ref <- genome@config$reference

    # Custom genome: check if chromosomes are defined
    chroms <- ref$chromosomes
    if (!is.null(chroms) && length(chroms) > 0L) {
        seqnames <- vapply(chroms, function(ch) ch$name, character(1))
        seqlengths <- vapply(chroms, function(ch) as.integer(ch$size), integer(1))
        return(GenomeInfoDb::Seqinfo(
            seqnames = seqnames,
            seqlengths = seqlengths,
            genome = genome@id
        ))
    }

    # FASTA-based custom genome: parse .fai if available
    idx_url <- ref$indexURL %||% .infer_fasta_index_url(ref$fastaURL)
    if (!is.null(idx_url)) {
        si <- .seqinfo_from_fai_url(idx_url, genome@id)
        if (!is.null(si)) return(si)
    }

    NULL
}

#' Build Seqinfo from a FASTA .fai URL
#' @keywords internal
.seqinfo_from_fai_url <- function(index_url, genome_id = "custom") {
    tryCatch({
        local_path <- .served_url_to_local_path(index_url)
        lines <- if (!is.null(local_path)) {
            if (!file.exists(local_path)) return(NULL)
            readLines(local_path, warn = FALSE)
        } else {
            readLines(index_url, warn = FALSE)
        }
        lines <- lines[nzchar(lines)]
        if (length(lines) == 0L) return(NULL)

        parts <- strsplit(lines, "\t")
        seqnames <- vapply(parts, `[`, character(1), 1L)
        seqlengths <- as.integer(vapply(parts, `[`, character(1), 2L))

        GenomeInfoDb::Seqinfo(
            seqnames = seqnames,
            seqlengths = seqlengths,
            genome = genome_id
        )
    }, error = function(e) {
        NULL
    })
}

#' Convert a local igvjsR /files URL back to an absolute file path
#' @keywords internal
.served_url_to_local_path <- function(url) {
    if (is.null(url) || !is.character(url) || length(url) != 1L || !nzchar(url)) {
        return(NULL)
    }

    m <- regmatches(
        url,
        regexec("^https?://(?:127\\.0\\.0\\.1|localhost):[0-9]+/files(/.*)$", url)
    )[[1L]]
    if (length(m) < 2L) return(NULL)

    utils::URLdecode(m[2L])
}

# ---- Built-in genome ID lookup table ----

#' @keywords internal
.igv_builtin_genomes <- c(
    "hg38"    = "hg38",    # Human
    "hg19"    = "hg19",
    "GRCh38"  = "hg38",
    "GRCh37"  = "hg19",
    "hs1"     = "hs1",
    "mm10"    = "mm10",    # Mouse
    "mm39"    = "mm39",
    "GRCm38"  = "mm10",
    "GRCm39"  = "mm39",
    "danRer11" = "danRer11",    # Zebrafish
    "danRer10" = "danRer10",
    "GRCz11"   = "danRer11",
    "GRCz10"   = "danRer10",
    "dm6"     = "dm6",    # Fly
    "dm3"     = "dm3",
    "BDGP6"   = "dm6",
    "ce11"     = "ce11",    # Worm
    "WBcel235" = "ce11",
    "sacCer3" = "sacCer3",    # S. cerevisiae
    "R64-1-1" = "sacCer3",
    "ASM294v2" = "ASM294v2",     # S. pombe
    "972h-"    = "ASM294v2",
    "tair10"  = "tair10",    # Arabidopsis
    "TAIR10"  = "tair10",
    "panTro4" = "panTro4",    # Chimp
    "panTro5" = "panTro5",
    "panTro6" = "panTro6",
    "rn6"     = "rn6",    # Rat
    "rn7"     = "rn7",
    "canFam3"  = "canFam3",    # Dog
    "canFam4"  = "canFam4",
    "canFam5"  = "canFam5",
    "canFam6"  = "canFam6",
    "susScr11" = "susScr11",    # Pig
    "galGal6"  = "galGal6",    # Chicken
    "bosTau8"  = "bosTau8",    # Cow
    "bosTau9"  = "bosTau9",
    "gorGor4"  = "gorGor4",    # Gorilla
    "gorGor6"  = "gorGor6",
    "ASM584v2" = "ASM584v2",    # E. coli K-12
    "xenTro10" = "xenTro10",    # Xenopus tropicalis
    "gasAcu1"  = "gasAcu1",     # Stickleback
    "ASM221405v1" = "GCA_000022165.1"    # Salmonella enterica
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

#' List supported built-in genomes
#'
#' Returns a character vector of genome identifiers that can be passed
#' directly to [IgvGenome()].
#'
#' @return A named character vector mapping aliases to IGV.js genome IDs.
#' @export
#' @examples
#' igv_supported_genomes()
igv_supported_genomes <- function() {
    .igv_builtin_genomes
}
