.onLoad <- function(libname, pkgname) {
    # Stop any orphaned httpuv servers from a previous load
    httpuv::stopAllServers()

    S7::methods_register()
    session_cls <- paste0(pkgname, "::", "IgvSession")
    genome_cls <- paste0(pkgname, "::", "IgvGenome")
    methods::setMethod("genome", session_cls, function(x) x@genome)
    methods::setMethod("seqinfo", genome_cls, function(x) {.seqinfo_from_igv_genome(x)})
    methods::setMethod("seqinfo", session_cls, function(x) {.seqinfo_from_igv_genome(x@genome)})
    registerS3method("knit_print", session_cls, knit_print.IgvSession)
}

.onUnload <- function(libpath) {
    igv_fileserver_stop()
    options(igvjsR.port = NULL)
}
