.onLoad <- function(libname, pkgname) {
    # Stop any orphaned httpuv servers from a previous load
    httpuv::stopAllServers()

    S7::methods_register()
    # Register genome() getter on IgvSession via S4 dispatch.
    # S7 registers the virtual S4 class as "pkgname::ClassName",
    # so we use the fully-qualified name for the method signature.
    session_cls <- paste0(pkgname, "::", "IgvSession")
    suppressMessages(
        methods::setMethod("genome", session_cls, function(x) x@genome)
    )
    # Register seqinfo() on IgvGenome and IgvSession
    genome_cls <- paste0(pkgname, "::", "IgvGenome")
    suppressMessages({
        methods::setMethod("seqinfo", genome_cls, function(x) {
            .seqinfo_from_igv_genome(x)
        })
        methods::setMethod("seqinfo", session_cls, function(x) {
            .seqinfo_from_igv_genome(x@genome)
        })
    })
}

.onUnload <- function(libpath) {
    igv_fileserver_stop()
    options(igvjsR.port = NULL)
}
