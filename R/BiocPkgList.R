BiocPkgList <- function(
    packages, version = BiocManager::version(), backend = .dash_backend()
) {
    if (missing(packages))
        stop("Argument 'packages' is required.")

    pkgs <- .pkg_list(version = version, backend = backend)

    inPkgs <- packages %in% pkgs[["Package"]]
    if (!all(inPkgs)) {
        missings <- packages[!inPkgs]
        showNotification(
            sprintf(
                "Packages not found in Bioconductor package list: %s",
                paste(missings, collapse = ", ")
            ),
            type = "warning",
            duration = 10
        )
    }

    filtered <- pkgs[pkgs[["Package"]] %in% packages, ]
    pkgType <-
        if ("pkgType" %in% names(filtered)) unique(filtered[["pkgType"]])
    .as_dash_data(filtered, attr(pkgs, "version"), pkgType, backend)
}
