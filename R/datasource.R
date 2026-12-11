## Data sources --------------------------------------------------------------
##
## The dashboard reads package data from one of two backends:
##
## * "bbs": the Bioconductor Build System, through BiocPkgTools (VIEWS,
##   BUILD_STATUS_DB.txt) and the bioconductor.org shields and checkResults.
## * "registry": the experimental Bioconductor registry (registry-next),
##   through BiocRegistry (packages.json, checks.json), with r-universe
##   badges, package pages and job pages.
##
## Data frames of maintained packages carry the backend in their "backend"
## attribute, so downstream functions dispatch on the data.

.BACKENDS <- c("bbs", "registry")

## r-universe check verdicts -> BBS status vocabulary (as in
## bioc-infrastructure's scripts/bbs_views.sql)
.REGISTRY_STATUS_MAP <- c(
    OK = "OK",
    NOTE = "OK",
    WARNING = "WARNINGS",
    ERROR = "ERROR",
    FAIL = "ERROR",
    FAILURE = "ERROR"
)

.RUNIVERSE_URL <- "https://{{universe}}.r-universe.dev/{{package}}"
.RUNIVERSE_BADGE_URL <-
    "https://{{universe}}.r-universe.dev/{{package}}/badges/checks"
.RUNIVERSE_JOB_URL <- "https://github.com/r-universe/{{universe}}/runs/{{job}}"

.dash_backend <- function(backend = getOption("BiocPkgDash.backend", "bbs")) {
    backend <- match.arg(backend, .BACKENDS)
    if (identical(backend, "registry"))
        checkInstalled("BiocRegistry")
    backend
}

.data_backend <- function(data) {
    backend <- attr(data, "backend")
    if (is.null(backend)) "bbs" else backend
}

.is_registry <- function(data) {
    identical(.data_backend(data), "registry")
}

.as_dash_data <- function(data, version, pkgType, backend) {
    attr(data, "version") <- version
    attr(data, "pkgType") <- pkgType
    attr(data, "backend") <- backend
    data
}

## registry cache ------------------------------------------------------------
##
## BiocRegistry caches nothing and leaves caching to long-running consumers
## such as Shiny apps. Keep registry responses for a short while so that the
## dashboard's modules share one request per file.

.registry_cache <- new.env(parent = emptyenv())

.REGISTRY_TTL <- 15 * 60

.registry_cached <- function(key, fun) {
    hit <- .registry_cache[[key]]
    if (!is.null(hit)) {
        age <- difftime(Sys.time(), hit[["time"]], units = "secs")
        if (age < .REGISTRY_TTL)
            return(hit[["value"]])
    }
    value <- fun()
    assign(key, list(time = Sys.time(), value = value), envir = .registry_cache)
    value
}

.registry_version <- function(version) {
    version <- as.character(version)
    .registry_cached(
        paste0("version-", version),
        function() BiocRegistry::registryVersion(version)
    )
}

## the full package index (all package types) for a Bioconductor version
.registry_index <- function(version) {
    version <- .registry_version(version)
    .registry_cached(
        paste0("index-", version),
        function() BiocRegistry::biocPkgIndex(version)
    )
}

.registry_checks <- function(version, pkgType) {
    version <- .registry_version(version)
    pkgType <- sort(unique(pkgType))
    .registry_cached(
        paste0("checks-", version, "-", paste(pkgType, collapse = "+")),
        function() BiocRegistry::biocChecksData(version, pkgType)
    )
}

## r-universe builds Bioconductor devel in 'bioc' and release in
## 'bioc-release'
.runiverse_name <- function(version) {
    if (identical(.registry_version(version), .registry_version("devel")))
        "bioc"
    else
        "bioc-release"
}

.runiverse_render <- function(template, package, universe, job = NA) {
    job <- rep_len(job, length(package))
    vapply(
        seq_along(package),
        function(i) whisker.render(
            template,
            list(universe = universe, package = package[[i]], job = job[[i]])
        ),
        character(1L)
    )
}

## maintained packages and package lists --------------------------------------

## match the maintainer's email in the 'Maintainer' field, ignoring case
.maintainer_matches <- function(maintainer, email) {
    !is.na(maintainer) &
        grepl(tolower(email), tolower(maintainer), fixed = TRUE)
}

.maintained <- function(email, version, pkgType, backend = .dash_backend()) {
    if (identical(backend, "registry")) {
        idx <- .registry_index(version)
        keep <- idx[["pkgType"]] %in% pkgType &
            .maintainer_matches(idx[["Maintainer"]], email)
        data <- idx[keep, ]
        version <- attr(idx, "version")
    } else {
        data <- BiocPkgTools::biocMaintained(
            main = email, version = version, pkgType = pkgType
        )
    }
    data <- .as_dash_data(data, version, pkgType, backend)
    attr(data, "maintainer") <- email
    data
}

.pkg_list <- function(version, backend = .dash_backend()) {
    if (identical(backend, "registry")) {
        idx <- .registry_index(version)
        return(
            .as_dash_data(idx, attr(idx, "version"), NULL, backend)
        )
    }
    pkgs <- BiocPkgTools::biocPkgList(
        version = version, addBiocViewParents = FALSE
    )
    .as_dash_data(pkgs, version, NULL, backend)
}

## package names in Bioconductor for a version, all repositories
.bioc_package_names <- function(version, backend = .dash_backend()) {
    if (identical(backend, "registry"))
        return(.registry_index(version)[["Package"]])
    pkgsdb <- utils::available.packages(
        repos = BiocManager:::.repositories_bioc(version = version)
    )
    rownames(pkgsdb)
}

## dependencies ---------------------------------------------------------------

.strip_version_spec <- function(x) {
    x <- trimws(sub("\\(.*", "", x))
    x[nzchar(x) & x != "R"]
}

## Bioconductor software packages that `pkg` depends on, any dependency type
.bioc_deps <- function(pkg, version, backend = .dash_backend()) {
    if (identical(backend, "registry")) {
        idx <- .registry_index(version)
        row <- match(pkg, idx[["Package"]])
        if (is.na(row))
            return(character(0L))
        fields <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
        deps <- unlist(
            lapply(fields, function(f) idx[[f]][[row]]), use.names = FALSE
        )
        deps <- unique(.strip_version_spec(deps))
        software <- idx[["Package"]][idx[["pkgType"]] == "software"]
        return(deps[deps %in% software])
    }
    unlist(
        BiocPkgTools::pkgBiocDeps(pkg, which = "all", version = version),
        use.names = FALSE
    )
}

## Bioconductor reverse dependencies of `pkg`: a list with elements Depends,
## Imports, LinkingTo and Suggests
.bioc_rev_deps <- function(pkg, version, pkgType, backend = .dash_backend()) {
    if (identical(backend, "registry")) {
        idx <- .registry_index(version)
        row <- match(pkg, idx[["Package"]])
        if (is.na(row))
            return(NULL)
        keep <- idx[["Package"]][idx[["pkgType"]] %in% pkgType]
        fields <- c(
            Depends = "dependsOnMe", Imports = "importsMe",
            LinkingTo = "linksToMe", Suggests = "suggestsMe"
        )
        return(lapply(fields, function(f) {
            revdeps <- idx[[f]][[row]]
            sort(revdeps[revdeps %in% keep])
        }))
    }
    BiocPkgTools::pkgBiocRevDeps(
        pkg = pkg,
        version = version,
        pkgType = pkgType,
        which = "most",
        only.bioc = TRUE
    )
}

## links ----------------------------------------------------------------------

## a package's build results page: the BBS checkResults page or the
## r-universe package page
.result_url <- function(packages, version, backend = .dash_backend()) {
    if (identical(backend, "registry"))
        return(
            .runiverse_render(
                .RUNIVERSE_URL, packages, .runiverse_name(version)
            )
        )
    pkgTypes <- .get_pkgTypes_from_URL(packages, version)
    paste0(
        .CHECK_RESULTS_URL, version, "/", pkgTypes[packages], "-LATEST/",
        packages, "/"
    )
}

## build status ---------------------------------------------------------------

## r-universe job configs -> BBS stages (as in bioc-infrastructure's
## scripts/bbs_views.sql)
.registry_stage <- function(config) {
    stage <- rep("checksrc", length(config))
    stage[config %in% "source"] <- "buildsrc"
    stage[config %in% "bioc-checks"] <- "bioccheck"
    stage[startsWith(config, "wasm-")] <- "buildbin"
    stage[is.na(config)] <- NA_character_
    stage
}

.registry_status <- function(check) {
    unname(.REGISTRY_STATUS_MAP[check])
}

## Build statuses of the packages in `data`: a data.frame with columns
## Package, Hostname (the BBS builder or the r-universe config), Stage, Status
## and url (the page of the result).
.build_status <- function(data) {
    version <- attr(data, "version")
    if (.is_registry(data)) {
        res <- BiocRegistry::biocCheckResults(
            packages = data[["Package"]],
            checks = .registry_checks(version, attr(data, "pkgType"))
        )
        res <- res[!is.na(res[["config"]]), ]
        universe <- .runiverse_name(version)
        return(data.frame(
            Package = res[["Package"]],
            Hostname = res[["config"]],
            Stage = .registry_stage(res[["config"]]),
            Status = .registry_status(res[["check"]]),
            url = .runiverse_render(
                .RUNIVERSE_JOB_URL, res[["Package"]], universe, res[["job"]]
            )
        ))
    }
    sdat <- BiocPkgTools::biocBuildStatusDB(
        version = version,
        pkgType = attr(data, "pkgType")
    )
    names(sdat) <- c("Package", "Hostname", "Stage", "Status")
    sdat <- sdat[sdat[["Package"]] %in% data[["Package"]], ]
    pkgTypes <- .get_pkgTypes_from_URL(unique(sdat[["Package"]]), version)
    sdat[["url"]] <- paste0(
        .CHECK_RESULTS_URL, version, "/",
        pkgTypes[sdat[["Package"]]], "-LATEST/", sdat[["Package"]], "/",
        sdat[["Hostname"]], "-", sdat[["Stage"]], ".html"
    )
    as.data.frame(sdat)
}

## Propagation decisions for the packages in `data` (registry only): one row
## per package with columns Package, Propagates and Blocked (the failed gate
## rules, as "rule: detail"). The registry's gate decides whether a package's
## new version reaches users (see BiocPropagate).
.gate_summary <- function(data) {
    gates <- BiocRegistry::biocGateDecisions(
        packages = data[["Package"]],
        checks = .registry_checks(attr(data, "version"), attr(data, "pkgType"))
    )
    pkgs <- unique(gates[["Package"]])
    failed <- gates[!is.na(gates[["ok"]]) & !gates[["ok"]], ]
    blocked <- vapply(
        pkgs,
        function(pkg) {
            f <- failed[failed[["Package"]] == pkg, ]
            if (!nrow(f))
                return("")
            detail <- ifelse(is.na(f[["detail"]]), "", f[["detail"]])
            paste0(f[["rule"]], ": ", detail, collapse = "; ")
        },
        character(1L)
    )
    data.frame(
        Package = pkgs,
        Propagates = gates[["propagate"]][match(pkgs, gates[["Package"]])],
        Blocked = unname(blocked)
    )
}
