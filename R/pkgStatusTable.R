.get_pkgTypes_from_URL <-
    function(packages, version) {
        repos <- BiocManager:::.repositories_bioc(version)
        pkgsdb <- utils::available.packages(repos = repos)
        pkgTypes <- structure(rep("bioc", length(packages)), names = packages)
        pkgs_in_db <- rownames(pkgsdb) %in% packages
        repo_urls <- pkgsdb[pkgs_in_db, "Repository"]
        tail_urls <- vapply(
            strsplit(repo_urls, paste0(version, "/")),
            "[",
            character(1L),
            2L
        )
        biocType <- gsub("/src/contrib", "", tail_urls)
        pkgTypes[names(biocType)] <- gsub("/", "-", biocType, fixed = TRUE)

        pkgsnot <- !packages %in% names(biocType)
        npkgs <- paste(packages[pkgsnot], collapse = ", ")
        if (any(pkgsnot))
            warning(
                "Bioconductor package category not found for: ",
                npkgs,
                call. = FALSE
            )
        pkgTypes
    }

.get_codecov_from_BugReports <- function(bugreports, package) {
    stopifnot(
        identical(length(bugreports), length(package))
    )
    names(bugreports) <- package
    Map(
        function(bugreplink, pkg) {
            expl <- strsplit(bugreplink, "/")[[1L]]
            owner <- expl[which(expl == "issues") - 2L]
            if (is.na(bugreplink))
                owner <- "Bioconductor"
            app_url <- paste0(
                .CODECOV_APP_URL, owner, "/", pkg
            )
            .build_codecov_badge(app_url, owner, pkg)
        },
        bugreplink = bugreports,
        pkg = package
    ) |>
        as.character()
}

.STATUS_ICONS <- c(
    ERROR = "x-circle",
    WARNINGS = "exclamation-circle",
    TIMEOUT = "clock",
    OK = "check2-circle",
    skipped = "dash-circle",
    "NA" = "question-circle"
)

## a status cell: the status with its icon, linked to the result's page when
## there is one
.html_status <- function(status, url) {
    icon <- .STATUS_ICONS[status]
    icon[is.na(icon)] <- .STATUS_ICONS[["NA"]]
    svgIcon <- vapply(
        icon, function(x) as.character(bsicons::bs_icon(x)), character(1L)
    )
    span <- paste0(
        '<span class="icon-status-', status, '">', svgIcon, ' ', status,
        '</span>'
    )
    ifelse(
        is.na(url),
        span,
        paste0('<a href=', dQuote(url, q = FALSE), ' target="_blank">', span,
            '</a>')
    )
}

#' Build a table of package build statuses
#'
#' @description This function builds a table of package build statuses for a
#'  given Bioconductor version and email combination. It is mainly used for the
#'  Bioconductor Package Dashboard.
#'
#' @details Provide the `data` argument to avoid recomputing the list of
#'   maintained packages for a given email and Bioconductor version. The build
#'   results come from the source of `data` (see [BiocPkgDash()]):
#'
#'   * Bioconductor Build System (BBS): one row per package and builder
#'     (`Hostname`). Binary build stages for the Linux builders are marked as
#'     `skipped` in the table. This is because the binaries are built on
#'     GitHub Actions and their result are not included in the BBS database.
#'     Annotation packages are not included in the table because they are not
#'     built regularly by the BBS.
#'   * Bioconductor registry (experimental): one row per package and
#'     r-universe build configuration (`Hostname`), with the configuration's
#'     result in the column of the stage it maps to (see [pkgStatusPlot()]).
#'     The columns `Propagates` and `Blocked` give the registry's propagation
#'     decision for the package and the gate rules that failed, if any.
#'
#' @inheritParams pkgStatusPlot
#'
#' @param status `character()` The status of the builders to include in the
#'   table. These values are obtained from the `result` column in
#'   [BiocPkgTools::biocBuildReport()]. The default is all:
#'   `c("OK", "WARNINGS", "ERROR", "TIMEOUT", "skipped")`. The registry
#'   reports only `"OK"`, `"WARNINGS"` and `"ERROR"`.
#'
#' @param stage `character()` A vector of the Bioconductor Build System (BBS)
#'   stages to include in the table. These values are obtained from the `stage`
#'   [BiocPkgTools::biocBuildReport()]. The default is all stages:
#'   `c("install", "buildsrc", "checksrc", "buildbin", "bioccheck")`. The
#'   `"bioccheck"` stage is reported by the registry only.
#'
#' @returns A `tibble()` / `data.frame()` with the package build statuses for
#'   the given `data` input: columns `Package`, `Hostname` and one column per
#'   stage with results (`Install`, `Build Source`, `Check Source`,
#'   `Build Binary`, `BiocCheck`), each cell an HTML status linked to its
#'   result; for the registry, also `Propagates` and `Blocked`.
#'
#' @examplesIf interactive()
#' data <- BiocPkgTools::biocMaintained("maintainer@bioconductor.org")
#' pkgStatusTable(data)
#' @export
pkgStatusTable <- function(
    data = NULL,
    status = c("OK", "WARNINGS", "ERROR", "TIMEOUT", "skipped"),
    stage = c("install", "buildsrc", "checksrc", "buildbin", "bioccheck")
) {
    if (missing(data))
        stop("Argument 'data' from 'biocMaintained()' is required.")

    status <- match.arg(status, several.ok = TRUE)
    stage <- match.arg(stage, several.ok = TRUE)

    statusPkgs <- .status_data(data, status, stage)
    statusPkgs[["StageLabel"]] <- factor(
        statusPkgs[["Stage"]],
        levels = .BIOC_STAGES,
        labels = .BIOC_STAGE_LABELS,
        ordered = TRUE
    )
    statusPkgs[["StageLabel"]] <- droplevels(statusPkgs[["StageLabel"]])
    statusPkgs[["Status"]] <- as.character(statusPkgs[["Status"]])
    statusPkgs[["Status"]][is.na(statusPkgs[["Status"]])] <- "NA"
    statusPkgs[["build_url"]] <- .html_status(
        statusPkgs[["Status"]], statusPkgs[["url"]]
    )

    res <- dplyr::select(
        statusPkgs,
        "Package",
        "Hostname",
        "StageLabel",
        "build_url"
    ) |>
        tidyr::pivot_wider(
            names_from = "StageLabel",
            values_from = "build_url",
            values_fn = unique,
            names_sort = TRUE
        )
    if (.is_registry(data))
        res <- dplyr::left_join(res, .gate_summary(data), by = "Package")
    res
}
