.SHIELDS_URL <- "http://bioconductor.org/shields/build/"
.CHECK_RESULTS_URL <- "http://bioconductor.org/checkResults/"
.CODECOV_BADGE_URL <- "https://codecov.io/github/"
.CODECOV_APP_URL <- "https://app.codecov.io/github/"

filterMaintained <- function(
    data = NULL,
    cols = c(
        "Package",
        "Version",
        "License",
        "NeedsCompilation",
        "Title",
        "hasREADME",
        "hasNEWS",
        "hasINSTALL",
        "hasLICENSE",
        "dependencyCount",
        "BugReports"
    )
) {
    ## the registry leaves out some VIEWS fields, e.g. NeedsCompilation and
    ## dependencyCount
    if (length(cols)) data <- data[, intersect(cols, names(data))]
    if (!nrow(data))
        stop("No packages found")
    if ("dependencyCount" %in% names(data))
        data[["dependencyCount"]] <- as.integer(data[["dependencyCount"]])
    data
}

## package types as used in BBS URLs ("bioc", "data-experiment", ...), named by
## package; NA for registry data, whose URLs do not use them
.badge_pkgTypes <- function(data) {
    if (.is_registry(data))
        return(
            structure(rep(NA_character_, nrow(data)), names = data[["Package"]])
        )
    .get_pkgTypes_from_URL(data[["Package"]], attr(data, "version"))
}

## badge image and link templates for the release and devel builds: the BBS
## shields and checkResults pages, or the r-universe check badges and
## package pages
.badge_templates <- function(data) {
    versions <- c("release", "devel")
    if (.is_registry(data)) {
        universes <- c("bioc-release", "bioc")
        templates <- c(
            vapply(
                universes,
                function(u) gsub("{{universe}}", u, .RUNIVERSE_BADGE_URL,
                    fixed = TRUE),
                character(1L)
            ),
            vapply(
                universes,
                function(u) gsub("{{universe}}", u, .RUNIVERSE_URL,
                    fixed = TRUE),
                character(1L)
            )
        )
    } else {
        templates <- c(
            paste0(.SHIELDS_URL, versions, "/{{pkgType}}/{{package}}.svg"),
            paste0(
                .CHECK_RESULTS_URL,
                versions,
                "/{{pkgType}}-LATEST/{{package}}"
            )
        )
    }
    names(templates) <- c("rshield", "dshield", "rresult", "dresult")
    templates
}

badgesDF <- function(data) {
    if (missing(data))
        stop("'data' argument is required")
    pkgTypes <- .badge_pkgTypes(data)
    codecov <- .get_codecov_from_BugReports(
        data[["BugReports"]], data[["Package"]]
    )
    names(codecov) <- data[["Package"]]

    ## adjust for missing package types
    data <- data[match(names(pkgTypes), data[["Package"]]), ]
    urldf <- .build_urls_temp(
        packages = data[["Package"]],
        pkgType = pkgTypes,
        templates = .badge_templates(data)
    )
    rellink <- .build_html_link(
        urldf,
        "rshield",
        "rresult",
        "release"
    )
    devlink <- .build_html_link(
        urldf,
        "dshield",
        "dresult",
        "devel"
    )

    data.frame(
        Package = data[["Package"]],
        `Bioc-release` = rellink,
        `Bioc-devel` = devlink,
        Codecov = unname(codecov[data[["Package"]]]),
        row.names = NULL,
        check.names = FALSE
    )
}

#' @importFrom whisker whisker.render
.build_urls_temp <- function(packages, pkgType, templates) {
    .data <- data.frame(
        package = packages,
        pkgType = pkgType
    )
    result <- lapply(
        templates,
        function(template, tdata) {
            apply(
                tdata,
                1L,
                function(x) {
                    whisker::whisker.render(
                        template = template,
                        data = x
                    )
                }
            )
        },
        tdata = .data
    )
    cbind.data.frame(package = .data[["package"]], result)
}

renderHTMLfrag <- function(file, data = NULL) {
    pkgType <- .badge_pkgTypes(data)
    templates <- c(
        pkgurl = "https://bioconductor.org/packages/{{package}}",
        .badge_templates(data)
    )
    ## adjust for missing package types
    data <- data[match(names(pkgType), data[["Package"]]), ]
    urldf <- .build_urls_temp(
        packages = data[["Package"]],
        pkgType = pkgType,
        templates = templates
    )

    datalist <- unname(split(urldf, urldf[["package"]]))
    tableTemplate <- c(
        "---",
        "title: Bioconductor Packages",
        "output: html_fragment",
        "---",
        "| Name | Bioc-release | Bioc-devel |",
        "|:-----:|:-----:|:-----:|",
        "{{#packages}}",
        paste0(
            "| [{{{package}}}]({{{pkgurl}}}) |",
            " [![Bioconductor-release Build Status]({{{rshield}}})]",
            "({{{rresult}}}) |",
            " [![Bioconductor-devel Build Status]({{{dshield}}})]",
            "({{{dresult}}}) |"
        ),
        "{{/packages}}"
    )
    rtext <- whisker::whisker.render(
        template = tableTemplate,
        data = list(packages = datalist)
    )
    mdfile <- tempfile(fileext = ".md")
    writeLines(text = rtext, con = mdfile)
    rmarkdown::render(input = mdfile, output_file = file)
}

.build_html_link <- function(.data, shieldCol, resultCol, version) {
    paste0(
        '<a href=',
        dQuote(.data[[resultCol]], q = FALSE),
        ' target="_blank">',
        '<img src=',
        dQuote(.data[[shieldCol]], q = FALSE),
        ' alt="Bioconductor-',
        version,
        ' Build Status"></a>'
    )
}

.build_codecov_badge <- function(url, owner, package) {
    imgsrc <- whisker::whisker.render(
        template = paste0(
            .CODECOV_BADGE_URL, "{{owner}}/{{package}}/graph/badge.svg"
        ),
        data = list(owner = owner, package = package)
    )
    paste0(
        '<a href=',
        dQuote(url, q = FALSE),
        ' target="_blank">',
        '<img src="', imgsrc, '"',
        ' alt="Codecov"></a>'
    )
}
