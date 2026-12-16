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
## package pages (badgesDF() and renderHTMLfrag() replace the r-universe
## badges with registry-based ones, see .with_registry_shields())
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

## registry badges ------------------------------------------------------------
##
## r-universe's own check badges summarize only the gating configurations, so
## they can disagree with the status tab and say nothing about propagation.
## Until the registry serves a badge, build one with shields.io from the same
## checks.json the status tab reads: the label gives the gate's decision and,
## when it propagates, the platform families whose binaries propagated; the
## message gives the worst check result among the gating configurations. The
## gate needs only one family to pass, so a package can propagate with an
## ERROR on another family, e.g. "propagates (win) | ERROR".

.SHIELDS_IO_URL <- "https://img.shields.io/badge/"

.CHECK_RANK <- c(
    OK = 1L, NOTE = 2L, WARNING = 3L, ERROR = 4L, FAIL = 4L, FAILURE = 4L
)

.CHECK_COLORS <- c(
    OK = "brightgreen", NOTE = "green", WARNING = "orange",
    ERROR = "red", FAIL = "red", FAILURE = "red"
)

## worst check result of the gating jobs of each package; NA without any
.worst_gating_check <- function(results, packages) {
    keep <- results[["gating"]] %in% TRUE &
        results[["check"]] %in% names(.CHECK_RANK)
    gating <- results[keep, ]
    vapply(
        packages,
        function(pkg) {
            checks <- gating[["check"]][gating[["Package"]] == pkg]
            if (!length(checks))
                return(NA_character_)
            checks[[which.max(.CHECK_RANK[checks])]]
        },
        character(1L),
        USE.NAMES = FALSE
    )
}

## platform families of the propagation gate, as in bioc-infrastructure's
## registry-next/src/gate.ts: the source job and linux x86_64 -> linux,
## windows x86_64 -> win, macos arm64 -> mac; other configs gate nothing
.GATE_FAMILIES <- c(linux = "Linux", win = "Windows", mac = "macOS")

.gate_family <- function(config) {
    arm <- grepl("arm64", config, fixed = TRUE)
    family <- rep(NA_character_, length(config))
    family[config %in% "source" | (startsWith(config, "linux-") & !arm)] <-
        "linux"
    family[startsWith(config, "windows-") & !arm] <- "win"
    family[startsWith(config, "macos-") & arm] <- "mac"
    family
}

## the families the gate can judge for a version, i.e. those with gating jobs
## (jobs on the gating R line), and that R line, e.g. "4.7"
.registry_gated <- function(checks) {
    jobs <- unlist(
        lapply(unname(unclass(checks)), function(entries)
            lapply(unname(entries), `[[`, "jobs")),
        recursive = FALSE
    )
    jobs <- unlist(jobs, recursive = FALSE)
    gating <- vapply(jobs, function(j) isTRUE(j[["gating"]]), logical(1L))
    jobs <- jobs[gating]
    config <- vapply(jobs, function(j) j[["config"]] %||% NA, character(1L))
    r <- vapply(jobs, function(j) j[["r"]] %||% NA, character(1L))
    families <- unique(.gate_family(config))
    list(
        families = intersect(names(.GATE_FAMILIES), families),
        r = paste(
            unique(sub("^(\\d+\\.\\d+).*", "\\1", r[!is.na(r)])),
            collapse = ", "
        )
    )
}

.family_names <- function(families) {
    paste(.GATE_FAMILIES[families], collapse = ", ")
}

## label, message, colors and tooltip of each package's badge, from the
## results of BiocRegistry::biocCheckResults() and biocGateDecisions(), the
## passing families of each package ('archs', comma-separated, "" or NA for
## none) and the families the gate can judge ('gated', from
## .registry_gated()). The label lists the passing families only when some
## family the gate judged failed, e.g. "propagates (win only)".
.registry_badge_info <- function(
    results, gates, packages, archs = NA, gated = NULL
) {
    check <- .worst_gating_check(results, packages)
    propagate <- gates[["propagate"]][match(packages, gates[["Package"]])]
    archs <- strsplit(rep_len(as.character(archs), length(packages)), ",")
    archs <- lapply(archs, function(a) a[!is.na(a) & nzchar(a)])
    judged <- gated[["families"]]
    partial <- vapply(
        archs,
        function(a) length(a) && length(judged) && !all(judged %in% a),
        logical(1L)
    )
    label <- ifelse(
        is.na(propagate),
        "no decision",
        ifelse(
            propagate,
            ifelse(
                partial,
                paste0(
                    "propagates (",
                    vapply(archs, paste, character(1L), collapse = ","),
                    " only)"
                ),
                "propagates"
            ),
            "blocked"
        )
    )
    failed <- gates[gates[["ok"]] %in% FALSE, ]
    rline <- if (length(gated[["r"]]) && nzchar(gated[["r"]]))
        paste0(" on R ", gated[["r"]]) else ""
    unjudged <- setdiff(names(.GATE_FAMILIES), judged)
    title <- vapply(
        seq_along(packages),
        function(i) {
            if (is.na(propagate[[i]]))
                return("No propagation decision.")
            if (!propagate[[i]]) {
                f <- failed[failed[["Package"]] == packages[[i]], ]
                detail <- ifelse(is.na(f[["detail"]]), "", f[["detail"]])
                return(paste0(
                    "Blocked: ", paste0(f[["rule"]], ": ", detail,
                        collapse = "; "), "."
                ))
            }
            a <- archs[[i]]
            if (!length(a))
                return("Propagates.")
            msg <- paste0("Propagates with binaries for ", .family_names(a),
                ".")
            missing <- setdiff(judged, a)
            if (length(missing))
                msg <- paste0(msg, " ", .family_names(missing),
                    " did not pass", rline, ".")
            if (length(unjudged))
                msg <- paste0(msg, " No ", .family_names(unjudged),
                    " build runs", rline, ", so no ",
                    .family_names(unjudged), " binaries propagate.")
            msg
        },
        character(1L)
    )
    data.frame(
        Package = packages,
        label = label,
        message = ifelse(is.na(check), "not built", check),
        color = ifelse(is.na(check), "lightgrey", .CHECK_COLORS[check]),
        labelColor = ifelse(propagate %in% FALSE, "critical", "555"),
        title = title,
        row.names = NULL
    )
}

## the platform families whose binaries propagated ('archs' of the gate
## decision in checks.json), comma-separated; NA without a decision
.registry_archs <- function(checks, packages) {
    entries <- do.call(c, unname(unclass(checks)))
    vapply(
        packages,
        function(pkg) {
            gate <- entries[[pkg]][["gate"]]
            if (is.null(gate))
                return(NA_character_)
            paste(unlist(gate[["archs"]]), collapse = ",")
        },
        character(1L),
        USE.NAMES = FALSE
    )
}

## a static shields.io badge; '-' and '_' are escaped by doubling
.shields_url <- function(label, message, color, labelColor) {
    esc <- function(x) {
        x <- gsub("-", "--", x, fixed = TRUE)
        x <- gsub("_", "__", x, fixed = TRUE)
        gsub(" ", "%20", x, fixed = TRUE)
    }
    paste0(
        .SHIELDS_IO_URL, esc(label), "-", esc(message), "-", color,
        "?labelColor=", labelColor
    )
}

## the package types whose checks to fetch: those of 'data', or of its
## packages when 'data' is a list of named packages
.registry_badge_pkgTypes <- function(data) {
    pkgType <- attr(data, "pkgType")
    if (is.null(pkgType) && "pkgType" %in% names(data)) {
        pkgType <- unique(data[["pkgType"]])
        pkgType <- pkgType[!is.na(pkgType)]
    }
    if (!length(pkgType))
        pkgType <- "software"
    pkgType
}

## shields.io badge URLs and tooltips of the packages in 'data' for a
## Bioconductor version: a data.frame with columns url and title
.registry_shields <- function(data, version) {
    packages <- data[["Package"]]
    checks <- .registry_checks(version, .registry_badge_pkgTypes(data))
    results <- BiocRegistry::biocCheckResults(
        packages = packages, checks = checks
    )
    gates <- BiocRegistry::biocGateDecisions(
        packages = packages, checks = checks
    )
    info <- .registry_badge_info(
        results, gates, packages,
        archs = .registry_archs(checks, packages),
        gated = .registry_gated(checks)
    )
    data.frame(
        url = .shields_url(
            info[["label"]], info[["message"]], info[["color"]],
            info[["labelColor"]]
        ),
        title = info[["title"]]
    )
}

## replace the r-universe badges in 'urldf' with registry-based ones, with
## tooltips in the rtitle and dtitle columns
.with_registry_shields <- function(urldf, data) {
    if (!.is_registry(data))
        return(urldf)
    rel <- .registry_shields(data, "release")
    dev <- .registry_shields(data, "devel")
    urldf[["rshield"]] <- rel[["url"]]
    urldf[["rtitle"]] <- rel[["title"]]
    urldf[["dshield"]] <- dev[["url"]]
    urldf[["dtitle"]] <- dev[["title"]]
    urldf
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
    urldf <- .with_registry_shields(urldf, data)
    rellink <- .build_html_link(
        urldf,
        "rshield",
        "rresult",
        "release",
        titleCol = "rtitle"
    )
    devlink <- .build_html_link(
        urldf,
        "dshield",
        "dresult",
        "devel",
        titleCol = "dtitle"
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
    urldf <- .with_registry_shields(urldf, data)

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

.html_escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub('"', "&quot;", x, fixed = TRUE)
}

## 'titleCol', when in '.data', gives each badge a tooltip
.build_html_link <- function(
    .data, shieldCol, resultCol, version, titleCol = NULL
) {
    title <- if (!is.null(titleCol) && titleCol %in% names(.data))
        paste0(' title="', .html_escape(.data[[titleCol]]), '"')
    else
        ""
    paste0(
        '<a href=',
        dQuote(.data[[resultCol]], q = FALSE),
        ' target="_blank">',
        '<img src=',
        dQuote(.data[[shieldCol]], q = FALSE),
        ' alt="Bioconductor-',
        version,
        ' Build Status"',
        title,
        '></a>'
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
