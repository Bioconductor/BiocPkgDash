.BIOC_PKG_STATUSES <- c("OK", "WARNINGS", "ERROR", "TIMEOUT", "skipped", "NA")

.BIOC_STAGES <- c("install", "buildsrc", "checksrc", "buildbin", "bioccheck")

.BIOC_STAGE_LABELS <- c(
    "Install", "Build Source", "Check Source", "Build Binary", "BiocCheck"
)

## Build statuses of the packages in `data`, filtered by `status` and
## `stage`, with every package listed for every builder (BBS) or
## configuration (registry). Missing results have an NA Status and url.
.status_data <- function(data, status, stage) {
    sdat <- .build_status(data)
    keep <- sdat[["Stage"]] %in% stage & sdat[["Status"]] %in% status
    statusPkgs <- tibble::as_tibble(sdat[keep, ])
    if (!nrow(statusPkgs))
        stop("No build results found for the selected packages.")

    statusPkgs[["Stage"]] <- factor(
        statusPkgs[["Stage"]],
        levels = intersect(.BIOC_STAGES, statusPkgs[["Stage"]]),
        ordered = TRUE
    )
    statusPkgs[["Status"]] <- factor(
        statusPkgs[["Status"]],
        levels = .BIOC_PKG_STATUSES,
        ordered = TRUE
    )
    if (.is_registry(data)) {
        ## an r-universe configuration belongs to a single stage, so cross
        ## packages with the observed configuration and stage pairs only
        grid <- merge(
            data.frame(Package = unique(statusPkgs[["Package"]])),
            unique(statusPkgs[, c("Hostname", "Stage")]),
            by = NULL
        )
        res <- dplyr::left_join(
            tibble::as_tibble(grid),
            statusPkgs,
            by = c("Package", "Hostname", "Stage")
        )
        dplyr::arrange(
            res, .data[["Package"]], .data[["Stage"]], .data[["Hostname"]]
        )
    } else
        complete(
            statusPkgs,
            .data[["Package"]],
            .data[["Hostname"]],
            .data[["Stage"]]
        )
}

#' A Summary Plot for Package Statuses
#'
#' This function generates a stacked bar plot of package statuses for
#' a given Bioconductor version and email combination. It is mainly used
#' for the Bioconductor Package Dashboard.
#'
#' @details The build results come from the source of `data` (see
#'   [BiocPkgDash()]):
#'
#'   * Bioconductor Build System (BBS): one bar per builder, faceted by BBS
#'     stage. Binary build stages for the Linux builders are not included in
#'     the plot. This is because the binaries are built on GitHub Actions and
#'     their result are not included in the BBS database.
#'   * Bioconductor registry (experimental): one bar per r-universe build
#'     configuration, grouped by the stage it maps to: `source` is
#'     `buildsrc`, `bioc-checks` is `bioccheck`, `wasm-*` is `buildbin` and
#'     the platform configurations are `checksrc`. r-universe verdicts map to
#'     BBS statuses: `OK` and `NOTE` are `OK`, `WARNING` is `WARNINGS`, and
#'     `ERROR`, `FAIL` and `FAILURE` are `ERROR`.
#'
#'   Clicking a bar opens the result: the BBS build report or the r-universe
#'   job.
#'
#' @param data `tibble()` / `data.frame()` A data frame of maintained packages,
#'   as from [BiocPkgTools::biocMaintained()] or, for the registry, the
#'   dashboard's data. Its `"backend"` attribute, `"bbs"` when absent, says
#'   where the build results are read.
#'
#' @param status `character()` A vector of `INSTALL`, `build` and `check`
#'   statuses to include in the plot. These values are obtained from the
#'   `result` column in [BiocPkgTools::biocBuildReport()]. The default is all:
#'   `c("OK", "WARNINGS", "ERROR", "TIMEOUT", "skipped")`. The registry
#'   reports only `"OK"`, `"WARNINGS"` and `"ERROR"`.
#'
#' @param stage `character()` A vector of the Bioconductor Build System (BBS)
#'   stages to include in the plot. These values are obtained from the `stage`
#'   [BiocPkgTools::biocBuildReport()]. The default is all stages:
#'   `c("install", "buildsrc", "checksrc", "buildbin", "bioccheck")`. The
#'   `"bioccheck"` stage is reported by the registry only.
#'
#' @importFrom BiocPkgTools biocMaintained
#' @importFrom ggplot2 ggplot aes geom_col facet_grid coord_flip
#'   scale_fill_manual ggtitle theme element_blank
#' @importFrom dplyr full_join mutate count .data
#' @importFrom tidyr complete
#' @importFrom plotly ggplotly
#'
#' @returns An interactive `ggplotly` object.
#'
#' @examplesIf interactive()
#' data <- BiocPkgTools::biocMaintained(
#'     "maintainer@bioconductor.org", pkgType = "software"
#' )
#' pkgStatusPlot(data)
#' @export
pkgStatusPlot <- function(
    data = NULL,
    status = c("OK", "WARNINGS", "ERROR", "TIMEOUT", "skipped"),
    stage = c("install", "buildsrc", "checksrc", "buildbin", "bioccheck")
) {
    if (missing(data))
        stop("Argument 'data' from 'biocMaintained()' is required.")
    status <- match.arg(status, several.ok = TRUE)
    stage <- match.arg(stage, several.ok = TRUE)

    version <- attr(data, "version")

    statusPkgs <- .status_data(data, status, stage)
    statusPkgs <- full_join(
        statusPkgs,
        count(
            statusPkgs,
            .data[["Hostname"]],
            .data[["Stage"]],
            .data[["Status"]]
        ),
        by = c("Hostname", "Stage", "Status")
    )
    statusPkgs <- mutate(statusPkgs, Packages = 1)

    cat_colors <-
        c('darkgreen', 'darkorange', 'darkred', 'purple', 'black', 'grey')
    names(cat_colors) <- .BIOC_PKG_STATUSES

    facets <-
        if (.is_registry(data))
            facet_grid(
                .data[["Stage"]] ~ ., scales = "free", space = "free"
            )
        else
            facet_grid(. ~ .data[["Stage"]])

    p <- ggplot(
        statusPkgs,
        aes(
            x = .data[["Hostname"]],
            y = .data[["Packages"]],
            label = .data[["Package"]],
            tooltip = .data[["n"]],
            customdata = .data[["url"]]
        )
    ) +
        geom_col(aes(fill = .data[["Status"]])) +
        facets +
        coord_flip() +
        scale_fill_manual(values = cat_colors) +
        ggtitle(paste0("Bioconductor version ", as.character(version))) +
        theme(
            axis.text.x = element_blank(),
            axis.ticks.x = element_blank()
        )

    p_interactive <-  ggplotly(
        p, tooltip = c("label", "n", "Status", "Stage", "Hostname")
    )

    htmlwidgets::onRender(
        p_interactive,
        "
        function(el, x) {
            el.on('plotly_click', function(d) {
                // get customdata (URL) from the clicked point
                var url = d.points[0].customdata;
                // if the url exists, open it in a new tab
                if (url) {
                    window.open(url, '_blank');
                }
            });
        }
        "
    )
}
