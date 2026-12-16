library(tinytest)
library(BiocPkgDash)

## offline: mapping r-universe results to BBS stages and statuses
stage <- BiocPkgDash:::.registry_stage(
    c("source", "bioc-checks", "wasm-release", "linux-release-x86_64", NA)
)
expect_identical(
    stage, c("buildsrc", "bioccheck", "buildbin", "checksrc", NA)
)

status <- BiocPkgDash:::.registry_status(
    c("OK", "NOTE", "WARNING", "ERROR", "FAIL", "FAILURE", NA)
)
expect_identical(
    status, c("OK", "OK", "WARNINGS", "ERROR", "ERROR", "ERROR", NA)
)

expect_identical(
    BiocPkgDash:::.maintainer_matches(
        c("A B <Maintainer@Bioconductor.org>", "C <c@x.org>", NA),
        "maintainer@bioconductor.org"
    ),
    c(TRUE, FALSE, FALSE)
)
## the email is matched literally, not as a regular expression
expect_false(
    BiocPkgDash:::.maintainer_matches("a <aXb@c.org>", "a.b@c.org")
)

expect_identical(
    BiocPkgDash:::.strip_version_spec(
        c("R (>= 4.6.0)", "methods", "S4Vectors (>= 0.47.1)", "")
    ),
    c("methods", "S4Vectors")
)

html <- BiocPkgDash:::.html_status(
    c("OK", "NA"), c("https://example.org/job", NA)
)
expect_true(grepl("^<a href=\"https://example.org/job\"", html[[1L]]))
expect_false(grepl("<a ", html[[2L]], fixed = TRUE))

## offline: registry badges
results <- data.frame(
    Package = c("a", "a", "a", "b", "b", "c"),
    gating = c(TRUE, TRUE, FALSE, TRUE, FALSE, NA),
    check = c("NOTE", "OK", "ERROR", "WARNING", "OK", NA)
)
gates <- data.frame(
    Package = c("a", "a", "b"),
    propagate = c(TRUE, TRUE, FALSE)
)
info <- BiocPkgDash:::.registry_badge_info(results, gates, c("a", "b", "c"))
## non-gating jobs are ignored
expect_identical(info[["message"]], c("NOTE", "WARNING", "not built"))
expect_identical(info[["label"]], c("propagates", "blocked", "no decision"))
## the passing families are listed only when a family the gate judged
## failed; families it cannot judge (no build on the gating R) are explained
## in the tooltip
gates2 <- data.frame(
    Package = c("a", "b"), propagate = c(TRUE, TRUE), ok = TRUE
)
gated <- list(families = c("linux", "win"), r = "4.7")
pinfo <- BiocPkgDash:::.registry_badge_info(
    results, gates2, c("a", "b"), archs = c("win", "linux,win"),
    gated = gated
)
expect_identical(pinfo[["label"]], c("propagates (win only)", "propagates"))
expect_true(grepl("Linux did not pass on R 4.7", pinfo[["title"]][[1L]]))
expect_true(
    grepl("No macOS build runs on R 4.7", pinfo[["title"]][[2L]], fixed = TRUE)
)
## without knowing what the gate judged, nothing is called partial
pinfo <- BiocPkgDash:::.registry_badge_info(
    results, gates2, c("a", "b"), archs = c("win", "linux,win")
)
expect_identical(pinfo[["label"]], c("propagates", "propagates"))
## blocked badges give the failed rules
gates3 <- data.frame(
    Package = "b", propagate = FALSE, rule = "deps", ok = FALSE,
    detail = "needs X"
)
pinfo <- BiocPkgDash:::.registry_badge_info(results, gates3, "b")
expect_identical(pinfo[["title"]], "Blocked: deps: needs X.")

expect_identical(
    BiocPkgDash:::.gate_family(c(
        "source", "linux-devel-x86_64", "linux-devel-arm64",
        "windows-release-x86_64", "macos-release-arm64",
        "macos-release-x86_64", "bioc-checks", "wasm-release"
    )),
    c("linux", "linux", NA, "win", "mac", NA, NA, NA)
)
checks <- structure(
    list(
        software = list(
            a = list(gate = list(archs = list("linux", "win"))),
            b = list(gate = list(archs = list())),
            c = list(gate = NULL)
        )
    ),
    class = "biocRegistryChecks"
)
expect_identical(
    BiocPkgDash:::.registry_archs(checks, c("a", "b", "c", "d")),
    c("linux,win", "", NA, NA)
)
checks[["software"]][["a"]][["jobs"]] <- list(
    list(config = "linux-devel-x86_64", r = "4.7.0", gating = TRUE),
    list(config = "macos-release-arm64", r = "4.6.2", gating = FALSE)
)
checks[["software"]][["b"]][["jobs"]] <- list(
    list(config = "windows-devel-x86_64", r = "4.7.0", gating = TRUE)
)
expect_identical(
    BiocPkgDash:::.registry_gated(checks),
    list(families = c("linux", "win"), r = "4.7")
)
expect_identical(unname(info[["color"]]), c("green", "orange", "lightgrey"))
expect_identical(info[["labelColor"]], c("555", "critical", "555"))
expect_identical(
    BiocPkgDash:::.shields_url("no decision", "not-built", "lightgrey", "555"),
    paste0(
        "https://img.shields.io/badge/no%20decision-not--built-lightgrey",
        "?labelColor=555"
    )
)

expect_identical(BiocPkgDash:::.data_backend(data.frame()), "bbs")
expect_error(BiocPkgDash:::.dash_backend("other"))

## online: the Bioconductor registry
if (at_home() && requireNamespace("BiocRegistry", quietly = TRUE)) {
    data <- BiocPkgDash:::.maintained(
        email = "maintainer@bioconductor.org",
        version = "release",
        pkgType = "software",
        backend = "registry"
    )
    expect_identical(attr(data, "backend"), "registry")
    expect_true("BiocVersion" %in% data[["Package"]])

    res <- pkgStatusTable(data)
    expect_true(inherits(res, "tbl_df"))
    expect_true(
        all(
            c("Package", "Hostname", "Build Source", "Check Source",
                "BiocCheck", "Propagates", "Blocked") %in% colnames(res)
        )
    )
    expect_true(all(res[["Package"]] %in% data[["Package"]]))

    expect_true(inherits(pkgStatusPlot(data), "plotly"))

    badges <- BiocPkgDash:::badgesDF(data)
    expect_identical(badges[["Package"]], data[["Package"]])
    ## links go to r-universe, badges are built from the registry's checks
    expect_true(all(grepl("r-universe.dev", badges[["Bioc-release"]])))
    expect_true(all(grepl("img.shields.io", badges[["Bioc-devel"]])))

    revdeps <- BiocPkgDash:::.bioc_rev_deps(
        "BiocBaseUtils", "release", "software", backend = "registry"
    )
    expect_identical(
        names(revdeps), c("Depends", "Imports", "LinkingTo", "Suggests")
    )
    expect_true("BiocCheck" %in% revdeps[["Imports"]])
}
