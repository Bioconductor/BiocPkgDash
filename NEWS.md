# BiocPkgDash 1.3.2

## New features

* The dashboard can read its data from the Bioconductor registry of the new
  Bioconductor infrastructure, through the experimental BiocRegistry package
  (Suggests; install with `BiocManager::install("LiNk-NY/BiocRegistry")`).
  Choose the source with the new `backend` argument of `BiocPkgDash()`, the
  `BiocPkgDash.backend` option or the "Data source" control in the sidebar.
  The Bioconductor Build System (`"bbs"`) remains the default.
* With the registry:
    * maintained packages, metadata and reverse dependencies come from the
      registry's package index (`BiocRegistry::biocPkgIndex()`);
    * build results are r-universe's checks (`BiocRegistry::biocCheckResults()`),
      one result per build configuration, mapped to BBS stages and statuses;
    * `pkgStatusTable()` adds the registry's propagation decision for each
      package, `Propagates`, and the gate rules that blocked it, `Blocked`
      (`BiocRegistry::biocGateDecisions()`);
    * badges and links go to r-universe's check badges, package pages and
      build jobs.
* `pkgStatusPlot()` and `pkgStatusTable()` accept the `"bioccheck"` stage,
  reported by the registry only, and show only the stages that have results.

## Bug fixes and minor improvements

* The badge wall's HTML download looks up package types for the selected
  Bioconductor version instead of devel.
* The dependencies card counts dependencies in the selected Bioconductor
  version.
* The Metadata tab shows only the columns the data source provides.

# BiocPkgDash 0.99.33

* Initial Bioconductor submission!
