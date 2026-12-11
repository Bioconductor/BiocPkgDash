# Plan: migrate BiocPkgDash to bioc-infrastructure

Drafted 2026-12-04 from the bioc-infrastructure README and docs site:

- <https://github.com/seandavi/bioc-infrastructure>
- <https://seandavi.github.io/bioc-infrastructure/> (see `roadmap`,
  `download-stats`, `views-and-r-universe`, and the `packages/registry`,
  `registry-next`, `checks`, `traffic` READMEs)

Re-check those sources before starting: several pieces were in shadow or pilot
when this was written.

## Progress (2026-12-11, version 1.3.2)

Phases 1-3 are done, through the BiocRegistry package (registry-next) instead
of reading the registry directly; see `R/datasource.R`. The backend is chosen
with `BiocPkgDash(backend =)`, the `BiocPkgDash.backend` option or the sidebar,
and BBS stays the default. BiocRegistry is in Suggests because it is not on
Bioconductor yet. With the registry:

- Metadata, maintainer filtering, dependencies and reverse dependencies come
  from `biocPkgIndex()`.
- Build status comes from `biocCheckResults()`, mapped as below.
- `pkgStatusTable()` adds `Propagates` and `Blocked` from
  `biocGateDecisions()`. The gate logic moved there from BiocPropagate.
- Badges use r-universe's `/{pkg}/badges/checks`. Links go to
  `https://{universe}.r-universe.dev/{pkg}` and job links to
  `https://github.com/r-universe/{universe}/runs/{job}`, with `bioc` for devel
  and `bioc-release` for release. This is in place of a bioc-checks URL, which
  does not exist yet.

Still open:

- Download stats (Phase 4) still go through BiocPkgTools.
- Phase 5, switching the default.
- Submitting BiocRegistry to Bioconductor.

## Status of the new stack (as of 2026-12-04)

- **Current registry** (`bioc-registry`): serving. Base URL
  `https://bioc-registry.seandavi.workers.dev`. The docs warn the `workers.dev`
  hostname "will change before a released package should depend on it". The
  universes are `bioc` (devel) and `bioc-release`. It serves CRAN-style
  repositories at `/repo/{universe}/` (`PACKAGES`, `VIEWS`, with no
  `PACKAGES.rds` and no `MD5sum`) and data at `/data/<r2-key>`, such as
  `prop/{universe}/index.json`.
- **registry-next**: in shadow since 2026-11-25, and "nothing reads from it
  yet". Its routes are `/packages/{version}/{repo}/` (`PACKAGES[.rds]`,
  `VIEWS`, `index.json`, `checks.json`) and the `/api/v1/packages/...`,
  `/api/v1/jobs/{job}` and `/api/v1/changes/...` APIs. Its `repo` field takes
  the values `bioc`, `data/annotation`, `data/experiment`, `workflows` and
  `books`.
- **bioc-checks**: a pilot, with no public base URL documented. Its pages are
  `/{branch}/package/{pkg}/` and `/job/?id={job}`.
- **Download stats**: the `/packages/stats/` `.tab` tree has been served from R2
  since 2026-10-16. Neither the per-package schema nor the URL pattern is
  documented, and the June and July 2026 numbers are flagged as unreliable.
- **"Stable tier"** for consumers (issue #167): mentioned but not yet defined.
- **Annotation, experiment and workflow packages**: no builder in the new stack
  yet.
- **Retiring the old build system (milestone M2)**: no date yet.

## Where BiocPkgDash depends on outside data

| Today | Where | Replacement | Ready? |
|---|---|---|---|
| `BiocPkgTools::biocMaintained()` | `R/BiocPkgDash.R` | `VIEWS` or `index.json`; the email is inside `meta.Maintainer` | yes |
| `biocPkgList()` | `R/BiocPkgList.R` | `/repo/{universe}/VIEWS`, which drops `Rank`, `MD5sum`, `dependencyCount` and `has*` | software only |
| `biocBuildStatusDB()` | `R/pkgStatusPlot.R`, `R/pkgStatusTable.R` | registry-next `checks.json` jobs, or `scripts/bbs_views.sql` | shadow |
| `available.packages(BiocManager:::.repositories_bioc())` for the package type | `R/pkgStatusTable.R`, `R/ghTopic.R` | registry-next `repo` field | shadow |
| `BiocManager:::.version_bioc()` | `R/badgesDF.R` | version helper (see below) | n/a |
| `pkgDownloadStats()` | `R/cards.R` | R2 `.tab` files | undocumented |
| `pkgBiocDeps()` / `pkgBiocRevDeps()` | `R/cards.R`, `R/depReport.R` | `PACKAGES` plus `VIEWS` `dependsOnMe`, `importsMe` and `suggestsMe` | yes |
| `bioconductor.org/shields/build/` badges | `R/badgesDF.R` | none documented | no |
| `checkResults/{ver}/{type}-LATEST/{pkg}/{host}-{stage}.html` | `R/pkgStatusPlot.R`, `R/pkgStatusTable.R`, `R/depReport.R`, `R/badgesDF.R` | bioc-checks pilot pages | no |

## Changes to the data model

- **Builders become configs.** BBS gives `Package / Hostname / Stage / Status`.
  The new jobs records carry a `config` (such as `source`,
  `linux-release-x86_64`, `bioc-checks`, `wasm-release`) and a `check` verdict.
  The "Hostname" facet becomes "config".
- **Stage mapping** (from `bbs_views.sql`): `source` -> `buildsrc`,
  `bioc-checks` -> `bioccheck` (a new stage), `wasm-*` -> `buildbin`, anything
  else -> `checksrc`.
- **Status mapping**: `OK`/`NOTE` -> `OK`, `WARNING` -> `WARNINGS`,
  `ERROR`/`FAIL`/`FAILURE` -> `ERROR`. `TIMEOUT` and `skipped` do not exist in
  the new data, so `.BIOC_PKG_STATUSES` and the `stage`/`status` argument
  defaults must allow for that.
- **Version naming**: the current registry uses `bioc` and `bioc-release`;
  registry-next uses `3.24`, `devel` or `RELEASE_3_24`. Translate both through
  one helper fed by `BiocManager::version()`.
- **Builds are no longer nightly.** r-universe rebuilds a package only when it
  changes.
- **Non-software repositories stay on BBS** until the new stack builds them.

## Phases

### Phase 0: decide where the adapter lives

Most of these calls go through BiocPkgTools. If BiocPkgTools is going to get a
registry backend, put the adapter there and keep BiocPkgDash thin. Check with
its maintainers before writing code here.

### Phase 1: add a data-source layer (no change in behaviour)

1. Add `R/datasource.R` with internal functions `.pkg_meta()`,
   `.build_status()`, `.pkg_type()`, `.download_stats()`, `.rev_deps()`,
   `.result_url()` and `.badge_url()`. Each dispatches on
   `getOption("BiocPkgDash.backend", "bbs")`.
2. Send every call site in the table above through these functions. This also
   removes the `BiocManager:::` internal calls.
3. Make the BBS backend return the same normalized
   `Package / Builder / Stage / Status / url` tibble the code builds today.
   Existing tinytests must still pass unchanged.

### Phase 2: registry backend for what is ready

1. Read metadata, filter by maintainer and get dependencies from `VIEWS` and
   `PACKAGES` with `read.dcf()`. Parse the email out of `Maintainer` and match
   it case-insensitively.
2. Keep the base URL in the option `BiocPkgDash.registry_url`, never
   hard-coded.
3. Cache downloads with BiocFileCache.

### Phase 3: build status from registry-next, behind a flag

1. Write `.build_status_registry()` to read `checks.json` and apply the
   mappings above.
2. Let the stage and status levels follow the data. Add `bioccheck` as a stage
   and keep colours for the old statuses.
3. Show which backend is in use in the UI and in `aboutPanel.R`.

### Phase 4: links, badges and download stats (blocked upstream)

- Point the result links at bioc-checks once it has a public URL.
- Badges: generate them with shields.io from the registry status, or ask
  upstream for a badge endpoint.
- Download stats: map the `.tab` columns once they are documented. Until then,
  keep `pkgDownloadStats()` and show the cutover caveat.

### Phase 5: switch the default and clean up

Once registry-next serves production, the hostname is stable and the stable
tier is defined:

- Make `registry` the default backend.
- Keep `bbs` for non-software repositories.
- Update the vignette and README, which describe BBS and checkResults.
- Remove BBS code only after M2.

### Tests

- Add trimmed `checks.json`, `VIEWS` and `PACKAGES` files under
  `inst/tinytest/fixtures/` so the mappings can be tested offline.
- Keep one live smoke test behind `at_home()`.

## Questions to raise upstream on bioc-infrastructure

1. Which routes are in the stable tier (#167), and when will a stable hostname
   be available?
2. Will there be a build badge endpoint and a public base URL for bioc-checks?
3. What is the per-package schema of the download-stats `.tab` files, and their
   R2 URL pattern?
4. What happens to annotation and experiment packages, and to the `TIMEOUT` and
   `skipped` statuses?
5. Will there be a separate maintainer email field, or is parsing `Maintainer`
   the supported way?

## Before removing or renaming anything

Phases 1-3 remove no functions. The exported `pkgStatusPlot()` and
`pkgStatusTable()` keep their signatures, but their output gains `bioccheck`
and loses `TIMEOUT`. Before any removal or rename, query the newest Bioconductor
usage index under `~/bioc-index/` for other packages that use the function.
