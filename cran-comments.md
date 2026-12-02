# canpumf 0.7.0

This is an update to the version currently on CRAN (0.6.0, published
2026-09-25). It fixes the `--run-donttest` error reported on the CRAN check
page (https://www.stats.ox.ac.uk/pub/bdr/donttest/canpumf.out), which we were
asked to correct before 2027-01-11.

## What triggered this

Statistics Canada has been moving its website behind a Cloudflare browser
check (a captcha), starting with the census files on www12.statcan.gc.ca on
October 2, 2026. In November 2026, after several rounds of changes on
www150.statcan.gc.ca (some of them reverted), the check came to cover the HTML
pages there, among them the product, catalogue and "Public use microdata" pages
that canpumf reads to find which survey files exist. They now answer any plain
HTTP client from R with a 403 challenge page instead of the page. The data
files themselves (the zip archives) are still served to a plain request, so
downloading still works, but finding out what to download no longer did.

With 0.6.0, a version list that could not be read fell back to a hard-coded
list that did not include the LFS, so `get_pumf("LFS", "2023")` stopped with
"version '2023' was not found" instead of returning `NULL` with a message as it
does for a failed download. That is the `add_lfs_SURVDATE()` example error in
the donttest log.

0.7.0 addresses this as follows:

* Discovery no longer depends on the challenged pages where that can be
  avoided. LFS file URLs are derived from StatCan's naming scheme and checked
  with a one-byte request (download URLs are not challenged), the annual LFS
  files are in the stored fallback list, and the GSS list falls back to the
  catalogue snapshot shipped with the package.
* A version that cannot be found while StatCan is unreachable or behind the
  check is now a network condition: `get_pumf()` gives a message and returns
  `NULL`, in line with the CRAN policy on Internet resources. The "stored
  copies" warning is given once per session.
* Optionally, a challenged page is read through a real Chrome via the
  **safeconduct** package (in Suggests, used only if installed with version
  0.1.1 or later and only if Chrome is found; `options(canpumf.browser =
  FALSE)` turns it off). safeconduct 0.1.1 is submitted at the same time. The
  Suggests entry carries no version so that canpumf checks cleanly against
  safeconduct 0.1.0, which is on CRAN now; the minimum version is checked at
  run time, and without it canpumf uses the fallbacks above. Nothing in the
  examples, tests or vignettes starts a browser.
* When a download fails, the error says where to place a file downloaded by
  hand in a web browser.

## Other changes since 0.6.0

* duckdb 1.5.6 makes `dbConnect()` fail when `read_only` differs from the
  database instance the R process already holds for the file. canpumf now works
  with duckdb before and after 1.5.6.
* The exported API was consolidated; the 0.6.0 names remain as `.Deprecated()`
  shims.
* Special values blanked to `NA` are kept in sidecar tables (`pumf_sidecar()`),
  new `pumf_dictionary()`, `pumf_translate()` and `collect_pumf()` for bilingual
  reporting and labels, and the DuckDB files built by the package now describe
  themselves (build stamp, provenance, dictionary, column comments).
* New datasets (1881 Census, 1911 Census sample, further CIUS releases) and
  fixes for several GSS and Census files. See NEWS.md.

The only dependency change is the addition of safeconduct to Suggests.

The package policy is unchanged. All file output goes to
`getOption("canpumf.cache_path", tempdir())`. The network-facing examples are
in `\donttest{}` and fail gracefully when the remote servers are unreachable.
The tests that need the network are skipped on CRAN.

## Donttest examples

All examples, including `\donttest{}`, were run locally with no cache path set
(so into `tempdir()`) and with the browser turned off, as on a CRAN machine
without safeconduct 0.1.1: 22 Rd files, 0 errors. With the StatCan pages
challenged, the LFS, SFS, SHS and GSS examples download and run.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test results

The tests download data from Statistics Canada and Borealis, so they run
only when `NOT_CRAN` is `"true"`. The skips cover survey vintages that are
not in the local cache and bilingual checks for the English-only Borealis
copies.

## Test environments

* local macOS 27 (aarch64-apple-darwin23), R 4.6.2, duckdb 2.0.1,
  `R CMD check --as-cran`
* win-builder: R-release (R 4.6.2) and R-devel (2026-11-17 r90926)
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release,
  oldrel-1)

## Reverse dependencies

There are none.
