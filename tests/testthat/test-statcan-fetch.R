# Discovery behind StatCan's Cloudflare browser check (R/statcan_fetch.R):
# LFS links guessed from the naming scheme, GSS from the catalogue snapshot,
# challenged pages refused cleanly when no browser may be used, and the
# manual-download instructions.  Offline: every probe and page read is mocked.

# Probe answers from the set of URLs that "exist".
.mock_probe <- function(present) function(urls, ...) urls %in% present

.lfs_url <- function(x) {
  base <- canpumf:::.lfs_pumf_page_base
  ifelse(nchar(x) == 4L, paste0(base, "2021001/hist/", x, "-CSV.zip"),
         paste0(base, "2021001/", x, "-CSV.zip"))
}

test_that("LFS links are guessed: this year's months plus the annual files", {
  present <- .lfs_url(c(sprintf("2026-%02d", 1:10), "2025"))
  local_mocked_bindings(.statcan_probe_urls = .mock_probe(present))
  g <- canpumf:::.lfs_guess_csv_links(as.Date("2026-12-01"))
  expect_true(attr(g, "complete"))
  expect_equal(g$url[1:2], .lfs_url(c("2026-10", "2026-09")))
  expect_equal(g$title[1:2], c("October 2026 | PUMF: CSV",
                               "September 2026 | PUMF: CSV"))
  expect_true(all(.lfs_url(as.character(2006:2025)) %in% g$url))
  expect_false(any(grepl("2026-11|2026-12|hist/2026", g$url)))
  expect_true("2025 | PUMF: CSV" %in% g$title)
})

test_that("LFS guess: last year's months stand in until its annual file is out", {
  present <- .lfs_url(c(sprintf("2026-%02d", 1:12)))
  local_mocked_bindings(.statcan_probe_urls = .mock_probe(present))
  g <- canpumf:::.lfs_guess_csv_links(as.Date("2027-02-03"))
  expect_true(attr(g, "complete"))           # 2026-12 is the expected release
  expect_true(all(.lfs_url(sprintf("2026-%02d", 1:12)) %in% g$url))
  expect_false(.lfs_url("2026") %in% g$url)
})

test_that("LFS guess that misses the latest release reads the page instead", {
  rm(list = ls(canpumf:::.lfs_links_cache), envir = canpumf:::.lfs_links_cache)
  withr::defer(rm(list = ls(canpumf:::.lfs_links_cache),
                  envir = canpumf:::.lfs_links_cache))
  page <- tibble::tibble(url = .lfs_url("2026-10"),
                         title = "October 2026 | PUMF: CSV")
  local_mocked_bindings(.statcan_probe_urls = .mock_probe(character(0)),
                        .lfs_read_csv_links = function() page)
  expect_equal(canpumf:::.lfs_scrape_csv_links(), page)

  # no page either: a partial guess StatCan answered beats the hard-coded list
  rm(list = ls(canpumf:::.lfs_links_cache), envir = canpumf:::.lfs_links_cache)
  local_mocked_bindings(.statcan_probe_urls = .mock_probe(.lfs_url("2026-03")),
                        .lfs_read_csv_links = function() NULL)
  links <- canpumf:::.lfs_scrape_csv_links()
  expect_true(all(.lfs_url(c("2026-03", "2006")) %in% links$url))
  expect_null(attr(links, "complete"))
  # ... but a guess no probe answered is no sign of StatCan: NULL (unreachable)
  rm(list = ls(canpumf:::.lfs_links_cache), envir = canpumf:::.lfs_links_cache)
  local_mocked_bindings(.statcan_probe_urls = .mock_probe(character(0)))
  expect_null(canpumf:::.lfs_scrape_csv_links())
})

test_that("GSS versions come from the catalogue snapshot when the index cannot be read", {
  withr::local_options(canpumf.cache_path = NULL)
  local_mocked_bindings(.statcan_read_html = function(url)
    stop(canpumf:::.pumf_network_error("behind a browser check")))
  gss <- canpumf:::list_gss_collection()
  expect_equal(attr(gss, "source"), "catalogue")
  expect_true(all(c("Cycle 16 (2002)", "Cycle 34 (2019)", "Cycle 36 (2022)") %in%
                    gss$Version[gss$Acronym == "GSS"]))
  expect_true(all(c("1997", "2023") %in% gss$Version[gss$Acronym == "SGVP"]))
  # a superset of the short hard-coded list
  fb <- canpumf:::.gss_collection_fallback()
  expect_true(all(paste(fb$Acronym, fb$Version, fb$url) %in%
                    paste(gss$Acronym, gss$Version, gss$url)))
})

test_that("a challenged page errors as unreachable when no browser may be used", {
  canpumf:::.pumf_session_reset("statcan_browser")
  withr::local_options(canpumf.browser = FALSE)
  local_mocked_bindings(read_html = function(...) stop("HTTP error 403."),
                        .package = "rvest")
  local_mocked_bindings(.statcan_is_challenged = function(url) TRUE)
  expect_message(
    expect_error(canpumf:::.statcan_read_html("https://www150.statcan.gc.ca/x"),
                 class = "canpumf_network_error"),
    "browser check.*turned off")
  # the note is given once per session
  expect_no_message(try(canpumf:::.statcan_read_html(
    "https://www150.statcan.gc.ca/x"), silent = TRUE))
})

test_that("a failed StatCan download says how to place the file by hand", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(
    .pumf_resolve_collection_row = function(series, version, ...)
      tibble::tibble(Acronym = series, Version = version,
                     url = "https://www150.statcan.gc.ca/n1/pub/x/2021001/SFS2019.zip"),
    .pumf_download = function(url, destfile, ...)
      stop(canpumf:::.pumf_network_error("Statistics Canada is unreachable.")))
  err <- expect_error(
    suppressMessages(pumf_locate_or_download("SFS", "2019", cache_path = dir)),
    class = "canpumf_network_error")
  expect_match(conditionMessage(err), "load it by hand", fixed = TRUE)
  expect_match(conditionMessage(err), "SFS2019.zip", fixed = TRUE)
  expect_match(conditionMessage(err), file.path(dir, "SFS", "2019"), fixed = TRUE)
})

test_that("an open browser session is used without a plain request or a probe", {
  skip_if_not_installed("safeconduct")
  state <- canpumf:::.statcan_browser_state
  old   <- state$session
  withr::defer(state$session <- old)
  state$session <- "session"
  plain <- 0L
  local_mocked_bindings(read_html = function(...) {
    plain <<- plain + 1L
    stop("HTTP error 404.")
  }, .package = "rvest")
  local_mocked_bindings(.statcan_is_challenged = function(url) {
    plain <<- plain + 1L
    FALSE
  })
  status <- 200L
  local_mocked_bindings(
    read_page = function(url, session, ...) list(status_code = status),
    page_html = function(r, ...) "html", .package = "safeconduct")

  base <- canpumf:::.statcan_base
  expect_identical(canpumf:::.statcan_read_html(paste0(base, "/canpumf-t1")), "html")
  status <- 404L
  expect_error(canpumf:::.statcan_read_html(paste0(base, "/canpumf-t2")),
               class = "canpumf_page_missing")
  status <- 403L
  e <- tryCatch(canpumf:::.statcan_read_html(paste0(base, "/canpumf-t3")),
                error = identity)
  expect_s3_class(e, "canpumf_network_error")
  expect_false(inherits(e, "canpumf_page_missing"))
  expect_identical(plain, 0L)

  # another host is not covered by the session's clearance
  expect_error(canpumf:::.statcan_read_html("https://example.invalid/x"),
               class = "canpumf_page_missing")
  expect_gt(plain, 0L)
})
