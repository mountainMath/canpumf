# Offline tests for the persistent (cross-session) catalogue cache layered on
# list_pumf_catalogue("statcan"): the cache-file path resolver, the
# write/read round-trip, the staleness warning, and the offline-fallback path
# when a live crawl fails. No network: the crawl is mocked.

test_that(".statcan_catalogue_cache_file resolves only when a cache_path is set", {
  expect_null(canpumf:::.statcan_catalogue_cache_file(NULL))
  expect_null(canpumf:::.statcan_catalogue_cache_file(""))
  expect_equal(
    canpumf:::.statcan_catalogue_cache_file("/tmp/somewhere"),
    file.path("/tmp/somewhere", "pumf_catalogue.rds"))
})

test_that("persistent write/read round-trips the catalogue and metadata", {
  dir  <- withr::local_tempdir()
  file <- file.path(dir, "pumf_catalogue.rds")
  data <- tibble::tibble(Acronym = "GSS", Version = "Cycle 21 (2007)",
                         url = "https://x/c21_2007.zip")

  canpumf:::.pumf_rds_write(file, data, prefer = c("CSV", "SAS"))
  expect_true(file.exists(file))

  got <- canpumf:::.pumf_rds_read(file)
  expect_identical(got$data, data)
  expect_identical(got$prefer, c("CSV", "SAS"))
  expect_s3_class(got$fetched, "POSIXct")
})

test_that("persistent read returns NULL for missing / malformed files", {
  expect_null(canpumf:::.pumf_rds_read(NULL))
  expect_null(canpumf:::.pumf_rds_read(
    file.path(withr::local_tempdir(), "nope.rds")))

  bad <- file.path(withr::local_tempdir(), "bad.rds")
  saveRDS(list(foo = 1), bad)               # wrong shape -> rejected
  expect_null(canpumf:::.pumf_rds_read(bad))
})

test_that("write is a no-op when there is no durable cache file", {
  expect_silent(canpumf:::.pumf_rds_write(NULL, data.frame(), "CSV"))
})

test_that("the rds cache file and staleness warning are shared by both catalogues", {
  expect_null(canpumf:::.pumf_rds_cache_file(NULL, "x.rds"))
  expect_null(canpumf:::.pumf_rds_cache_file("", "x.rds"))
  expect_identical(canpumf:::.pumf_rds_cache_file("/c", "x.rds"), "/c/x.rds")
  expect_identical(basename(canpumf:::.statcan_catalogue_cache_file("/c")),
                   "pumf_catalogue.rds")
  expect_identical(basename(canpumf:::.borealis_catalogue_cache_file("/c")),
                   "borealis_catalogue.rds")
  withr::local_options(canpumf.catalogue_max_age_days = 30)
  old <- Sys.time() - as.difftime(45, units = "days")
  expect_warning(canpumf:::.statcan_warn_if_stale(old),
                 "Cached StatCan PUMF catalogue is 45 days old .* list_pumf_catalogue\\(\"statcan\", refresh = TRUE\\)")
  expect_warning(canpumf:::.borealis_warn_if_stale(old),
                 "Cached Borealis PUMF catalogue is 45 days old .* list_pumf_catalogue\\(\"borealis\", refresh = TRUE\\)")
  expect_silent(canpumf:::.borealis_warn_if_stale(Sys.time()))
})

test_that(".statcan_warn_if_stale warns past the threshold, silent when fresh", {
  withr::local_options(canpumf.catalogue_max_age_days = 30)

  expect_silent(canpumf:::.statcan_warn_if_stale(Sys.time() - as.difftime(1, units = "days")))
  expect_warning(
    canpumf:::.statcan_warn_if_stale(Sys.time() - as.difftime(45, units = "days")),
    "out of date")
})

test_that("a full crawl is persisted and reused across a cleared session cache", {
  dir <- withr::local_tempdir()
  withr::local_options(canpumf.cache_path = dir)

  fake <- tibble::tibble(catalogue_id = "45250001", Acronym = "GSS",
                         Title = "General Social Survey",
                         survey_url = "u", edition = "2007", format = "CSV",
                         url = "https://x/c21_2007.zip", product_url = "p")
  calls <- 0L

  testthat::with_mocked_bindings(
    .statcan_crawl_catalogue = function(...) {
      calls <<- calls + 1L
      fake
    },
    {
      # clear any session cache so the disk path is exercised
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)

      one <- list_pumf_catalogue("statcan", verbose = FALSE)
      expect_identical(one, fake)
      expect_equal(calls, 1L)
      expect_true(file.exists(file.path(dir, "pumf_catalogue.rds")))

      # clear the session cache again; a fresh call must read from disk, not crawl
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)
      two <- list_pumf_catalogue("statcan", verbose = FALSE)
      expect_identical(two, fake)
      expect_equal(calls, 1L)           # crawl not called a second time
    })
})

test_that("an unreachable crawl falls back to the last persisted catalogue", {
  dir <- withr::local_tempdir()
  withr::local_options(canpumf.cache_path = dir)

  fake <- tibble::tibble(catalogue_id = "45250001", Acronym = "GSS",
                         Title = "General Social Survey",
                         survey_url = "u", edition = "2007", format = "CSV",
                         url = "https://x/c21_2007.zip", product_url = "p")
  # seed a good persisted copy
  canpumf:::.pumf_rds_write(
    file.path(dir, "pumf_catalogue.rds"), fake,
    prefer = names(canpumf:::.statcan_format_tokens))

  testthat::with_mocked_bindings(
    .statcan_crawl_catalogue = function(...)
      stop("StatCan unreachable"),
    {
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)
      expect_warning(
        out <- list_pumf_catalogue("statcan", refresh = TRUE, verbose = FALSE),
        "unreachable")
      expect_identical(out, fake)
    })
})

test_that("an unreachable crawl with no cached copy re-raises the error", {
  dir <- withr::local_tempdir()                 # empty: no persisted catalogue
  withr::local_options(canpumf.cache_path = dir)

  testthat::with_mocked_bindings(
    .statcan_crawl_catalogue = function(...)
      stop("StatCan unreachable"),
    # with no persisted *and* no shipped snapshot, the error must surface
    .statcan_shipped_snapshot = function() NULL,
    {
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)
      expect_error(
        list_pumf_catalogue("statcan", refresh = TRUE, verbose = FALSE),
        "unreachable")
    })
})

test_that("an unreachable crawl falls back to the shipped snapshot when no user cache", {
  dir <- withr::local_tempdir()                 # empty: no persisted catalogue
  withr::local_options(canpumf.cache_path = dir)

  shipped <- tibble::tibble(catalogue_id = "62m0004x", Acronym = "SHS",
                            SeriesTitle = "Survey of Household Spending",
                            Title = "Survey of Household Spending — 2017",
                            survey_url = "u", edition = "2017", format = "CSV",
                            url = "https://x/SHS_2017.zip", product_url = "p")

  testthat::with_mocked_bindings(
    .statcan_crawl_catalogue = function(...)
      stop("StatCan unreachable"),
    .statcan_shipped_snapshot = function()
      list(fetched = Sys.time(), prefer = names(canpumf:::.statcan_format_tokens),
           data = shipped),
    {
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)
      expect_warning(
        out <- list_pumf_catalogue("statcan", refresh = TRUE, verbose = FALSE),
        "unreachable")
      expect_identical(out, shipped)
    })
})

# ---- non-crawling cached accessor + download-URL resolver -------------------

test_that(".statcan_catalogue_cached reads cache/snapshot without crawling", {
  dir <- withr::local_tempdir()
  withr::local_options(canpumf.cache_path = dir)
  rm(list = ls(canpumf:::.statcan_catalogue_cache),
     envir = canpumf:::.statcan_catalogue_cache)

  fake <- tibble::tibble(catalogue_id = "13m0006x", Acronym = "SFS",
                         SeriesTitle = "Survey of Financial Security",
                         Title = "Survey of Financial Security — 2019",
                         survey_url = "u", edition = "2019", format = "CSV",
                         url = "https://x/SFS2019-eng.zip", product_url = "p")

  # A live crawl must never be triggered by the cached accessor.
  testthat::with_mocked_bindings(
    .statcan_crawl_catalogue = function(...) stop("must not crawl"),
    {
      # (1) nothing on disk, no shipped copy -> NULL
      expect_null(testthat::with_mocked_bindings(
        .statcan_shipped_snapshot = function() NULL,
        canpumf:::.statcan_catalogue_cached(dir)))

      # (2) shipped snapshot used when no user cache
      got <- testthat::with_mocked_bindings(
        .statcan_shipped_snapshot = function()
          list(fetched = Sys.time(), prefer = "CSV", data = fake),
        canpumf:::.statcan_catalogue_cached(dir))
      expect_identical(got, fake)

      # (3) user persisted cache wins over the shipped snapshot
      canpumf:::.pumf_rds_write(
        file.path(dir, "pumf_catalogue.rds"), fake,
        prefer = names(canpumf:::.statcan_format_tokens))
      rm(list = ls(canpumf:::.statcan_catalogue_cache),
         envir = canpumf:::.statcan_catalogue_cache)
      got2 <- testthat::with_mocked_bindings(
        .statcan_shipped_snapshot = function() stop("should not be reached"),
        canpumf:::.statcan_catalogue_cached(dir))
      expect_identical(got2, fake)
    })
})

test_that(".pumf_resolve_collection_row: adapter hit for a supported series", {
  dir <- withr::local_tempdir()
  rm(list = ls(canpumf:::.statcan_catalogue_cache),
     envir = canpumf:::.statcan_catalogue_cache)

  fake <- tibble::tibble(catalogue_id = "13m0006x", Acronym = "SFS",
                         SeriesTitle = "Survey of Financial Security",
                         Title = "Survey of Financial Security — 2019",
                         survey_url = "u", edition = "2019", format = "CSV",
                         url = "https://x/SFS2019-eng.zip", product_url = "p")

  testthat::with_mocked_bindings(
    .statcan_catalogue_cached = function(cache_path = NULL) fake,
    # curated fallback must NOT be consulted on an adapter hit
    .canpumf_collection = function(...) stop("curated path must not run"),
    {
      row <- canpumf:::.pumf_resolve_collection_row("SFS", "2019", dir)
      expect_equal(nrow(row), 1L)
      expect_equal(row$url, "https://x/SFS2019-eng.zip")
    })
})

test_that(".pumf_resolve_collection_row: falls back to curated for SGVP and on miss", {
  dir <- withr::local_tempdir()
  rm(list = ls(canpumf:::.statcan_catalogue_cache),
     envir = canpumf:::.statcan_catalogue_cache)

  sfs <- tibble::tibble(catalogue_id = "13m0006x", Acronym = "SFS",
                        SeriesTitle = "Survey of Financial Security",
                        Title = "Survey of Financial Security — 2019",
                        survey_url = "u", edition = "2019", format = "CSV",
                        url = "https://x/SFS2019-eng.zip", product_url = "p")
  curated <- tibble::tibble(
    Acronym = c("SGVP", "SFS"),
    Version = c("2013", "2099"),
    url     = c("https://curated/GVP_PUMF_MAIN.zip", "https://curated/SFS2099.zip"))

  testthat::with_mocked_bindings(
    .statcan_catalogue_cached = function(cache_path = NULL) sfs,
    .canpumf_collection = function(...) curated,
    {
      # SGVP is not a scraper-supported series -> curated path
      sgvp <- canpumf:::.pumf_resolve_collection_row("SGVP", "2013", dir)
      expect_equal(sgvp$url, "https://curated/GVP_PUMF_MAIN.zip")

      # supported series but version absent from the adapter -> curated fallback
      miss <- canpumf:::.pumf_resolve_collection_row("SFS", "2099", dir)
      expect_equal(miss$url, "https://curated/SFS2099.zip")
    })
})

test_that(".pumf_resolve_collection_row: hard-coded URLs need no web page", {
  # A version missing from the stored catalogue (VTS 2024, released after the
  # shipped snapshot) must not build the whole curated collection, which reads
  # the LFS, GSS and Census pages.
  testthat::with_mocked_bindings(
    .statcan_catalogue_cached = function(cache_path = NULL) NULL,
    .canpumf_collection = function(...) stop("web pages must not be read"),
    {
      row <- canpumf:::.pumf_resolve_collection_row("VTS", "2024", NULL)
      expect_match(row$url, "24-25-0002/2021001/2024/CSV\\.zip$")
    })
})

# ---- failed, partial and resumed crawls --------------------------------------

.clear_catalogue_cache <- function()
  rm(list = ls(canpumf:::.statcan_catalogue_cache),
     envir = canpumf:::.statcan_catalogue_cache)

.cat_row <- function(id, title, edition = "2019", url = paste0("https://x/", id, ".zip"))
  tibble::tibble(catalogue_id = id,
                 Acronym = canpumf:::.statcan_acronym(title),
                 SeriesTitle = canpumf:::.statcan_series_title(title),
                 Title = title, survey_url = paste0("https://x/cat/", id),
                 edition = edition, format = "CSV", url = url,
                 product_url = "p")

# Two supported surveys and two canpumf has no wrapper for.
.cat_stored <- function() dplyr::bind_rows(
  .cat_row("13M0006X", "Survey of Financial Security"),
  .cat_row("99M0001X", "Survey of Obscure Things"),
  .cat_row("62M0004X", "Survey of Household Spending"),
  .cat_row("99M0002X", "Another Obscure Survey"))

.cat_listing <- function(data = .cat_stored())
  canpumf:::.statcan_listing_from_catalogue(data)

# Run a crawl over `listing` (NULL: the listing page fails); `fail` are the
# catalogue ids whose pages fail.  Returns the result, the ids read and the
# warnings.
.run_crawl <- function(listing = .cat_listing(), fail = character(0), ...) {
  .clear_catalogue_cache()
  asked <- character(0)
  testthat::local_mocked_bindings(
    .statcan_microdata_page = function()
      if (is.null(listing)) stop("blocked") else "page",
    .statcan_parse_microdata_list = function(page) listing,
    .statcan_crawl_survey = function(row, listing_ids, prefer) {
      asked <<- c(asked, row$catalogue_id)
      if (row$catalogue_id %in% fail)
        stop(canpumf:::.pumf_network_error("blocked"))
      dplyr::select(.cat_row(row$catalogue_id, row$Title, edition = "2030"),
                    -"Acronym", -"SeriesTitle")
    },
    .package = "canpumf")
  w <- character(0)
  out <- withCallingHandlers(
    list_pumf_catalogue("statcan", verbose = FALSE, ...),
    warning = function(e) {
      w <<- c(w, conditionMessage(e))
      invokeRestart("muffleWarning")
    })
  .clear_catalogue_cache()
  list(out = out, asked = asked, warnings = w)
}

# A cache directory holding the stored catalogue, 100 days old.
.cat_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_options(canpumf.cache_path = dir, .local_envir = env)
  canpumf:::.pumf_rds_write(file.path(dir, "pumf_catalogue.rds"), .cat_stored(),
                            prefer  = names(canpumf:::.statcan_format_tokens),
                            fetched = Sys.time() - as.difftime(100, units = "days"))
  dir
}
.cat_age <- function(dir)
  as.numeric(difftime(Sys.time(),
                      readRDS(file.path(dir, "pumf_catalogue.rds"))$fetched,
                      units = "days"))

test_that("a fallback is not persisted, so the stored catalogue keeps its date", {
  dir <- .cat_dir()
  file <- file.path(dir, "pumf_catalogue.rds")
  before <- tools::md5sum(file)
  r <- .run_crawl(listing = NULL, fail = .cat_stored()$catalogue_id,
                  refresh = TRUE)
  expect_match(r$warnings, "unreachable", all = FALSE)
  expect_identical(r$out, .cat_stored())
  expect_identical(tools::md5sum(file), before)

  # a restricted request gets the restricted part of the stored copy
  r <- .run_crawl(listing = NULL, fail = .cat_stored()$catalogue_id,
                  surveys = "62M0004X")
  expect_identical(r$out$catalogue_id, "62M0004X")
  r <- .run_crawl(listing = NULL, fail = .cat_stored()$catalogue_id,
                  max_surveys = 1)
  expect_identical(r$out$catalogue_id, "13M0006X")
  expect_identical(tools::md5sum(file), before)
})

test_that("refresh = TRUE reads supported and new surveys, 'all' reads every one", {
  dir <- .cat_dir()
  listing <- dplyr::bind_rows(
    .cat_listing(), .cat_listing(.cat_row("99M0003X", "A New Survey")))
  r <- .run_crawl(listing, refresh = TRUE)
  expect_length(r$warnings, 0L)
  expect_identical(r$asked, c("13M0006X", "62M0004X", "99M0003X"))
  expect_identical(r$out$catalogue_id, listing$catalogue_id)
  expect_identical(r$out$edition, c("2030", "2019", "2030", "2019", "2030"))
  expect_null(attr(r$out, "crawl"))
  expect_lt(.cat_age(dir), 1)
  saved <- readRDS(file.path(dir, "pumf_catalogue.rds"))
  expect_identical(saved$data, r$out)
  # the kept rows keep their date
  expect_gt(as.numeric(difftime(Sys.time(), saved$kept_from, units = "days")), 99)

  r <- .run_crawl(listing, refresh = "all")
  expect_identical(r$asked, listing$catalogue_id)
  expect_identical(unique(r$out$edition), "2030")

  # a survey gone from the listing is dropped
  r <- .run_crawl(.cat_listing()[1:3, ], refresh = TRUE)
  expect_false("99M0002X" %in% r$out$catalogue_id)

  expect_error(list_pumf_catalogue("statcan", refresh = "some"), "refresh")
  expect_error(list_pumf_catalogue("borealis", refresh = "all"), "refresh")
})

test_that("a blocked listing uses the stored survey list and says so", {
  dir <- .cat_dir()
  r <- .run_crawl(listing = NULL, refresh = TRUE)
  expect_match(r$warnings, "surveys added since then are missing")
  expect_identical(r$asked, c("13M0006X", "62M0004X"))
  saved <- readRDS(file.path(dir, "pumf_catalogue.rds"))
  expect_lt(.cat_age(dir), 1)
  first <- saved$listing_fetched
  expect_gt(as.numeric(difftime(Sys.time(), first, units = "days")), 99)
  # the list does not get younger by being used again
  .run_crawl(listing = NULL, refresh = TRUE)
  expect_identical(readRDS(file.path(dir, "pumf_catalogue.rds"))$listing_fetched,
                   first)
})

test_that("the listing rebuilt from the shipped snapshot reproduces its titles", {
  data <- canpumf:::.statcan_shipped_snapshot()$data
  l    <- canpumf:::.statcan_listing_from_catalogue(data)
  u    <- data[!duplicated(data$catalogue_id), ]
  expect_identical(
    vapply(l$Title, canpumf:::.statcan_acronym, "", USE.NAMES = FALSE), u$Acronym)
  expect_identical(
    vapply(l$Title, canpumf:::.statcan_series_title, "", USE.NAMES = FALSE),
    u$SeriesTitle)
  expect_false(anyNA(l$catalogue_url))

  # a routine refresh covers every supported series and the Census files
  hit <- canpumf:::.statcan_refresh_surveys(l)
  expect_setequal(u$Acronym[hit], c(canpumf:::.statcan_supported_series, "Census"))
  expect_identical(toupper(l$catalogue_id[hit & u$Acronym == "Census"]), "98M0001X")
})

test_that("unread surveys keep their rows, are not cached, and the crawl resumes", {
  dir  <- .cat_dir()
  file <- file.path(dir, "pumf_catalogue.rds")
  progress <- file.path(dir, "pumf_catalogue_progress.rds")
  before <- tools::md5sum(file)

  r <- .run_crawl(fail = "62M0004X", refresh = "all")
  expect_match(r$warnings, "1 of 4 surveys could not be read")
  expect_identical(r$out$edition, c("2030", "2030", "2019", "2030"))
  expect_false("(EFT)" %in% r$out$url)
  expect_identical(tools::md5sum(file), before)
  expect_true(file.exists(progress))

  # only the missing survey is read on the next run
  r <- .run_crawl(refresh = "all")
  expect_length(r$warnings, 0L)
  expect_identical(r$asked, "62M0004X")
  expect_identical(unique(r$out$edition), "2030")
  expect_identical(readRDS(file)$data, r$out)
  expect_false(file.exists(progress))

  # progress older than a week is not used
  .run_crawl(fail = "62M0004X", refresh = "all")
  p <- readRDS(progress)
  p$fetched <- Sys.time() - as.difftime(8, units = "days")
  saveRDS(p, progress)
  expect_length(.run_crawl(refresh = "all")$asked, 4L)
})

test_that("two unreadable surveys in a row stop the crawl, scattered ones do not", {
  .cat_dir()
  r <- .run_crawl(fail = c("99M0001X", "62M0004X"), refresh = "all")
  expect_identical(r$asked, c("13M0006X", "99M0001X", "62M0004X"))
  expect_match(r$warnings, "3 of 4 surveys")

  .cat_dir()
  r <- .run_crawl(fail = c("99M0001X", "99M0002X"), refresh = "all")
  expect_length(r$asked, 4L)
})

test_that("an unreadable page is an error, a page that is gone is empty", {
  fail <- function(missing) function(url)
    stop(canpumf:::.statcan_page_error("no", missing = missing))
  local_mocked_bindings(.statcan_read_html = fail(FALSE))
  expect_error(canpumf:::.statcan_product_urls("u"), class = "canpumf_network_error")
  expect_error(canpumf:::.statcan_parse_product_page("u"),
               class = "canpumf_network_error")
  local_mocked_bindings(.statcan_read_html = fail(TRUE))
  expect_length(canpumf:::.statcan_product_urls("u"), 0L)
  expect_null(canpumf:::.statcan_parse_product_page("u"))
})

test_that("an unreachable Borealis does not re-date its stored catalogue", {
  dir  <- withr::local_tempdir()
  file <- file.path(dir, "borealis_catalogue.rds")
  canpumf:::.pumf_rds_write(file, tibble::tibble(doi = "x"),
                            fetched = as.POSIXct("2026-01-01"))
  before <- tools::md5sum(file)
  old <- canpumf:::.borealis_catalogue_cache$data
  withr::defer(assign("data", old, envir = canpumf:::.borealis_catalogue_cache))
  local_mocked_bindings(.borealis_crawl_catalogue = function(verbose) stop("down"))
  expect_warning(
    out <- list_pumf_catalogue("borealis", refresh = TRUE, cache_path = dir),
    "unreachable")
  expect_identical(out$doi, "x")
  expect_identical(tools::md5sum(file), before)
})
