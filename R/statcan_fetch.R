# Reading Statistics Canada web pages behind the Cloudflare browser check.
#
# Since November 2026 the HTML pages on www150.statcan.gc.ca (product pages,
# catalogue pages, the "Public use microdata" listing) answer a plain client
# with a 403 and `cf-mitigated: challenge`.  The download files themselves
# (the .zip archives) are still served to a plain request, so discovery is
# what breaks, not the downloads.  Mitigations, in order of preference:
#
#   1. Avoid the page: guess the file URL and probe it (LFS, .lfs_guess_csv_links()),
#      or use a list that cannot change (pre-2006 LFS EFT months) or the
#      catalogue snapshot shipped with the package (GSS, Census).
#   2. Read the page through a real browser with the 'safeconduct' package
#      (Suggests), which passes the check in headless Chrome and reads the page
#      from inside it.  Gated by getOption("canpumf.browser", TRUE); the tests
#      turn it off.
#
# Pages read are kept for the R session (.statcan_page_cache), so a browser is
# opened at most once per page and session.

.statcan_page_cache <- new.env(parent = emptyenv())

# The browser state of a running crawl: `session` is a safeconduct browser
# session shared by every page read while .statcan_with_browser() is active.
.statcan_browser_state <- new.env(parent = emptyenv())

# Can canpumf read a challenged page through a browser here?
.statcan_browser_ok <- function() {
  isTRUE(getOption("canpumf.browser", TRUE)) &&
    .statcan_safeconduct_ok() &&
    isTRUE(safeconduct::browser_available())
}

# safeconduct installed, and new enough to read www150 (0.1.1 reads from the
# host's own origin when its root redirects to www.statcan.gc.ca).
.statcan_safeconduct_ok <- function() {
  requireNamespace("safeconduct", quietly = TRUE) &&
    utils::packageVersion("safeconduct") >= "0.1.1"
}

# How the browser runs: headless, with a window for a check that wants a click
# only in an interactive session.
.statcan_browser_headed <- function() if (interactive()) "auto" else FALSE

# Does `url` answer a plain client with a browser check (or a Cloudflare block
# page)?  One ranged GET; FALSE when the host is unreachable.
.statcan_is_challenged <- function(url) {
  h <- curl::new_handle(range = "0-0", timeout = 20, followlocation = TRUE)
  r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
  if (is.null(r)) return(FALSE)
  hd <- curl::parse_headers_list(r$headers)
  identical(tolower(hd[["cf-mitigated"]] %||% ""), "challenge") ||
    (identical(r$status_code, 403L) &&
       grepl("cloudflare", tolower(hd[["server"]] %||% "")))
}

# Note, once per session, that a page needs the browser and either that it is
# being used or how to make it available.
.statcan_challenge_note <- function(browser) {
  if (browser) {
    .pumf_once_per_session("statcan_browser_note", message(
      "Statistics Canada's web pages now sit behind a Cloudflare browser ",
      "check; reading them through a headless browser (safeconduct)."))
  } else {
    .pumf_once_per_session("statcan_browser_hint", message(
      "Statistics Canada's web pages now sit behind a Cloudflare browser ",
      "check. ",
      if (!isTRUE(getOption("canpumf.browser", TRUE)))
        "Reading them through a browser is turned off (option canpumf.browser)."
      else if (!.statcan_safeconduct_ok())
        paste0("Install the 'safeconduct' package (version 0.1.1 or later; ",
               "it needs Chrome or Chromium) to read them through a browser.")
      else "No Chrome or Chromium was found to read them through (see safeconduct::browser_available()).",
      " Falling back to stored version lists; a file canpumf cannot find or ",
      "download can be placed in the cache by hand (the error says where)."))
  }
}

# Parsed HTML of a StatCan page: a plain request first, and when the page is
# behind the browser check, a read through a browser (safeconduct).  Errors
# (a canpumf_network_error) when neither works; callers fall back.  A page
# StatCan answers with 404 or 410 raises the subclass canpumf_page_missing: the
# page is gone, which is an answer, not an outage.
#
# While a crawl holds a browser session (.statcan_with_browser()) the plain
# request and the challenge probe are skipped: the session was only opened
# because the site is challenged, and every extra request from this address
# brings Cloudflare closer to tightening the check.
.statcan_read_html <- function(url) {
  hit <- .statcan_page_cache[[url]]
  if (!is.null(hit)) return(rvest::read_html(hit$content, base_url = hit$url))

  if (is.null(.statcan_browser_state$session) ||
      !startsWith(url, paste0(.statcan_base, "/"))) {
    page <- tryCatch(rvest::read_html(url), error = function(e) e)
    if (!inherits(page, "error")) return(page)
    if (!.statcan_is_challenged(url)) stop(.statcan_page_error(
      paste0("Could not read '", url, "': ", conditionMessage(page)),
      missing = grepl("HTTP error (404|410)", conditionMessage(page))))

    browser <- .statcan_browser_ok()
    .statcan_challenge_note(browser)
    if (!browser) stop(.pumf_network_error(paste0(
      "'", url, "' is behind a browser check and no browser is available.")))
  }

  r <- tryCatch(
    safeconduct::read_page(url, session = .statcan_browser_state$session,
                           quiet = TRUE, headed = .statcan_browser_headed()),
    error = function(e) e)
  if (inherits(r, "error") || r$status_code < 200L || r$status_code >= 300L)
    stop(.statcan_page_error(paste0(
      "Could not read '", url, "' through a browser: ",
      if (inherits(r, "error")) conditionMessage(r)
      else paste0("HTTP status ", r$status_code)),
      missing = !inherits(r, "error") && r$status_code %in% c(404L, 410L)))
  .statcan_page_cache[[url]] <- list(url = r$url, content = r$content)
  safeconduct::page_html(r)
}

# The condition for a page that could not be read; `missing` marks one the
# server says does not exist.
.statcan_page_error <- function(message, missing = FALSE) {
  e <- .pumf_network_error(message)
  if (isTRUE(missing)) class(e) <- c("canpumf_page_missing", class(e))
  e
}

# Run `code` with one browser session shared by every challenged page read
# inside it (the catalogue crawl reads a few hundred pages).  The session is
# opened at the first page that needs it and closed on exit.
.statcan_with_browser <- function(code) {
  if (!is.null(.statcan_browser_state$session)) return(force(code))
  if (!.statcan_browser_ok() || !.statcan_is_challenged(.statcan_microdata_url))
    return(force(code))
  .statcan_challenge_note(TRUE)
  s <- tryCatch(
    safeconduct::browser_session(.statcan_microdata_url, quiet = TRUE,
                                 headed = .statcan_browser_headed()),
    error = function(e) NULL)
  if (is.null(s)) return(force(code))
  .statcan_browser_state$session <- s
  on.exit({
    try(close(s), silent = TRUE)
    .statcan_browser_state$session <- NULL
  }, add = TRUE)
  force(code)
}

# Which of `urls` serve a file to a plain client: one ranged GET each, run in
# parallel.  A URL counts when it answers 200/206 with a non-HTML content type
# (a missing file is a 404 HTML page).  Returns a logical vector, all FALSE
# when the host is unreachable.
.statcan_probe_urls <- function(urls, max_parallel = 8L, timeout = 20) {
  ok <- rep(FALSE, length(urls))
  if (!length(urls)) return(ok)
  pool <- curl::new_pool(total_con = max_parallel, host_con = max_parallel)
  for (i in seq_along(urls)) local({
    j <- i
    h <- curl::new_handle(range = "0-0", timeout = timeout,
                          followlocation = TRUE)
    curl::curl_fetch_multi(urls[[j]], handle = h, pool = pool,
      done = function(r) {
        type <- tolower(curl::parse_headers_list(r$headers)[["content-type"]] %||% "")
        ok[[j]] <<- r$status_code %in% c(200L, 206L) && !grepl("html", type)
      },
      fail = function(msg) NULL)
  })
  tryCatch(curl::multi_run(pool = pool), error = function(e) NULL)
  ok
}
