# Tests for the public API: get_pumf() and pumf_metadata().

# ---- get_pumf: input validation ---------------------------------------------

test_that("get_pumf: errors when series is NULL", {
  expect_error(get_pumf(), regexp = "series.*must be specified")
})

test_that("get_pumf: errors on invalid lang", {
  expect_error(get_pumf("SFS", "2019", lang = "deu"), regexp = "lang")
})

test_that("get_pumf: errors on refresh='auto' for non-LFS", {
  expect_error(
    get_pumf("SFS", "2019", refresh = "auto"),
    regexp = "auto.*LFS"
  )
})

test_that("get_pumf: errors on invalid refresh value", {
  expect_error(
    get_pumf("SFS", "2019", refresh = "yes"),
    regexp = "refresh.*must be"
  )
})

test_that("get_pumf: errors when redownload=TRUE and refresh='auto'", {
  expect_error(
    get_pumf("LFS", refresh = "auto", redownload = TRUE),
    regexp = "redownload.*auto|auto.*redownload",
    ignore.case = TRUE
  )
})

test_that("get_pumf: errors when version=NULL and multiple exist", {
  skip_if_offline()
  tryCatch(
    expect_error(get_pumf("SFS"), regexp = "multiple versions"),
    error = function(e) skip(paste("StatCan unreachable:", conditionMessage(e)))
  )
})

# ---- get_pumf: deprecated parameter names -----------------------------------

test_that("get_pumf: warns on deprecated 'pumf_series'", {
  # Don't actually run pipeline; the warning fires before any download
  expect_warning(
    tryCatch(
      get_pumf(pumf_series = "SFS", version = "2019",
               cache_path = tempdir()),
      error = function(e) NULL  # pipeline may fail without real data
    ),
    regexp = "pumf_series.*deprecated"
  )
})

test_that("get_pumf: warns on deprecated 'pumf_version'", {
  expect_warning(
    tryCatch(
      get_pumf(series = "SFS", pumf_version = "2019",
               cache_path = tempdir()),
      error = function(e) NULL
    ),
    regexp = "pumf_version.*deprecated"
  )
})

test_that("get_pumf: warns on deprecated 'pumf_cache_path'", {
  expect_warning(
    tryCatch(
      get_pumf(series = "SFS", version = "2019",
               pumf_cache_path = tempdir()),
      error = function(e) NULL
    ),
    regexp = "pumf_cache_path.*deprecated"
  )
})

# ---- pumf_metadata: basic contract ------------------------------------------

test_that("pumf_metadata returns list with three elements", {
  tmp  <- withr::local_tempdir()
  # Use a pre-built fixture version directory (no download needed)
  vdir     <- file.path(tmp, "FAKE", "2099")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)

  vars  <- tibble::tibble(name="X", label_en="V", label_fr="V",
                           type="character", decimals=NA_integer_,
                           missing_low=NA_real_, missing_high=NA_real_)
  codes <- tibble::tibble(name="X", val="1", label_en="One", label_fr="Un")
  readr::write_csv(vars,  file.path(meta_dir, "variables.csv"))
  readr::write_csv(codes, file.path(meta_dir, "codes.csv"))
  writeLines("X\n1", file.path(vdir, "data.csv"))
  writeLines("", file.path(vdir, "sentinel.txt"))

  # pumf_metadata calls pumf_locate_or_download then pumf_parse_metadata.
  # Since the version dir already has extracted content + metadata/,
  # both stages are no-ops and it reads the existing canonical CSVs.
  m <- pumf_metadata("FAKE", "2099", cache_path = tmp)

  expect_named(m, c("variables", "codes", "layout"), ignore.order = TRUE)
  expect_equal(nrow(m$variables), 1L)
  expect_equal(nrow(m$codes),     1L)
  expect_null(m$layout)
})

test_that("pumf_metadata: variables has expected columns", {
  tmp  <- withr::local_tempdir()
  vdir <- file.path(tmp, "FAKE", "2099")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)
  vars <- tibble::tibble(name="X", label_en="V", label_fr="V",
                          type="character", decimals=NA_integer_,
                          missing_low=NA_real_, missing_high=NA_real_)
  readr::write_csv(vars, file.path(meta_dir, "variables.csv"))
  readr::write_csv(tibble::tibble(name=character(), val=character(),
                                   label_en=character(), label_fr=character()),
                   file.path(meta_dir, "codes.csv"))
  writeLines("", file.path(vdir, "sentinel.txt"))

  m <- pumf_metadata("FAKE", "2099", cache_path = tmp)
  expect_named(m$variables,
               c("name","label_en","label_fr","type","decimals",
                 "missing_low","missing_high","description_en","description_fr"),
               ignore.order = TRUE)
})


test_that("label_pumf_columns: errors clearly when tbl has no provenance", {
  tmp <- withr::local_tempdir()
  vdir     <- file.path(tmp, "FAKE", "2099")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)
  readr::write_csv(tibble::tibble(name="X", label_en="MyX", label_fr=NA_character_,
                                   type="numeric", decimals=0L,
                                   missing_low=NA_real_, missing_high=NA_real_),
                   file.path(meta_dir, "variables.csv"))
  readr::write_csv(tibble::tibble(name=character(), val=character(),
                                   label_en=character(), label_fr=character()),
                   file.path(meta_dir, "codes.csv"))

  db <- tempfile(fileext = ".duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db)
  DBI::dbWriteTable(con, "t", data.frame(X = 1L))
  bare_tbl <- dplyr::tbl(con, "t")

  expect_error(label_pumf_columns(bare_tbl), regexp = "pumf provenance")
  DBI::dbDisconnect(con, shutdown = TRUE)
})

# ---- multi-module announcement (registry-only, no cache) --------------------

test_that(".pumf_announce_modules: lists sibling modules once per survey", {
  # Reset the once-per-session memo so the message reliably fires.
  canpumf:::.pumf_session_reset("modules::")

  # SHS/2017 is multi-module (Interview primary + Diary): get_pumf() loads the
  # primary, so the hint must name the Diary module and a pumf_module() example.
  expect_message(
    canpumf:::.pumf_announce_modules("SHS", "2017"),
    "multi-module")
  canpumf:::.pumf_session_reset("modules::")
  expect_message(
    canpumf:::.pumf_announce_modules("SHS", "2017"),
    'pumf_module\\(main, "Diary"\\)')

  # Second call for the same survey is silent (announced only once).
  expect_silent(canpumf:::.pumf_announce_modules("SHS", "2017"))

  # Single-module surveys never announce.
  expect_silent(canpumf:::.pumf_announce_modules("SFS", "2019"))
})

# ---- get_pumf end-to-end (uses synthetic fixture) ---------------------------

test_that("get_pumf_connection (deprecated): returns a DBI connection with table list message", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  con <- expect_warning(expect_message(
    get_pumf_connection("FAKE", "2099", cache_path = tmp),
    regexp = "Available tables"
  ), "deprecated")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  expect_true(inherits(con, "duckdb_connection"))
  expect_true(length(DBI::dbListTables(con)) > 0L)
})

test_that("get_pumf_connection (deprecated): connection is read-write (can create a table)", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  con <- suppressWarnings(suppressMessages(
    get_pumf_connection("FAKE", "2099", cache_path = tmp)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbWriteTable(con, "derived", data.frame(x = 1L))
  expect_true(DBI::dbExistsTable(con, "derived"))
})

test_that("get_pumf: returns lazy tbl for non-LFS survey", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit(DBI::dbDisconnect(tbl$src$con, shutdown = TRUE))

  expect_s3_class(tbl, "tbl")
  result <- dplyr::collect(tbl)
  expect_equal(nrow(result), 3L)
  expect_setequal(na.omit(unique(result$PROV)), c("Newfoundland","Ontario"))
  expect_true(is.na(result$WEIGHT[result$WEIGHT == 9999L]) ||
              any(is.na(result$WEIGHT)))  # missing range applied
})

test_that("label_pumf_columns: renames columns using variable labels", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl     <- get_pumf("FAKE", "2099", cache_path = tmp)
  labeled <- label_pumf_columns(tbl)
  on.exit(DBI::dbDisconnect(tbl$src$con, shutdown = TRUE))

  cols <- colnames(labeled)
  expect_true("Province" %in% cols)
  expect_true("Survey weight" %in% cols)
  expect_false("PROV" %in% cols)
  expect_false("WEIGHT" %in% cols)

  # Collecting still works
  result <- dplyr::collect(labeled)
  expect_equal(nrow(result), 3L)
})

# ---- collect_pumf -----------------------------------------------------------

test_that("collect_pumf: keeps coded names and attaches label attributes", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  tbl <- suppressMessages(get_pumf("FAKE", "2099", cache_path = tmp))
  on.exit(close_pumf(tbl))

  df <- collect_pumf(tbl)
  expect_s3_class(df, "tbl_df")
  expect_named(df, c("pumf_row_id", "PROV", "WEIGHT"))
  expect_equal(nrow(df), 3L)
  expect_equal(attr(df$PROV, "label"), "Province")
  expect_equal(attr(df$WEIGHT, "label"), "Survey weight")
  expect_null(attr(df$pumf_row_id, "label"))      # not a survey variable
  expect_null(attr(df$PROV, "description"))       # none documented
  expect_s3_class(df$PROV, "factor")               # ENUM levels kept
  expect_equal(levels(df$PROV), c("Newfoundland", "Ontario"))

  prov <- attr(df, "pumf_provenance")
  expect_equal(prov[c("series", "version", "lang")],
               list(series = "FAKE", version = "2099", lang = "eng"))
  expect_null(prov$con)
  expect_true(DBI::dbIsValid(tbl$src$con))         # close = FALSE
})

test_that("collect_pumf: labels follow dplyr verbs, French build, n =", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  tbl <- suppressMessages(get_pumf("FAKE", "2099", lang = "fra", cache_path = tmp))
  on.exit(close_pumf(tbl))

  df <- tbl |> dplyr::select(PROV, WEIGHT) |> collect_pumf(n = 2)
  expect_equal(nrow(df), 2L)
  expect_equal(attr(df$WEIGHT, "label"), "Poids")
  expect_equal(attr(df, "pumf_provenance")$lang, "fra")

  # Column attributes survive filter/arrange/select and a mutate of another
  # column.  Arithmetic carries them (base R), a fresh column has none.
  kept <- df |> dplyr::filter(!is.na(WEIGHT)) |> dplyr::arrange(WEIGHT) |>
    dplyr::mutate(w2 = WEIGHT * 2, n = dplyr::row_number()) |>
    dplyr::select(PROV, WEIGHT, w2, n)
  expect_equal(attr(kept$PROV, "label"), "Province")
  expect_equal(attr(kept$WEIGHT, "label"), "Poids")
  expect_equal(attr(kept$w2, "label"), "Poids")
  expect_null(attr(kept$n, "label"))
  expect_null(attr(dplyr::count(df, PROV)$n, "label"))
  expect_equal(attr(kept, "pumf_provenance")$series, "FAKE")
})

test_that("collect_pumf: labels = \"name\" renames, \"none\" only collects", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  tbl <- suppressMessages(get_pumf("FAKE", "2099", cache_path = tmp))
  on.exit(close_pumf(tbl))

  named <- collect_pumf(tbl, labels = "name")
  expect_named(named, c("pumf_row_id", "Province", "Survey weight"))
  attr(named, "pumf_provenance") <- NULL
  expect_equal(named, label_pumf_columns(tbl) |> dplyr::collect())

  bare <- collect_pumf(tbl, labels = "none")
  expect_named(bare, c("pumf_row_id", "PROV", "WEIGHT"))
  expect_null(attr(bare$PROV, "label"))
  expect_equal(attr(bare, "pumf_provenance")$version, "2099")

  expect_error(collect_pumf(tbl, labels = "both"), "arg")
  expect_error(collect_pumf(data.frame(x = 1)), "lazy tbl")
})

test_that("collect_pumf: close = TRUE releases the connection; the frame keeps working", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  tbl <- suppressMessages(get_pumf("FAKE", "2099", cache_path = tmp))
  con <- tbl$src$con

  df <- tbl |> dplyr::filter(!is.na(WEIGHT)) |> collect_pumf(close = TRUE)
  expect_false(DBI::dbIsValid(con))
  expect_equal(nrow(df), 2L)
  expect_equal(attr(df$PROV, "label"), "Province")

  # Provenance travels with the frame: dictionary, renaming and translation
  # work after the connection is gone.
  vars <- pumf_dictionary(df, what = "variables")
  expect_setequal(vars$name, c("PROV", "WEIGHT"))
  expect_named(label_pumf_columns(df), c("pumf_row_id", "Province", "Survey weight"))
  fr <- pumf_translate(df, "fra", warn = FALSE)
  expect_equal(levels(fr$PROV), c("Terre-Neuve", "Ontario"))
  expect_equal(attr(fr$WEIGHT, "label"), "Poids")

  # A frame that never came from collect_pumf() is still refused.
  plain <- as.data.frame(df)
  attr(plain, "pumf_provenance") <- NULL
  expect_error(label_pumf_columns(plain), "collect_pumf")
  expect_error(pumf_dictionary(plain), "series name")
})

test_that("collect_pumf: attaches the description attribute where documented", {
  tmp <- withr::local_tempdir()
  vdir <- make_e2e_version_dir(tmp)
  vars <- readr::read_csv(file.path(vdir, "metadata", "variables.csv"),
                          show_col_types = FALSE)
  vars$description_en <- c("Province of residence of the respondent", NA)
  vars$description_fr <- c("Province de r\u00e9sidence du r\u00e9pondant", NA)
  readr::write_csv(vars, file.path(vdir, "metadata", "variables.csv"))
  tbl <- suppressMessages(get_pumf("FAKE", "2099", cache_path = tmp))
  on.exit(close_pumf(tbl))

  df <- collect_pumf(tbl)
  expect_equal(attr(df$PROV, "description"),
               "Province of residence of the respondent")
  expect_null(attr(df$WEIGHT, "description"))
  fr <- pumf_translate(df, "fra", warn = FALSE)
  expect_equal(attr(fr$PROV, "description"),
               "Province de r\u00e9sidence du r\u00e9pondant")
  expect_equal(attr(fr$PROV, "label"), "Province")
})

test_that("get_pumf: lang=fra returns French labels", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", lang = "fra", cache_path = tmp)
  on.exit(DBI::dbDisconnect(tbl$src$con, shutdown = TRUE))

  result <- dplyr::collect(tbl)
  expect_true("Terre-Neuve" %in% result$PROV)
  expect_false("Newfoundland" %in% result$PROV)
})

test_that("get_pumf: refresh=TRUE rebuilds without re-downloading", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl1 <- get_pumf("FAKE", "2099", cache_path = tmp)
  db   <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")
  m1   <- file.info(db)$mtime
  close_pumf(tbl1)

  Sys.sleep(0.05)
  tbl2 <- get_pumf("FAKE", "2099", cache_path = tmp, refresh = TRUE)
  m2   <- file.info(db)$mtime
  close_pumf(tbl2)

  # DuckDB was rewritten; raw data file still present
  expect_true(m2 > m1)
  expect_true(file.exists(file.path(tmp, "FAKE", "2099", "survey.csv")))
})

test_that("get_pumf: redownload=TRUE wipes version dir and rebuilds", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  # Seed a canary file to verify it gets removed by redownload
  canary <- file.path(tmp, "FAKE", "2099", "canary.txt")
  writeLines("canary", canary)

  tbl1 <- get_pumf("FAKE", "2099", cache_path = tmp)
  close_pumf(tbl1)
  expect_true(file.exists(canary))

  # redownload would attempt a network fetch for an unknown series; the canary
  # and DuckDB should be gone before it hits the network error.
  expect_error(
    suppressWarnings(  # "version lists from stored copies" (no browser in tests)
      get_pumf("FAKE", "2099", cache_path = tmp, redownload = TRUE)),
    regexp = "not found in the canpumf collection|download"
  )
  expect_false(file.exists(canary))
})

test_that("get_pumf: second call is a no-op (cached)", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl1 <- get_pumf("FAKE", "2099", cache_path = tmp)
  db   <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")
  m1   <- file.info(db)$mtime
  DBI::dbDisconnect(tbl1$src$con, shutdown = TRUE)

  Sys.sleep(0.05)
  tbl2 <- get_pumf("FAKE", "2099", cache_path = tmp)
  m2   <- file.info(db)$mtime
  DBI::dbDisconnect(tbl2$src$con, shutdown = TRUE)

  expect_equal(m1, m2)
})

test_that("get_pumf: LFS dispatches to lfs_get_pumf", {
  tmp <- withr::local_tempdir()
  # Synthetic LFS "version dir" — same structure as test-pipeline-lfs.R
  vdir     <- file.path(tmp, "LFS", "2022")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)

  vars  <- tibble::tibble(name=c("SURVYEAR","PROV"), label_en=c("Year","Province"),
                           label_fr=c("Annee","Province"), type=c("numeric","character"),
                           decimals=c(0L,NA_integer_), missing_low=NA_real_, missing_high=NA_real_)
  codes <- tibble::tibble(name="PROV", val="35", label_en="Ontario", label_fr="Ontario")
  readr::write_csv(vars,  file.path(meta_dir, "variables.csv"))
  readr::write_csv(codes, file.path(meta_dir, "codes.csv"))
  cb <- data.frame(Field_Champ=c("PROV",NA), Variable_Variable=c("PROV","35"),
                   EnglishLabel_EtiquetteAnglais=c("Province","Ontario"),
                   FrenchLabel_EtiquetteFrancais=c("Province","Ontario"),
                   stringsAsFactors=FALSE)
  readr::write_csv(cb, file.path(vdir, "codebook.csv"))
  readr::write_csv(tibble::tibble(SURVYEAR=2022L, SURVMNTH=1L, PROV="35"),
                   file.path(vdir, "pub2022.csv"))
  writeLines("", file.path(vdir, "sentinel.txt"))

  tbl <- get_pumf("LFS", "2022", cache_path = tmp)
  on.exit(DBI::dbDisconnect(tbl$src$con, shutdown = TRUE))

  expect_s3_class(tbl, "tbl")
  result <- dplyr::collect(tbl)
  expect_equal(nrow(result), 1L)
  expect_equal(unique(result$SURVYEAR), 2022L)
})

# ---- close_pumf -------------------------------------------------------------

test_that("close_pumf: disconnects the connection", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  con <- tbl$src$con
  expect_true(DBI::dbIsValid(con))

  close_pumf(tbl)
  expect_false(DBI::dbIsValid(con))
})

test_that("close_pumf: is idempotent on already-closed connection", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  close_pumf(tbl)
  expect_no_error(close_pumf(tbl))
})

test_that("close_pumf: closes a raw DuckDB connection", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  # The deprecated get_pumf_connection() hands back a DBIConnection, not a
  # tbl; close_pumf() must accept it directly even though it was never
  # registered by get_pumf().
  con <- suppressWarnings(suppressMessages(
    get_pumf_connection("FAKE", "2099", cache_path = tmp)))
  expect_true(inherits(con, "DBIConnection"))
  expect_true(DBI::dbIsValid(con))

  expect_no_error(close_pumf(con))
  expect_false(DBI::dbIsValid(con))
})

# ---- read_only parameter ----------------------------------------------------

test_that("get_pumf: read_only=TRUE (default) returns a valid tbl", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit(close_pumf(tbl))
  expect_s3_class(tbl, "tbl")
})

test_that("get_pumf: read_only=FALSE opens a writable connection", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp, read_only = FALSE)
  on.exit(close_pumf(tbl))
  con <- tbl$src$con
  # A writable connection allows DDL operations
  expect_no_error(DBI::dbExecute(con,
    "CREATE OR REPLACE VIEW test_view AS SELECT 1 AS x"))
})

# ---- lock detection ---------------------------------------------------------

test_that(".assert_duckdb_writable: no error when file does not exist", {
  tmp <- withr::local_tempdir()
  expect_no_error(
    canpumf:::.assert_duckdb_writable(file.path(tmp, "nonexistent.duckdb"))
  )
})

test_that(".assert_duckdb_writable: no error on an unlocked DuckDB file", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  # Build a DuckDB, close it, then confirm the helper sees it as writable.
  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  db  <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")
  close_pumf(tbl)
  expect_no_error(canpumf:::.assert_duckdb_writable(db))
})

test_that(".assert_duckdb_writable: clear error when read-only connection is open", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)
  # Open a read-only tbl (default) and keep it open.
  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  db  <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")
  # The check must detect the in-process read-only sharing and give a clear message.
  expect_error(
    canpumf:::.assert_duckdb_writable(db),
    regexp = "held open by a read-only connection",
    fixed  = FALSE
  )
  close_pumf(tbl)
})

# ---- read path never takes a write lock (issue #18) -------------------------

test_that("get_pumf: cache hit succeeds when the DuckDB file is not writable", {
  skip_on_os("windows")
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl1 <- get_pumf("FAKE", "2099", cache_path = tmp)
  close_pumf(tbl1)

  # A write-protected file stands in for "someone else holds the write lock"
  # (the notebook-render scenario: the render process must be able to read
  # while the interactive session's connections are open).  Any attempt to
  # open read-write fails on this file, so a cache hit only passes if the
  # whole read path stays read-only.
  db <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")
  Sys.chmod(db, "0444")
  on.exit(Sys.chmod(db, "0644"), add = TRUE)

  tbl2 <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit(close_pumf(tbl2), add = TRUE)
  expect_equal(nrow(dplyr::collect(tbl2)), 3L)
})

test_that("get_pumf: default connection refuses writes", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit(close_pumf(tbl))
  expect_error(
    DBI::dbExecute(tbl$src$con, "CREATE TABLE should_fail (x INTEGER)"),
    regexp = "read[ _-]only"
  )
})

test_that("get_pumf: cache hit leaves an already-open tbl on the same file valid", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl1 <- get_pumf("FAKE", "2099", cache_path = tmp)
  tbl2 <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit({ close_pumf(tbl2); close_pumf(tbl1) }, add = TRUE)

  expect_equal(nrow(dplyr::collect(tbl1)), 3L)
  expect_equal(nrow(dplyr::collect(tbl2)), 3L)
})

test_that("get_pumf: reads share a read-write connection the session holds", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  # duckdb >= 1.5.6 refuses read_only = TRUE on a file whose in-process
  # instance is read-write; the read path then shares that instance.
  rw <- get_pumf("FAKE", "2099", cache_path = tmp, read_only = FALSE)
  on.exit(close_pumf(rw), add = TRUE)
  db <- file.path(tmp, "FAKE", "2099", "FAKE_2099.duckdb")

  expect_true(canpumf:::.duckdb_table_exists(db, "eng"))
  expect_false(is.na(list_pumf_cache(cache_path = tmp)$built_with))
  tbl <- get_pumf("FAKE", "2099", cache_path = tmp)
  expect_equal(nrow(dplyr::collect(tbl)), 3L)
  expect_equal(nrow(dplyr::collect(rw)), 3L)
  expect_no_error(DBI::dbExecute(rw$src$con,
    "CREATE OR REPLACE VIEW test_view AS SELECT 1 AS x"))
})

test_that(".is_duckdb_read_only_mismatch: recognises duckdb's wording only", {
  mismatch <- simpleError(paste0(
    "`read_only` can't be applied to the database instance for ",
    "`/tmp/FAKE_2099.duckdb`, which already exists."))
  expect_true(canpumf:::.is_duckdb_read_only_mismatch(mismatch))
  expect_false(canpumf:::.is_duckdb_read_only_mismatch(
    simpleError("IO Error: Could not set lock on file")))
  expect_false(canpumf:::.is_duckdb_read_only_mismatch(simpleError(paste0(
    "`config$threads` can't be applied to the database instance for ",
    "`/tmp/FAKE_2099.duckdb`, which already exists."))))
})

test_that("get_pumf: read_only = FALSE cannot write while a tbl holds the file", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  ro <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit(close_pumf(ro), add = TRUE)
  # duckdb >= 1.5.6 fails in dbConnect(), reported with the close_pumf()
  # message; earlier versions hand back the read-only instance.
  rw <- tryCatch(get_pumf("FAKE", "2099", cache_path = tmp, read_only = FALSE),
                 canpumf_read_only_held = function(e) e)
  if (inherits(rw, "error")) {
    expect_match(conditionMessage(rw), "close_pumf")
  } else {
    expect_error(DBI::dbExecute(rw$src$con, "CREATE TABLE should_fail (x INTEGER)"),
                 regexp = "read[ _-]only")
  }
  expect_equal(nrow(dplyr::collect(ro)), 3L)
})

test_that("add_bootstrap_weights: never takes a write lock on a read-only tbl", {
  tmp <- withr::local_tempdir()
  make_e2e_version_dir(tmp)

  tbl   <- get_pumf("FAKE", "2099", cache_path = tmp)
  other <- get_pumf("FAKE", "2099", cache_path = tmp)
  on.exit({ close_pumf(other); try(close_pumf(tbl), silent = TRUE) }, add = TRUE)

  # The weights go to a temporary table of the tbl's connection: no connection
  # is closed, so both tbls on the file stay usable.
  # (The fixture has one sentinel weight, which is NA and counts as 0.)
  expect_warning(
    expect_message(
      out <- add_bootstrap_weights(tbl, weight_col = "WEIGHT", n_replicates = 4L),
      regexp = "temporary table"),
    regexp = "NA weight")
  expect_equal(sum(grepl("^CPBSW", colnames(out))), 4L)
  expect_equal(nrow(dplyr::collect(out)), 3L)
  expect_equal(nrow(dplyr::collect(tbl)), 3L)
  expect_equal(nrow(dplyr::collect(other)), 3L)
  expect_error(
    DBI::dbExecute(tbl$src$con, "CREATE TABLE should_fail (x INTEGER)"),
    regexp = "read[ _-]only"
  )
})


# ---- pumf_sidecar ----------------------------------------------------------

# A DuckDB with a labelled main table, its sentinel sidecar and (optionally)
# a removed-records sidecar, registered with provenance as get_pumf() would.
.sentinel_db <- function(with_companion = TRUE, with_removed = FALSE,
                         env = parent.frame()) {
  cache <- withr::local_tempdir(.local_envir = env)
  s <- list(cache = cache, series = "SENT", version = "2099", lang = "eng")
  s$db_path <- .pumf_db_path(s$series, s$version, cache)
  dir.create(dirname(s$db_path), recursive = TRUE, showWarnings = FALSE)
  s$tname <- .pumf_table_name(s$series, s$version, s$lang)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path)
  DBI::dbWriteTable(con, s$tname,
    data.frame(pumf_row_id = 1:4, INC = c(10, NA, NA, 40), HRS = c(NA, 2, 3, 4)))
  if (with_companion)
    DBI::dbWriteTable(con, .sentinel_table_name(s$tname),
      data.frame(pumf_row_id = c(1L, 2L, 3L),
                 INC = factor(c(NA, "Not available", "Not applicable")),
                 HRS = factor(c("Not applicable", NA, NA))))
  if (with_removed)
    DBI::dbWriteTable(con, .removed_table_name(s$tname),
      data.frame(pumf_row_id = 5:6, INC = c(50, 60), HRS = c(5, NA)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path, read_only = TRUE)
  .pumf_register_con(con, s$series, s$version, cache, s$lang)
  dplyr::tbl(con, s$tname)
}

test_that("pumf_sidecar: returns the sentinel table on the same connection", {
  t <- .sentinel_db()
  on.exit(close_pumf(t))
  sent <- pumf_sidecar(t, "sentinels")
  expect_s3_class(sent, "tbl_sql")
  expect_identical(sent$src$con, t$src$con)
  d <- dplyr::collect(dplyr::arrange(sent, pumf_row_id))
  expect_equal(d$pumf_row_id, c(1, 2, 3))
  expect_equal(as.character(d$INC), c(NA, "Not available", "Not applicable"))
})

test_that("pumf_sidecar: join = TRUE suffixes the sentinel columns", {
  t <- .sentinel_db()
  on.exit(close_pumf(t))
  j <- dplyr::collect(dplyr::arrange(
    pumf_sidecar(t, "sentinels", join = TRUE), pumf_row_id))
  expect_true(all(c("INC", "INC_sentinel", "HRS", "HRS_sentinel") %in% names(j)))
  expect_equal(nrow(j), 4L)
  expect_equal(j$INC, c(10, NA, NA, 40))
  expect_equal(as.character(j$INC_sentinel),
               c(NA, "Not available", "Not applicable", NA))
  # composes with dplyr verbs applied first
  f <- t |> dplyr::filter(is.na(INC)) |>
    pumf_sidecar("sentinels", join = TRUE) |>
    dplyr::count(INC_sentinel) |> dplyr::collect()
  expect_equal(nrow(f), 2L)
})

test_that("pumf_sidecar: join = TRUE needs pumf_row_id in the tbl", {
  t <- .sentinel_db()
  on.exit(close_pumf(t))
  expect_error(pumf_sidecar(dplyr::select(t, INC), "sentinels", join = TRUE),
               "pumf_row_id")
})

test_that("pumf_sidecar: errors on a table built without a sentinel table", {
  t <- .sentinel_db(with_companion = FALSE)
  on.exit(close_pumf(t))
  expect_error(pumf_sidecar(t, "sentinels"), "refresh = TRUE")
})

test_that("pumf_sidecar: the removed records, alone and appended", {
  t <- .sentinel_db(with_removed = TRUE)
  on.exit(close_pumf(t))
  rem <- pumf_sidecar(t, "removed")
  expect_identical(rem$src$con, t$src$con)
  expect_equal(dplyr::collect(dplyr::arrange(rem, pumf_row_id))$pumf_row_id,
               c(5, 6))
  all <- dplyr::collect(dplyr::arrange(
    pumf_sidecar(t, "removed", join = TRUE), pumf_row_id))
  expect_equal(all$pumf_row_id, 1:6)
  expect_equal(all$INC, c(10, NA, NA, 40, 50, 60))
  # rows may be filtered first, but the columns must be the survey table's
  f <- t |> dplyr::filter(pumf_row_id > 3) |>
    pumf_sidecar("removed", join = TRUE) |> dplyr::collect()
  expect_equal(sort(f$pumf_row_id), c(4, 5, 6))
  expect_error(pumf_sidecar(dplyr::select(t, INC), "removed", join = TRUE),
               "columns of the survey table")
})

test_that("pumf_sidecar: a dataset that sets no records aside has no \"removed\"", {
  t <- .sentinel_db()
  on.exit(close_pumf(t))
  expect_error(pumf_sidecar(t, "removed"), "sets no records aside")
})

test_that("pumf_sidecar: the sidecar must be a known name", {
  t <- .sentinel_db()
  on.exit(close_pumf(t))
  expect_error(pumf_sidecar(t, "weights"), "lists the ones")
  expect_error(pumf_sidecar(t, 1), "lists the ones")
  expect_error(pumf_sidecar(t, c("sentinels", "removed")), "lists the ones")
})

test_that("pumf_sidecar: errors on a data.frame or a tbl without provenance", {
  expect_error(pumf_sidecar(data.frame(x = 1), "sentinels"), "lazy tbl")
  expect_error(pumf_sidecar(data.frame(x = 1)), "lazy tbl")
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "t", data.frame(X = 1L))
  expect_error(pumf_sidecar(dplyr::tbl(con, "t"), "sentinels"), "provenance")
  expect_error(pumf_sidecar(dplyr::tbl(con, "t")), "provenance")
})

test_that("pumf_sidecar: refuses the longitudinal series, which list none", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "lfs_eng", data.frame(X = 1L))
  .pumf_register_con(con, "LFS", "2024-01", tempdir(), "eng")
  expect_error(pumf_sidecar(dplyr::tbl(con, "lfs_eng"), "sentinels"),
               "longitudinal")
  expect_equal(nrow(pumf_sidecar(dplyr::tbl(con, "lfs_eng"))), 0L)
})

test_that("pumf_sidecar(tbl): one row per sidecar the table has", {
  t <- .sentinel_db(with_removed = TRUE)
  l <- pumf_sidecar(t)
  expect_named(l, c("sidecar", "table", "kind", "n_rows", "description"))
  expect_equal(l$sidecar, c("sentinels", "removed"))
  expect_equal(l$table, c("pumf_sentinels_eng", "pumf_removed_eng"))
  expect_equal(l$kind, c("values", "records"))
  expect_equal(l$n_rows, c(3, 2))
  # every listed name is accepted by pumf_sidecar()
  for (nm in l$sidecar) expect_s3_class(pumf_sidecar(t, nm), "tbl_sql")
  close_pumf(t)

  t <- .sentinel_db()
  expect_equal(pumf_sidecar(t)$sidecar, "sentinels")
  close_pumf(t)
  t <- .sentinel_db(with_companion = FALSE)
  on.exit(close_pumf(t))
  expect_equal(nrow(pumf_sidecar(t)), 0L)
})

test_that("pumf_sidecar: resolves the module from the tbl, not from the connection", {
  # Two modules share one connection.  pumf_module() re-registers the
  # connection's provenance with the module it opened, so the sidecar of the
  # primary tbl must follow the tbl's own table name (via .pumf_tbl_module()),
  # not the provenance module stored on the connection (regression).
  cache <- withr::local_tempdir()
  series <- "SENT"; version <- "2099"
  .pumf_registry_override_set(series, version, structure(list(
    modules = list(MAIN = list(layout_mask = "main"),
                   CG   = list(layout_mask = "cg"))),
    class = "pumf_registry_entry"))
  on.exit(.pumf_registry_override_clear(series, version), add = TRUE)
  db_path <- .pumf_db_path(series, version, cache)
  dir.create(dirname(db_path), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
  DBI::dbWriteTable(con, "eng_main",
    data.frame(pumf_row_id = 1:3, INC = c(10, NA, 30)))
  DBI::dbWriteTable(con, "pumf_sentinels_eng_main",
    data.frame(pumf_row_id = 2L, INC = factor("Not available")))
  DBI::dbWriteTable(con, "eng_cg",
    data.frame(pumf_row_id = 1:2, HRS = c(NA, 2)))
  DBI::dbWriteTable(con, "pumf_sentinels_eng_cg",
    data.frame(pumf_row_id = 1L, HRS = factor("Not applicable")))
  DBI::dbDisconnect(con, shutdown = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  .pumf_register_con(con, series, version, cache, "eng", NULL)
  main <- dplyr::tbl(con, "eng_main")
  on.exit(close_pumf(main), add = TRUE)

  cg <- suppressMessages(pumf_module(main, "CG"))
  expect_equal(.pumf_lookup_con(con)$module, "CG")   # the connection now says CG

  expect_equal(.pumf_sidecar_locate(main)$table_name, "eng_main")
  expect_equal(.pumf_sidecar_locate(cg)$table_name,   "eng_cg")
  expect_equal(pumf_sidecar(main)$table, "pumf_sentinels_eng_main")
  expect_equal(pumf_sidecar(cg)$table,   "pumf_sentinels_eng_cg")
  m <- dplyr::collect(pumf_sidecar(main, "sentinels"))
  expect_equal(names(m), c("pumf_row_id", "INC"))
  expect_equal(as.character(m$INC), "Not available")
  g <- dplyr::collect(pumf_sidecar(cg, "sentinels"))
  expect_equal(names(g), c("pumf_row_id", "HRS"))
  expect_equal(as.character(g$HRS), "Not applicable")
})


# ---- build stamp: tables built before 0.7.0 ---------------------------------

# A table with no pumf_build_info row is one built before 0.7.0.  get_pumf()
# says so once per session and table, through .pumf_check_build_stamp().
test_that(".pumf_check_build_stamp: speaks once per table, never for a stamped one", {
  t <- .sentinel_db(with_companion = FALSE)   # written without a stamp
  on.exit(close_pumf(t), add = TRUE)
  con <- t$src$con
  args <- list(con, "SENT", "2099", "eng", "eng", "/tmp/stamp-a.duckdb")
  msg <- NULL
  withCallingHandlers(
    spoke <- do.call(.pumf_check_build_stamp, args),
    message = function(m) { msg <<- conditionMessage(m); invokeRestart("muffleMessage") })
  expect_true(spoke)
  expect_match(msg, "SENT 2099 \\[eng\\] was built by canpumf before 0.7.0")
  expect_match(msg, "codes that share a label are merged")
  expect_match(msg, "refresh = TRUE.*list_pumf_cache\\(\\).*canpumf.stale_cache_message")
  # the second time the same table is opened it is silent
  expect_silent(again <- do.call(.pumf_check_build_stamp, args))
  expect_false(again)
  # another table of another database speaks again
  expect_message(.pumf_check_build_stamp(con, "SENT", "2099", "fra", "fra",
                                         "/tmp/stamp-b.duckdb"),
                 "SENT 2099 \\[fra\\]")
  # a stamped table without metadata/codes_applied.csv was built by a 0.7.0
  # development version before value labels were made unique: it speaks once
  vdir <- withr::local_tempdir()
  db3  <- file.path(vdir, "stamped.duckdb")
  wcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = db3)
  for (tab in c("eng", "fra")) {
    DBI::dbWriteTable(wcon, tab, data.frame(pumf_row_id = 1:2, X = 1:2))
    .write_build_info(wcon, tab)
  }
  DBI::dbDisconnect(wcon, shutdown = TRUE)
  rcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = db3, read_only = TRUE)
  on.exit(DBI::dbDisconnect(rcon, shutdown = TRUE), add = TRUE)
  expect_message(res <- .pumf_check_build_stamp(rcon, "S", "v", "eng", "eng", db3),
                 "S v \\[eng\\] was built by a canpumf 0.7.0 development version.*refresh = TRUE")
  expect_true(res)
  # a stamped table with the side-car is silent (a fresh key: another table)
  dir.create(file.path(vdir, "metadata"))
  .write_codes_applied(data.frame(name = "X", val = "1", label_en = "a", label_fr = "a"),
                       file.path(vdir, "metadata"))
  expect_silent(res <- .pumf_check_build_stamp(rcon, "S", "v", "fra", "fra", db3))
  expect_false(res)
})

test_that(".pumf_check_build_stamp: options(canpumf.stale_cache_message = FALSE) silences it", {
  withr::local_options(canpumf.stale_cache_message = FALSE)
  t <- .sentinel_db(with_companion = FALSE)
  on.exit(close_pumf(t), add = TRUE)   # add = TRUE keeps withr's option restore
  expect_silent(res <- .pumf_check_build_stamp(t$src$con, "SENT", "2099", "eng",
                                               "eng", "/tmp/stamp-c.duckdb"))
  expect_false(res)
})

# A minimal FAKE/2099 version directory get_pumf() can build without network.
.stamp_version_dir <- function(tmp) {
  vdir <- file.path(tmp, "FAKE", "2099")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)
  readr::write_csv(tibble::tibble(
    name = "X", label_en = "V", label_fr = "V", type = "character",
    decimals = NA_integer_, missing_low = NA_real_, missing_high = NA_real_),
    file.path(meta_dir, "variables.csv"))
  readr::write_csv(tibble::tibble(name = character(), val = character(),
                                  label_en = character(), label_fr = character()),
                   file.path(meta_dir, "codes.csv"))
  readr::write_csv(tibble::tibble(X = c("a", "b")), file.path(vdir, "data.csv"))
  readr::write_csv(tibble::tibble(
    Field_Champ = c("X", NA_character_), Variable_Variable = c("X", "a"),
    EnglishLabel_EtiquetteAnglais = c("Var", "Label a"),
    FrenchLabel_EtiquetteFrancais = c("Var", "Etiq a")),
    file.path(vdir, "codebook.csv"))
  writeLines("", file.path(vdir, "sentinel.txt"))
  vdir
}

test_that("get_pumf: a freshly built table is silent, one without a stamp is announced once", {
  tmp <- withr::local_tempdir()
  .stamp_version_dir(tmp)
  expect_no_message(t <- get_pumf("FAKE", "2099", cache_path = tmp),
                    message = "before 0.7.0")
  db_path <- DBI::dbGetInfo(t$src$con)$dbname
  close_pumf(t)

  # strip the stamp: the table now looks like a pre-0.7.0 build
  wcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
  DBI::dbRemoveTable(wcon, "pumf_build_info")
  DBI::dbDisconnect(wcon, shutdown = TRUE)
  expect_message(t <- get_pumf("FAKE", "2099", cache_path = tmp),
                 "FAKE 2099 \\[eng\\] was built by canpumf before 0.7.0")
  close_pumf(t)
  expect_no_message(t <- get_pumf("FAKE", "2099", cache_path = tmp),
                    message = "before 0.7.0")
  close_pumf(t)
})
