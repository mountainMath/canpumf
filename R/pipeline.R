# R/pipeline.R — Three-stage data pipeline for standard (non-LFS) surveys.
#
# Stage 1: pumf_locate_or_download() — find or fetch the zip, extract alongside it.
# Stage 2: pumf_parse_metadata()     — in metadata_parsers.R
# Stage 3: pumf_build_duckdb()       — reads data, applies labels, writes DuckDB.


# ---- internal helpers -------------------------------------------------------

# File name of a survey version's DuckDB (the version string sanitised for the
# file system) and its expected path in the cache.
.pumf_db_file <- function(series, version) {
  paste0(series, "_", gsub("[^A-Za-z0-9._-]", "_", version), ".duckdb")
}
.pumf_db_path <- function(series, version, cache_path) {
  if (.is_longitudinal(series))
    return(.long_db_path(.pumf_longitudinal_spec(series), cache_path))
  file.path(cache_path, series, version, .pumf_db_file(series, version))
}

# Table name of a language's main table: `lang`, suffixed with the layout mask
# of a survey whose data file is one of several (`eng_indiv`).
.pumf_lang_table <- function(lang, layout_mask = NULL) {
  if (is.null(layout_mask)) lang else paste0(lang, "_", layout_mask)
}

# Compute the DuckDB table name for a given series / version / lang.
.pumf_table_name <- function(series, version, lang, module = NULL) {
  if (.is_longitudinal(series))
    return(.long_table_name(.pumf_longitudinal_spec(series), lang))
  reg <- pumf_registry_lookup(series, version)
  lm  <- reg$layout_mask
  if (!is.null(module)) {
    mods <- .pumf_entry_modules(reg)
    if (is.null(mods))
      stop(series, " ", version, " has no modules; omit 'module'.",
           call. = FALSE)
    if (is.null(mods[[module]]))
      stop("Unknown module '", module, "' for ", series, " ", version,
           ". Available: ", paste(names(mods), collapse = ", "), ".",
           call. = FALSE)
    lm <- mods[[module]]$layout_mask
  }
  .pumf_lang_table(lang, lm)
}

# Cheap, lock-friendly check for whether a table exists in a DuckDB file.
# Uses a read-only connection and shutdown = FALSE so it never disturbs an
# in-process instance another open connection may be sharing.
.duckdb_table_exists <- function(db_path, table_name) {
  if (!file.exists(db_path)) return(FALSE)
  con <- tryCatch(
    .duckdb_connect_quiet(db_path, read_only = TRUE),
    error = function(e) NULL)
  if (is.null(con)) return(FALSE)
  on.exit(DBI::dbDisconnect(con, shutdown = FALSE))
  isTRUE(tryCatch(DBI::dbExistsTable(con, table_name), error = function(e) FALSE))
}

# Probe whether a DuckDB file can be opened for writing.
#
# Two failure modes require detection:
#   (a) External lock (OS-level): dbConnect itself raises an error containing
#       "lock", "conflict", etc.
#   (b) In-process read-only sharing: DuckDB silently hands back a connection
#       that shares the read-only in-process instance already open (e.g. from
#       a get_pumf() tbl the user is holding).  dbConnect succeeds, but the
#       first write raises "attached in read-only mode".  duckdb >= 1.5.6
#       fails in dbConnect instead (see .duckdb_connect()).
#
# We probe for (b) with a rolled-back DDL statement.  DuckDB DDL is fully
# transactional, so BEGIN + CREATE TABLE + ROLLBACK leaves no trace.
# shutdown=FALSE on disconnect: if the connection shares an existing in-process
# instance (the user's open tbl), shutdown=TRUE would invalidate that instance.
.assert_duckdb_writable <- function(db_path) {
  if (!file.exists(db_path)) return(invisible(NULL))
  con <- tryCatch(
    .duckdb_connect_quiet(db_path),
    error = function(e) e
  )
  if (inherits(con, "error")) {
    msg <- conditionMessage(con)
    # duckdb >= 1.5.6 refuses case (b) in dbConnect() itself, which
    # .duckdb_connect() has already turned into the close_pumf() message.
    if (inherits(con, "canpumf_read_only_held")) stop(con)
    if (grepl("lock|conflict|in use|block|used by another process|already open",
              msg, ignore.case = TRUE))
      stop("'", basename(db_path), "' is locked by an open connection.\n",
           "Close it first with close_pumf(tbl) and then retry.",
           call. = FALSE)
    stop(con)
  }

  # Case (b) is visible on the driver: duckdb's per-file driver registry
  # hands back the existing instance whatever read_only was asked for, so a
  # read_only driver here is the user's open tbl.  Checking the slot avoids
  # the probe, whose failing statement would otherwise hold the file open
  # until garbage collection (on Windows that blocks the next writer).
  if (isTRUE(tryCatch(con@driver@read_only, error = function(e) FALSE))) {
    DBI::dbDisconnect(con, shutdown = FALSE)
    .stop_duckdb_read_only_held(db_path)
  }

  write_err <- tryCatch({
    DBI::dbExecute(con, "BEGIN")
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _canpumf_rw_probe (x INTEGER)")
    DBI::dbExecute(con, "ROLLBACK")
    NULL
  }, error = function(e) {
    tryCatch(DBI::dbExecute(con, "ROLLBACK"), error = function(e2) NULL)
    e
  })

  if (!is.null(write_err)) {
    # Probe failed: this connection shares the existing in-process instance
    # (the user's open tbl).  Use shutdown=FALSE to leave that instance intact.
    DBI::dbDisconnect(con, shutdown = FALSE)
    msg <- conditionMessage(write_err)
    if (grepl("read[_-]?only|attached in read", msg, ignore.case = TRUE))
      .stop_duckdb_read_only_held(db_path)
    stop(write_err)
  }

  # Probe succeeded: no other connection is sharing this instance, so a clean
  # shutdown leaves no lingering driver reference that would interfere with
  # subsequent connections.
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}

# Returns the path to the single zip in dir, or NULL if none exists.
# How to deposit a file by hand when canpumf cannot download it: open `url`
# (or the survey's page) in a web browser, save the zip into `version_dir`,
# and call get_pumf() again; Stage 1 takes any .zip it finds there.  A
# manually deposited file is recorded as such in the build stamp.
.pumf_manual_download_hint <- function(version_dir, url = NULL) {
  paste0(
    "To load it by hand: ",
    if (!is.null(url)) paste0("open\n  ", url, "\nin a web browser, ")
    else "download the zip file from the survey's page on the Statistics Canada website in a web browser, ",
    "save the zip (keep its name) into\n  ", version_dir,
    "\nand run the same get_pumf() call again; canpumf uses the zip it finds there.")
}

.find_version_zip <- function(dir) {
  if (!dir.exists(dir)) return(NULL)
  zips <- list.files(dir, pattern = "\\.zip$", ignore.case = TRUE, full.names = TRUE)
  if (length(zips) == 0L) NULL else zips[[1L]]
}

# TRUE when version_dir contains something other than the zip and metadata/.
# Presence of any such item means the zip was already extracted.
#
# StatCan occasionally ships zips whose top-level entry has the same name as
# the zip file (e.g. 2025-CSV.zip/ inside 2025-CSV.zip).  After extraction
# this creates a subdirectory named "2025-CSV.zip" — a directory, not a file,
# even though its name ends in .zip.  We use file.info() to distinguish real
# zip files from extracted directories with zip-like names.
.version_is_extracted <- function(dir) {
  if (!dir.exists(dir)) return(FALSE)
  items    <- list.files(dir)
  if (length(items) == 0L) return(FALSE)
  are_dirs <- file.info(file.path(dir, items))$isdir
  # Any subdirectory other than metadata/ is extracted content.
  if (any(are_dirs & items != "metadata", na.rm = TRUE)) return(TRUE)
  # Among regular files, exclude zip archives and duckdb files (metadata/ is
  # a directory, so it is already out).
  # A download manifest (statcan_manifest.csv, borealis_manifest.csv) and
  # the user's pumf_provenance.csv sit beside the raw files and are not
  # content either.
  other_files <- items[!are_dirs &
                        !grepl("\\.zip$|\\.duckdb$|_manifest\\.csv$|^pumf_provenance\\.csv$",
                               items, ignore.case = TRUE)]
  length(other_files) > 0L
}

# Delete what Stages 2 and 3 built in a version directory -- every DuckDB
# file (and its .wal etc.: the pattern has no $ anchor) and metadata/ -- and
# leave the raw files alone.  With `close`, a connection the package registered
# on the file is closed first; the unlink is retried once after a short wait,
# because the OS lock can outlive the shutdown by a moment.
.pumf_clear_built <- function(version_dir, close = TRUE) {
  if (!dir.exists(version_dir)) return(invisible(FALSE))
  for (p in list.files(version_dir, pattern = "\\.duckdb",
                       ignore.case = TRUE, full.names = TRUE)) {
    if (close) {
      .pumf_close_for_db(p)
      gc(verbose = FALSE)   # ensure C++ destructors fire before OS lock release
    }
    if (unlink(p) != 0L) {
      Sys.sleep(0.1)
      gc(verbose = FALSE)
      if (unlink(p) != 0L)
        warning("Could not delete '", basename(p), "'. ",
                "Close connections with close_pumf() first.", call. = FALSE)
    }
  }
  meta_dir <- file.path(version_dir, "metadata")
  if (dir.exists(meta_dir)) unlink(meta_dir, recursive = TRUE)
  invisible(TRUE)
}

# Strip any query string from a URL and return the bare filename.
.zip_filename_from_url <- function(url) {
  basename(strsplit(url, "?", fixed = TRUE)[[1L]][[1L]])
}


# ---- Stage 1 ----------------------------------------------------------------

#' Locate or download a PUMF version directory
#'
#' Ensures the version directory exists and its zip has been extracted.
#' With `refresh = TRUE`, clears the DuckDB file(s) and `metadata/` subdirectory
#' so that Stages 2 and 3 re-run, but does **not** re-download or re-extract
#' raw data.
#'
#' For EFT-only surveys (older Census years), stops with an informative error
#' asking the user to deposit the zip manually.
#'
#' @param series Survey series acronym, e.g. `"SFS"`.
#' @param version Version string, e.g. `"2019"` or `"2021 (individuals)"`.
#' @param cache_path Root cache directory. Defaults to
#'   `getOption("canpumf.cache_path", tempdir())`.
#' @param refresh If `TRUE`, delete the `.duckdb` file and `metadata/` dir so
#'   the downstream stages re-run. Raw zip and extracted files are untouched.
#'
#' @return The version directory path, invisibly.
#' @keywords internal
pumf_locate_or_download <- function(series,
                                    version,
                                    cache_path = getOption("canpumf.cache_path",
                                                           tempdir()),
                                    refresh    = FALSE,
                                    redownload = FALSE) {
  version_dir <- file.path(cache_path, series, version)
  reg         <- pumf_registry_lookup(series, version)

  # ---- Bundled-archive branch ------------------------------------------------
  # Version strings containing "/" (e.g. "1986/individuals") indicate that raw
  # data and command files live in the PARENT directory (the bundle dir), while
  # version_dir is used only for per-type metadata CSVs and the DuckDB file.
  # The bundle dir is simply dirname(version_dir).
  if (grepl("/", version, fixed = TRUE) &&
      !.version_is_extracted(version_dir) &&
      is.null(.find_version_zip(version_dir))) {
    source_dir <- dirname(version_dir)   # e.g. <cache>/Census/1986/

    if (redownload)
      warning(series, " ", version, " uses a shared bundle; only per-type ",
              "outputs (DuckDB + metadata) are cleared. Re-deposit the bundle ",
              "zip in '", source_dir, "' if needed.", call. = FALSE)

    # Clear only this type's outputs on refresh (never touch the shared bundle).
    if (refresh || redownload) .pumf_clear_built(version_dir)

    # Ensure the shared bundle is extracted in source_dir.
    if (!.version_is_extracted(source_dir)) {
      bzip <- .find_version_zip(source_dir)
      if (is.null(bzip)) {
        # Check if the bundle year has a download URL (most EFT years do not).
        bundle_year <- sub("/.*", "", version)
        src_row <- tryCatch(
          filter(.canpumf_collection(),
                 .data$Acronym == series, .data$Version == bundle_year),
          error = function(e) tibble::tibble()
        )
        src_url <- if (nrow(src_row) > 0L) src_row$url[[1L]] else "(EFT)"
        if (identical(src_url, "(EFT)")) {
          alt <- .pumf_borealis_alternative(series, version)
          stop(series, " ", version, " is part of a bundled EFT archive.\n",
               "Deposit the bundle zip in:\n  ", source_dir,
               if (!is.null(alt))
                 paste0("\nOr load the Borealis copy instead: get_pumf(\"",
                        series, "\", \"", alt, "\")"),
               call. = FALSE)
        }
        dir.create(source_dir, recursive = TRUE, showWarnings = FALSE)
        bzip <- file.path(source_dir, .zip_filename_from_url(src_url))
        .pumf_warn_cache_path_on_download()
        message("Downloading shared bundle for ", series, " ", bundle_year, " ...")
        .pumf_download(src_url, bzip, mode = "wb", quiet = FALSE)
        .write_statcan_manifest(source_dir, src_url, basename(bzip), series,
                                bundle_year)
      }
      message("Extracting ", basename(bzip), " ...")
      robust_unzip(bzip, exdir = source_dir)
    }
    .extract_inner_zips(source_dir)

    dir.create(version_dir, recursive = TRUE, showWarnings = FALSE)
    return(invisible(version_dir))
  }
  # ---- End bundled-archive branch --------------------------------------------

  # Borealis source.  An explicit get_pumf(borealis =) request always uses it;
  # a registry DOI is only the fallback when StatCan has no download.  A
  # directory previously filled from Borealis keeps that source on redownload
  # (the manifest DOI is read before the wipe).
  bor          <- reg$borealis
  if (is.character(bor)) bor <- list(doi = bor)
  bor_explicit <- isTRUE(bor$explicit)
  prior_doi    <- .borealis_manifest_doi(version_dir)
  if (bor_explicit && !redownload && .version_is_extracted(version_dir) &&
      !identical(prior_doi, .borealis_normalize_doi(bor$doi)))
    stop(series, " ", version, " is already cached from ",
         if (is.null(prior_doi)) "Statistics Canada" else prior_doi,
         " in\n  ", version_dir, "\n",
         "Pass redownload = TRUE to replace it with ", bor$doi,
         ", or load the Borealis dataset under a different version name.",
         call. = FALSE)
  bor_doi <- if (bor_explicit) bor$doi else prior_doi

  # Step 2a: redownload — wipe the entire version directory (zip, extracted
  # content, DuckDB, metadata) so the download/extract cycle starts fresh.
  # DuckDB lock check must have already passed before this point.
  if (redownload && dir.exists(version_dir)) {
    message("Removing cached data for ", series, " ", version, " ...")
    unlink(version_dir, recursive = TRUE)
  }

  # Step 2b: refresh — wipe DuckDB(s) and metadata/, leave raw files alone.
  # No-op when redownload already wiped the directory.
  if (refresh || redownload) .pumf_clear_built(version_dir)

  # Step 3: download zip when neither zip nor extracted content is present.
  # Skips download when content already exists (manual deposit, previous run
  # where zip was removed, or test fixtures with pre-built extracted dirs).
  zip_path     <- .find_version_zip(version_dir)
  is_extracted <- .version_is_extracted(version_dir)

  if (is.null(zip_path) && !is_extracted) {
    # Resolve the download URL: scraped catalogue first for series the crawler
    # covers, otherwise the curated collection (see .pumf_resolve_collection_row).
    # StatCan wins over a registry Borealis DOI; Borealis fills in when StatCan
    # has no public download (no row, or an EFT-only vintage).
    url <- NULL
    if (is.null(bor_doi)) {
      row <- .pumf_resolve_collection_row(series, version)
      url <- if (nrow(row) > 0L) row$url[[1L]] else NULL
      if (!is.null(url) && startsWith(url, BOREALIS_SERVER)) url <- "(EFT)"
      if (is.null(url) || identical(url, "(EFT)")) {
        bor_doi <- bor$doi
        if (is.null(bor_doi) && is.null(url)) {
          list_name <- if (series %in% c("GSS", "SGVP")) "GSS/SGVP" else series
          unreachable <- list_name %in% attr(row, "statcan_unreachable")
          # With StatCan unreachable the miss may be the stored list's, not
          # the user's: a network error, which get_pumf() turns into a
          # message and NULL (CRAN policy for Internet resources).
          msg <- paste0(series, " version '", version, "' was not found in the canpumf ",
               "collection. ",
               if (unreachable)
                 paste0("Statistics Canada is currently unreachable (or its ",
                        "pages are behind a browser check), so the ",
                        series, " version list is hard-coded and may be ",
                        "incomplete; try again later, or download the file ",
                        "by hand. ", .pumf_manual_download_hint(version_dir),
                        "\n"),
               "Check available versions with ",
               "list_pumf_catalogue(), or load a Borealis copy with ",
               "get_pumf(..., borealis = <doi>) (see ",
               "list_pumf_catalogue(\"borealis\")).")
          if (unreachable) stop(.pumf_network_error(msg))
          stop(msg, call. = FALSE)
        }
        if (is.null(bor_doi))
          stop(series, " ", version, " is distributed via Statistics Canada's ",
               "Electronic File Transfer (EFT) and cannot be downloaded automatically.\n",
               "Download the zip file manually from the Statistics Canada EFT portal ",
               "and place it in:\n  ", version_dir)
      }
    }
    if (!is.null(bor_doi)) {
      if (bor_explicit) .borealis_warn_statcan_available(bor_doi)
      .borealis_download_dataset(bor_doi, version_dir, files = bor$files)
      is_extracted <- TRUE
    } else {
      dir.create(version_dir, recursive = TRUE, showWarnings = FALSE)
      zip_name <- .zip_filename_from_url(url)
      zip_path  <- file.path(version_dir, zip_name)
      .pumf_warn_cache_path_on_download()
      message("Downloading ", series, " ", version, " ...")
      tryCatch(
        .pumf_download(url, zip_path, mode = "wb", quiet = FALSE),
        canpumf_network_error = function(e) stop(.pumf_network_error(paste0(
          conditionMessage(e), "\n",
          .pumf_manual_download_hint(version_dir, url)))))
      # Where it came from, for the build stamp (.pumf_source_info()).
      .write_statcan_manifest(version_dir, url, zip_name, series, version)
      is_extracted <- FALSE  # need extraction after download
    }
  }

  # Step 4: extract zip when not yet done.
  if (!is_extracted) {
    message("Extracting ", basename(zip_path), " ...")
    robust_unzip(zip_path, exdir = version_dir)
  }

  # Step 5: extract any inner zips found in subdirectories.
  .extract_inner_zips(version_dir)

  invisible(version_dir)
}

# Extract any nested zips found under `dir` (used by 1996 Census bundles
# and re-used for the bundle_source path in bundled-archive versions).
# Extraction repeats while a pass exposes zips not seen before, so zips inside
# zips are handled at any depth (CIUS 2018/2020: Data.zip holds RAW.zip holds
# the data).  Each zip is visited once per call: the "already extracted" probe
# below compares the zip's entry names with the files on disk, and for an
# archive with accented entry names (CIUS 2020 "Data_Donn\u00e9es.zip") the
# two spellings can differ, so re-probing would extract it again every pass.
.extract_inner_zips <- function(dir) {
  dir_n <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  seen  <- character(0L)
  repeat {
    inner_zips <- list.files(dir, pattern = "\\.zip$",
                              ignore.case = TRUE, recursive = TRUE,
                              full.names = TRUE)
    # Exclude top-level zips (only nested ones are inner zips).  Compare
    # normalized paths: on Windows `dir` can carry backslashes from tempdir()
    # while list.files() returns forward slashes, so a raw dirname() != dir test
    # wrongly keeps a top-level zip and tries to re-extract it.
    inner_zips <- inner_zips[
      normalizePath(dirname(inner_zips), winslash = "/", mustWork = FALSE) != dir_n]
    inner_zips <- setdiff(inner_zips, seen)
    if (length(inner_zips) == 0L) break
    for (iz in inner_zips) {
      target_dir <- dirname(iz)
      contents   <- tryCatch(utils::unzip(iz, list = TRUE)$Name,
                              error = function(e) character(0L))
      already_done <- length(contents) > 0L &&
        all(file.exists(file.path(target_dir, contents)))
      if (!already_done) {
        message("Extracting inner zip ", basename(iz), " ...")
        .unzip_impl(iz, target_dir)
      }
    }
    seen <- c(seen, inner_zips)
  }
  invisible(NULL)
}


# ============================================================================
# Stage 3 helpers
# ============================================================================

# Recursive search for the main data file inside version_dir.
# Excludes metadata/, SPSS command file directories, and documentation files.
# Applies file_mask regex when multiple candidates remain.
.find_pumf_data_file <- function(version_dir, file_mask, prefer_fwf = FALSE) {
  # Derive the extension pattern from the file_mask when it contains an
  # explicit extension; otherwise use prefer_fwf (TRUE → TXT/DAT, FALSE → CSV).
  # This avoids the chicken-and-egg problem of needing is_fwf before finding
  # the file, while keeping backward-compatible behaviour for surveys that have
  # only one type of data file.
  # When file_mask has a recognised extension, use it to pre-filter by
  # extension; otherwise (unusual extensions like .INDIV) set ext_pat=NULL
  # and rely solely on file_mask to select the correct file.
  # A CSV may be gzip-compressed (`.csv.gz`, how a Borealis download is kept).
  ext_pat <- if (!is.null(file_mask) && grepl("\\.csv$", file_mask, ignore.case = TRUE))
    "\\.csv(\\.gz)?$"
  else if (!is.null(file_mask) && grepl("\\.(txt|dat)$", file_mask, ignore.case = TRUE))
    "\\.(txt|dat)$"
  else if (!is.null(file_mask) && grepl("\\.sas7bdat$", file_mask, ignore.case = TRUE))
    "\\.sas7bdat$"
  else if (!is.null(file_mask))
    NULL  # unusual extension — search all files, let file_mask select
  else if (prefer_fwf)
    "\\.(txt|dat)$"
  else
    "\\.csv(\\.gz)?$"
  # Subdirectory names that hold metadata/layout but not data.
  # Also exclude *_CMA and *_PR directories (e.g. 1986_individuals_CMA/,
  # 1971_individuals_PR/) which hold geographic-subset data files that duplicate
  # the national-level basenames once inner zips are extracted.
  excl_pat <- paste0(
    "/(metadata|SPSS|SAS|STATA|Command|Syntax|Layout|SpssCard|",
    "Reading[_ ]cards|Documents|canpumf|[^/]+_CMA|[^/]+_PR)/")

  all_files  <- list.files(version_dir, recursive = TRUE, full.names = TRUE)
  candidates <- if (!is.null(ext_pat))
    all_files[grepl(ext_pat, all_files, ignore.case = TRUE)]
  else
    all_files
  candidates <- candidates[!grepl(excl_pat, candidates, ignore.case = TRUE)]
  # BSW files are always handled separately; exclude them regardless of format
  candidates <- candidates[!grepl("_BSW\\.", basename(candidates), ignore.case = TRUE)]

  if (isTRUE(grepl("\\.csv", ext_pat, fixed = TRUE))) {
    candidates <- candidates[!grepl(
      "codebook|variables|layout|readme|lisezmoi|dictionary|_manifest|^pumf_provenance",
      basename(candidates), ignore.case = TRUE)]
  }

  if (!is.null(file_mask) && length(candidates) > 1L) {
    filtered <- candidates[grepl(file_mask, basename(candidates),
                                  ignore.case = TRUE)]
    if (length(filtered) > 0L) candidates <- filtered
  }

  if (length(candidates) == 0L)
    stop("Could not find data file in ", version_dir,
         if (!is.null(file_mask)) paste0(" matching '", file_mask, "'"), ".")
  if (length(candidates) > 1L) {
    # If all remaining candidates share the same basename, the zip shipped
    # duplicate copies (e.g. once in the root and once in Data_DonnÇes/).
    # Pick the shallowest copy to avoid ambiguity.
    if (length(unique(tolower(basename(candidates)))) == 1L) {
      depths <- nchar(candidates) - nchar(gsub("/", "", candidates))
      candidates <- candidates[which.min(depths)]
    } else {
      stop("Found multiple candidate data files:\n",
           paste(" ", basename(candidates), collapse = "\n"),
           "\nSet file_mask in the registry entry to select one.")
    }
  }

  candidates[[1L]]
}


# Read a SAS dataset (.sas7bdat) as the survey's data file.
#
# StatCan PUMF archives normally ship a flat file plus command files; a few
# older releases ship the SAS dataset instead (PALS 2001).  Those datasets
# carry no embedded labels -- SAS keeps value labels in a separate format
# catalogue that is not distributed -- so all labelling still comes from the
# command file, exactly as for the flat-file path.
#
# SAS character columns already hold the raw codes verbatim (zero-padding
# intact), and numeric columns arrive native -- .apply_numeric_conversion()
# skips non-character columns, so they pass through unharmed.  Coded numeric
# columns are rendered back to code strings later, once any column renames have
# run (see .coerce_coded_to_character).
.read_sas_data <- function(data_path) {
  data <- haven::read_sas(data_path)
  names(data) <- toupper(names(data))
  # haven returns labelled/ISO-date classes for some columns; drop the
  # attributes so downstream type checks see a plain vector.
  for (col in names(data)) {
    v <- data[[col]]
    data[[col]] <- if (is.character(v)) as.character(v) else haven::zap_labels(v)
  }
  data
}


# Render numeric columns that carry value labels back to their code strings so
# .apply_code_labels() (which only touches character columns) can match them.
# A no-op on the FWF and CSV paths, where every column is already character.
.coerce_coded_to_character <- function(data, codes) {
  for (col in intersect(names(data), unique(codes$name)))
    if (!is.character(data[[col]])) data[[col]] <- .code_chr(data[[col]])
  data
}


# Read bootstrap weight data for a survey version.
# CSV BSW files are read directly.
# FWF BSW files: parse the BSW-specific SPSS command files to get column
# positions, then read FWF.  Returns NULL with a warning if the file is not
# found or the layout cannot be determined.
.read_bsw_data <- function(version_dir, reg, data_encoding) {
  bsw_file_mask <- reg$bsw_file_mask
  if (is.null(bsw_file_mask)) return(NULL)

  all_files <- list.files(version_dir, recursive = TRUE, full.names = TRUE)
  all_files <- all_files[!grepl("/metadata/", all_files, fixed = TRUE)]

  bsw_files <- all_files[grepl(bsw_file_mask, basename(all_files),
                                 ignore.case = TRUE)]
  if (length(bsw_files) == 0L) {
    warning("BSW file matching '", bsw_file_mask, "' not found; ",
            "bootstrap weights will not be joined.")
    return(NULL)
  }
  bsw_path <- bsw_files[[1L]]

  is_csv <- .is_csv_path(bsw_path)

  # Parse BSW-specific SPSS metadata (layout + variable types).
  # For FWF BSW this is required; for CSV BSW it provides type information so
  # weight columns are stored as DOUBLE rather than VARCHAR in DuckDB.
  formats    <- detect_formats(version_dir)
  bsw_parsed <- NULL
  if (!is.null(reg$bsw_mask) && !is.null(formats$spss_split)) {
    bsw_parsed <- tryCatch(
      parse_spss_split(formats$spss_split, layout_mask = reg$bsw_mask),
      error = function(e) NULL
    )
  }

  if (!is_csv) {
    # FWF BSW: need column positions from the BSW-specific SPSS command files.
    # Fallback: some surveys (e.g. SHS 2019/2021) ship the BSW layout as a SAS
    # @pos .txt file co-located with the BSW data rather than in the SPSS cards
    # directory. Parse it directly if the SPSS path yielded no layout.
    if (is.null(bsw_parsed$layout)) {
      layout_txts <- list.files(dirname(bsw_path),
                                 pattern    = "layout.*\\.txt$",
                                 full.names = TRUE, ignore.case = TRUE)
      bsw_parsed <- .bsw_layout_from_cards(layout_txts[layout_txts != bsw_path],
                                           data_encoding)
    }
    # Second fallback: the BSW card lives outside the SPSS cards directory and
    # is not named "layout*" -- e.g. CHSS ships Layout_Cards/bsw_i.sas next to
    # the per-survey SPSS/ and SAS/ subdirectories.  Search the whole version
    # directory for a command file whose basename matches bsw_mask.  SAS INPUT
    # cards come first: their @pos specs are unambiguous, whereas the companion
    # .sps sometimes states only the first field's columns and leaves the rest
    # implicit.
    if (is.null(bsw_parsed$layout) && !is.null(reg$bsw_mask)) {
      cards <- all_files[grepl(reg$bsw_mask, basename(all_files), ignore.case = TRUE) &
                           grepl("\\.(sas|sps)$", all_files, ignore.case = TRUE)]
      cards <- cards[order(!grepl("\\.sas$", cards, ignore.case = TRUE))]
      bsw_parsed <- .bsw_layout_from_cards(cards, data_encoding)
    }
    if (is.null(bsw_parsed$layout)) {
      warning("Could not determine BSW column layout for mask '", reg$bsw_mask,
              "'; bootstrap weights will not be joined.")
      return(NULL)
    }
  }

  bsw <- .pumf_read_chr(bsw_path, data_encoding,
                        layout = if (is_csv) NULL else bsw_parsed$layout)
  # The join key (e.g. PUMFID) must stay character at join time: the main
  # data frame is also all-character until Step 7's .apply_numeric_conversion.
  # Exclude it from all BSW numeric conversions here.
  join_cols <- toupper(reg$bsw_join_key %||% character(0L))
  if (!is.null(bsw_parsed)) {
    bsw_vars <- bsw_parsed$variables[
      !bsw_parsed$variables$name %in% join_cols, , drop = FALSE]
    # Fixed-width BSW files store weights with the decimal point *implied* by
    # the card's w.d informat, so the scale correction has to happen inside the
    # numeric conversion (before the missing-value range, which is stated in
    # display units).
    bsw <- .apply_numeric_conversion(bsw, bsw_vars, implied_decimals = !is_csv)
  }
  # BSW weight columns are continuous by definition.  The _vare.sps often
  # labels only the join key, leaving BSWxx columns absent from bsw_vars and
  # still character after the above.  Sweep any remaining character columns.
  for (col in setdiff(names(bsw)[vapply(bsw, is.character, logical(1L))], join_cols))
    bsw[[col]] <- suppressWarnings(as.numeric(bsw[[col]]))
  bsw
}

# The record layout of a bootstrap-weight file from the first of `files` (SPSS
# or SAS reading cards) whose DATA LIST / INPUT parses to at least one field:
# list(layout, variables) in the shape parse_spss_split() returns, with
# upper-cased names, the type from the card's format and no missing range.
# NULL when none of them does.
.bsw_layout_from_cards <- function(files, encoding) {
  for (f in files) {
    lr <- tryCatch(.spss_split_parse_layout(f, encoding),
                   error = function(e) NULL)
    if (is.null(lr) || is.null(lr$layout) || nrow(lr$layout) == 0L) next
    lr$layout$name <- toupper(lr$layout$name)
    vars_df <- lr$formats
    vars_df$name         <- toupper(vars_df$name)
    vars_df$type         <- ifelse(vars_df$fmt_type == "A", "character", "numeric")
    vars_df$missing_low  <- NA_real_
    vars_df$missing_high <- NA_real_
    return(list(layout    = lr$layout,
                variables = vars_df[, c("name", "type", "decimals",
                                         "missing_low", "missing_high")]))
  }
  NULL
}


# Apply pre-label data fixups from the registry entry:
#   str_pad      — left/right-pad specified columns to a target width
#   rename       — rename columns (only when the old name is present)
#   force_numeric — character vector of column names to treat as numeric
#                   even if they have non-sentinel VALUE LABELS (top-coded
#                   boundary labels like "85 years and over")
.apply_data_fixups <- function(data, fixups, known_vars = character(0L)) {
  data <- .pumf_fixup_str_pad(data, fixups)
  names(data) <- .pumf_fixup_names(names(data), fixups, known_vars)
  data
}

# The str_pad fixup alone: the values of the named columns padded to a width.
# The DuckDB-native build applies it to its distinct-values frame, where the
# renames have already happened on the column names (.pumf_fixup_names()).
.pumf_fixup_str_pad <- function(data, fixups) {
  for (spec in fixups$str_pad) {
    for (col in spec$cols) {
      if (col %in% names(data))
        data[[col]] <- stringr::str_pad(data[[col]], width = spec$width,
                                         side = spec$side, pad = spec$pad)
    }
  }
  data
}

# The name fixups (rename, rename_regex, cols_swap) applied to a vector of
# column names; the values are not needed, so the native build runs it on the
# header of the staged file.
.pumf_fixup_names <- function(nms, fixups, known_vars = character(0L)) {
  # [["rename"]], not $rename: `$` partial-matches, so an entry that declares
  # only rename_regex would otherwise have its patterns applied here as literal
  # column names.
  if (length(fixups[["rename"]]) > 0L) {
    old <- names(fixups[["rename"]])
    new <- unname(fixups[["rename"]])
    for (i in seq_along(old))
      if (old[[i]] %in% nms)
        nms[nms == old[[i]]] <- new[[i]]
  }
  # rename_regex: c(pattern = replacement) rewriting *many* column names at
  # once, for releases whose data file decorates the documented variable names
  # (e.g. the PALS 2001 SAS dataset prefixes 632 of its 758 columns with "A",
  # while the command file and the User Guide both use the bare names).  Listing
  # those one by one in `rename` would be unreadable and unreviewable.
  #
  # A rewrite is only applied when it lands on a name the metadata actually
  # declares and the column's current name is not itself declared -- so a
  # pattern can never rename a legitimately-named column onto another one, and
  # a stale pattern silently does nothing rather than corrupting the table.
  if (length(fixups$rename_regex) > 0L && length(known_vars) > 0L) {
    for (pat in names(fixups$rename_regex)) {
      repl      <- fixups$rename_regex[[pat]]
      candidate <- sub(pat, repl, nms)
      apply_it  <- candidate != nms &
                   candidate %in% known_vars &
                   !(nms %in% known_vars) &
                   !(candidate %in% nms)
      nms[apply_it] <- candidate[apply_it]
    }
  }
  if (length(fixups$cols_swap) > 0L) {
    for (v1 in names(fixups$cols_swap)) {
      v2 <- fixups$cols_swap[[v1]]
      i1 <- match(v1, nms); i2 <- match(v2, nms)
      if (!is.na(i1) && !is.na(i2)) {
        nms[i1] <- v2; nms[i2] <- v1
        warning("Columns ", v1, " and ", v2, ": names swapped relative to ",
                "command file \u2014 DATA LIST variable names appear transposed.",
                call. = FALSE)
      }
    }
  }
  nms
}

# Where Stage 3 reads the raw data of a version: for a bundled-archive version
# (version contains "/") the data and BSW files live in dirname(version_dir),
# while the metadata CSVs and the DuckDB stay in version_dir.  The file mask
# is the caller's, else the registry's, else the one a Borealis manifest
# records (ODESI datasets also carry fixed-width copies and text codebooks
# that could be mistaken for the data file); the encoding is the registry's,
# CP1252 being StatCan's default.
.pumf_data_source <- function(version_dir, version, reg, file_mask = NULL) {
  dir <- if (grepl("/", version, fixed = TRUE) &&
             .version_is_extracted(dirname(version_dir)))
    dirname(version_dir) else version_dir
  list(dir       = dir,
       file_mask = file_mask %||% reg$file_mask %||% .borealis_manifest_file_mask(dir),
       encoding  = reg$data_encoding %||% "CP1252")
}

# Write a data frame with a pumf_row_id column as a table, replacing any
# table of that name, with the key stored as BIGINT (dbWriteTable() makes an
# R integer INTEGER).
.pumf_write_keyed <- function(con, name, df) {
  DBI::dbWriteTable(con, name, df, overwrite = TRUE)
  DBI::dbExecute(con, sprintf(
    "ALTER TABLE %s ALTER COLUMN pumf_row_id SET DATA TYPE BIGINT", .qid(con, name)))
  invisible(name)
}

# The data_fixups that need the records themselves (a line-level CSV repair,
# a rule over text columns) and so exist on the readr path only; the
# DuckDB-native reader refuses an entry that declares one of them.
.pumf_readr_only_fixups <- c("rejoin_split_records", "column_encoding",
                             "text_missing_codes")

# Which of the readr-only fixups `fx` declares (a flag counts when TRUE, a
# vector or list when non-empty).
.pumf_readr_only_used <- function(fx) {
  used <- vapply(.pumf_readr_only_fixups, function(f) {
    v <- fx[[f]]
    if (is.logical(v)) isTRUE(v) else length(v) > 0L
  }, logical(1L))
  .pumf_readr_only_fixups[used]
}


# Convert character columns to numeric per the variables metadata.
# Applies missing-value range and registry na_values.
# All numeric columns are stored as double.  A declared 0-decimal format
# reflects how StatCan rounded/stored the source values, not a guarantee that
# the column is conceptually an integer; double also avoids the 32-bit overflow
# that as.integer() hits on large IDs/counts (values > ~2.1e9 silently become
# NA).  Callers that genuinely need an integer column (e.g. LFS
# SURVYEAR/SURVMNTH for make_date) cast explicitly.
# na_values: character vector of raw values that become NA (e.g. c("99999999", "88888888")).
# missing_codes: named list VAR -> numeric codes that become NA in that column
#   only, for variables whose sentinels do not form one contiguous range.
# The sentinel values each rule blanks are returned in the "pumf_sentinels"
# attribute of the result: a named list VAR -> numeric vector of nrow(data),
# holding the code where a value became NA and NA elsewhere.  Stage 3 stores
# them in the companion table (.sentinel_companion()).  Only variables in
# which a rule fired are listed.
.apply_numeric_conversion <- function(data, variables, na_values = character(0L),
                                      implied_decimals = FALSE,
                                      missing_codes = list()) {
  num_vars  <- variables[variables$type == "numeric", ]
  sentinels <- list()
  for (i in seq_len(nrow(num_vars))) {
    v   <- num_vars[i, ]
    col <- v$name
    if (!col %in% names(data) || !is.character(data[[col]])) next

    raw  <- data[[col]]
    vals <- suppressWarnings(as.numeric(raw))
    # A SAS `w.d` informat (SPSS `(Fw.d)`) means the field is d digits narrower
    # than it looks: "   8269" read with 7.2 is 82.69.  Values that already carry
    # an explicit "." are taken at face value, per the informat's own rule.
    # Callers enable it only for fixed-width data, passing read-side decimals.
    if (implied_decimals && !is.na(v$decimals) && v$decimals > 0L) {
      plain <- !is.na(vals) & !grepl(".", raw, fixed = TRUE)
      vals[plain] <- vals[plain] / 10^v$decimals
    }
    vals0 <- vals
    if (!is.na(v$missing_low) && !is.na(v$missing_high))
      vals[!is.na(vals) & vals >= v$missing_low & vals <= v$missing_high] <-
        NA_real_
    if (length(na_values) > 0L)
      vals[trimws(raw) %in% na_values] <- NA_real_
    mc <- missing_codes[[col]]
    # Rounded, so a code written as 999.7 matches 9997 read with 1 implied
    # decimal whatever the floating-point route.
    if (length(mc) > 0L)
      vals[!is.na(vals) & round(vals, 8) %in% round(as.numeric(mc), 8)] <-
        NA_real_

    hit <- !is.na(vals0) & is.na(vals)
    if (any(hit)) sentinels[[col]] <- .sentinel_vec(hit, vals0[hit])
    data[[col]] <- vals
  }
  attr(data, "pumf_sentinels") <- sentinels
  data
}

# One column of the "pumf_sentinels" attribute: the blanked code (`vals`, one
# per TRUE of `hit`) where a value became NA, NA elsewhere.
.sentinel_vec <- function(hit, vals) {
  s <- rep(NA_real_, length(hit))
  s[hit] <- vals
  s
}


# Of `vars`, those whose every non-empty data value is a labelled code.
# Values compare numerically ("01" == "1"), and a fixed-width field's value
# also as read with its layout's implied decimals.  A variable absent from the
# data or without codes is never returned.
.fully_labelled_vars <- function(data, codes, vars, na_values = character(0L),
                                 decimals = NULL) {
  out <- character(0L)
  for (v in intersect(vars, intersect(names(data), unique(codes$name)))) {
    lab <- codes[codes$name == v & !(is.na(codes$label_en) & is.na(codes$label_fr)), ]
    raw <- trimws(as.character(data[[v]]))
    raw <- unique(raw[!is.na(raw) & nzchar(raw) & !raw %in% na_values])
    if (length(raw) == 0L || nrow(lab) == 0L) next
    if (all(raw %in% trimws(lab$val))) { out <- c(out, v); next }
    cv <- suppressWarnings(as.numeric(lab$val))
    rv <- suppressWarnings(as.numeric(raw))
    if (anyNA(rv)) next
    dec <- if (!is.null(decimals) && "decimals" %in% names(decimals))
      decimals$decimals[match(v, decimals$name)] else NA
    hit <- round(rv, 8) %in% round(cv, 8)
    if (!is.na(dec) && dec > 0L)
      hit <- hit | round(rv / 10^dec, 8) %in% round(cv, 8)
    if (all(hit)) out <- c(out, v)
  }
  out
}

# Companion table name for a data table ("eng" -> "pumf_sentinels_eng").
.sentinel_table_name <- function(table_name) paste0("pumf_sentinels_", table_name)

# The build stamp (.write_build_info(), .read_build_info()) and the other
# self-describing tables live in R/db_metadata.R.

# Build the sentinel companion tibble from the "pumf_sentinels" attributes
# collected in Stage 3: pumf_row_id plus one numeric column per variable in
# which a sentinel was blanked, keeping only the rows where at least one
# column is non-NA.  With no sentinels the result has the key column only.
.sentinel_companion <- function(sentinels, n) {
  out <- tibble::tibble(pumf_row_id = seq_len(n))
  if (length(sentinels) == 0L) return(out[0L, , drop = FALSE])
  sent <- tibble::as_tibble(sentinels)
  keep <- rowSums(!is.na(sent)) > 0L
  dplyr::bind_cols(out[keep, , drop = FALSE], sent[keep, , drop = FALSE])
}

# A sentinel code as the string the metadata spells it ("9999999", not
# "1e+07"; "99.99" for a field read with implied decimals).
.sentinel_key <- function(x)
  vapply(x, function(v) format(v, scientific = FALSE, drop0trailing = TRUE),
         character(1L))

# The label of one sentinel code of one variable, in this order: the code's
# label in codes.csv (the command file labelled it), the registry's
# sentinel_labels for that variable, the registry's sentinel_labels for the
# code across all variables, and finally the code itself as a string.
# codes_var: the codes.csv rows of this variable; label_col: label_en/label_fr.
.sentinel_label_one <- function(col, v, codes_var, label_col, sentinel_labels) {
  pick <- function(lab) {
    if (is.null(lab)) return(NULL)
    l <- if (!is.null(names(lab)) && label_col %in% names(lab)) lab[[label_col]]
         else if (!is.null(names(lab)) && "label_en" %in% names(lab)) lab[["label_en"]]
         else lab[[1L]]
    if (is.na(l) || !nzchar(l)) NULL else l
  }
  if (nrow(codes_var) > 0L) {
    hit <- which(suppressWarnings(as.numeric(codes_var$val)) == v)
    if (length(hit) > 0L) {
      l <- codes_var[[label_col]][hit[1L]]
      if (is.na(l) || !nzchar(l)) l <- codes_var$label_en[hit[1L]]
      if (!is.na(l) && nzchar(l)) return(l)
    }
  }
  key <- .sentinel_key(v)
  pick(sentinel_labels[[col]][[key]]) %||%
    pick(sentinel_labels[[key]]) %||%
    key
}

.fill_sentinel_labels_from_registry <- function(codes, label_col, sentinel_labels) {
  if (length(sentinel_labels) == 0L || nrow(codes) == 0L) return(codes)
  todo <- which(is.na(codes[[label_col]]))
  for (i in todo) {
    num <- suppressWarnings(as.numeric(codes$val[i]))
    if (is.na(num)) next
    key <- .sentinel_key(num)
    lab <- sentinel_labels[[codes$name[i]]][[key]] %||% sentinel_labels[[key]]
    if (!is.null(names(lab)) && label_col %in% names(lab) &&
        !is.na(lab[[label_col]]) && nzchar(lab[[label_col]]))
      codes[[label_col]][i] <- lab[[label_col]]
  }
  codes
}

# Turn every code column of the companion into a factor whose levels are the
# codes' labels, in code order.  Written to DuckDB the factor becomes an ENUM,
# so a count() of a sentinel column reads "Not available" / "Not applicable"
# instead of 888888 / 999999.  Two codes with the same label are kept apart
# by the code suffix, as in the main table.
# codes: the merged codes tibble; sentinel_labels: the registry data_fixups
# field (see registry.R).
.label_sentinel_companion <- function(sent, codes, label_col,
                                      sentinel_labels = list()) {
  cols <- setdiff(names(sent), "pumf_row_id")
  if (length(cols) == 0L || nrow(sent) == 0L) return(sent)
  if (is.null(codes)) codes <- tibble::tibble(name = character(), val = character(),
                                              label_en = character(), label_fr = character())
  if (!label_col %in% names(codes)) codes[[label_col]] <- NA_character_
  # A code the file labels in the other language only (CCRI's English-only
  # card) takes the registry's label in this language before the fallback
  # to the file's English below.
  codes <- .fill_sentinel_labels_from_registry(codes, label_col, sentinel_labels)
  # French fallback and one row per code; no suffix yet -- the companion
  # holds only the sentinel values that occur, deduped below.
  codes <- .pumf_unique_code_labels(codes, present = list())
  for (col in cols) {
    x    <- sent[[col]]
    vals <- sort(unique(x[!is.na(x)]))
    codes_var <- codes[codes$name == col, , drop = FALSE]
    labs <- vapply(vals, function(v)
      .sentinel_label_one(col, v, codes_var, label_col, sentinel_labels),
      character(1L))
    # Two sentinel codes with one label (registry "NA" for 99 and 999) stay
    # apart, as in the main table.
    labs <- .pumf_dedupe_labels(labs, .sentinel_key(vals))
    sent[[col]] <- factor(labs[match(x, vals)], levels = unique(labs))
  }
  sent
}

# Numeric code values labelled as true missing (English or French label), per
# variable.  Returns a named list of numeric vectors.
.label_missing_codes <- function(codes) {
  if (is.null(codes) || nrow(codes) == 0L) return(list())
  is_miss <- function(l) !is.na(l) & grepl(.missing_prefix_pat, trimws(l), perl = TRUE)
  hit  <- is_miss(codes$label_en) | is_miss(codes$label_fr)
  vals <- suppressWarnings(as.numeric(codes$val))
  keep <- hit & !is.na(vals)
  if (!any(keep)) return(list())
  lapply(split(vals[keep], codes$name[keep]), unique)
}


# ---- Unique value labels ------------------------------------------------------
#
# Statistics Canada's command files give several codes of one variable the same
# label more often than one would hope: genuinely shared categories (Census
# 1986 HHMOTG "Other" on 3 and 6, ITS "South Shore" on two region codes, CHSS
# with two "Don't know" codes), scale midpoints printed as "|", "???" or "..."
# placeholders across a whole code range, and truncated labels that collide.
# A factor built from such labels would merge categories the survey keeps
# apart, and the code would be lost.  When at least two of the codes sharing a
# label occur in the data, every member of the group gets the code appended:
# "Other (3)", "Other (6)".  All members are suffixed (not only the later ones)
# so the result is symmetric, the same rule label_pumf_columns() uses for
# column names.  A label whose other codes never occur stays as documented
# (CHS PITM_05 declares 5 and 8 both "Do not know", and only 8 appears), so
# the suffix shows up only where the data need it.

# labels: the labels of one variable; vals: the codes as documented (used for
# the suffix); key: the identity of each code (defaults to vals; the caller
# passes normalised codes so "01" and "1" are one code, not two); present:
# which codes occur in the data (default: all of them, the document-based
# rule).  A group is suffixed when at least two of its present codes differ.
.pumf_dedupe_labels <- function(labels, vals, key = vals,
                                present = rep(TRUE, length(labels))) {
  ok <- !is.na(labels) & nzchar(labels) & present
  if (!any(ok)) return(labels)
  n_codes <- tapply(key[ok], labels[ok], function(k) length(unique(k)))
  dup <- !is.na(labels) & labels %in% names(n_codes)[n_codes > 1L]
  labels[dup] <- paste0(labels[dup], " (", vals[dup], ")")
  labels
}

# ---- Integer code normalisation ----------------------------------------------
#
# Fixed-width data preserves zero-padding verbatim ("01", "02") while
# unquoted SPSS codes are normalised via as.numeric() ("01" -> "1") and quoted
# ones are kept as-is ("01").  Where every documented code of a variable is an
# integer, codes and data values are therefore compared as integers, so the
# representation does not matter.  Only strings that are integers through and
# through are touched: "1.5" stays "1.5" (as.integer() would make it "1", a
# collision with code 1), as do "A" and NA.  The normalisation is on the string,
# so a code longer than an int32 cannot overflow to NA.

# Every integer-looking string of `vals` as its canonical integer string
# ("01" -> "1", "-007" -> "-7", "000" -> "0", surrounding blanks dropped);
# every other element unchanged.
.pumf_int_codes <- function(vals) {
  v  <- as.character(vals)
  ok <- !is.na(v) & grepl("^\\s*-?[0-9]+\\s*$", v)
  v[ok] <- sub("^(-?)0+([0-9])", "\\1\\2", trimws(v[ok]))
  v[ok][v[ok] == "-0"] <- "0"
  v
}

# The identity of the codes of one variable: compared as integers when every
# code is integer-like ("01" == "1"), otherwise verbatim -- the rule
# .apply_code_labels() applies to the data values.  TRUE in `all_int` says
# the caller already knows the codes are integers.
.pumf_int_key <- function(x, all_int = .pumf_all_int(x)) {
  if (isTRUE(all_int)) .pumf_int_codes(x) else x
}

# TRUE when `x` is non-empty and every element is an integer-looking string.
.pumf_all_int <- function(x) {
  length(x) > 0L && all(grepl("^-?[0-9]+$", as.character(x)))
}

# The codes (as .pumf_int_key() keys) of each coded variable that occur in
# the character data, a named list by variable.  na_values are not counted.
.pumf_codes_present <- function(data, codes, na_values = character(0L)) {
  out <- list()
  if (is.null(codes) || nrow(codes) == 0L) return(out)
  for (col in intersect(unique(codes$name), names(data))) {
    x <- data[[col]]
    if (!is.character(x)) next
    raw <- unique(x[!is.na(x)])
    if (length(na_values) > 0L) raw <- raw[!trimws(raw) %in% na_values]
    vals <- as.character(codes$val[codes$name == col])
    out[[col]] <- unique(.pumf_int_key(raw, all_int = .pumf_all_int(vals)))
  }
  out
}

# The codes tibble (name, val, label_en, label_fr) with unique labels within
# each variable and language.  A missing French label is first filled from the
# English one, as the build does, so the French uniqueness is judged on what
# the French table will show; a code documented in neither language stays NA.
# Exact repeats of one code (the same (name, val) listed twice) are reduced to
# the first listing, which is the one the label lookup would have used anyway.
# present: the .pumf_codes_present() list; NULL treats every code as present
# (the document-based rule), and a variable absent from a non-NULL list has
# no present code, so its labels are left as documented.
.pumf_unique_code_labels <- function(codes, present = NULL) {
  if (is.null(codes) || nrow(codes) == 0L) return(codes)
  codes$val <- as.character(codes$val)
  na_fr <- is.na(codes$label_fr)
  codes$label_fr[na_fr] <- codes$label_en[na_fr]
  keys  <- unsplit(lapply(split(codes$val, codes$name), .pumf_int_key),
                   codes$name)
  keep  <- !duplicated(paste(codes$name, keys))
  codes <- codes[keep, , drop = FALSE]
  keys  <- keys[keep]
  by_var <- split(seq_len(nrow(codes)), codes$name)
  pres <- unsplit(lapply(names(by_var), function(v) {
    k <- keys[by_var[[v]]]
    if (is.null(present)) rep(TRUE, length(k)) else k %in% present[[v]]
  }), codes$name)
  for (lc in intersect(c("label_en", "label_fr"), names(codes))) {
    codes[[lc]] <- unsplit(
      Map(.pumf_dedupe_labels,
          split(codes[[lc]], codes$name), split(codes$val, codes$name),
          split(keys, codes$name), split(pres, codes$name)),
      codes$name)
  }
  codes
}

# The value labels as the table shows them: the codes after the registry's
# code fixups, the French fallback and the code suffix decided on the data.
# Stage 3 writes them to metadata/codes_applied.csv, which pumf_dictionary()
# reads, so the dictionary and the ENUM levels agree by construction.
.pumf_codes_applied_path <- function(meta_dir) file.path(meta_dir, "codes_applied.csv")
.write_codes_applied <- function(codes, meta_dir) {
  cols <- intersect(c("name", "val", "label_en", "label_fr", "applied_as"),
                    names(codes))
  readr::write_csv(as.data.frame(codes)[, cols], .pumf_codes_applied_path(meta_dir),
                   na = "")
}

# How Stage 3 applied each documented code, the applied_as column of
# codes_applied.csv:
#   "level"    the code is a level of the variable's factor (ENUM) column;
#   "value"    the variable is numeric and the code stays a number in the
#              table: a top code ("75 and more"), a bottom code or another
#              boundary label ("None" on 0).  pumf_dictionary(what =
#              "topcodes") lists these;
#   "sentinel" the code becomes NA in the table and is labelled in the
#              sentinel companion.
# NA for a variable the table does not hold, or a code that is not a number
# on a numeric column.  A numeric column's codes go through the same
# .apply_numeric_conversion() as the data (without implied decimals: the
# documented codes are already in their decimal form), so the two agree.
.pumf_codes_applied_as <- function(codes, data, conv_vars, na_values,
                                   missing_codes) {
  out <- rep(NA_character_, nrow(codes))
  for (v in unique(codes$name)) {
    if (!v %in% names(data)) next
    idx  <- which(codes$name == v)
    vals <- trimws(as.character(codes$val[idx]))
    col  <- data[[v]]
    if (is.factor(col)) {
      out[idx] <- ifelse(vals %in% na_values, "sentinel", "level")
    } else if (is.numeric(col)) {
      cv <- conv_vars[conv_vars$name == v, , drop = FALSE]
      if (nrow(cv) != 1L) next
      cv$type <- "numeric"
      probe <- data.frame(vals, stringsAsFactors = FALSE)
      names(probe) <- v
      kept <- .apply_numeric_conversion(probe, cv, na_values = na_values,
                                        implied_decimals = FALSE,
                                        missing_codes = missing_codes)[[v]]
      isnum <- !is.na(suppressWarnings(as.numeric(vals)))
      out[idx] <- ifelse(!isnum, NA_character_,
                         ifelse(is.na(kept), "sentinel", "value"))
    }
  }
  out
}
.read_codes_applied <- function(meta_dir) {
  f <- .pumf_codes_applied_path(meta_dir)
  if (!file.exists(f)) return(NULL)
  as.data.frame(readr::read_csv(f, col_types = readr::cols(.default = "c"),
                                na = "", progress = FALSE))
}


# Apply the registry's code-row fixups to a codes tibble (name, val, label_en,
# label_fr).  Both are keyed by variable name and hold a data frame of
# (val, label_en, label_fr):
#   codes_supplement -- rows appended for codes the command file omits,
#   codes_override   -- rows that replace the command file's label for a code
#                       it declares (Census 1986 HHMOTG labels 3 and 6 both
#                       "Other"; the user guide has "Other single responses" /
#                       "Other multiple responses").  A code the file does not
#                       declare is appended.
# Codes match as strings after trimming and, when both sides are integers, by
# value ("01" == "1").  Stage 3 and .pumf_dictionary_from_prov() both call this
# so the dictionary describes what the table shows.
.pumf_apply_code_fixups <- function(codes, fx) {
  if (is.null(fx)) return(codes)
  cols <- c("name", "val", "label_en", "label_fr")
  if (length(fx$codes_supplement) > 0L) {
    for (vname in names(fx$codes_supplement)) {
      extra <- fx$codes_supplement[[vname]]
      extra$name <- vname
      codes <- bind_rows(codes, extra[, cols])
    }
  }
  if (length(fx$codes_override) > 0L) {
    key <- function(v) .pumf_int_codes(trimws(as.character(v)))
    for (vname in names(fx$codes_override)) {
      repl <- fx$codes_override[[vname]]
      repl$name <- vname
      repl <- repl[, cols]
      hit  <- which(codes$name == vname)
      m    <- match(key(repl$val), key(codes$val[hit]))
      have <- !is.na(m)
      if (any(have)) {
        codes$label_en[hit[m[have]]] <- repl$label_en[have]
        codes$label_fr[hit[m[have]]] <- repl$label_fr[have]
      }
      if (any(!have)) codes <- bind_rows(codes, repl[!have, , drop = FALSE])
    }
  }
  codes
}

# Map raw character values → factor labels using codes metadata.
# label_col is "label_en" or "label_fr".
# Unmatched raw values become NA (warned).  Raw values listed in na_values
# (registry-declared missing markers, e.g. SAS-style ".") become NA silently.
# Factor levels are the complete ordered set from codes, not just those seen in
# the data; this is the contract from test-factor-enum.R.
# Values blanked by na_values in a labelled column are returned in the
# "pumf_sentinels" attribute, as .apply_numeric_conversion() does for numeric
# columns (numeric where the raw value parses as a number, else NA).
# present: the .pumf_codes_present() list of the codes that occur, when the
# caller has it already (Stage 3 computes it once for codes_applied.csv too);
# NULL computes it here from `data`.
.apply_code_labels <- function(data, codes, label_col, na_values = character(0L),
                               present = NULL) {
  # Codes sharing a label are told apart by the code suffix where the data
  # hold at least two of them (.pumf_unique_code_labels()).  This also fills a
  # missing French label from the English one.
  if (is.null(present)) present <- .pumf_codes_present(data, codes, na_values)
  codes      <- .pumf_unique_code_labels(codes, present)
  char_cols  <- names(data)[vapply(data, is.character, logical(1L))]
  coded_cols <- intersect(char_cols, unique(codes$name))
  sentinels  <- list()

  if (length(na_values) > 0L)
    for (col in coded_cols) {
      raw <- trimws(data[[col]])
      hit <- !is.na(raw) & raw %in% na_values
      if (any(hit)) {
        sentinels[[col]] <- .sentinel_vec(hit, suppressWarnings(as.numeric(raw[hit])))
        data[[col]][hit] <- NA_character_
      }
    }

  for (col in coded_cols) {
    col_codes <- codes[codes$name == col, ]
    labels    <- col_codes[[label_col]]

    valid     <- !is.na(labels)
    lookup    <- stats::setNames(labels[valid], col_codes$val[valid])
    lvls      <- unique(labels[valid])
    # Codes listed with NA labels are intentionally NA (e.g. "not in this file
    # variant") — track them separately so they don't trigger the unmatched warning.
    na_coded  <- col_codes$val[!valid]

    raw_vals  <- data[[col]]
    # Integer codes and values are compared as integers ("01" == "1"), see
    # .pumf_int_codes(); when every labelled code is an integer, both sides
    # are normalised.
    if (.pumf_all_int(names(lookup))) {
      names(lookup) <- .pumf_int_codes(names(lookup))
      na_coded      <- .pumf_int_codes(na_coded)
      raw_vals      <- .pumf_int_codes(raw_vals)
    }
    unmatched <- unique(raw_vals[!raw_vals %in% c(names(lookup), NA_character_, na_coded)])
    if (length(unmatched) > 0L)
      warning("Variable ", col, ": ", length(unmatched),
              " unmatched raw value(s) become NA: ",
              paste(sort(unmatched)[seq_len(min(5L, length(unmatched)))],
                    collapse = ", "),
              if (length(unmatched) > 5L) " ...")

    data[[col]] <- factor(lookup[raw_vals], levels = lvls)
  }
  attr(data, "pumf_sentinels") <- sentinels
  data
}


# Verify that the factor columns were written as ENUM (not VARCHAR).  duckdb
# >= 1.5.2 (the package minimum) writes factors as ENUM itself; a VARCHAR here
# would mean the levels are lost to the dictionary, so it is worth a warning.
# factor_levels: named list  col_name -> character vector of levels
.ensure_enum_columns <- function(con, table_name, factor_levels) {
  if (length(factor_levels) == 0L) return(invisible(NULL))
  info <- DBI::dbGetQuery(
    con, sprintf("PRAGMA table_info(%s)", .qstr(con, table_name)))
  cols <- intersect(names(factor_levels), info$name)
  bad  <- cols[!grepl("^ENUM", info$type[match(cols, info$name)])]
  if (length(bad))
    warning("Factor column(s) of '", table_name, "' were not written as ENUM: ",
            paste(bad, collapse = ", "), call. = FALSE)
  invisible(NULL)
}


# ---- Registry fixups on the data records --------------------------------------

# fix_mojibake: repair double-encoded UTF-8 in every character column, through
# the distinct values of the column (a place name occurs many thousand times).
.fix_data_mojibake <- function(data) {
  for (col in names(data)) {
    x <- data[[col]]
    if (!is.character(x)) next
    u <- unique(x)
    f <- .fix_mojibake(u)
    if (any(!is.na(u) & u != f)) data[[col]] <- f[match(x, u)]
  }
  data
}

# rejoin_split_records / column_encoding: a CSV that cannot be parsed as it is
# (CCRI 1911).  The file is read byte for byte -- latin1 gives every byte its
# own character -- so that neither repair depends on the other:
#   rejoin_split_records  a record broken by a line break inside an unquoted
#                         field is two lines with fewer fields than the header;
#                         consecutive short lines that add up to exactly one
#                         record are joined with a space.
#   column_encoding       list(<encoding> = <columns>): the columns that are
#                         not in the file's `encoding`.
# Only the empty string is NA: transcribed text such as the name "NA" stays.
.pumf_csv_field_count <- function(lines) {
  q <- grepl('"', lines, fixed = TRUE)
  lines[q] <- gsub('"[^"]*"', "", lines[q])
  nchar(lines, type = "chars") -
    nchar(gsub(",", "", lines, fixed = TRUE), type = "chars") + 1L
}

.pumf_rejoin_split_records <- function(lines, file = "the data file") {
  n      <- .pumf_csv_field_count(lines)
  width  <- n[1L]
  short  <- which(n < width)
  if (!length(short)) return(lines)
  quotes <- nchar(lines[short], type = "chars") -
    nchar(gsub('"', "", lines[short], fixed = TRUE), type = "chars")
  if (any(quotes %% 2L == 1L))
    stop("rejoin_split_records: ", file, " has line breaks inside quoted ",
         "fields, which this repair does not handle.", call. = FALSE)
  drop <- integer(0L)
  i <- 1L
  while (i <= length(short)) {
    first <- short[i]
    last  <- first
    total <- n[first]
    while (total < width && last < length(lines) && n[last + 1L] < width) {
      last  <- last + 1L
      total <- total + n[last] - 1L
    }
    if (total != width)
      stop("rejoin_split_records: line ", first, " of ", file, " has ", n[first],
           " of ", width, " fields and the lines after it do not complete the ",
           "record.", call. = FALSE)
    lines[first] <- paste(lines[first:last], collapse = " ")
    drop <- c(drop, seq.int(first + 1L, last))
    i <- i + (last - first) + 1L
  }
  message("Rejoined ", length(short) - length(drop), " record(s) of ", file,
          " that a line break inside a field had split.")
  lines[-drop]
}

# Characters read as latin1 back to the bytes they stand for, then decoded.
.pumf_decode_bytes <- function(x, encoding) {
  u  <- unique(x)
  hi <- !is.na(u) & grepl("[^\\x01-\\x7f]", u, perl = TRUE)
  if (!any(hi)) return(x)
  d <- iconv(iconv(u[hi], "UTF-8", "latin1"), encoding, "UTF-8", sub = "?")
  i <- match(x, u[hi])
  x[!is.na(i)] <- d[i[!is.na(i)]]
  x
}

.pumf_read_csv_repaired <- function(path, encoding, fx) {
  lines <- readr::read_lines(path, locale = readr::locale(encoding = "latin1"),
                             progress = FALSE)
  if (isTRUE(fx$rejoin_split_records))
    lines <- .pumf_rejoin_split_records(lines, basename(path))
  data <- readr::read_csv(I(lines), col_types = readr::cols(.default = "c"),
                          na = "", show_col_types = FALSE, progress = FALSE)
  rm(lines)
  names(data) <- toupper(.pumf_decode_bytes(names(data), encoding))
  enc <- rep(encoding, ncol(data))
  for (e in names(fx$column_encoding)) {
    cols <- toupper(fx$column_encoding[[e]])
    if (length(absent <- setdiff(cols, names(data))))
      warning("column_encoding: not in the data: ",
              paste(absent, collapse = ", "), call. = FALSE)
    enc[names(data) %in% cols] <- e
  }
  for (j in seq_along(data)) data[[j]] <- .pumf_decode_bytes(data[[j]], enc[j])
  data
}

# text_missing_codes: missing codes that the source writes into its text
# columns as well (CCRI 1911 has "99999003" = Illegible in LAST_NAME).  In
# every column that is still character after the numeric conversion and the
# code labels, a value that is one of `codes` becomes NA and is returned in
# the "pumf_sentinels" attribute, like the sentinels of a numeric column; the
# registry's sentinel_labels name it in the sidecar.  Codes must be numbers.
.apply_text_missing_codes <- function(data, codes) {
  sentinels <- list()
  codes <- trimws(as.character(codes))
  if (anyNA(suppressWarnings(as.numeric(codes))))
    stop("text_missing_codes must be numeric codes.", call. = FALSE)
  for (col in names(data)) {
    x <- data[[col]]
    if (!is.character(x)) next
    hit <- !is.na(x) & trimws(x) %in% codes
    if (!any(hit)) next
    sentinels[[col]] <- .sentinel_vec(hit, as.numeric(trimws(x[hit])))
    x[hit] <- NA_character_
    data[[col]] <- x
  }
  attr(data, "pumf_sentinels") <- sentinels
  data
}

# removed_records: the side table of a data table ("eng" -> "pumf_removed_eng")
# and the records it takes -- those whose raw value of spec$var is one of
# spec$values.  NULL when the entry declares none or the variable is absent.
.removed_table_name <- function(table_name) paste0("pumf_removed_", table_name)

# Whether the spec applies to a table with columns `cols`; FALSE (with the
# warning) when there is no spec or its variable is absent.
.pumf_removed_spec_ok <- function(spec, cols) {
  if (is.null(spec)) return(FALSE)
  if (!spec$var %in% cols) {
    warning("removed_records: variable ", spec$var, " is not in the data; ",
            "no record is set aside.", call. = FALSE)
    return(FALSE)
  }
  TRUE
}

.pumf_removed_mask <- function(data, spec) {
  if (!.pumf_removed_spec_ok(spec, names(data))) return(NULL)
  x <- trimws(as.character(data[[spec$var]]))
  !is.na(x) & x %in% trimws(as.character(spec$values))
}

# keep_unlabelled_codes: a data value of a labelled variable that has no code
# row gets one whose label is the code itself, in both languages, so the value
# stays a level ("40") instead of becoming NA with a warning.  `vars` is TRUE
# (every variable in `codes`) or a character vector.  Only values that occur
# are added, after the documented codes and in numeric order.  A variable
# whose documented codes are all integers takes integer values only, so that
# the "01" == "1" matching of .apply_code_labels() stays in force.
.pumf_keep_unlabelled_codes <- function(codes, data, vars = TRUE,
                                        na_values = character(0L)) {
  if (is.null(codes) || nrow(codes) == 0L) return(codes)
  if (isTRUE(vars)) vars <- unique(codes$name)
  for (v in intersect(vars, intersect(unique(codes$name), names(data)))) {
    x <- data[[v]]
    if (!is.character(x)) next
    raw  <- unique(trimws(x[!is.na(x)]))
    raw  <- raw[nzchar(raw) & !raw %in% na_values]
    have <- trimws(as.character(codes$val[codes$name == v]))
    if (.pumf_all_int(have)) {
      raw  <- unique(.pumf_int_codes(raw[grepl("^-?[0-9]+$", raw)]))
      have <- .pumf_int_codes(have)
    }
    new <- setdiff(raw[!is.na(raw)], have)
    if (length(new) == 0L) next
    num <- suppressWarnings(as.numeric(new))
    new <- new[order(num, new)]
    codes <- dplyr::bind_rows(codes, tibble::tibble(
      name = v, val = new, label_en = new, label_fr = new))
  }
  codes
}


# ---- csv_reader = "duckdb": Stage 3 without the records in R -------------------
#
# readr hands Stage 3 every field of the file as an R string, which for a
# complete-count census is several gigabytes before the first label is
# applied.  With the registry field csv_reader = "duckdb" the records stay in
# DuckDB, which reads the file into a temporary all-VARCHAR table (fields
# trimmed, "" and "NA" NULL, as readr does), and R only sees the *distinct
# values* of the columns Stage 3 transforms: the numeric and the coded ones.  They form a small frame, one
# column per such variable, padded with NA to a common length.  Every Stage 3
# rule is a function of a column's set of values (numeric conversion, missing
# codes, the data-based label rules, the label lookup), so the unchanged
# helpers run on the frame and give, per column, a map from raw value to
# result.  The table is then written by one CREATE TABLE AS that joins the
# staged records to those maps; columns nothing transforms pass straight
# through, with their double-encoded strings repaired through a map of the
# distinct non-ASCII values when the entry asks for fix_mojibake.
# pumf_row_id is the stage table's rowid + 1, the record's position in the
# file, exactly as on the readr path.
#
# DuckDB takes whatever memory it is allowed (80% of RAM by default) before it
# spills a temporary table or a sort to disk, so the build runs under a
# memory limit (.pumf_native_limits()).  TCP 1881 (4.3 million records, a
# 1.1 GB file) builds in 31 s with a peak of 2 GB for the R process under the
# default limit of 1 GB, in 20 s / 3.5 GB under 2 GB and in 13 s / 5.4 GB
# under 4 GB; readr takes about a minute and 7 to 8 GB.

.pumf_native_stage_table <- "pumf_csv_stage"
.pumf_native_rn          <- "__pumf_rn"

# The resource limits of a csv_reader = "duckdb" build.  The memory limit is
# the option canpumf.native_memory_limit (a DuckDB size such as "4GB"; NULL
# or "" leaves DuckDB's setting alone).  DuckDB's sort and joins need working
# memory per thread and fail rather than spill when the limit is small for
# the number of threads (27 joins sorted on 10 threads do not fit in 2 GB),
# so the threads are capped at two per GB.  .pumf_native_oom() points a
# build that still runs out of memory to the option.  `restore` (the value of an
# earlier call) puts the previous settings back, for an instance the session
# shares.
.pumf_native_limits <- function(con, restore = NULL,
    limit = getOption("canpumf.native_memory_limit", "1GB")) {
  set <- function(name, value) DBI::dbExecute(con, sprintf(
    "SET %s = %s", name, as.character(DBI::dbQuoteString(con, as.character(value)))))
  cur <- function() DBI::dbGetQuery(con, paste(
    "SELECT current_setting('memory_limit') AS memory_limit,",
    "current_setting('threads') AS threads"))
  if (!is.null(restore)) {
    # DuckDB reports the limit rounded ("12.4 GiB"), and setting that string
    # back can land on a different value; RESET restores the default exactly.
    DBI::dbExecute(con, "RESET memory_limit")
    if (!identical(cur()$memory_limit, restore$memory_limit))
      set("memory_limit", restore$memory_limit)
    set("threads", restore$threads)
    return(invisible(NULL))
  }
  old <- cur()
  if (is.null(limit) || !nzchar(limit)) return(old)
  set("memory_limit", limit)
  m  <- regmatches(cur()$memory_limit,
                   regexec("^([0-9.]+) *([KMGT])i?B", cur()$memory_limit))[[1L]]
  gb <- if (length(m) == 3L)
    as.numeric(m[2L]) * c(K = 2^-20, M = 2^-10, G = 1, T = 2^10)[[m[3L]]]
  else NA_real_
  if (!is.na(gb))
    set("threads", max(1L, min(as.integer(old$threads), as.integer(round(2 * gb)))))
  old
}

# Run `expr`; a DuckDB out-of-memory error is re-raised with the way out.
.pumf_native_oom <- function(expr) {
  tryCatch(expr, error = function(e) {
    if (!grepl("Out of Memory", conditionMessage(e), ignore.case = TRUE)) stop(e)
    stop("DuckDB ran out of memory reading the data file under the limit of ",
         "this build. Raise it with options(canpumf.native_memory_limit = ",
         "\"4GB\") and try again.\n", conditionMessage(e), call. = FALSE)
  })
}

# DuckDB's name for the data encoding; an error for one it cannot read
# without an extension (CP1252 differs from Latin-1 in 0x80-0x9F).
.pumf_native_encoding <- function(encoding) {
  e <- toupper(gsub("[^A-Za-z0-9]", "", encoding %||% "CP1252"))
  if (e %in% c("UTF8")) return("utf-8")
  if (e %in% c("LATIN1", "ISO88591")) return("latin-1")
  stop("csv_reader = \"duckdb\" reads UTF-8 or Latin-1 data only; this entry ",
       "declares data_encoding = \"", encoding, "\".", call. = FALSE)
}

# Read the CSV into the stage table and return what the rest of Stage 3 needs:
#   src         the SQL of the staged records: the columns of the file under
#               their upper-cased names, plus the record number,
#   stage_cols  those column names,
#   out_cols    their names after the registry's rename fixups,
#   cand        the positions of the columns Stage 3 may transform,
#   raw         the distinct-values frame of those columns (named by out_cols),
#   non_ascii   for fix_mojibake, the distinct non-ASCII values of the other
#               columns (a list by position),
#   n           the number of records.
# NULL (with a message) when the distinct values would not make a small
# frame, e.g. a survey whose every record has its own weight; the caller then
# reads the file with readr.
.pumf_native_scan <- function(con, data_path, encoding, variables, codes, fx) {
  csv <- sprintf(paste0(
    "read_csv(%s, all_varchar = true, header = true, delim = ',', ",
    "quote = '\"', escape = '\"', encoding = '%s')"),
    .qstr(con, normalizePath(data_path)),
    .pumf_native_encoding(encoding))
  hdr        <- DBI::dbGetQuery(con, paste0("DESCRIBE SELECT * FROM ", csv))$column_name
  stage_cols <- toupper(hdr)
  if (anyDuplicated(stage_cols))
    stop("The data file has column names that differ only by case: ",
         paste(unique(stage_cols[duplicated(stage_cols)]), collapse = ", "),
         call. = FALSE)
  # DuckDB preserves the order of read_csv on insertion, so the rowid of the
  # stage table is the record's position in the file.
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE %s AS SELECT %s FROM %s",
    .pumf_native_stage_table,
    paste(sprintf("NULLIF(NULLIF(trim(%s, ' \t'), ''), 'NA') AS %s",
                  .qid(con, hdr), .qid(con, stage_cols)), collapse = ", "),
    csv))
  src <- sprintf("(SELECT rowid + 1 AS %s, * FROM %s)",
                 .qid(con, .pumf_native_rn), .pumf_native_stage_table)

  # The rename fixups only touch names.
  out_cols <- .pumf_fixup_names(stage_cols, fx, known_vars = variables$name)

  cand <- which(out_cols %in% unique(c(
    variables$name[variables$type == "numeric"], codes$name,
    names(fx$codes_supplement), names(fx$codes_override), fx$force_numeric,
    unlist(lapply(fx$str_pad, function(sp) sp$cols), use.names = FALSE))))
  pass <- setdiff(seq_along(out_cols), cand)

  # Pass 1: the record count and how many distinct values the frame would hold.
  stat <- DBI::dbGetQuery(con, sprintf(
    "SELECT count(*) AS n%s FROM %s AS s",
    paste(sprintf(", approx_count_distinct(%s)", .qid(con, stage_cols[cand])),
          collapse = ""), src))
  nd <- as.numeric(unlist(stat[-1L], use.names = FALSE))
  if (length(cand) > 0L &&
      max(nd) * length(cand) > getOption("canpumf.native_max_cells", 5e7)) {
    message("csv_reader = \"duckdb\": the numeric and coded columns have too ",
            "many distinct values (about ", format(max(nd), big.mark = ","),
            "); reading with readr instead.")
    DBI::dbExecute(con, paste("DROP TABLE IF EXISTS",
                              .qid(con, .pumf_native_stage_table)))
    return(NULL)
  }

  # Pass 2: the distinct values themselves.
  want_mj <- isTRUE(fx$fix_mojibake) && length(pass) > 0L
  aggs <- c(
    sprintf("list(DISTINCT %1$s) FILTER (WHERE %1$s IS NOT NULL) AS c%2$d",
            .qid(con, stage_cols[cand]), cand),
    if (want_mj) sprintf(
      "list(DISTINCT %1$s) FILTER (WHERE strlen(%1$s) <> length(%1$s)) AS c%2$d",
      .qid(con, stage_cols[pass]), pass))
  dist <- if (length(aggs) > 0L) DBI::dbGetQuery(con, sprintf(
    "SELECT %s FROM %s AS s", paste(aggs, collapse = ", "), src))
  pick <- function(i) {
    v <- dist[[paste0("c", i)]][[1L]]
    v <- as.character(unlist(v, use.names = FALSE))
    sort(v[!is.na(v)])
  }
  vals <- lapply(cand, pick)
  len  <- max(1L, lengths(vals))
  raw  <- tibble::as_tibble(stats::setNames(
    lapply(vals, function(v) c(v, rep(NA_character_, len - length(v)))),
    out_cols[cand]))
  non_ascii <- list()
  if (want_mj) for (i in pass) non_ascii[[as.character(i)]] <- pick(i)
  list(src = src, stage_cols = stage_cols, out_cols = out_cols, cand = cand,
       raw = raw, non_ascii = non_ascii, n = as.numeric(stat$n))
}

# Write the main table, the removed-records side table and the sentinel
# companion from the records.  `data` is the distinct-values frame after
# Stage 3's Step 7 (row-aligned with native$raw), `sentinels` the blanked
# values Step 7 reported on that frame, `removed` the registry's
# removed_records spec.  Returns the number of records set aside (NA: none
# declared).
.pumf_native_write <- function(con, native, data, sentinels, codes_full,
                               label_col, sent_labels, table_name,
                               removed = NULL) {
  rn         <- .qid(con, .pumf_native_rn)
  stage_cols <- native$stage_cols
  out_cols   <- native$out_cols
  s_col      <- function(i) paste0("s.", .qid(con, stage_cols[i]))
  temp_tbls  <- character(0L)
  write_map  <- function(name, df) {
    DBI::dbWriteTable(con, name, df, temporary = TRUE, overwrite = TRUE)
    temp_tbls <<- c(temp_tbls, name)
  }
  # A map table joined on the raw value of stage column i.
  map_join <- function(nm, i, alias = nm)
    sprintf("LEFT JOIN %s AS %s ON %s = %s.raw", nm, alias, s_col(i), alias)

  sel   <- character(length(out_cols))
  joins <- character(0L)
  # Transformed columns: one map (raw value -> numeric / factor / string) each.
  for (i in native$cand) {
    col <- out_cols[i]
    raw <- native$raw[[col]]
    out <- data[[col]]
    ok  <- !is.na(raw)
    if (is.character(out) && identical(out[ok], raw[ok])) next
    map <- data.frame(raw = raw[ok], stringsAsFactors = FALSE)
    map$out <- out[ok]
    nm  <- paste0("pumf_map_", i)
    write_map(nm, map)
    sel[i] <- sprintf("%s.out AS %s", nm, .qid(con, col))
    joins  <- c(joins, map_join(nm, i))
  }
  # The other columns pass through; their double-encoded strings are repaired
  # through one map of the distinct non-ASCII values that the repair changes.
  fixes <- list()
  for (i in which(!nzchar(sel))) {
    sel[i] <- sprintf("%s AS %s", s_col(i), .qid(con, out_cols[i]))
    v  <- native$non_ascii[[as.character(i)]]
    if (length(v) == 0L) next
    f  <- .fix_mojibake(v)
    ch <- v != f
    if (!any(ch)) next
    fixes[[length(fixes) + 1L]] <-
      data.frame(raw = v[ch], fixed = f[ch], stringsAsFactors = FALSE)
    al <- paste0("pumf_mj_", i)
    sel[i] <- sprintf("COALESCE(%s.fixed, %s) AS %s", al, s_col(i),
                      .qid(con, out_cols[i]))
    joins  <- c(joins, map_join("pumf_mojibake_map", i, alias = al))
  }
  if (length(fixes) > 0L) {
    mj <- do.call(rbind, fixes)
    write_map("pumf_mojibake_map", mj[!duplicated(mj$raw), , drop = FALSE])
  }
  sel <- sel[out_cols != "pumf_row_id"]

  is_removed <- NULL
  if (.pumf_removed_spec_ok(removed, out_cols))
    is_removed <- sprintf(
      "coalesce(%s IN (%s), false)",
      s_col(match(removed$var, out_cols)),
      paste(.qstr(con, trimws(as.character(removed$values))), collapse = ", "))

  # CREATE TABLE AS the records with pumf_row_id first.  ORDER BY: a join does
  # not promise to keep the order of the records.
  create <- function(tbl, sel, joins, where = NULL) {
    DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", .qid(con, tbl)))
    DBI::dbExecute(con, sprintf(
      "CREATE TABLE %s AS SELECT CAST(s.%s AS BIGINT) AS pumf_row_id, %s FROM %s AS s %s%s ORDER BY s.%s",
      .qid(con, tbl), rn, paste(sel, collapse = ", "), native$src,
      paste(joins, collapse = " "),
      if (is.null(where)) "" else paste(" WHERE", where), rn))
  }

  # The sentinel companion: the blanked values of the frame, labelled as on
  # the readr path, joined back to the records.
  sent_table <- .sentinel_table_name(table_name)
  scols      <- intersect(names(sentinels), out_cols[native$cand])
  sent_sel <- sent_join <- sent_maps <- character(0L)
  sent_levels <- list()
  if (length(scols) > 0L) {
    lab <- .label_sentinel_companion(
      tibble::as_tibble(c(list(pumf_row_id = seq_len(nrow(data))),
                          sentinels[scols])),
      codes_full, label_col, sent_labels)
    for (col in scols) {
      i   <- match(col, out_cols)
      raw <- native$raw[[col]]
      ok  <- !is.na(raw) & !is.na(lab[[col]])
      if (!any(ok)) next
      map <- data.frame(raw = raw[ok], stringsAsFactors = FALSE)
      map$out <- droplevels(lab[[col]][ok])
      nm  <- paste0("pumf_smap_", i)
      write_map(nm, map)
      sent_sel  <- c(sent_sel, sprintf("%s.out AS %s", nm, .qid(con, col)))
      sent_join <- c(sent_join, map_join(nm, i))
      sent_maps <- c(sent_maps, nm)
      sent_levels[[col]] <- levels(map$out)
    }
  }

  DBI::dbBegin(con)
  tryCatch({
    create(table_name, sel, joins,
           if (!is.null(is_removed)) paste("NOT", is_removed))
    if (!is.null(is_removed))
      create(.removed_table_name(table_name), sel, joins, is_removed)
    if (length(sent_sel) > 0L) {
      # Only the records with a sentinel: a map row is NULL where none hit.
      create(sent_table, sent_sel, sent_join,
             paste(sprintf("%s.out IS NOT NULL", sent_maps), collapse = " OR "))
    } else {
      DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", .qid(con, sent_table)))
      DBI::dbExecute(con, sprintf("CREATE TABLE %s (pumf_row_id BIGINT)",
                                  .qid(con, sent_table)))
    }
    DBI::dbCommit(con)
  }, error = function(e) {
    try(DBI::dbRollback(con), silent = TRUE)
    stop(e)
  })
  if (length(sent_levels) > 0L)
    .ensure_enum_columns(con, sent_table, sent_levels)
  for (t in unique(c(temp_tbls, .pumf_native_stage_table)))
    DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", .qid(con, t)))

  if (is.null(is_removed)) NA_real_
  else as.numeric(DBI::dbGetQuery(con, sprintf(
    "SELECT count(*) AS n FROM %s", .qid(con, .removed_table_name(table_name))))$n)
}


# ============================================================================
# Stage 3 — public function
# ============================================================================

#' Build a labeled DuckDB table for a PUMF version
#'
#' Reads the canonical metadata from `metadata/`, reads the raw data file,
#' optionally joins bootstrap weights, applies code labels as factors, converts
#' numeric columns, and writes to a `.duckdb` file.
#'
#' Skips re-building if the named table already exists in the DuckDB file and
#' `refresh = FALSE`.  Passing `refresh = TRUE` drops and rewrites the table
#' without re-downloading or re-extracting raw data.
#'
#' Returns the db path and table name invisibly.  Call [pumf_open_duckdb()] to
#' open a read-only connection and get a lazy `dplyr::tbl()`.  Keeping Stage 3
#' and connection-opening separate prevents DuckDB file-lock conflicts when
#' building multiple language tables for the same survey in one session.
#'
#' @param version_dir Path returned by [pumf_locate_or_download()].
#' @param series Survey series acronym, e.g. `"SFS"`.
#' @param version Version string, e.g. `"2019"`.
#' @param lang `"eng"` (default) or `"fra"`.
#' @param layout_mask Optional layout mask; used in the DuckDB table name.
#' @param file_mask Optional regex to select the data file.  Overrides registry.
#' @param refresh If `TRUE`, drop and rewrite the DuckDB table.
#' @param db_path Optional explicit path to the DuckDB file.  Defaults to
#'   `<version_dir>/<series>_<version>.duckdb`.  Multi-module surveys pass one
#'   shared path so every module table lands in the same file.
#' @param meta_subdir Optional metadata subdirectory under `metadata/` to read
#'   for this build.  `NULL` (default) uses `metadata/` (the primary module);
#'   secondary modules pass their module id so `metadata/<id>/` is read.
#' @param data_fixups Optional `data_fixups` list overriding the registry
#'   entry's for this build.  Used by secondary modules, which supply their own
#'   complete fixup set (e.g. `force_numeric`), replacing the entry's primary
#'   fixups.
#' @param module The module id of a multi-module survey's table (recorded in
#'   the build stamp); `NULL` for a single-table survey.
#' @param bsw_override Optional list of bootstrap-weight config
#'   (`bsw_mask`, `bsw_file_mask`, `bsw_join_key`, `bsw_drop_cols`,
#'   `bsw_strata`) overriding the registry entry's BSW config for this build.
#'   Each module of a multi-module survey joins its own bootstrap weights (or
#'   none), so the caller passes that module's BSW config; an override whose
#'   fields are all `NULL` means "this module has no bootstrap weights".
#'
#' @return Invisibly, a named list with `db_path` and `table_name`.
#' @keywords internal
pumf_build_duckdb <- function(version_dir,
                               series,
                               version,
                               lang        = "eng",
                               layout_mask = NULL,
                               file_mask   = NULL,
                               refresh      = FALSE,
                               db_path      = NULL,
                               meta_subdir  = NULL,
                               data_fixups  = NULL,
                               bsw_override = NULL,
                               module       = NULL) {
  stopifnot(lang %in% c("eng", "fra"))

  # Step 1: DuckDB path and table name
  if (is.null(db_path))
    db_path <- file.path(version_dir, .pumf_db_file(series, version))
  table_name <- .pumf_lang_table(lang, layout_mask)
  result     <- list(db_path = db_path, table_name = table_name)

  # Step 3: skip if the table is already built.
  # .duckdb_table_exists probes with a read-only connection and
  # shutdown = FALSE, so a tbl the user already holds on this file (e.g. the
  # eng table while the fra build is requested) shares the in-process instance
  # undisturbed, and a pure cache hit never touches a write lock.
  if (!refresh && .duckdb_table_exists(db_path, table_name))
    return(invisible(result))

  # Step 4: read canonical metadata (a per-module subdir for secondary modules)
  meta_dir <- if (is.null(meta_subdir)) file.path(version_dir, "metadata")
              else file.path(version_dir, "metadata", meta_subdir)
  if (!dir.exists(meta_dir))
    stop("metadata/ not found in ", version_dir,
         ". Run pumf_parse_metadata() first.")

  meta      <- read_metadata(meta_dir)
  variables <- meta$variables
  codes     <- meta$codes
  layout    <- meta$layout  # NULL for CSV-format data
  label_col <- .pumf_label_col(lang)

  # Normalise variable-name case: CSV data columns are uppercased on read and
  # registry fixups use uppercase names, but some command files declare
  # mixed-case names (e.g. Census 2021 "TotInc").  Without this, mixed-case
  # variables silently skip numeric conversion and code labeling.
  variables$name <- toupper(variables$name)
  codes$name     <- toupper(codes$name)
  if (!is.null(layout)) layout$name <- toupper(layout$name)

  reg <- pumf_registry_lookup(series, version)
  # For a secondary module, the caller supplies that module's complete fixup set
  # (force_numeric etc.); it replaces the registry entry's primary fixups.
  if (!is.null(data_fixups)) reg$data_fixups <- data_fixups
  # Likewise each module joins its OWN bootstrap weights (or none): the caller
  # passes that module's BSW config, replacing the entry's primary BSW so the
  # Interview BSW is not mis-joined onto the Diary table, etc.  An explicit
  # bsw_override with NULL fields means "this module has no BSW".
  if (!is.null(bsw_override)) {
    reg$bsw_mask      <- bsw_override$bsw_mask
    reg$bsw_file_mask <- bsw_override$bsw_file_mask
    reg$bsw_join_key  <- bsw_override$bsw_join_key
    reg$bsw_drop_cols <- bsw_override$bsw_drop_cols %||% character(0L)
    reg$bsw_strata    <- bsw_override$bsw_strata
  }
  # The data fixups of this build (the module's or the entry's), one name.
  fx <- reg$data_fixups %||% list()

  # labels_supplement: supply variable labels that the source metadata leaves
  # blank (e.g. CPSS 1 ships only a PDF codebook whose weight variable COVID_WT
  # has an empty Concept line in BOTH the English and French documents).
  variables <- .pumf_apply_labels_supplement(variables, reg)

  # Warn about missing French labels.  Separate the two cases: variables that
  # have an English label fall back to it, but variables the source documents in
  # neither language (e.g. an unlabeled CPSS weight) have nothing to fall back to
  # -- conflating them wrongly implies a label_en exists.
  if (lang == "fra") {
    fmt_vars <- function(v) paste0(
      paste(head(v, 5L), collapse = ", "),
      if (length(v) > 5L) paste0(" ... and ", length(v) - 5L, " more."))
    na_fr    <- is.na(variables$label_fr)
    fallback <- variables$name[na_fr & !is.na(variables$label_en)]
    neither  <- setdiff(variables$name[na_fr & is.na(variables$label_en)],
                        .layout_promoted_vars(variables, layout))
    if (length(fallback) > 0L)
      warning("lang='fra': ", length(fallback),
              " variable(s) have no French label; using label_en for: ",
              fmt_vars(fallback))
    if (length(neither) > 0L)
      warning("lang='fra': ", length(neither),
              " variable(s) have no label in either language: ",
              fmt_vars(neither))

    # A sentinel code the file labels in English only takes the registry's
    # French label before the fallback (CCRI's English-only card).
    codes <- .fill_sentinel_labels_from_registry(
      codes, label_col, fx$sentinel_labels %||% list())
    na_code <- is.na(codes[[label_col]])
    if (any(na_code)) codes[[label_col]][na_code] <- codes$label_en[na_code]
  }

  # Step 5: read data file
  src        <- .pumf_data_source(version_dir, version, reg, file_mask)
  data_enc   <- src$encoding
  source_dir <- src$dir
  data_path  <- .find_pumf_data_file(source_dir, src$file_mask,
                                     prefer_fwf = !is.null(layout))
  # A few releases ship no flat file at all, only the SAS dataset the flat file
  # was built from (e.g. PALS 2001, whose SAS command file even names a
  # pals2001dat.txt that is not in the archive).  Read those with haven; the
  # layout is irrelevant since the columns are already delimited.
  is_sas    <- grepl("\\.sas7bdat$", data_path, ignore.case = TRUE)
  # FWF only when layout exists AND the actual data file is not CSV.
  # Some surveys (e.g. CHS) ship both a CSV and a TXT file; the SPSS DATA LIST
  # section creates a layout.csv, but data must be read from the CSV.
  is_fwf    <- !is_sas && !is.null(layout) &&
               !.is_csv_path(data_path)

  # csv_reader = "duckdb": DuckDB reads the file on the write connection of
  # this build, and `data` is the frame of the distinct values of the columns
  # Stage 3 transforms (.pumf_native_scan()).  The connection is therefore
  # opened here, not at Step 9.
  con    <- NULL
  on.exit(if (!is.null(con))
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)
  native <- NULL
  if (identical(reg$csv_reader, "duckdb") && !is_sas && !is_fwf) {
    .pumf_native_encoding(data_enc)
    if (!is.null(reg$bsw_file_mask) && !is.null(reg$bsw_join_key))
      stop("csv_reader = \"duckdb\" does not join a bootstrap-weight file; ",
           "drop csv_reader for ", series, " ", version, ".", call. = FALSE)
    if (length(.pumf_readr_only_used(fx)) > 0L)
      stop("csv_reader = \"duckdb\" does not apply rejoin_split_records, ",
           "column_encoding or text_missing_codes; drop csv_reader for ",
           series, " ", version, ".", call. = FALSE)
    message("Reading CSV data from ", basename(data_path), " with DuckDB ...")
    .assert_duckdb_writable(db_path)
    con    <- .duckdb_connect_quiet(db_path)
    native_lim <- .pumf_native_limits(con)
    native <- .pumf_native_oom(.pumf_native_scan(
      con, data_path, data_enc, variables,
      .pumf_apply_code_fixups(codes, fx), fx))
    if (is.null(native)) {
      DBI::dbDisconnect(con, shutdown = TRUE)
      con <- NULL
    }
  }
  if (is.null(native))
    message("Reading ", if (is_sas) "SAS" else if (is_fwf) "fixed-width" else "CSV",
            " data from ", basename(data_path), " ...")

  if (!is.null(native)) {
    data <- native$raw
  } else if (is_sas) {
    data <- .read_sas_data(data_path)
  } else if (is_fwf) {
    data <- .pumf_read_chr(data_path, data_enc, layout = layout)
  } else if (isTRUE(fx$rejoin_split_records) || length(fx$column_encoding)) {
    data <- .pumf_read_csv_repaired(data_path, data_enc, fx)
  } else {
    data <- .pumf_read_chr(data_path, data_enc)
  }

  # Drop trailing junk rows from FWF files: older StatCan archives end with
  # \r\n\x1a (DOS EOF marker), producing a last row with exactly one non-NA
  # field ("\x1a" in col 1) and NAs everywhere else.  Only applied to FWF
  # files — CSV parsers handle trailing newlines correctly, and small fixtures
  # with few columns would be incorrectly filtered otherwise.
  if (is_fwf) {
    junk <- rowSums(!is.na(data)) < 2L
    if (any(junk)) data <- data[!junk, ]
  }

  # fix_mojibake: double-encoded UTF-8 in the text fields (TCP 1881).
  if (isTRUE(fx$fix_mojibake)) data <- .fix_data_mojibake(data)

  # Apply pre-label data fixups (str_pad, column renames) from registry.  The
  # DuckDB reader has applied the renames to its frame already.
  data <- if (is.null(native)) .apply_data_fixups(data, fx, known_vars = variables$name)
          else .pumf_fixup_str_pad(data, fx)

  # Runs after the fixups so a renamed column is matched under the name the
  # metadata declares, not the one the source file happened to use.
  if (is_sas) data <- .coerce_coded_to_character(data, codes)

  # Step 6: BSW join
  if (!is.null(reg$bsw_file_mask) && !is.null(reg$bsw_join_key)) {
    bsw <- .read_bsw_data(source_dir, reg, data_enc)
    if (!is.null(bsw)) {
      drop_cols <- intersect(reg$bsw_drop_cols, names(bsw))
      if (length(drop_cols) > 0L)
        bsw <- bsw[, !names(bsw) %in% drop_cols, drop = FALSE]
      data <- left_join(data, bsw, by = reg$bsw_join_key)
    }
  }

  # removed_records: which records go to the side table, decided on the raw
  # values (the DuckDB reader decides in SQL).
  removed <- if (is.null(native)) .pumf_removed_mask(data, fx$removed_records)

  # Step 7: numeric types, then code labels → factors
  na_vals <- fx$na_values %||% character(0L)

  # Storage-type overrides keep a variable's raw string values (no numeric
  # conversion, no code labeling) so leading zeros and out-of-int-range IDs
  # survive.  force_character stays VARCHAR; force_integer/bigint additionally
  # get their DuckDB column type set by ALTER after the table is written.
  # All force_* sets (including force_numeric) must be disjoint.
  force_char <- fx$force_character %||% character(0L)
  force_int  <- fx$force_integer   %||% character(0L)
  force_big  <- fx$force_bigint    %||% character(0L)
  force_raw  <- c(force_char, force_int, force_big)
  all_forced <- c(fx$force_numeric %||% character(0L), force_raw)
  dup_forced <- unique(all_forced[duplicated(all_forced)])
  if (length(dup_forced) > 0L)
    stop("Variable(s) listed in more than one force_* type override: ",
         paste(dup_forced, collapse = ", "), call. = FALSE)
  # codes_supplement / codes_override: registry code rows injected before
  # label mapping (shared with pumf_dictionary(), so both see the same codes).
  codes <- .pumf_apply_code_fixups(codes, fx)
  codes_full <- codes
  # Labelled missing codes, captured before the force_* blocks drop codes: each
  # numeric code value whose English or French label is a true-missing label
  # (qualified forms included).  They become discrete missing codes for every
  # variable that is still numeric after promotion below.
  label_miss <- .label_missing_codes(codes)

  # force_numeric: override type to "numeric" for variables that carry
  # top-coded boundary labels (e.g. "85 years and over") alongside unlabeled
  # data values, preventing the character-type path from NAs-ing valid data.
  # Before the codes are dropped, true-missing sentinel codes (Not stated,
  # Don't know, Valid skip, … — but NOT zero-value labels like "No hours")
  # become a per-variable missing range so those values turn NA instead of
  # polluting the continuous data (e.g. GSS 2012 declares no MISSING VALUES,
  # so ages would otherwise contain 998/999).  An existing missing range
  # (from MISSING VALUES or a split-SPSS miss file) takes precedence.
  #
  # Labels win: a forced variable whose every non-missing data value has a
  # label is a category, so the override is ignored for it.  Only unlabelled
  # values justify numeric.  GSS Cycle 17 once forced 236 fully labelled
  # variables (SEX, PRV, …) and Cycle 12 its DDAY (Sunday-Saturday), and the
  # 1971 Census SUBSAMPL is labelled ONE-FIVE except in the household files.
  if (length(fx$force_numeric) > 0L) {
    # A forced name the metadata does not declare but the data carry (a
    # layout-only column in a hand-written pumf_registry_entry()) gets an
    # unlabelled numeric row, with the layout's implied decimals when the
    # data are fixed-width, so that the override is not silently a no-op.
    absent <- setdiff(intersect(fx$force_numeric, names(data)), variables$name)
    if (length(absent) > 0L) {
      dec <- if (is_fwf && "decimals" %in% names(layout))
        suppressWarnings(as.integer(layout$decimals))[match(absent, layout$name)]
      else rep(NA_integer_, length(absent))
      variables <- dplyr::bind_rows(variables, tibble::tibble(
        name = absent, label_en = NA_character_, label_fr = NA_character_,
        type = "numeric", decimals = dec,
        missing_low = NA_real_, missing_high = NA_real_))
      variables <- .pumf_apply_labels_supplement(variables, reg)
    }
    fn <- setdiff(fx$force_numeric,
                  .fully_labelled_vars(data, codes, fx$force_numeric,
                                       na_values = na_vals,
                                       decimals  = if (is_fwf) layout else NULL))
    variables$type[variables$name %in% fn] <- "numeric"
    for (v in intersect(fn, unique(codes$name))) {
      i <- which(variables$name == v)
      if (length(i) != 1L || !is.na(variables$missing_low[i])) next
      vc   <- codes[codes$name == v, ]
      lbl  <- ifelse(is.na(vc$label_en), vc$label_fr, vc$label_en)
      sent <- suppressWarnings(as.numeric(
        vc$val[!is.na(lbl) & grepl(.missing_pat, trimws(lbl), perl = TRUE)]))
      sent <- sent[!is.na(sent)]
      if (length(sent) > 0L) {
        variables$missing_low[i]  <- min(sent)
        variables$missing_high[i] <- max(sent)
      }
    }
    codes <- codes[!codes$name %in% fn, ]
  }
  # Raw-keep storage-type overrides: treat as character and drop any codes so
  # the values pass through unconverted (force_integer/bigint are cast in the
  # DuckDB column type after the write).
  if (length(force_raw) > 0L) {
    variables$type[variables$name %in% force_raw] <- "character"
    codes <- codes[!codes$name %in% force_raw, ]
  }
  # missing_supplement: explicit per-variable missing ranges that override
  # whatever was parsed or derived (e.g. GSS 2007 age variables with special
  # codes like 999.5 "Child deceased" that no generic pattern can classify).
  if (length(fx$missing_supplement) > 0L) {
    for (v in names(fx$missing_supplement)) {
      rng <- fx$missing_supplement[[v]]
      i   <- which(variables$name == v)
      if (length(i) == 1L) {
        variables$missing_low[i]  <- rng[1L]
        variables$missing_high[i] <- rng[2L]
      }
    }
  }

  # missing_codes: discrete per-variable missing codes, for variables whose
  # sentinels sit on both sides of the valid data (PALS 2006 AUDE_Q02 declares
  # -5/-6/-7 and 998/999 around hours worked 1-97, so the [-7, 999] range a
  # single min/max pair yields would NA the whole column).  The discrete set
  # replaces any range derived or parsed for the variable, unless the registry
  # also gives the variable a missing_supplement range: then both apply (CCRI
  # 1911 YEAR_OF_NATURALIZATION, where 1-3 are coded answers below the years
  # and the 9xxxxxxx missing codes sit above them).
  miss_codes <- fx$missing_codes %||% list()
  for (v in setdiff(names(miss_codes), names(fx$missing_supplement))) {
    i <- which(variables$name == v)
    if (length(i) == 1L) {
      variables$missing_low[i]  <- NA_real_
      variables$missing_high[i] <- NA_real_
    }
  }

  # Promote numeric → character for variables that have non-sentinel codes
  # (e.g. binary indicators 0=Yes/1=No from a PDF dictionary where the data
  # format file did not use an (A) annotation). Mirrors the inverse of
  # detect_sentinel_only: if NOT all codes are sentinels, the variable carries
  # real categorical labels and should go through .apply_code_labels().
  if (nrow(codes) > 0L) {
    sentinel_only_vars <- names(.detect_sentinel_only(codes, label_col))
    coded_vars         <- unique(codes$name)
    non_sentinel_coded <- setdiff(coded_vars, sentinel_only_vars)
    promote_to_char    <- intersect(
      variables$name[variables$type == "numeric"],
      non_sentinel_coded
    )
    if (length(promote_to_char) > 0L)
      variables$type[variables$name %in% promote_to_char] <- "character"
  }

  # Labelled non-response codes of numeric variables become NA even when
  # MISSING VALUES does not declare them (GSS Cycle 21 AGE_DIV_MA1 999.7 "Not
  # asked", Cycle 8 D11 996 "NOT APPLICABLE(DOES NOT DRIVE)").  Discrete codes,
  # not a range, since a span over the sentinels could cover valid values (the
  # Cycle 21 HLTH_UTIL_INDEX has 7/9 "Not asked"/"Don't know" and a -0.3 to 1
  # scale, and PALS 2006 AUDE_Q02 has sentinels on both sides of its data).
  # They add to any parsed or derived range.
  for (v in intersect(names(label_miss),
                      variables$name[variables$type == "numeric"]))
    miss_codes[[v]] <- union(as.numeric(miss_codes[[v]]), label_miss[[v]])

  # A fixed-width field declared with implied decimals (DATA LIST "( 4 )", SAS
  # w.d) is divided on read, as SPSS/SAS would.  Only the layout's read-side
  # decimals count: variables$decimals also takes display FORMATS, which do not
  # change the stored value.  GSS cycles 8-9 weights were 10^4 too large before.
  conv_vars <- variables
  if (is_fwf) {
    lay_dec <- if ("decimals" %in% names(layout)) layout$decimals else NA_integer_
    conv_vars$decimals <- lay_dec[match(variables$name, layout$name)]
  }
  # keep_unlabelled_codes: the variables about to be labelled get a code row
  # for every data value that has none, so the value stays a level.
  if (!is.null(fx$keep_unlabelled_codes) &&
      !isFALSE(fx$keep_unlabelled_codes)) {
    keep_vars <- intersect(unique(codes$name),
                           variables$name[variables$type == "character"])
    if (!isTRUE(fx$keep_unlabelled_codes))
      keep_vars <- intersect(keep_vars, fx$keep_unlabelled_codes)
    n_codes <- nrow(codes)
    codes <- .pumf_keep_unlabelled_codes(codes, data, keep_vars, na_vals)
    if (nrow(codes) > n_codes)
      codes_full <- dplyr::bind_rows(
        codes_full, codes[seq.int(n_codes + 1L, nrow(codes)), , drop = FALSE])
  }

  # Which documented codes occur, for every variable with codes (the data are
  # still character here): the code suffix that .apply_code_labels() adds to
  # shared labels depends on it, and metadata/codes_applied.csv records the
  # resulting labels for pumf_dictionary().
  present_all <- .pumf_codes_present(data, codes_full, na_vals)
  # Each step reports the values it blanked in the "pumf_sentinels" attribute;
  # take() collects them and strips the attribute.
  sentinels <- list()
  take <- function(d) {
    sentinels <<- c(sentinels, attr(d, "pumf_sentinels") %||% list())
    attr(d, "pumf_sentinels") <- NULL
    d
  }
  data <- take(.apply_numeric_conversion(data, conv_vars, na_values = na_vals,
                                         implied_decimals = is_fwf,
                                         missing_codes = miss_codes))
  data <- take(.apply_code_labels(data, codes, label_col, na_values = na_vals,
                                  present = present_all))
  if (length(fx$text_missing_codes) > 0L)
    data <- take(.apply_text_missing_codes(data, fx$text_missing_codes))
  applied <- as.data.frame(.pumf_unique_code_labels(codes_full, present_all))
  applied$applied_as <- .pumf_codes_applied_as(applied, data, conv_vars, na_vals,
                                               miss_codes)
  .write_codes_applied(applied, meta_dir)

  sent_table  <- .sentinel_table_name(table_name)
  rm_table    <- .removed_table_name(table_name)
  sent_labels <- fx$sentinel_labels %||% list()

  if (!is.null(native)) {
    # Steps 8c and 9 in SQL: the records joined to the maps the frame gives
    # (.pumf_native_write()).
    message("Writing DuckDB table '", table_name, "' ...")
    n_removed <- .pumf_native_oom(.pumf_native_write(
      con, native, data, sentinels, codes_full, label_col, sent_labels,
      table_name, removed = fx$removed_records))
    .pumf_native_limits(con, restore = native_lim)
  } else {
    # Step 8c: permanent row key.  pumf_row_id (1-based, the file's record
    # order) links the main table to its companion tables: the sentinel table
    # written below and the bootstrap-weight tables of add_bootstrap_weights().
    data <- dplyr::bind_cols(
      tibble::tibble(pumf_row_id = seq_len(nrow(data))),
      data[setdiff(names(data), "pumf_row_id")])
    # codes_full: the force_* blocks above removed the rows of the variables
    # they made numeric, but their labelled sentinels ("Not stated" on a
    # top-coded hours variable) still name the companion's levels.
    sent_df    <- .label_sentinel_companion(
      .sentinel_companion(sentinels, nrow(data)), codes_full, label_col, sent_labels)
    # removed_records: the flagged records leave the main table with the
    # pumf_row_id they have in the file, so the key keeps naming the record's
    # position and the main table's ids have gaps.
    removed_df <- NULL
    n_removed  <- NA_real_
    if (!is.null(removed)) {
      removed_df <- data[removed, , drop = FALSE]
      data       <- data[!removed, , drop = FALSE]
      n_removed  <- nrow(removed_df)
    }

    # Step 9: write to DuckDB
    .assert_duckdb_writable(db_path)
    con <- .duckdb_connect_quiet(db_path)
    message("Writing DuckDB table '", table_name, "' ...")
    .pumf_write_keyed(con, table_name, data)
    if (!is.null(removed_df)) .pumf_write_keyed(con, rm_table, removed_df)
    # The sentinel companion: one row per record in which at least one value
    # was a sentinel, one ENUM column per such variable holding the sentinel's
    # label.  It is always written, so an empty table means "no sentinels", and
    # a missing one means a cache built before 0.7.0.
    .pumf_write_keyed(con, sent_table, sent_df)
    sent_factor <- names(sent_df)[vapply(sent_df, is.factor, logical(1L))]
    if (length(sent_factor) > 0L)
      .ensure_enum_columns(
        con, sent_table,
        stats::setNames(lapply(sent_factor, function(c) levels(sent_df[[c]])),
                        sent_factor))
  }
  if (!is.na(n_removed))
    message(format(n_removed, big.mark = ","), " record(s) flagged by ",
            fx$removed_records$var, " set aside in '", rm_table,
            "' (pumf_sidecar(tbl, \"removed\")).")
  # The build stamp: which canpumf built this table, when, from which file
  # and source (R/db_metadata.R), and the dictionary the table was labelled
  # with, so that the database describes itself without metadata/.
  src_info <- .pumf_source_info(version_dir, data_path, source_dir,
                                provenance = reg$provenance)
  .write_build_info(con, table_name,
                    .pumf_stamp_info(series, version, lang, module, src_info, fx))
  dict <- .pumf_dictionary_assemble(
    variables, applied, .pumf_sentinel_label_rows(fx$sentinel_labels), series)
  .write_dictionary(con, table_name, dict)

  # Step 8: verify / enforce ENUM on factor columns
  factor_cols <- names(data)[vapply(data, is.factor, logical(1L))]
  if (length(factor_cols) > 0L)
    for (t in c(table_name, if (!is.na(n_removed)) rm_table))
      .ensure_enum_columns(
        con, t,
        stats::setNames(lapply(factor_cols, function(c) levels(data[[c]])),
                        factor_cols))

  # Step 8b: set INTEGER/BIGINT storage for the raw-kept ID columns by casting
  # from VARCHAR.  An INTEGER cast that overflows surfaces as a DuckDB error —
  # use force_bigint for IDs beyond the 32-bit range.
  if (length(force_int) > 0L || length(force_big) > 0L) {
    tbl_fields <- DBI::dbListFields(con, table_name)
    for (tbl in c(table_name, if (!is.na(n_removed)) rm_table)) {
      set_type <- function(col, type) DBI::dbExecute(con, sprintf(
        "ALTER TABLE %s ALTER COLUMN %s SET DATA TYPE %s",
        .qid(con, tbl), .qid(con, col), type))
      for (col in intersect(force_int, tbl_fields))
        tryCatch(set_type(col, "INTEGER"),
          error = function(e)
            stop("force_integer: could not cast '", col, "' to INTEGER ",
                 "(values may exceed the 32-bit range; use force_bigint). ",
                 conditionMessage(e), call. = FALSE))
      for (col in intersect(force_big, tbl_fields)) set_type(col, "BIGINT")
    }
  }

  # Step 8c: the variable labels as column comments and a one-line table
  # comment, readable from any DuckDB client.
  .pumf_comment_tables(
    con, c(table_name, if (!is.na(n_removed)) rm_table), dict, lang,
    comment = .pumf_table_comment(series, version, lang, module, src_info))

  # Step 10: disconnect writer — no lingering connections so the next
  # pumf_build_duckdb call (e.g. for lang="fra") can open the file read-write.
  DBI::dbDisconnect(con, shutdown = TRUE)
  con <- NULL
  invisible(result)
}


#' Open a DuckDB table as a lazy dplyr tbl
#'
#' Opens a connection to the `.duckdb` file produced by [pumf_build_duckdb()]
#' and returns a lazy `dplyr::tbl()`.  Use [close_pumf()] to release the
#' connection when done.
#'
#' @param db_path Path to the `.duckdb` file.
#' @param table_name Name of the table to open.
#' @param read_only Open in read-only mode (default `TRUE`).  Pass `FALSE` to
#'   allow write operations on the DuckDB file (e.g. to add custom views).
#'
#' @return A lazy `dplyr::tbl()`.
#' @keywords internal
pumf_open_duckdb <- function(db_path, table_name, read_only = TRUE) {
  if (!file.exists(db_path))
    stop("DuckDB file not found: ", db_path,
         ". Run pumf_build_duckdb() first.")
  con <- .duckdb_connect(db_path, read_only = read_only)
  if (!DBI::dbExistsTable(con, table_name)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
    stop("Table '", table_name, "' not found in ", db_path, ".")
  }
  tbl(con, table_name)
}


# ============================================================================
# Pipeline orchestrator
# ============================================================================

#' Run the full three-stage PUMF pipeline for one survey version
#'
#' Convenience wrapper that:
#' 1. Looks up the survey registry entry for `(series, version)`.
#' 2. Calls [pumf_locate_or_download()] (Stage 1).
#' 3. Calls [pumf_parse_metadata()] (Stage 2) with the registry's
#'    `layout_mask` and `metadata_encoding`.
#' 4. Calls [pumf_build_duckdb()] (Stage 3).
#' 5. Returns a lazy `dplyr::tbl()` via [pumf_open_duckdb()].
#'
#' Each stage is idempotent: subsequent calls reuse cached results unless
#' `refresh = TRUE`.
#'
#' @param series Survey series acronym, e.g. `"SFS"` or `"CHS"`.
#' @param version Version string, e.g. `"2019"` or `"2021 (individuals)"`.
#' @param lang `"eng"` (default) or `"fra"`.
#' @param cache_path Root cache directory.  Defaults to
#'   `getOption("canpumf.cache_path", tempdir())`.
#' @param refresh If `TRUE`, clear DuckDB and metadata and rebuild from
#'   already-extracted raw data.  Does **not** re-download.
#' @param redownload If `TRUE`, delete the zip and all extracted content and
#'   re-download from StatCan before rebuilding.  Implies `refresh = TRUE`.
#' @param read_only Open the DuckDB in read-only mode (default `TRUE`).
#'
#' @return A lazy `dplyr::tbl()` backed by a DuckDB connection.
#' @keywords internal
pumf_run_pipeline <- function(series,
                               version,
                               lang       = "eng",
                               cache_path = getOption("canpumf.cache_path",
                                                      tempdir()),
                               refresh    = FALSE,
                               redownload = FALSE,
                               read_only  = TRUE) {
  stopifnot(lang %in% c("eng", "fra"))

  reg <- pumf_registry_lookup(series, version)

  # redownload implies a full rebuild
  eff_refresh <- refresh || redownload

  # When a rebuild is requested and the DB already exists, verify it is not
  # locked before doing any download / parse work.  For cache hits (no refresh,
  # table already built) no write will occur, so multiple read-only connections
  # are fine and the check must not run.  For first-time builds the file does
  # not exist yet, so .assert_duckdb_writable is a no-op; the check inside
  # pumf_build_duckdb() covers that write.
  if (eff_refresh) {
    db_path  <- .pumf_db_path(series, version, cache_path)
    n_closed <- .pumf_close_for_db(db_path)
    # Only probe for external locks when no canpumf-registered connection was
    # found.  When .pumf_close_for_db closed one, calling assert_duckdb_writable
    # would open a fresh write probe that briefly re-locks the file and causes
    # the subsequent unlink() in pumf_locate_or_download to fail.
    if (n_closed == 0L)
      .assert_duckdb_writable(db_path)
  }

  # Stage 1 — locate or download
  version_dir <- pumf_locate_or_download(series, version,
                                          cache_path = cache_path,
                                          refresh    = eff_refresh,
                                          redownload = redownload)

  # Stages 2 + 3 — parse metadata and build DuckDB, module by module.
  # Multi-module surveys (reg$modules) build every module as its own table in
  # the one shared DuckDB file so callers can join them; the primary module's
  # table is returned by default.  A single-table survey is its one primary
  # module (.pumf_stage_modules()).
  result <- NULL
  for (m in .pumf_stage_modules(reg)) {
    .pumf_parse_stage2(version_dir, reg, eff_refresh, modules = list(m))
    r <- pumf_build_duckdb(version_dir, series, version,
                            lang         = lang,
                            layout_mask  = m$layout_mask,
                            file_mask    = m$file_mask,
                            refresh      = eff_refresh,
                            meta_subdir  = m$meta_subdir,
                            data_fixups  = m$data_fixups,
                            bsw_override = m$bsw_override,
                            module       = m$id)
    if (isTRUE(m$is_primary)) result <- r
  }

  pumf_open_duckdb(result$db_path, result$table_name, read_only = read_only)
}

# The modules Stages 2 and 3 run over: the entry's modules
# (.pumf_entry_modules()), each with its BSW config as `bsw_override`, or for
# a single-table survey one synthetic primary module that inherits the entry
# (NULL data_fixups and bsw_override make pumf_build_duckdb() use the entry's,
# NULL meta_subdir reads metadata/).
.pumf_stage_modules <- function(reg) {
  mods <- .pumf_entry_modules(reg)
  if (is.null(mods))
    return(list(list(layout_mask  = reg$layout_mask,
                     layout_file  = reg$layout_file,
                     file_mask    = reg$file_mask,
                     data_fixups  = NULL,
                     meta_subdir  = NULL,
                     is_primary   = TRUE,
                     bsw_override = NULL)))
  lapply(mods, function(m) {
    # A module without BSW fields gives an empty override: "no weights here".
    m$bsw_override <- m[intersect(c("bsw_mask", "bsw_file_mask", "bsw_join_key",
                                    "bsw_drop_cols", "bsw_strata"), names(m))]
    m
  })
}

# Stage 2 for the given modules (default: all of the entry's), exactly as
# pumf_run_pipeline() runs it: the module's layout mask, metadata subdir, file
# mask and reading-card choice, the entry's metadata encoding.  pumf_metadata()
# calls this too, so both see the same metadata.
.pumf_parse_stage2 <- function(version_dir, reg, refresh = FALSE,
                               modules = .pumf_stage_modules(reg)) {
  for (m in modules)
    pumf_parse_metadata(version_dir,
                        layout_mask       = m$layout_mask,
                        metadata_encoding = reg$metadata_encoding,
                        refresh           = refresh,
                        meta_subdir       = m$meta_subdir,
                        file_mask         = m$file_mask,
                        layout_file       = m$layout_file)
  invisible(version_dir)
}
