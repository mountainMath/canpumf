# Integration tests for the National Travel Survey (NTS) 2024 pipeline: three
# linked fixed-width files (persons, their trips, the places visited) with
# split-SPSS cards, as modules Person, Trip and Visit of one database.
# The build test runs against data already in the user's canpumf cache.

.nts_vdir <- function() file.path(getOption("canpumf.cache_path", ""), "NTS", "2024")

.skip_nts <- function()
  skip_if_not(canpumf:::.version_is_extracted(.nts_vdir()),
              "NTS 2024 not extracted in cache")

# Records, weighted totals and an unweighted count or two, from the codebooks
# (NTS_CdBk_PUMF_2024_{Person,Trip,Visit}_E.pdf).  The Person weights add up
# to the population of twelve monthly samples.
.nts_facts <- list(
  Person = list(rows = 103388L, weights = c(PUMFWP = 387703715), bsw = "WP_BP",
                id = "PUMFID"),
  Trip   = list(rows = 66716L, weights = c(WPT = 330822841.5, WT = 225235686),
                bsw = c("WPTBP", "WT_BP"), id = c("PUMFID", "TRIPID")),
  Visit  = list(rows = 147581L, weights = numeric(0L), bsw = character(0L),
                id = c("PUMFID", "TRIPID", "VISITID")))


# ---- Registry and resolution (no data needed) --------------------------------

test_that("NTS 2024 is registered with its three linked files", {
  reg  <- canpumf:::pumf_registry_lookup("NTS", "2024")
  mods <- canpumf:::.pumf_entry_modules(reg)
  expect_named(mods, c("Person", "Trip", "Visit"))
  expect_true(mods$Person$is_primary)
  expect_identical(canpumf:::.pumf_module_key(reg), c("PUMFID", "TRIPID"))

  # every mask picks its own file and no other
  files <- c(Person = "PERSON_NTS2024_PUMF.txt", Trip = "TRIPS_NTS2024_PUMF.txt",
             Visit = "VISIT_NTS2024_PUMF.txt",
             bsw_Person = "BSW_PERS_NTS2024_PUMF.txt",
             bsw_Trip = "BSW_TRIP_NTS2024_PUMF.txt")
  for (m in names(mods)) {
    expect_identical(names(files)[grepl(mods[[m]]$file_mask, files)], m)
    if (m != "Visit")
      expect_identical(names(files)[grepl(mods[[m]]$bsw_file_mask, files)],
                       paste0("bsw_", m))
  }
  expect_null(mods$Visit$bsw_file_mask)

  # and the table names are plain identifiers
  for (m in names(mods))
    expect_match(canpumf:::.pumf_table_name("NTS", "2024", "eng", m),
                 "^eng_[A-Za-z_]+$")
})

test_that("NTS 2024 resolves to the StatCan zip without a web page", {
  testthat::with_mocked_bindings(
    .statcan_catalogue_cached = function(cache_path = NULL) NULL,
    .canpumf_collection = function(...) stop("web pages must not be read"),
    {
      row <- canpumf:::.pumf_resolve_collection_row("NTS", "2024", NULL)
      expect_match(row$url, "24-25-0001/2020001/2024-SPSS\\.zip$")
    })
})


# ---- pumf_module(): the join key of two modules ------------------------------

test_that("pumf_module() names the key columns both modules have", {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  tn <- function(m) canpumf:::.pumf_table_name("NTS", "2024", "eng", m)
  DBI::dbWriteTable(con, tn("Person"), data.frame(PUMFID = "1"))
  DBI::dbWriteTable(con, tn("Trip"),   data.frame(PUMFID = "1", TRIPID = "01"))
  DBI::dbWriteTable(con, tn("Visit"),
                    data.frame(PUMFID = "1", TRIPID = "01", VISITID = "01"))
  canpumf:::.pumf_register_con(con, "NTS", "2024", tempdir(), "eng", NULL)

  # the message appears once per session and key
  canpumf:::.pumf_session_reset("module_key:")

  person <- dplyr::tbl(con, tn("Person"))
  expect_message(trip <- pumf_module(person, "Trip"),
                 "join on 'PUMFID' \\(.*by = \"PUMFID\"\\)")
  expect_message(pumf_module(trip, "Visit"),
                 "join on 'PUMFID' and 'TRIPID' .*by = c\\(\"PUMFID\", \"TRIPID\"\\)")
  canpumf:::.pumf_session_reset("module_key:")
  expect_message(pumf_module(person, "Visit"), "join on 'PUMFID' \\(")
})


# ---- Full pipeline (Stage 2 + Stage 3), both languages -----------------------

for (.m in names(.nts_facts)) {
  local({
    id    <- .m
    facts <- .nts_facts[[id]]

    test_that(paste0("NTS 2024 ", id, ": bilingual build matches the codebook"), {
      .skip_nts()
      tmp <- tempfile(fileext = ".duckdb")
      on.exit(unlink(tmp), add = TRUE)
      reg <- canpumf:::pumf_registry_lookup("NTS", "2024")
      m   <- canpumf:::.pumf_entry_modules(reg)[[id]]

      build <- function(lang) canpumf:::pumf_build_duckdb(
        .nts_vdir(), "NTS", "2024", lang = lang, layout_mask = m$layout_mask,
        file_mask = m$file_mask, db_path = tmp, meta_subdir = m$meta_subdir,
        data_fixups = m$data_fixups, module = id,
        bsw_override = m[c("bsw_mask", "bsw_file_mask", "bsw_join_key",
                           "bsw_drop_cols", "bsw_strata")])
      expect_no_warning({
        canpumf:::.pumf_parse_stage2(.nts_vdir(), reg, refresh = TRUE,
                                     modules = list(m))
        r_eng <- build("eng")
        r_fra <- build("fra")
      })
      eng <- .collect_pumf_table(tmp, r_eng$table_name)
      fra <- .collect_pumf_table(tmp, r_fra$table_name)
      expect_pumf_bilingual_parity(eng, fra, label = paste("NTS 2024", id))
      expect_equal(nrow(eng), facts$rows)

      # every variable apart from the replicate weights is labelled
      meta <- canpumf:::read_metadata(
        do.call(file.path, as.list(c(.nts_vdir(), "metadata", m$meta_subdir))))
      vars <- meta$variables[!grepl("BP\\d+$", meta$variables$name), ]
      expect_false(anyNA(vars[c("label_en", "label_fr")]))
      expect_false(anyNA(meta$codes[c("label_en", "label_fr")]))

      # weights, and each file's own replicate weights
      for (w in names(facts$weights))
        expect_lt(abs(sum(eng[[w]]) - facts$weights[[w]]), 1)
      bsw <- grep("BP\\d+$", names(eng), value = TRUE)
      expect_setequal(bsw, as.character(unlist(lapply(facts$bsw, paste0, 1:500))))
      expect_true(all(vapply(eng[bsw], is.numeric, logical(1L))))
      expect_false(anyNA(eng[bsw]))

      # identifiers are text and identify the records
      for (k in facts$id) expect_type(eng[[k]], "character")
      expect_false(anyDuplicated(eng[facts$id]) > 0L)

      if (id == "Visit") {
        # airport codes, with "Valid skip" in the sidecar rather than as "996"
        expect_equal(sum(is.na(eng$AIRCODE)), 140951L)
        expect_equal(sum(eng$AIRCODE == "YCD", na.rm = TRUE), 107L)
        expect_true(all(grepl("^Y[A-Z]{2}$", eng$AIRCODE[!is.na(eng$AIRCODE)])))
        for (l in list(c("eng", "Valid skip"),
                       c("fra", "Encha\u00eenement valide"))) {
          sent <- .collect_pumf_table(
            tmp, paste0("pumf_sentinels_", l[[1L]], "_", m$layout_mask))
          expect_equal(sum(sent$AIRCODE == l[[2L]], na.rm = TRUE), 140951L)
        }
      }
    })
  })
}
