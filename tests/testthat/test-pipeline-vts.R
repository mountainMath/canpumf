# Integration tests for the Visitor Travel Survey (VTS) pipeline, 2023 on: the
# Air Exit Survey file.  A CSV with its bootstrap weights in a second CSV and no
# command files, so all metadata comes from the bilingual PDF codebook
# (parse_pdf_codebook(), unit tests in test-pdf-codebook.R).
# The build tests run against data already in the user's canpumf cache.

.vts_vdir <- function(version) {
  file.path(getOption("canpumf.cache_path", ""), "VTS", version)
}

.skip_vts <- function(version) {
  skip_if_not_installed("pdftools")
  skip_if_not(canpumf:::.version_is_extracted(.vts_vdir(version)),
              paste("VTS", version, "not extracted in cache"))
}

# Figures of the codebooks (AES_PUMF_<year>_Codebook.pdf).  Only 2023 prints
# unweighted counts.
.vts_facts <- list(
  "2023" = list(rows = 13078L, weighted = 6846802, spend_max = 51300, fares = c(1, 44870)),
  "2024" = list(rows = 13204L, weighted = 7421531, spend_max = 40505, fares = c(11, 34500)))


# ---- Registry and resolution (no data needed) --------------------------------

test_that("VTS 2023 and 2024 are registered with their bootstrap file", {
  for (v in names(.vts_facts)) {
    reg <- canpumf:::pumf_registry_lookup("VTS", v)
    main <- paste0("aes_", v, "_pumf.csv")
    boot <- paste0("aes_", v, "_pumf_bootstrap.csv")
    expect_true(grepl(reg$file_mask, main))
    expect_false(grepl(reg$file_mask, boot))
    expect_true(grepl(reg$bsw_file_mask, boot))
    expect_false(grepl(reg$bsw_file_mask, main))
    expect_identical(reg$bsw_join_key, "VPUMFID")
  }
})

test_that("VTS 2018 and 2019 point to ITS", {
  expect_error(canpumf:::pumf_resolve_version("VTS", "2018"), "ITS")
  expect_error(get_pumf("VTS", "2019", cache_path = tempfile()), "get_pumf\\(\"ITS\", \"2019\"\\)")
  expect_identical(canpumf:::pumf_resolve_version("VTS", "2023"), "2023")
})


# ---- Full pipeline (Stage 2 + Stage 3), both languages -----------------------

for (.v in names(.vts_facts)) {
  local({
    ver   <- .v
    facts <- .vts_facts[[ver]]

    test_that(paste0("VTS ", ver, ": bilingual build matches the codebook"), {
      .skip_vts(ver)
      tmp <- tempfile(fileext = ".duckdb")
      on.exit(unlink(tmp), add = TRUE)

      expect_no_warning({
        meta <- canpumf:::pumf_parse_metadata(.vts_vdir(ver), refresh = TRUE)
        r_eng <- canpumf:::pumf_build_duckdb(.vts_vdir(ver), "VTS", ver, lang = "eng",
                                             db_path = tmp, refresh = TRUE)
        r_fra <- canpumf:::pumf_build_duckdb(.vts_vdir(ver), "VTS", ver, lang = "fra",
                                             db_path = tmp, refresh = FALSE)
      })
      eng <- .collect_pumf_table(tmp, r_eng$table_name)
      fra <- .collect_pumf_table(tmp, r_fra$table_name)
      expect_pumf_bilingual_parity(eng, fra, label = paste("VTS", ver))

      # every variable and value is labelled in both languages
      meta <- canpumf:::read_metadata(file.path(.vts_vdir(ver), "metadata"))
      expect_equal(nrow(meta$variables), 268L)
      expect_false(anyNA(meta$variables[c("label_en", "label_fr")]))
      expect_false(anyNA(meta$codes[c("label_en", "label_fr")]))

      # records, weights and bootstrap weights
      expect_equal(nrow(eng), facts$rows)
      expect_lt(abs(sum(eng$VWEIGHTP) - facts$weighted), 1)
      bsw <- grep("^bsw\\d+$", names(eng), ignore.case = TRUE, value = TRUE)
      expect_length(bsw, 500L)
      expect_true(all(vapply(eng[bsw], is.numeric, logical(1L))))
      expect_false(anyNA(eng[bsw]))

      # the identifier stays character
      expect_type(eng$VPUMFID, "character")
      expect_false(anyDuplicated(eng$VPUMFID) > 0L)

      # the printed ranges, with the sentinels out of the data
      expect_equal(range(eng$VGLSPV01, na.rm = TRUE), c(0, facts$spend_max))
      expect_equal(range(eng$VFARES, na.rm = TRUE), facts$fares)
      if (ver == "2023") {
        expect_equal(sum(is.na(eng$VGLSPV01)), 18L)
        expect_equal(sum(!is.na(eng$VNTSVS05)), 844L)
        expect_equal(range(eng$VNTSVS05, na.rm = TRUE), c(0, 176))
        expect_equal(sum(is.na(eng$VM0_17P)), 93L)
      }
    })
  })
}
