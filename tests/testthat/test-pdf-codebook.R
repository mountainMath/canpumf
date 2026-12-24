# Unit tests for parse_pdf_codebook() (the "Variable Name: / Answer Categories"
# codebook of CPSS 1 and VTS 2023+) on synthetic page text, no download needed.

.cb_page <- c(
  "                         Air Exit Survey - Data Dictionary",
  " Variable Name:   VPUMFID      Length: 7       Position: 1 - 7",
  " Concept:                      Unique Record Number",
  "",
  " Variable Name:   VQUARTER     Length: 1       Position: 8",
  " Concept:                      Quarter of the",
  "                               trip",
  "",
  " Answer Categories                Code      Frequency   Weighted Frequency     %",
  " First quarter                       1          2,320            1,200,000  40.0",
  " Second quarter                      2          4,627            1,800,000  60.0",
  " Total                                          6,947            3,000,000 100.0",
  "",
  " Variable Name:   VNIGHTS      Length: 5       Position: 9 - 13",
  " Concept:                      Number of nights",
  "",
  " Answer Categories                Code      Frequency   Weighted Frequency     %",
  " Number of nights          000 - 176            844              400,000  13.3",
  " Not stated                      999             93               50,000   1.7",
  " Valid skip                    99996          6,010            2,550,000  85.0",
  " Total                                          6,947            3,000,000 100.0",
  "",
  " Variable Name:   VFARES       Length: 7       Position: 14 - 20",
  " Concept:                      Total fares",
  "",
  " Answer Categories                Code      Frequency   Weighted Frequency     %",
  " Total fares       0000001 - 0044870          6,929            2,990,000  99.7",
  " Valid skip                  9999996             18               10,000   0.3",
  " Total                                          6,947            3,000,000 100.0",
  "",
  " Variable Name:   VWEIGHTP     Length: 16.7    Position: 21 - 36",
  " Concept:                      Person weight"
)

.parse_cb <- function(lines, lang = "eng") {
  local_mocked_bindings(.pdf_lines = function(...) lines, .package = "canpumf")
  canpumf:::.parse_pdf_codebook_single("synthetic.pdf", lang)
}

test_that("a range row makes the variable numeric and is not a code", {
  p <- .parse_cb(.cb_page)
  type <- stats::setNames(p$variables$type, p$variables$name)
  expect_identical(type[["VNIGHTS"]], "numeric")
  n <- p$codes[p$codes$name == "VNIGHTS", ]
  expect_identical(n$val, c("999", "99996"))
  expect_identical(n$label_en, c("Not stated", "Valid skip"))
})

test_that("a category starting with 'Total' does not end the answer table", {
  p <- .parse_cb(.cb_page)
  expect_identical(p$variables$type[p$variables$name == "VFARES"], "numeric")
  f <- p$codes[p$codes$name == "VFARES", ]
  expect_identical(f$val, "9999996")
  expect_false(any(grepl("^Total", p$codes$label_en)))
})

test_that("a variable without a table is numeric only when its length has decimals", {
  p <- .parse_cb(.cb_page)
  v <- p$variables
  expect_identical(v$type[v$name == "VWEIGHTP"], "numeric")
  expect_equal(v$decimals[v$name == "VWEIGHTP"], 7)
  expect_identical(v$type[v$name == "VPUMFID"], "character")
  expect_false(any(c("VPUMFID", "VWEIGHTP") %in% p$codes$name))
})

test_that("a coded variable stays character with its codes and wrapped label", {
  p <- .parse_cb(.cb_page)
  v <- p$variables[p$variables$name == "VQUARTER", ]
  expect_identical(v$type, "character")
  expect_match(v$label_en, "Quarter of the\\s+trip")
  expect_identical(p$codes$val[p$codes$name == "VQUARTER"], c("1", "2"))
})

test_that("French number grouping and headings are read the same way", {
  p <- .parse_cb(c(
    " Nom de la variable :   VNIGHTS      Longueur : 5    Position : 9 - 13",
    " Concept :                      Nombre de nuits",
    "",
    " Catégories de réponse            Code      Fréquence   Fréquence pondérée     %",
    " Nombre de nuits           000 - 176            844              400 000  13,3",
    " Enchaînement valide           99996          6 010            2 550 000  85,0",
    " Total                                          6 854            2 950 000 100,0"),
    "fra")
  expect_identical(p$variables$type, "numeric")
  expect_identical(p$codes$val, "99996")
  expect_identical(p$codes$label_fr, "Enchaînement valide")
})

test_that("a French codebook is recognised by its file name, not its folder", {
  dir <- "/x/Documentation/Codebook-Livre_de_codes/"
  expect_identical(
    canpumf:::.is_fra_path(paste0(dir, c("AES_PUMF_2023_Codebook.pdf",
                                         "EDA_FMGD_2023_Livre_de_code.pdf")), "pdf"),
    c(FALSE, TRUE))
})
