# Deprecated functions in canpumf

These functions were folded into others in canpumf 0.7.0. They still
work, with a deprecation warning, and will be removed in a later
release.

## Usage

``` r
pumf_var_labels(tbl)

get_pumf_connection(
  series = NULL,
  version = NULL,
  lang = "eng",
  cache_path = getOption("canpumf.cache_path", tempdir()),
  refresh = FALSE,
  redownload = FALSE,
  ...
)

list_pumf_registry()

pumf_label_repairs(tbl, action = NULL)

pumf_freq_validation(tbl)

add_lfs_SURVDATE(tbl)

add_lfs_GENDER_SEX(tbl)

get_lfs_timeline(
  lang = c("eng", "fra"),
  sources = c("LFS_HIST", "LFS"),
  refresh = FALSE,
  cache_path = getOption("canpumf.cache_path", tempdir())
)

list_canpumf_collection()

list_statcan_pumf_catalogue(...)

list_borealis_pumf_catalogue(...)

list_available_lfs_pumf_versions()
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\].

- series, version, lang, cache_path, refresh, redownload, ...:

  As in \[get_pumf()\].

- action:

  As in \[pumf_pdf_crosscheck()\].

- sources:

  As in \[lfs_timeline\].

## Value

What the replacement returns.

## Details

\| Deprecated \| Use instead \| \|—\|—\| \| \`pumf_var_labels(tbl)\` \|
\`pumf_dictionary(tbl, what = "variables")\` \| \|
\`list_pumf_registry()\` \| \`pumf_registry()\` \| \|
\`pumf_label_repairs(tbl, action)\` \| \`pumf_pdf_crosscheck(tbl,
"repairs", action)\` \| \| \`pumf_freq_validation(tbl)\` \|
\`pumf_pdf_crosscheck(tbl, "validation")\` \| \|
\`add_lfs_SURVDATE(tbl)\` \| \`add_lfs_columns(tbl, "SURVDATE")\` \| \|
\`add_lfs_GENDER_SEX(tbl)\` \| \`add_lfs_columns(tbl, "GENDER_SEX")\` \|
\| \`get_lfs_timeline(lang, sources, refresh)\` \|
\`get_pumf("LFS_TIMELINE", lang = lang, sources = sources, refresh =
refresh)\` \| \| \`list_canpumf_collection()\` \|
\`list_pumf_catalogue()\` \| \| \`list_statcan_pumf_catalogue(...)\` \|
\`list_pumf_catalogue("statcan", ...)\` \| \|
\`list_borealis_pumf_catalogue(...)\` \|
\`list_pumf_catalogue("borealis", ...)\` \| \|
\`list_available_lfs_pumf_versions()\` \| \`list_pumf_catalogue("lfs")\`
\| \| \`get_pumf_connection(series, version)\` \| \`get_pumf(series,
version, read_only = FALSE)\`, and \`dbplyr::remote_con()\` on the
result for the connection \|
