# Construct a custom PUMF registry entry

Builds a survey-configuration patch that can be passed to \[get_pumf()\]
(or \[pumf_metadata()\]) via the \`registry\` argument to drive parsing
and building for a survey that is not in the built-in registry, or to
override specific fields of one that is.

## Usage

``` r
pumf_registry_entry(
  layout_mask = NULL,
  layout_file = NULL,
  bsw_mask = NULL,
  bsw_file_mask = NULL,
  bsw_join_key = NULL,
  bsw_drop_cols = NULL,
  bsw_strata = NULL,
  file_mask = NULL,
  data_encoding = NULL,
  metadata_encoding = NULL,
  data_fixups = NULL,
  bundled_eng_sps = NULL,
  bundle_source = NULL,
  bundle_sps_mask = NULL,
  doc_mask = NULL,
  download_format = NULL,
  csv_reader = NULL,
  borealis = NULL,
  provenance = NULL,
  ...
)
```

## Arguments

- layout_mask:

  SPSS/SAS command-file disambiguator for split-file surveys; also
  becomes part of the DuckDB table name when set.

- layout_file:

  Regex (matched against file names anywhere under the version
  directory, case-insensitively) naming the one command file whose
  \`DATA LIST\` / SAS \`INPUT\` statement is the record layout of the
  data file. Only needed when a release ships reading cards that
  disagree about the layout: the layout parsed from this file replaces
  whatever the other command files declare (GSS Cycle 36 (2022) Episode,
  whose SPSS card does not read the file its SAS card reads). A name the
  file declares twice keeps its first field.

- bsw_mask, bsw_file_mask, bsw_join_key, bsw_drop_cols, bsw_strata:

  Bootstrap weight join configuration.

- file_mask:

  Regex selecting the data file (its extension also decides CSV vs
  fixed-width).

- data_encoding, metadata_encoding:

  Encoding overrides (default \`"CP1252"\` in the pipeline).

- data_fixups:

  A named list of pre-label fixups: any of \`str_pad\`, \`rename\`,
  \`rename_regex\`, \`cols_swap\`, \`na_values\`, \`force_numeric\`,
  \`force_character\`, \`force_integer\`, \`force_bigint\`,
  \`codes_supplement\`, \`missing_supplement\`, \`missing_codes\`,
  \`labels_supplement\`, \`fix_mojibake\`, \`removed_records\`,
  \`keep_unlabelled_codes\`, \`rejoin_split_records\`,
  \`column_encoding\`, \`text_missing_codes\`,
  \`labels_as_description\`, \`sentinel_labels\`. The
  \`force_character\`/\`force_integer\`/\`force_bigint\` fields take
  character vectors of variable names and override the DuckDB storage
  type (VARCHAR / INTEGER / BIGINT) so geographic codes keep leading
  zeros and large IDs are not lost; a variable may appear in at most one
  \`force\_\*\` set. \`rename_regex\` takes \`c(pattern =
  "replacement")\` and rewrites many column names at once
  (\[base::sub()\] semantics), for releases whose data file decorates
  the documented names wholesale; a rewrite is applied only where it
  lands on a name the metadata declares and the current name is not
  itself declared, so it can never collide with a correctly-named
  column. \`missing_codes\` takes \`list(VAR = c(codes))\` and blanks
  those discrete values, for variables whose sentinels do not form one
  contiguous range (and which a single \`missing_low\`/\`missing_high\`
  pair therefore cannot express); an empty vector keeps every value of
  the variable. \`fix_mojibake = TRUE\` repairs double-encoded UTF-8
  text in the character columns of the data. \`removed_records =
  list(var = , values = )\` moves the records whose raw value of \`var\`
  is one of \`values\` to the \`"removed"\` sidecar (see
  \[pumf_sidecar()\]). \`keep_unlabelled_codes\` (\`TRUE\` or a
  character vector of variables) keeps data values without a value label
  as a level named by the code instead of turning them into \`NA\`.
  \`rejoin_split_records = TRUE\` repairs a CSV in which a line break
  inside a field has split records over two lines; \`column_encoding =
  list(CP850 = c(...))\` decodes the named columns with a code page
  other than \`data_encoding\`; \`text_missing_codes\` (numeric codes,
  as strings) blanks those codes where they occur in text columns and
  records them in the \`"sentinels"\` sidecar under the labels
  \`sentinel_labels\` gives them; \`labels_as_description = TRUE\` keeps
  a source's sentence-long variable labels as the
  \`description_en\`/\`description_fr\` columns of the metadata and
  takes the short labels from \`labels_supplement\` (the CCRI census
  samples).

- bundled_eng_sps, bundle_source, bundle_sps_mask, doc_mask:

  Advanced bundled-archive and documentation options.

- download_format:

  Format bundle to download when Statistics Canada offers the same
  edition in several (\`"CSV"\`, \`"SAS"\`, \`"TXT"\`, ...). By default
  the preferred format wins; set this when only one bundle carries the
  command files the metadata parsers need (e.g. the Canadian Health
  Survey on Seniors, whose CSV zip ships the data alone).

- csv_reader:

  \`"duckdb"\` reads a CSV data file with DuckDB's own reader instead of
  \`readr\` (the default, \`"readr"\`), so that the records never pass
  through R. Meant for files too large to hold in memory as character
  columns; needs UTF-8 or Latin-1 data and no bootstrap-weight file to
  join.

- borealis:

  A Borealis Dataverse source for the data: a DOI string
  (\`"doi:10.5683/SP3/XXXXXX"\`) or \`list(doi = , files = )\`, where
  the optional \`files\` (file ids or names from
  \[list_borealis_pumf_files()\]) overrides canpumf's automatic choice
  of data and command files. A registry \`borealis\` source is used only
  when Statistics Canada has no download for the version; pass
  \`get_pumf(..., borealis =)\` to force it.

- provenance:

  A named list stating or correcting the provenance the build records in
  the database (see the \`"provenance"\` sidecar in \[pumf_sidecar()\]):
  \`source\`, \`source_url\`, \`source_doi\`, \`source_title\`,
  \`downloaded\`, \`licence\`, \`licence_url\`, \`citation\`, \`note\`,
  each a single string. Meant for data deposited in the cache by hand,
  which has no download manifest, and for a licence or title the
  automatic record gets wrong. The same fields can be given in a file
  \`pumf_provenance.csv\` (columns \`field\`, \`value\`) placed beside
  the raw data in the version directory, which wins over this list; both
  win over what the download recorded. The stamp names the fields set
  this way in \`user_fields\`. A built database is not updated in place:
  rebuild it with \`get_pumf(..., refresh = TRUE)\` to apply a change.

- ...:

  Reserved; passing any unrecognised field name raises an error.

## Value

A classed \`"pumf_registry_entry"\` list containing only the supplied
fields.

## Details

Only the arguments you actually supply are recorded; unspecified fields
fall back to the built-in entry (when overriding a known survey) or to
the pipeline defaults (for a new survey). This makes the result a
\*patch\* rather than a full replacement. Use \[pumf_registry()\] to
inspect an existing entry as a starting template.

The custom registry covers parsing and building configuration, plus an
optional Borealis source (\`borealis\`); it does not provide a StatCan
download URL. For a survey not in \[list_pumf_catalogue()\], either
point \`borealis\` at the dataset on Borealis, or deposit the raw zip
(or extracted files) under \`\<cache_path\>/\<series\>/\<version\>/\`
first, then call \`get_pumf(series, version, registry = ...)\`.

## See also

\[pumf_registry()\], \[get_pumf()\]

## Examples

``` r
if (FALSE) { # \dontrun{
# New CSV survey not yet in the registry (raw files already in the cache):
entry <- pumf_registry_entry(
  file_mask   = "DATA\\.csv",
  data_fixups = list(force_numeric = "WEIGHT"))
get_pumf("NEWSURVEY", "2025", registry = entry)
} # }
```
