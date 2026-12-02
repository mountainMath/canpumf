# Sidecar tables of a PUMF: sentinel codes, removed records, provenance

Besides the survey table that \[get_pumf()\] returns, a database holds
tables that belong to it: record-level tables linked by the permanent
\`pumf_row_id\` column (the record's 1-based position in the data file),
and the table's own provenance. \`pumf_sidecar(tbl)\` says which ones a
table has, and \`pumf_sidecar(tbl, sidecar)\` returns one of them as a
lazy tbl, or the survey table combined with it. (Bootstrap weights are
kept apart: see \[add_bootstrap_weights()\] and \[bsw_info()\].)

## Usage

``` r
pumf_sidecar(tbl, sidecar = NULL, join = FALSE)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\].

- sidecar:

  The sidecar's name: \`"sentinels"\`, \`"removed"\` or
  \`"provenance"\`. \`NULL\` (the default) lists the sidecars the table
  has instead.

- join:

  If \`TRUE\`, return \`tbl\` combined with the sidecar instead of the
  sidecar: for \`"sentinels"\` a left join on \`pumf_row_id\` with the
  sentinel columns suffixed \`\_sentinel\` (\`INCTAX_sentinel\`), for
  \`"removed"\` the union of the two. Apply it before
  \[label_pumf_columns()\], and for \`"removed"\` before any verb that
  changes the columns.

## Value

With a \`sidecar\` name: a lazy \`dplyr::tbl()\` on the same connection
as \`tbl\`. An error is raised when the table has no such sidecar; for
\`"sentinels"\` that means it was built by canpumf before 0.7.0 and
needs \`refresh = TRUE\`.

With \`sidecar = NULL\`: a tibble with one row per sidecar the table has
and the columns \`sidecar\` (the name to pass as \`sidecar\`), \`table\`
(the DuckDB table), \`kind\` (\`"values"\`: columns annotating the
survey table's records; \`"records"\`: records left out of it;
\`"info"\`: rows describing the table), \`n_rows\` and \`description\`.

## Sidecars

- \`"sentinels"\`:

  Statistics Canada codes "not applicable", "not available", "not
  stated" and similar non-responses in numeric variables as sentinel
  values (Census income \`9999999\` / \`8888888\`, GSS \`996\`-\`999\`,
  ...). \[get_pumf()\] converts them to \`NA\` so that sums and means
  are right, which loses the distinction between the reasons. The
  sidecar keeps it: one row per record in which at least one value was a
  sentinel, and one column per variable in which a sentinel occurred,
  named as in the survey table. A cell holds the sentinel's label
  (\`"Not applicable"\`; the code's digits where nothing labels it)
  where the survey table has \`NA\` for that reason, and \`NA\` where it
  has a value. With \`join = TRUE\` the columns are left-joined onto
  \`tbl\` as \`\<VAR\>\_sentinel\`. It covers the sentinel rules Stage 3
  applies: declared \`MISSING VALUES\` ranges, labelled missing codes,
  and the registry's \`na_values\` / \`missing_codes\` fixups (see
  \`vignette("pipeline")\`). Values the data file could not parse as
  numbers, and unlabelled values of a categorical variable, are not
  sentinels and are not recorded. Every table built by canpumf 0.7.0 or
  later has this sidecar.

- \`"removed"\`:

  Records the producer of the file flags as not belonging to the data.
  The 1881 census of The Canadian Peoples project (\`"TCP"\`,
  \`"1881"\`) marks 1,137 rows that were crossed out on the census page,
  are duplicates or blank, or do not refer to a person (\`remove_TCP =
  1\`, the reason in \`remove_why_TCP\`). \[get_pumf()\] leaves such
  records out of the survey table, so that counts are right without a
  filter; the sidecar holds them with the survey table's columns, labels
  and types. Their \`pumf_row_id\` values are the gaps in the survey
  table's. With \`join = TRUE\` they are appended to \`tbl\` (\`UNION
  ALL\`), which gives the file as published. Only datasets whose
  registry entry declares \`removed_records\` have this sidecar (see
  \[pumf_registry_entry()\]).

- \`"provenance"\`:

  One row describing the table itself, from the build stamp the build
  writes into the database (table \`pumf_build_info\`): the canpumf and
  duckdb versions that built it and when (\`built\`, UTC); the survey
  (\`series\`, \`version\`, \`lang\`, \`module\`); where the data came
  from (\`source\`: \`"statcan"\`, \`"borealis"\` or \`"deposit"\` for a
  file placed in the cache by hand; \`source_url\`, \`source_doi\`,
  \`source_title\`, \`downloaded\`); the data file read (\`data_file\`);
  the licence the data are distributed under (\`licence\`,
  \`licence_url\`: the Statistics Canada Open Licence, or the licence a
  Borealis dataset declares); a \`citation\` and a \`note\`; the names
  of the registry data fixups that applied (\`fixups\`); and
  \`user_fields\`, the fields that were stated by hand. Any of the
  provenance fields (\`source\` through \`note\`) can be set or
  corrected in a file \`pumf_provenance.csv\` (columns \`field\`,
  \`value\`) placed beside the raw data in the version directory, or in
  the registry entry's \`provenance\` list (see
  \[pumf_registry_entry()\]); the file wins, and both win over what the
  download recorded. That is how a dataset deposited in the cache by
  hand gets its source, licence and citation. The file is read when the
  database is built, so a change needs \`get_pumf(..., refresh =
  TRUE)\`; \`redownload = TRUE\` deletes it with the version directory.
  The sidecar cannot be joined. Every table built by canpumf 0.7.0 or
  later has it; a table built earlier has no stamp.

Sidecars are not available for the longitudinal series (\`"LFS"\`,
\`"LFS_HIST"\`), whose shared databases are appended month by month:
\`pumf_sidecar(tbl)\` returns no rows for them.

## Self-describing databases

A DuckDB file built by canpumf 0.7.0 or later carries everything needed
to read it without the package or the cached \`metadata/\` directory:
the \`pumf_build_info\` stamp above, the bilingual dictionary of every
table (\[pumf_dictionary()\] reads it from the table
\`pumf_dictionary\`) and, as DuckDB comments, the variable label of
every column and a one-line description of every table
(\`duckdb_columns()\`, \`duckdb_tables()\`). \[label_pumf_columns()\],
\[pumf_dictionary()\] and this function therefore also work on a tbl
opened on the file with \[DBI::dbConnect()\] directly.

## Examples

``` r
if (FALSE) { # \dontrun{
census <- get_pumf("Census", "2011 (individuals)")
pumf_sidecar(census)

# how many NA incomes are "Not available" vs "Not applicable"?
pumf_sidecar(census, "sentinels") |> dplyr::count(TOTINC) |> dplyr::collect()

# keep the reason next to the value
census |>
  pumf_sidecar("sentinels", join = TRUE) |>
  dplyr::filter(is.na(TOTINC)) |>
  dplyr::count(TOTINC_sentinel)

# the records the 1881 census file flags for removal, by reason
tcp <- get_pumf("TCP", "1881")
pumf_sidecar(tcp, "removed") |> dplyr::count(REMOVE_WHY_TCP)

# where the data came from, and under which licence
pumf_sidecar(tcp, "provenance") |> dplyr::collect() |> t()
} # }
```
