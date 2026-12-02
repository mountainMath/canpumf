# Remove a PUMF version, or one of its languages, from the local cache

Deletes the DuckDB table (and optionally the raw zip and extracted
files) for one cached PUMF version, or with \`lang\` only the tables of
one language.

## Usage

``` r
remove_pumf_cache(
  series,
  version,
  keep_raw = TRUE,
  cache_path = getOption("canpumf.cache_path", tempdir()),
  lang = NULL
)
```

## Arguments

- series:

  Survey series acronym, e.g. \`"SFS"\` or \`"LFS"\`.

- version:

  Version string, e.g. \`"2019"\` or \`"2023-06"\`.

- keep_raw:

  If \`TRUE\` (default), keep the raw zip and extracted data so
  \[get_pumf()\] can rebuild without re-downloading. If \`FALSE\`,
  delete everything including raw files.

- cache_path:

  Root cache directory. Defaults to \`getOption("canpumf.cache_path",
  tempdir())\`.

- lang:

  \`NULL\` (default) removes the version. \`"eng"\` or \`"fra"\` removes
  only that language's tables from the DuckDB and compacts the file.

## Value

Invisibly \`NULL\`.

## Details

With the default \`keep_raw = TRUE\`, only the DuckDB and parsed
\`metadata/\` are removed; the raw zip and extracted data are left
intact so that \[get_pumf()\] can rebuild without re-downloading. Set
\`keep_raw = FALSE\` to delete everything, freeing the full disk space.

A survey built in both languages holds an \`eng\` and a \`fra\` table
(each with its sentinel companion) in one DuckDB file. \`lang = "fra"\`
drops the French tables and keeps everything else: the English tables,
the shared bootstrap-weight tables, the metadata and the raw files.
DuckDB does not return the space of a dropped table to the file system
on its own, so the database is then compacted by copying it to a fresh
file, which takes about as long as reading the remaining tables once.
When no table remains, the file is deleted instead. The database must
not be open: close tbls with \[close_pumf()\] first. \`keep_raw\` is
ignored with \`lang\`, and the longitudinal series (\`"LFS"\`,
\`"LFS_HIST"\`) do not support it.

For LFS surveys the DuckDB is shared across all versions. Removing one
version deletes only that version's rows from the shared \`LFS.duckdb\`;
if it was the last loaded version the shared database file is also
deleted.

## See also

\[list_pumf_cache()\], \[get_pumf()\]

## Examples

``` r
# \donttest{
# Drop the French tables of a bilingual build and shrink the file:
fra <- get_pumf("SFS", "2019", lang = "fra")   # NULL if StatCan is unreachable
if (!is.null(fra)) {
  close_pumf(fra)
  remove_pumf_cache("SFS", "2019", lang = "fra")
}
#> Removed the 'fra' table of SFS 2019 and compacted SFS_2019.duckdb: 104 MB to 46 MB.

# Remove only DuckDB and metadata, keep raw files for quick rebuild:
remove_pumf_cache("SFS", "2019")
#> Removed DuckDB and metadata for SFS 2019. Raw files kept; use get_pumf() to rebuild.

# Remove everything including raw files:
remove_pumf_cache("SFS", "2019", keep_raw = FALSE)
#> Removed all cached data for SFS 2019.
# }
```
