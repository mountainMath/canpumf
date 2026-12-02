# Rename PUMF table columns to human-readable variable labels

Takes a lazy \`dplyr::tbl()\` returned by \[get_pumf()\] and returns the
same lazy table with column names replaced by the variable labels from
the survey metadata (e.g. \`PHHSIZE\` becomes \`"Household size"\`).
Duplicate labels are disambiguated by appending \` (VAR_NAME)\`. A data
frame returned by \[collect_pumf()\] is renamed the same way.

## Usage

``` r
label_pumf_columns(tbl)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\], or a data frame
  returned by \[collect_pumf()\].

## Value

\`tbl\` with column names replaced by human-readable variable labels.
Columns with no metadata label are left unchanged.

## Details

Renaming makes a table readable but trades away the coded names that
analysis code and the metadata use. \[collect_pumf()\] keeps the names
and attaches each label as the column's \`label\` attribute instead.

The \`tbl\` must have been produced by \[get_pumf()\]; the function
reads survey provenance (series, version, cache path, language) from the
underlying DuckDB connection, or from the \`pumf_provenance\` attribute
of a \[collect_pumf()\] data frame. Use \`pumf_dictionary(tbl, what =
"variables")\` to inspect the name-to-label mapping without renaming.

## See also

\[collect_pumf()\], \[pumf_dictionary()\], \[get_pumf()\]

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  sfs_labeled <- label_pumf_columns(sfs)
  colnames(sfs_labeled)
  close_pumf(sfs_labeled)
}
# }
```
