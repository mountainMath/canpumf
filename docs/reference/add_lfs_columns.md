# Add derived columns to an LFS table

Adds columns the Labour Force Survey PUMF does not ship but most
analyses of it need. Works on both unlabelled tables and labelled tables
produced by \[label_pumf_columns()\], where the new columns get their
labels as names.

## Usage

``` r
add_lfs_columns(tbl, columns = c("SURVDATE", "GENDER_SEX"))
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\] for an LFS survey,
  optionally passed through \[label_pumf_columns()\].

- columns:

  The columns to add: one or both of \`"SURVDATE"\` and \`"GENDER_SEX"\`
  (default both).

## Value

The same lazy table with the new columns.

## Details

- \`"SURVDATE"\`:

  A date column set to the first day of the survey month, inserted after
  the survey month column. Built from \`SURVYEAR\` / \`SURVMNTH\`
  (labelled: \`"Survey year"\` / \`"Survey month"\`, output named
  \`"Survey date"\`).

- \`"GENDER_SEX"\`:

  LFS introduced \`GENDER\` (\`"Men+"\` / \`"Women+"\` / \`"Non-binary
  persons"\`) to replace the binary \`SEX\` variable (\`"Male"\` /
  \`"Female"\`) starting in 2020; in any given row exactly one of the
  two columns is non-\`NA\`. \`GENDER_SEX\` coalesces them into one
  harmonised column, recoding \`SEX\` to the \`GENDER\` scale
  (\`"Male"\` \\\rightarrow\\ \`"Men+"\`, \`"Female"\` \\\rightarrow\\
  \`"Women+"\`), so the result is consistent across all LFS vintages. It
  is inserted after \`GENDER\` when present, after \`SEX\` otherwise
  (labelled: \`"Gender of respondent"\` / \`"Sex of respondent"\`,
  output named \`"Gender/sex of respondent"\`).

## See also

\[get_pumf()\], \[label_pumf_columns()\]

## Examples

``` r
# \donttest{
# NULL if StatCan is unreachable
lfs <- tryCatch(get_pumf("LFS", "2023"), error = function(e) NULL)
if (!is.null(lfs)) {
  # Unlabelled
  lfs |> add_lfs_columns("SURVDATE") |>
    dplyr::select(SURVYEAR, SURVMNTH, SURVDATE) |>
    dplyr::distinct() |> dplyr::collect()
  lfs |> add_lfs_columns("GENDER_SEX") |>
    dplyr::count(GENDER, GENDER_SEX) |> dplyr::collect()

  # Labelled
  lfs |> label_pumf_columns() |> add_lfs_columns() |>
    dplyr::select(`Survey year`, `Survey month`, `Survey date`,
                  `Gender/sex of respondent`) |>
    dplyr::distinct() |> dplyr::collect()

  close_pumf(lfs)
}
# }
```
