# Summarise the bootstrap weights of a PUMF table

Lists the bootstrap weights available for a PUMF lazy table, one row per
set of replicates, and says for each where it comes from:

- \`source = "survey"\`: replicate weights that came with the survey.
  They are columns of the survey table itself and are always part of the
  table \[get_pumf()\] returns.

- \`source = "generated"\`: weights made by \[add_bootstrap_weights()\],
  which are kept in a table of their own: stored in the DuckDB file, or
  temporary on this connection.

Returns an empty tibble (invisibly) when there are none.

## Usage

``` r
bsw_info(tbl)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\] or by
  \[add_bootstrap_weights()\].

## Value

A tibble with one row per set of replicate weights and the columns:

- \`source\`:

  \`"survey"\` for replicate weights that came with the survey,
  \`"generated"\` for weights made by \[add_bootstrap_weights()\].

- \`weight_col\`:

  The weight column the generated weights were built from (matched back
  to the case used in the survey table). \`NA\` for the survey's own
  replicates: the survey's documentation says which weight they belong
  to.

- \`prefix\`:

  Common prefix of the replicate columns, which are named prefix plus
  number (\`"BSW"\` for \`BSW1\`, ..., \`BSW1000\`; \`"WTBS\_"\` for
  \`WTBS_001\`, ..., \`WTBS_500\`).

- \`bsw_table\`:

  Name of the DuckDB table holding the replicate columns: the survey
  table for \`source = "survey"\`, the weights table for \`source =
  "generated"\`.

- \`temporary\`:

  \`TRUE\` for a temporary table, which belongs to this connection and
  is gone when it is closed; \`FALSE\` for weights stored in the
  database.

- \`n_replicates\`:

  Number of bootstrap replicate columns.

- \`size_mb\`:

  Size of the weights in megabytes before compression (rows times
  replicates times 8 bytes). Stored weights take less on disk.

## Details

The survey's own replicate weights are recognised by their column names
and variable labels: a family of numeric columns numbered from 1 without
gaps (\`BSW1\`, ..., \`BSW1000\`) that the survey's metadata labels as
bootstrap or replicate weights, or does not describe at all. The
survey's documentation has the last word on what they are and which
weight they belong to. They are not reported for the longitudinal series
(LFS), which ship none.

## See also

\[add_bootstrap_weights()\], \[remove_bootstrap_weights()\]

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  bsw_info(sfs)   # the replicate weights SFS 2019 ships with
  sfs_bsw <- add_bootstrap_weights(sfs, weight_col = "PWEIGHT",
                                   n_replicates = 50L, seed = 1L)
  bsw_info(sfs_bsw)
  close_pumf(sfs)
}
#> Generating 50 CPBSW replicates for 10422 observations...
#>   Replicate 5 / 50 ...
#>   Replicate 10 / 50 ...
#>   Replicate 15 / 50 ...
#>   Replicate 20 / 50 ...
#>   Replicate 25 / 50 ...
#>   Replicate 30 / 50 ...
#>   Replicate 35 / 50 ...
#>   Replicate 40 / 50 ...
#>   Replicate 45 / 50 ...
#>   Replicate 50 / 50 ...
#> The bootstrap weights are in a temporary table: 'tbl' is on a read-only connection, so they last until it is closed.
#> Open the table with get_pumf(..., read_only = FALSE) to store them in the database.
# }
```
