# Remove bootstrap weight tables from a PUMF DuckDB database

Drops the bootstrap weight table(s) created by
\[add_bootstrap_weights()\]. The temporary tables of a read-only
connection are always dropped. Weights stored in the DuckDB file are
dropped only through a write connection (\`get_pumf(..., read_only =
FALSE)\`); on a read-only connection they are left in place and the
function says so.

## Usage

``` r
remove_bootstrap_weights(tbl, weight_col = NULL)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\] or by
  \[add_bootstrap_weights()\].

- weight_col:

  Name of the weight column whose BSW table should be removed (e.g.
  \`"PWEIGHT"\`). If \`NULL\` (default), \*\*all\*\* bootstrap weight
  tables are removed.

## Value

A lazy \`dplyr::tbl()\` of the survey table (without BSW columns) on the
connection of \`tbl\`.

## Details

Like \[add_bootstrap_weights()\], the function works on the connection
of \`tbl\` and never closes it. Tables that \[add_bootstrap_weights()\]
returned for the removed weights can no longer be queried.

## See also

\[add_bootstrap_weights()\], \[bsw_info()\], \[get_pumf()\]

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  sfs_bsw <- add_bootstrap_weights(sfs, weight_col = "PWEIGHT", seed = 1L)
  # Remove only the PWEIGHT BSW table
  sfs <- remove_bootstrap_weights(sfs_bsw, weight_col = "PWEIGHT")
  close_pumf(sfs)
}
#> Generating 500 CPBSW replicates for 10422 observations...
#>   Replicate 50 / 500 ...
#>   Replicate 100 / 500 ...
#>   Replicate 150 / 500 ...
#>   Replicate 200 / 500 ...
#>   Replicate 250 / 500 ...
#>   Replicate 300 / 500 ...
#>   Replicate 350 / 500 ...
#>   Replicate 400 / 500 ...
#>   Replicate 450 / 500 ...
#>   Replicate 500 / 500 ...
#> The bootstrap weights are in a temporary table: 'tbl' is on a read-only connection, so they last until it is closed.
#> Open the table with get_pumf(..., read_only = FALSE) to store them in the database.
#> Dropping temporary bootstrap weight table 'tmp_pumf_bsw_pweight'...
# }
```
