# Collect a PUMF table with its variable labels

Loads a lazy table from \[get_pumf()\] into memory, like
\`dplyr::collect()\`, and attaches the survey's variable labels to the
result. By default the column names stay as coded (\`PROV\`,
\`PUMFID\`), so code written against the metadata keeps working, and
each column carries its label (\`"Province"\`) as its \`label\`
attribute, the convention of haven, labelled, and the RStudio data
viewer: \`attr(df\$PROV, "label")\`, \`labelled::var_label(df)\` and
\`labelled::look_for(df)\` read it, and gt, gtsummary and ggplot helpers
use it for headings and axis titles. Where the metadata has a longer
description of a variable (the \`description_en\`/\`description_fr\`
columns of \`variables.csv\`), it is attached as the \`description\`
attribute.

## Usage

``` r
collect_pumf(tbl, labels = c("attribute", "name", "none"), close = FALSE, ...)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\], after any dplyr
  verbs.

- labels:

  How to attach the variable labels: \`"attribute"\` (default) sets each
  column's \`label\` attribute and keeps the coded names; \`"name"\`
  renames the columns to their labels, as \[label_pumf_columns()\] does;
  \`"none"\` collects without labels (the provenance attribute is still
  set).

- close:

  If \`TRUE\`, the DuckDB connection behind \`tbl\` is closed with
  \[close_pumf()\] after collecting. Every tbl and module opened from
  the same \[get_pumf()\] call shares that connection, so only do this
  when the collected frame is all you need from it.

- ...:

  Passed on to \`dplyr::collect()\` (\`n = \` to collect the first rows
  only).

## Value

A tibble. With \`labels = "attribute"\`, each column that is a survey
variable has a \`label\` attribute (and a \`description\` attribute
where the metadata has one); the tibble has a \`pumf_provenance\`
attribute.

## Details

The data frame also carries the table's provenance (series, version,
language, module, cache path) in its \`pumf_provenance\` attribute, so
\[pumf_dictionary()\], \[pumf_translate()\] and \[label_pumf_columns()\]
work on it after the connection is closed. Column attributes survive
\`filter()\`, \`select()\`, \`arrange()\`, \`mutate()\` and joins on the
left table, and arithmetic on a column carries them along as in base R;
a column \`summarise()\` computes starts without one, as with any
labelled data. \`r2parquet::data_to_parquet()\` writes the \`label\`
attributes into the parquet column metadata.

## See also

\[label_pumf_columns()\] to rename a lazy table instead,
\[pumf_dictionary()\] for the full dictionary, \[pumf_translate()\] to
switch the labels to the other language.

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  df <- sfs |>
    dplyr::select(PREGION, PWEIGHT, PWNETWPG) |>
    collect_pumf(close = TRUE)
  attr(df$PWNETWPG, "label")
  sapply(df, attr, "label")
  pumf_dictionary(df, what = "variables")   # from the provenance attribute
}
#> duckdb is storing downloaded extensions and secrets under ~/.duckdb:
#> ℹ /Users/jens/.duckdb
#> This persists across sessions and is shared with the DuckDB CLI and other clients.
#> ℹ Run duckdb(shared_home = FALSE) to use a temporary directory instead.
#> ℹ See ?duckdb_storage for details and alternatives.
#> # A tibble: 100 × 7
#>    name     val   label_en     label_fr description_en description_fr applied_as
#>    <chr>    <chr> <chr>        <chr>    <chr>          <chr>          <chr>     
#>  1 PEFAMID  NA    Family unit… Unité f… NA             NA             NA        
#>  2 PWEIGHT  NA    Survey weig… Poids d… NA             NA             NA        
#>  3 PAGEMIEG NA    Age of the … Age du … NA             NA             NA        
#>  4 PAS1MRAG NA    Amount borr… Montant… NA             NA             NA        
#>  5 PAS1MRG1 NA    Refinancing… Refinan… NA             NA             NA        
#>  6 PAS1MRG2 NA    Other reaso… Autres … NA             NA             NA        
#>  7 PASR1MFA NA    Amount of a… Montant… NA             NA             NA        
#>  8 PASR1MR  NA    Mortgage re… Hypothè… NA             NA             NA        
#>  9 PASRBUYG NA    Year proper… L'année… NA             NA             NA        
#> 10 PASRCNMG NA    Number of '… Nombre … NA             NA             NA        
#> # ℹ 90 more rows
# }
```
