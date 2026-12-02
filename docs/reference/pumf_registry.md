# Inspect the registry configuration

With a \`series\` and \`version\`, returns the resolved configuration
entry for that pair: the built-in registry entry when one exists,
otherwise an all-default entry. Useful for understanding the parsing
strategy and overrides applied to a survey, and as a template for
\[pumf_registry_entry()\]. Without a \`version\`, returns an overview of
the built-in registry entries instead, of every series or of the one
named.

## Usage

``` r
pumf_registry(series = NULL, version = NULL)
```

## Arguments

- series:

  Survey series acronym, e.g. \`"SFS"\`. \`NULL\` (default) with no
  \`version\` gives the overview of every registered series.

- version:

  Version string, e.g. \`"2019"\`. \`NULL\` (default) gives the overview
  of the registered versions of \`series\`.

## Value

With a \`version\`: a classed \`"pumf_registry_entry"\` list of all
configuration fields. Without: a tibble with one row per registered
\`(series, version)\` and columns summarising the key configuration:
\`file_mask\`, \`layout_mask\`, \`bsw_join_key\`, and \`data_fixups\`
(comma-separated fixup types present).

## See also

\[pumf_registry_entry()\], \[get_pumf()\]

## Examples

``` r
pumf_registry("SFS", "2019")
#> <pumf_registry_entry> SFS 2019
#>   layout_mask:       EFAM_PUMF
#>   bsw_mask:          bsweights
#>   bsw_file_mask:     BSWEIGHTS_PUMF\.txt
#>   bsw_join_key:      PEFAMID
#>   bsw_drop_cols:     PWEIGHT
#>   file_mask:         EFAM_PUMF\.txt
#>   data_encoding:     CP1252
#>   metadata_encoding: CP1252
pumf_registry("GSS")   # every registered GSS cycle
#> # A tibble: 21 × 6
#>    series version         file_mask         layout_mask bsw_join_key data_fixups
#>    <chr>  <chr>           <chr>             <chr>       <chr>        <chr>      
#>  1 GSS    Cycle 11 (1996) "c11mice\\.dat"   NA          NA           NA         
#>  2 GSS    Cycle 21 (2007) "C21PUMFM\\.DAT"  NA          NA           force_nume…
#>  3 GSS    Cycle 26 (2012) "GSS26PUMFM\\.DA… NA          NA           force_nume…
#>  4 GSS    Cycle 32 (2018) "C32PUMFM\\.txt"  NA          NA           force_nume…
#>  5 GSS    Cycle 34 (2019) "GSS34PUMFM\\.tx… GSS34PUMFM  NA           force_nume…
#>  6 GSS    Cycle 28 (2014) "GSS28PUMFM\\.tx… GSS28PUMFM  NA           force_nume…
#>  7 GSS    Cycle 13 (1999) "C13MICM\\.DAT"   c13micm     NA           force_nume…
#>  8 GSS    Cycle 8 (1993)  "C8MICRO\\.DAT"   NA          NA           force_nume…
#>  9 GSS    Cycle 31 (2017) "GSS31PUMF\\.txt" NA          NA           force_nume…
#> 10 GSS    Cycle 25 (2011) "C25PUMF\\.DAT"   NA          NA           force_nume…
#> # ℹ 11 more rows
pumf_registry()        # the whole registry
#> # A tibble: 108 × 6
#>    series version file_mask         layout_mask    bsw_join_key data_fixups  
#>    <chr>  <chr>   <chr>             <chr>          <chr>        <chr>        
#>  1 SFS    2023    "EFAM_PUMF\\.txt" EFAM_PUMF_[^R] PEFAMID      NA           
#>  2 SFS    2019    "EFAM_PUMF\\.txt" EFAM_PUMF      PEFAMID      NA           
#>  3 SFS    2016    "EFAM_PUMF\\.txt" EFAM_PUMF      PEFAMID      NA           
#>  4 SFS    2012     NA               NA             NA           NA           
#>  5 SFS    2005    "ec2005ef\\.txt"  NA             NA           force_numeric
#>  6 SFS    1999    "ec1999ef\\.sdf"  NA             NA           NA           
#>  7 CIS    2022    "PUMF\\.txt"      NA             NA           NA           
#>  8 CIS    2021    "PUMF\\.txt"      NA             NA           NA           
#>  9 CIS    2020    "PUMF\\.txt"      NA             NA           NA           
#> 10 CIS    2019    "PUMF\\.txt"      NA             NA           NA           
#> # ℹ 98 more rows
```
