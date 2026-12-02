# Parse a JSON value-label dictionary into canonical metadata

The Canadian Peoples (TCP) historical census files on Borealis document
their coded fields in one JSON object per release
(`<year>_value_labels.json`): each member is a variable, holding an
object that maps code strings to English labels. The file names only the
coded variables and carries no variable labels, types or French text, so
the variable list is the header of the data CSV, every variable is typed
`character`, and both variable-label columns are `NA`. The registry
supplies what the file cannot (`labels_supplement`, `force_numeric`).

## Usage

``` r
parse_json_value_labels(json_path, data_path = NULL)
```

## Arguments

- json_path:

  Path to the `*_value_labels.json` file.

- data_path:

  Optional path to the data CSV whose header lists the variables.
  Without it only the coded variables are returned.

## Value

Named list with elements `variables`, `codes`, and `layout` (always
`NULL`: the data are delimited).
