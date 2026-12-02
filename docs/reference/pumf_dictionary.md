# Bilingual label dictionary of a PUMF

Returns every variable label and value label of a survey in both English
and French, as one tibble. It is the lookup \[pumf_translate()\] uses to
relabel a finished result in the other language, and it is a plain data
frame: it stays usable after \[close_pumf()\] and can be extended with
custom rows.

## Usage

``` r
pumf_dictionary(
  x,
  version = NULL,
  module = NULL,
  cache_path = getOption("canpumf.cache_path", tempdir()),
  what = c("all", "variables", "values", "topcodes")
)
```

## Arguments

- x:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\] or
  \`get_pumf("LFS_TIMELINE")\` (\[lfs_timeline\]), a data frame returned
  by \[collect_pumf()\], or a series name (\`"SFS"\`).

- version:

  The version, when \`x\` is a series name; the aliases \[get_pumf()\]
  accepts work here too (\`"2021"\` for the Census individuals file,
  \`"Cycle 31"\` or \`"2017"\` for a GSS cycle). Ignored for a tbl.

- module:

  For a multi-module survey given by name, the module whose dictionary
  to return (default: the primary module). A tbl carries its module.

- cache_path:

  Root cache directory, when \`x\` is a series name.

- what:

  Which rows to return: \`"all"\` (default), \`"variables"\` (the
  variable labels, one row per variable), \`"values"\` (the value
  labels) or \`"topcodes"\` (the labelled values the table keeps as
  numbers, sorted by variable and value; see the section below).

## Value

A tibble with columns \`name\`, \`val\`, \`label_en\`, \`label_fr\`,
\`description_en\`, \`description_fr\` and \`applied_as\`. Rows with
\`val\` \`NA\` are variable labels; the other rows are value labels. A
row with \`name\` \`NA\` is a value label that applies to every variable
(the registry's labels for Census sentinel codes). \`description_en\`
and \`description_fr\` hold, on variable rows, a longer explanation of
the variable where the source documents one beside the short label (the
CCRI census samples), \`NA\` otherwise. \`applied_as\` says, on value
rows, how the build applied the label: \`"level"\` of a factor column,
\`"value"\` kept as a number (a top code), \`"sentinel"\` blanked to
\`NA\`; \`NA\` where that was not recorded.

## Details

The dictionary is stored in the survey's DuckDB file (table
\`pumf_dictionary\`, written by the build that labelled the table, so
the two agree), and is available as soon as the survey has been built in
either language. A database built by an earlier canpumf version has no
such table; its dictionary is then read from the cached \`metadata/\`
files (\`variables.csv\`, \`codes.csv\`, plus labels the registry
supplies for sentinel codes). For the longitudinal series (\`"LFS"\`,
\`"LFS_HIST"\`) the stored dictionary merges the metadata of every
loaded version, keeping every distinct wording, since each version was
labelled from its own metadata when it was appended.

Where the source documents a label in one language only, that label is
repeated in the other column, which is what the built table shows.

## Top codes

Some count, age and amount variables carry a label on one or two of
their values only: the top code ("75 and more" on hours worked, "85
years and over" on age), sometimes a bottom code or a labelled zero
("None"). canpumf keeps such a variable numeric, so that its unlabelled
values are not lost, and drops the label from the table: a 75 is a plain
75 although it stands for 75 or more. These are the rows with
\`applied_as\` \`"value"\`, and \`what = "topcodes"\` returns just them,
so that a mean or a range can be read with the ceiling in mind. Sentinel
codes of the same variables ("Not stated", "Don't know") have
\`applied_as\` \`"sentinel"\`: they become \`NA\` in the table and are
reported, with their labels, by \[pumf_sidecar()\]. \`applied_as\` is
recorded by the build (in the database and in
\`metadata/codes_applied.csv\`); for a database built by an earlier
canpumf version it is \`NA\`, and \`what = "topcodes"\` asks for a
rebuild with \`get_pumf(..., refresh = TRUE)\`. The longitudinal series
have no such variables, and \`what = "topcodes"\` is an error for them.

## See also

\[pumf_translate()\], \[label_pumf_columns()\], \[pumf_sidecar()\]

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  d <- pumf_dictionary(sfs)
  d[d$name == "PREGION", ]
  pumf_dictionary(sfs, what = "variables")
  close_pumf(sfs)
}
gss <- get_pumf("GSS", "Cycle 17 (2003)")
if (!is.null(gss)) {
  pumf_dictionary(gss, what = "topcodes")   # WKWEHR 75 "75 and more", ...
  close_pumf(gss)
}
# }
```
