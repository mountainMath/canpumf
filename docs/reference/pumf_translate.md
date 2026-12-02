# Translate the labels of a result between English and French

Relabels a data frame produced from a \[get_pumf()\] table (after
\`dplyr::collect()\`, typically a summary table) from one language to
the other, using the survey's bilingual dictionary. Factor levels and
the values of character columns are translated, and column names that
are variable labels (from \[label_pumf_columns()\]) are translated too.
Columns that keep their coded names (\`PROV\`) are left alone.

## Usage

``` r
pumf_translate(
  x,
  to = c("fra", "eng"),
  dict = NULL,
  custom = NULL,
  warn = TRUE
)
```

## Arguments

- x:

  A data frame. Grouped tibbles keep their grouping. A lazy tbl is
  rejected: \`collect()\` it first. A frame from \[collect_pumf()\]
  needs no \`dict\`, and its \`label\` (and \`description\`) column
  attributes are translated along with the rest.

- to:

  Target language, \`"fra"\` (default) or \`"eng"\`. The source language
  is the other one.

- dict:

  The survey dictionary from \[pumf_dictionary()\], or the lazy tbl from
  \[get_pumf()\] (or data frame from \[collect_pumf()\]) the result was
  computed from (its dictionary is looked up). May be \`NULL\` when
  \`x\` is a \[collect_pumf()\] frame or \`custom\` covers every label.

- custom:

  Translations for labels the dictionary does not know. Either a named
  character vector read in the direction of the translation (\`c("Young"
  = "Jeune")\`), or a data frame with columns \`label_en\` and
  \`label_fr\` and an optional \`name\` (a coded variable name to
  restrict the entry to, \`NA\` for any column). Custom entries take
  precedence over the dictionary. They also rename a column whose name
  matches.

- warn:

  Warn about labels that were left untranslated (default \`TRUE\`).

## Value

\`x\` with translated levels, values and column names. The attribute
\`"pumf_translation"\` holds a tibble of what happened to every label:
\`column\`, \`from\`, \`to\` and \`status\` (\`"translated"\`,
\`"custom"\`, \`"ambiguous"\` when the source label has several
translations and the first was used, or \`"untranslated"\`).

## Details

The translation is keyed on the column and the label. A column is
matched to a survey variable by its coded name, by its variable label in
the source language, or, for the \`\<VAR\>\_sentinel\` columns of
\`pumf_sidecar("sentinels", join = TRUE)\`, by the variable it
annotates. Its labels are then looked up among that variable's codes.
Custom entries and the dictionary's variable-independent rows apply to
every column.

Labels the analysis introduced (\`forcats::fct_collapse()\`, a
\`case_when()\` recode) are not in the dictionary. They are kept
unchanged and reported once as a warning; supply their translations
through \`custom\`. Two source levels that translate to the same label
are merged into one level.

## See also

\[pumf_dictionary()\], \[label_pumf_columns()\]

## Examples

``` r
# \donttest{
sfs <- get_pumf("SFS", "2019")
if (!is.null(sfs)) {
  res <- sfs |>
    dplyr::count(PREGION, wt = PWEIGHT) |>
    dplyr::collect()
  pumf_translate(res, "fra", dict = sfs)

  # A recoded level the survey does not know
  levels(res$PREGION)[levels(res$PREGION) %in%
                        c("Prairie provinces", "British Columbia")] <- "West"
  pumf_translate(res, "fra", dict = sfs, custom = c(West = "Ouest"))
  close_pumf(sfs)
}
# }
```
