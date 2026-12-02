# Inspect the cross-check against the PDF data dictionary

Statistics Canada's PUMF command files routinely ship truncated value
and variable labels – hard cuts at 60 characters, dropped leading text,
dropped interior text. The damage is upstream of the command files (SAS,
SPSS and Stata carry byte-identical text), but the same survey's user
guide contains a data dictionary with the full label text.

## Usage

``` r
pumf_pdf_crosscheck(tbl, report = c("repairs", "validation"), action = NULL)
```

## Arguments

- tbl:

  A lazy \`dplyr::tbl()\` returned by \[get_pumf()\].

- report:

  \`"repairs"\` (default) for the ledger of label repairs and
  divergences, \`"validation"\` for the frequency validation.

- action:

  For \`report = "repairs"\`, an optional filter on \`action\`, e.g.
  \`"repaired"\` or \`c("repaired", "filled")\`.

## Value

For \`report = "repairs"\`: a tibble with columns \`kind\`
(\`"variable"\`/\`"code"\`), \`name\`, \`val\`, \`lang\`,
\`label_command_file\`, \`label_pdf\`, \`action\`, \`reason\` and
\`validation\`.

For \`report = "validation"\`: a tibble with columns \`block\` (the
guide block the check ran on), \`name\`, \`status\`, \`n_codes\`,
\`n_matched\` and \`note\`.

Zero rows when the survey ships no parseable PDF dictionary (or, for the
repairs, nothing diverged).

## Details

For surveys that ship such a guide, \`canpumf\` parses it during
metadata preparation, validates it against the microdata using the
per-code frequencies the guide prints, and then repairs labels the guide
demonstrably extends. \`pumf_pdf_crosscheck()\` returns one of the two
reports of that cross-check: the ledger of label repairs (\`report =
"repairs"\`), or the frequency validation that decides which of the
guide's labels may be trusted (\`report = "validation"\`).

## Label repairs (\`report = "repairs"\`)

Every divergence between the command file and the guide, whether or not
it was acted on. \`action\` is one of:

- \`repaired\`:

  The command-file label was replaced, because the guide's text extends
  it \*and\* the command-file label carries a damage signature: either
  it sits at the width the command file's labels were hard-cut to, or it
  is what a dropped prefix leaves behind (a strict suffix of the guide's
  text). A guide that merely words a label differently is \`flagged\`
  instead, as is one whose extra text is an annotation prepended to a
  label the command file has in full – recognised by the \`Key: value\`
  shape of the dropped text, which running prose lost to truncation does
  not have.

- \`filled\`:

  The command file had no label at all; the guide supplied one.

- \`flagged\`:

  Recorded but not acted on – the two simply differ, or the variable's
  frequencies contradicted the data file, or the guide documents a code
  the command file never declared. Read \`reason\` for which.

The \`validation\` column carries the variable's frequency-check status
(next section), so a repair corroborated against the microdata can be
told apart from one the check simply could not reach.

## Frequency validation (\`report = "validation"\`)

Per variable, whether the frequencies printed in the guide reconcile
against a tabulation of the actual data file. \`status\` is one of:

- \`validated\`:

  Every documented code's count matches the data exactly, and the data
  holds no undocumented values.

- \`continuous\`:

  The documented sentinel codes match and the remaining values are
  accounted for by the guide's \`lo : hi\` range row – a continuous
  variable, correctly parsed.

- \`mismatch\`:

  Counts disagree; nothing from the guide is used for this variable.

- \`unchecked\`:

  The check could not be run: no data file, no overlapping codes, or –
  common for a multi-module survey – the variable belongs to a sibling
  module and is absent from this one's data file. Also used when the
  guide's field positions reproduce the command file's layout but none
  of its counts reproduce the data (note \`"guide frequencies use a
  different population"\`): the guide is the right document, its tables
  were simply tabulated on another base, so the counts are treated as
  absent rather than as evidence against the parse.

A guide corroborated by \*neither\* channel – neither its counts nor its
field positions – is rejected as the wrong document. Its validation
table is still returned (it is the evidence for that decision), but the
repair ledger is empty and no label from it is used.

## See also

\[pumf_dictionary()\], \[open_pumf_documentation()\]

## Examples

``` r
# \donttest{
gss <- get_pumf("GSS", "Cycle 16 (2002)")
if (!is.null(gss)) {
  pumf_pdf_crosscheck(gss, action = "repaired")
  table(pumf_pdf_crosscheck(gss, "validation")$status)
  close_pumf(gss)
}
# }
```
