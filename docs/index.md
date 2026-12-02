# canpumf

The goal of **canpumf** is to facilitate ingesting, organizing, and
working with StatCan PUMF data in R.

## Installation

The **canpumf** package is available on CRAN and can be installed
directly.

``` r

install.packages("canpumf")
```

Alternatively the current development version of canpumf from
[GitHub](https://github.com/mountainMath/canpumf) with:

``` r

remotes::install_github("mountainmath/canpumf")
```

## Documentation

Please consult the [documentation and example
articles](https://mountainmath.github.io/canpumf/) for further
information.

Version 0.7.0 consolidated the exported functions: the catalogue
listings are now `list_pumf_catalogue(source)`, the LFS timeline is
`get_pumf("LFS_TIMELINE")`, and the label lookups and PDF cross-check
reports are
[`pumf_dictionary()`](https://mountainmath.github.io/canpumf/reference/pumf_dictionary.md)
and
[`pumf_pdf_crosscheck()`](https://mountainmath.github.io/canpumf/reference/pumf_pdf_crosscheck.md).
The old names still work with a deprecation warning; `NEWS.md` lists
each replacement.

StatCan publishes an [official guide to the Labour Force
Survey](https://www150.statcan.gc.ca/n1/en/catalogue/71-543-G) for
different vintages of the
[LFS](https://www23.statcan.gc.ca/imdb/p2SV.pl?Function=getSurvey&SDDS=3701).

## Cache path

PUMF data can be large and should be cached locally. Set the
`canpumf.cache_path` option to a local directory via
`options(canpumf.cache_path="<your local path>")` in your `.Rprofile`.
Without this, data is stored in
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) for the session
only.

## DuckDB

On first use PUMF data is imported into DuckDB. By default a PUMF DuckDB
connection will be shown in the RStudio (or Positron) Connections Pane
once a connection is opened, you control the default behaviour by
setting the `canpumf.register_connection` option in your .Rprofile:

    options("canpumf.register_connection" = TRUE)

Every table carries a permanent `pumf_row_id` column, the record’s
1-based position in the data file, which links it to its sidecar tables.
Statistics Canada codes non-responses in numeric variables as sentinel
values (a Census income of `9999999` means “not applicable”, `8888888`
“not available”). canpumf converts them to `NA` so that sums and means
are right, and keeps the reason in a sidecar table:
`pumf_sidecar(tbl, "sentinels")` returns it, with one labelled column
per affected variable, and `pumf_sidecar(tbl, "sentinels", join = TRUE)`
joins it onto the data as `<VAR>_sentinel` columns. `pumf_sidecar(tbl)`
lists the sidecar tables a survey has, among them `"provenance"`: one
row recording which canpumf built the table, where the data came from
(Statistics Canada download URL or Borealis DOI, download date, data
file) and the licence they are distributed under. Data you deposit in
the cache by hand have no download record; a `pumf_provenance.csv`
beside them (columns `field`, `value`: `source`, `licence`, `citation`,
…) supplies it, and also corrects a recorded licence or title. The
DuckDB file is self-contained: it also holds the bilingual dictionary
and, as DuckDB comments, every column’s variable label, so it can be
read and cited from any DuckDB client without the package. A variable
whose only labels sit on a top code (“75 and more” hours) is kept
numeric with the label dropped;
`pumf_dictionary(tbl, what = "topcodes")` lists such values, so a mean
or a range can be read with the ceiling in mind.

``` r

census <- get_pumf("Census", "2011 (individuals)")
pumf_sidecar(census, "sentinels") |> count(TOTINC)    # "Not available" vs "Not applicable"
```

## Basic usage

Some PUMF data is available from StatCan via direct download and can be
accessed directly via
[`get_pumf()`](https://mountainmath.github.io/canpumf/reference/get_pumf.md).
In other cases, PUMF data must be ordered via EFT and deposited in the
cache directory so
[`get_pumf()`](https://mountainmath.github.io/canpumf/reference/get_pumf.md)
can find it.

PUMF data can also be loaded from the
[Borealis](https://borealisdata.ca) Dataverse, which hosts the ODESI
collection of Statistics Canada PUMFs. Statistics Canada stays the
primary source; Borealis is used automatically for vintages StatCan does
not post (the 1971–1986 Census PUMFs), and any other Borealis PUMF
dataset can be loaded by its DOI:

``` r

cat <- list_pumf_catalogue("borealis")             # browse the Borealis PUMF collection
list_borealis_pumf_files("doi:10.5683/SP3/EZXFNL")   # inspect a dataset's files
shs_1997 <- get_pumf("SHS", "1997", borealis = "doi:10.5683/SP3/EZXFNL")
```

The `version` names the cache directory, and later calls to
`get_pumf("SHS", "1997")` reopen the Borealis copy. Datasets outside the
built-in registry are parsed by auto-detection. If the build warns that
a variable’s unmatched values become `NA`, that variable is usually
continuous with only a top-code labelled. Pass
`registry = pumf_registry_entry(data_fixups = list(force_numeric = c("NUMROOM", "AGEREFP")))`
together with `refresh = TRUE` to keep it numeric.

No account is needed. If the `BOREALIS_DATAVERSE_KEY` environment
variable is set, it is sent to Borealis as the API key, which gives
access to restricted files the key’s owner is entitled to.

[`get_pumf()`](https://mountainmath.github.io/canpumf/reference/get_pumf.md)
downloads (if needed), parses metadata, applies value labels
automatically, and returns a lazy
[`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html) backed
by a local DuckDB database. Call
[`collect_pumf()`](https://mountainmath.github.io/canpumf/reference/collect_pumf.md)
(or
[`dplyr::collect()`](https://dplyr.tidyverse.org/reference/compute.html))
to load into memory.

Column values are labeled automatically (e.g. province codes become
factor levels like `"British Columbia"`). When several codes of one
variable carry the same label and at least two of them occur in the
data, every one of them gets its code appended (`"Other (3)"`,
`"Other (6)"`), so no two codes share a level. Column *names* remain as
short coded names by default (e.g. `PROV`, `LFSSTAT`). To rename columns
to human-readable variable labels, pipe through
[`label_pumf_columns()`](https://mountainmath.github.io/canpumf/reference/label_pumf_columns.md):

``` r

tbl <- get_pumf("LFS", "2022") |>
  label_pumf_columns()
```

When done querying, release the DuckDB connection with
`close_pumf(tbl)`.

Renaming is handy for display but trades away the coded names that code
written against the metadata uses.
[`collect_pumf()`](https://mountainmath.github.io/canpumf/reference/collect_pumf.md)
keeps both: it collects the table like
[`dplyr::collect()`](https://dplyr.tidyverse.org/reference/compute.html),
leaves the names alone and attaches each variable label as the column’s
`label` attribute, the convention haven, labelled and the RStudio data
viewer share (`labelled::look_for()`, gt and ggplot helpers pick it up).
The collected frame also carries its provenance, so
[`pumf_dictionary()`](https://mountainmath.github.io/canpumf/reference/pumf_dictionary.md),
[`pumf_translate()`](https://mountainmath.github.io/canpumf/reference/pumf_translate.md)
and
[`label_pumf_columns()`](https://mountainmath.github.io/canpumf/reference/label_pumf_columns.md)
work on it after the connection is closed:

``` r

df <- get_pumf("SFS", "2019") |>
  select(PREGION, PWEIGHT, PWNETWP) |>
  collect_pumf(close = TRUE)        # close = TRUE releases the connection
attr(df$PWNETWP, "label")           # "Net worth (assets less debts)"
pumf_translate(df, "fra")           # levels and label attributes in French
```

### Reporting in the other language

An analysis is usually carried out in one language, but results are
sometimes needed in both. Every survey’s metadata is bilingual, so a
finished result can be relabelled without a second build.
[`pumf_dictionary()`](https://mountainmath.github.io/canpumf/reference/pumf_dictionary.md)
returns the variable and value labels in both languages, and
[`pumf_translate()`](https://mountainmath.github.io/canpumf/reference/pumf_translate.md)
applies them to a collected data frame: factor levels, values of survey
variables, labelled column names and the `label` attributes of a
[`collect_pumf()`](https://mountainmath.github.io/canpumf/reference/collect_pumf.md)
frame are translated, everything else is left alone. A
[`collect_pumf()`](https://mountainmath.github.io/canpumf/reference/collect_pumf.md)
frame knows its survey, so no `dict` is needed; pass `dict = sfs` for a
plain `collect()` result.

``` r

sfs <- get_pumf("SFS", "2019")
res <- sfs |>
  count(PREGION, wt = PWEIGHT) |>
  collect_pumf()
pumf_translate(res, "fra")                 # "Atlantique", "Québec", ...
```

Levels the analysis introduced (`fct_collapse()`, a `case_when()`
recode) are kept and reported once. Add their translations with
`custom = c(West = "Ouest")`, or as a data frame with `label_en` and
`label_fr` columns.

## Label repair

Statistics Canada’s shipped command files routinely carry truncated
value and variable labels — hard cuts at 60 characters, dropped leading
or interior text. The damage is upstream (SAS, SPSS and Stata versions
of the same file agree byte for byte), and it is quiet: the codes and
frequencies are correct, only the human-readable label is wrong.

For surveys whose user guide includes a data-dictionary appendix,
`canpumf` parses that appendix and uses it to repair the labels. Because
the appendix prints the frequency of every code, the scrape is first
reconciled against the actual microdata: a guide whose counts do not
reproduce a tabulation of the data *and* whose printed field positions
do not reproduce the command file’s layout is discarded as the wrong
document. A label is then only ever replaced when two things hold — the
guide’s text demonstrably extends the command file’s, **and** the
command file’s labels show the fingerprint of hard truncation (a spike
of labels at a fixed ceiling). Without that second test a guide that
prints full question wording where the command file carries a
hand-written short label would “repair” perfectly good labels into
questions. Two functions expose what happened:

``` r

gss <- get_pumf("GSS", "Cycle 16 (2002)")

# per-variable: did the guide's frequencies reconcile with the data?
table(pumf_pdf_crosscheck(gss, "validation")$status)

# every divergence found, repaired or not
pumf_pdf_crosscheck(gss, action = "repaired")
pumf_pdf_crosscheck(gss, action = "flagged")
```

`flagged` rows are divergences that were recorded but *not* acted on —
most usefully, places where the guide and the command file genuinely
disagree rather than one being a truncation of the other. Nothing is
repaired silently. Set `options(canpumf.pdf_crosscheck = FALSE)` to turn
the whole step off.

## LFS data

LFS data is organized by year, except for the current year where it is
organized by month. To access data for a specific year:

``` r

lfs_2022 <- get_pumf("LFS", "2022")
```

This downloads the 2022 LFS PUMF data if needed, parses it, loads
labeled data into a shared DuckDB database, and returns a lazy tbl
filtered to 2022. To access all LFS data currently in the local
database:

``` r

lfs_all_local <- get_pumf("LFS")
```

To ensure the local database contains all available LFS versions, use
`refresh = "auto"`. This checks StatCan for versions not yet in the
database and imports them:

``` r

lfs_all <- get_pumf("LFS", refresh = "auto")
```

### Historical LFS (1976–2005)

Statistics Canada posts the LFS PUMF from 2006 onwards. The monthly
files for January 1976 to December 2005 are available from the [Borealis
Dataverse](https://borealisdata.ca) (ODESI) as series `"LFS_HIST"`. They
use the legacy (pre-2017) LFS layout, so they live in their own database
rather than being mixed into `"LFS"`.

``` r

lfs_1995_06 <- get_pumf("LFS_HIST", "1995-06")  # one month
lfs_1995    <- get_pumf("LFS_HIST", "1995")     # all twelve months of 1995
lfs_hist    <- get_pumf("LFS_HIST", refresh = "auto")  # all 360 months (large)
```

ODESI labelled the same codes differently in different years
(“Unemployed, temporary layoff” vs “Unemploy,temp layoff”). canpumf
therefore applies one harmonised bilingual dictionary to every month, so
each factor has the same levels across the whole 1976–2005 table. The
deposits after 1986 carry weights rebased to a later Census (1987–1995
to 2001, 1996–2000 to 2006, 2001–2005 to 2011), so weighted levels can
step at those boundaries.

### One LFS timeline, 1976 onward

`get_pumf("LFS_TIMELINE")` stacks whatever is loaded of `"LFS_HIST"` and
`"LFS"` into one lazy table with a curated set of common variables. It
attaches both databases read-only. By default it loads nothing itself.
`get_pumf("LFS_TIMELINE", refresh = "auto")` first loads any newly
released months, so an analysis script built on it stays up to date.

``` r

tl <- get_pumf("LFS_TIMELINE")
tl |>
  dplyr::filter(SURVMNTH == 6L) |>
  dplyr::summarise(employed = sum(FINALWT[LFSSTAT %in% c("Employed, at work",
                                                         "Employed, absent from work")]),
                   .by = SURVYEAR) |>
  collect_pumf()
close_pumf(tl)
```

Variables with the same codes in both series carry the current LFS
labels. A few are recoded to a common scheme: - `LFSSTAT`: the three
historical unemployment categories are collapsed. - `GENDER_SEX`: sex
and gender are combined. - `MARSTAT`: four categories; the files before
November 1999 only have these four. - `CMA`: Montréal, Toronto,
Vancouver or other, and `NA` before 1987. - Also recoded: `SCHOOLN`,
`AGYOWNK`, `NAICS_18` (18 industry groups), and `EDUC` (from 1990).

The hours and wage columns are in plain hours and dollars in both
series, and the weight is `FINALWT`. Occupation and the historical
family and spouse variables are left out; use
[`get_pumf()`](https://mountainmath.github.io/canpumf/reference/get_pumf.md)
on each series for those.

## Census data

The canpumf package supports Census PUMF from 1971 through 2021. All
releases from 1991 onward are available via direct download from
Statistics Canada. Years 1986 and earlier are downloaded automatically
from Borealis (English labels only). If you have ordered the Statistics
Canada EFT bundle for one of those years and placed it in the cache
directory, it is used instead; add `"eft"` or `"borealis"` to the
version string to pick a source explicitly,
e.g. `get_pumf("Census", "1971 individuals CMA borealis")`.

``` r

pumf_2021 <- get_pumf("Census", "2021")
```

By default the package loads the *individuals* file. Available variants
by year:

| Years | Variants                                                            |
|-------|---------------------------------------------------------------------|
| 2021  | individuals, hierarchical                                           |
| 2016  | individuals, hierarchical                                           |
| 2011  | individuals (NHS), hierarchical (NHS)                               |
| 2006  | individuals, hierarchical                                           |
| 2001  | individuals, households, families                                   |
| 1996  | individuals, households, families                                   |
| 1991  | individuals, households, families                                   |
| 1986  | individuals, households, families                                   |
| 1981  | individuals, households                                             |
| 1976  | individuals, households, families                                   |
| 1971  | individuals, households, families (each as provincial and CMA file) |

``` r

pumf_h_2016 <- get_pumf("Census", "2016 (hierarchical)")
```

### The 1881 Census, complete count

The complete-count microdata of the 1881 Census of Canada, published by
The Canadian Peoples / Les populations canadiennes (TCP) project [on
Borealis](https://doi.org/10.5683/SP3/FXZEVO), is available as series
`"TCP"`. It is not a Statistics Canada PUMF: it holds every enumerated
person (4.3 million records, a 1.1 GB file that is downloaded and kept
compressed, at 88 MB), with the transcribed names, places and
occupations next to the project’s coded variables. Variable labels are
available in English and French, value labels in English only.

``` r

census_1881 <- get_pumf("TCP", "1881")

# the 1,137 records the project flags for removal (crossed-out rows and the
# like) are kept out of the table, in a sidecar
pumf_sidecar(census_1881, "removed")
```

### The 1911 Census, 5% sample (CCRI)

The Canadian Century Research Infrastructure (CCRI) project’s 5% sample
of the 1911 Census is available as series `"CCRI"`, from the ODESI
deposit [on Borealis](https://doi.org/10.5683/SP3/MDTWGJ): 371,373
persons in a sample of dwellings, with the transcribed names, places and
occupations next to the project’s coded variables and census geography.
It is the only CCRI vintage with an openly downloadable file (1921 to
1951 require access through CCRI). The documentation describes each
variable with a sentence; it is kept as the variable’s description, and
the short labels are supplied in both languages.

``` r

census_1911 <- get_pumf("CCRI", "1911")

# labels and descriptions
pumf_dictionary(census_1911, what = "variables")

# the enumerator's "Blank", "Illegible", ... entries are kept out of the data,
# in the sentinel sidecar
pumf_sidecar(census_1911, "sentinels")
```

## Verified datasets

The following datasets have been end-to-end tested (metadata parsed,
data imported, DuckDB built) without errors or unexpected warnings.
Known, benign warnings (e.g. no French translation for the 2021 Census
individuals file) are documented in `tests/TEST_COVERAGE.md`. Versions
marked **direct download** can be fetched automatically by
[`get_pumf()`](https://mountainmath.github.io/canpumf/reference/get_pumf.md)
(from Statistics Canada, or from Borealis where marked); others must be
placed in the cache directory via Statistics Canada’s EFT portal.

| Survey | Series | Verified versions | Direct download |
|----|----|----|:--:|
| Labour Force Survey | LFS | annual and monthly files | ✓ |
| Labour Force Survey, historical | LFS_HIST | monthly files 1976-01 to 2005-12 (validated against StatCan table 14-10-0287) | ✓ (Borealis) |
| Census of Population | Census | 2021 (individuals, hierarchical), 2016 (individuals, hierarchical), 2011 (individuals, hierarchical), 2006 (individuals, hierarchical), 2001 (individuals, households, families), 1996 (individuals, households, families), 1991 (individuals, households, families) | ✓ |
| Census of Population (EFT) | Census | 1986 (individuals, households, families), 1981 (individuals, households), 1976 (individuals, households, families), 1971 (individuals, households, families — prov and cma variants) | — |
| Census of Population (Borealis) | Census | 1986 (individuals, households, families), 1981 (individuals, households), 1976 (individuals, households, families), 1971 (individuals, households, families — provincial and CMA variants) | ✓ (Borealis) |
| Census of Canada 1881, complete count (The Canadian Peoples) | TCP | 1881 | ✓ (Borealis) |
| Census of Canada 1911, 5% sample (CCRI) | CCRI | 1911 | ✓ (Borealis) |
| General Social Survey — Caregiving | GSS | Cycle 11 (1996), Cycle 21 (2007), Cycle 26 (2012), Cycle 32 (2018) | ✓ |
| General Social Survey — Caregiving (Aging and Social Support) | GSS | Cycle 16 (2002) — MAIN + CG4 + CG6 + CR modules joinable on RECID | ✓ |
| General Social Survey — Safety | GSS | Cycle 8 (1993), Cycle 13 (1999), Cycle 28 (2014), Cycle 34 (2019) | ✓ |
| General Social Survey — Family | GSS | Cycle 10 (1995), Cycle 15 (2001), Cycle 25 (2011), Cycle 31 (2017) | ✓ |
| General Social Survey — Social Identity | GSS | Cycle 17 (2003), Cycle 27 (2013), Cycle 35 (2020) | ✓ |
| General Social Survey — Education | GSS | Cycle 9 (1994) | ✓ |
| General Social Survey — Time Use | GSS | Cycle 12 (1998), Cycle 24 (2010), Cycle 29 (2015), Cycle 36 (2022) — each Main + Episode modules joinable on PUMFID/RECID | ✓ |
| GSS Giving, Volunteering and Participating | SGVP | 1997, 2000, 2004, 2007, 2010, 2013, 2018, 2023 (1997–2010 add GS/VD/GIVE/VOLNTR detail modules joinable on PUMFID/MICRO_ID/IDNUM) | ✓ |
| Canadian COVID-19 Antibody and Health Survey | CCAHS | 1 | ✓ |
| International Travel Survey | ITS | 2018, 2019 | ✓ |
| Canadian Housing Survey | CHS | 2018, 2021, 2022 | ✓ |
| Canadian Health Survey on Seniors | CHSS | 2019-2020 | ✓ |
| Canadian Internet Use Survey | CIUS | 2005, 2007, 2009, 2018, 2020, 2022 | ✓ |
| Participation and Activity Limitation Survey | PALS | 2001, 2006 | ✓ |
| Survey of Financial Security | SFS | 1999, 2005, 2012, 2016, 2019, 2023 | ✓ |
| Canadian Perspectives Survey Series | CPSS | 1–6 | ✓ |
| Canadian Income Survey | CIS | 2017–2022 | ✓ |
| Survey of Household Spending | SHS | 2017 (Interview + Diary modules joinable on CASEID), 2019, 2021, 2023 | ✓ |

GSS surveys are keyed by their canonical `Cycle N (YYYY)` version (e.g.
`get_pumf("GSS", "Cycle 16 (2002)")`), since a bare year is not unique
across the GSS — several years carry both a regular cycle and a
Giving/Volunteering survey. For convenience the cycle number alone
(`"Cycle 16"`, `"16"`), the bare year (`"2002"`), and the historical
theme name (`"Aging and Social Support"`, `"Family 2017"`,
`"Time Use 2022"`) all resolve to the canonical key.

CPSS and CCAHS are keyed by their bare cycle number
(`get_pumf("CPSS", "1")`, `get_pumf("CCAHS", "1")`). StatCan styles
these cycles “Series N” (CPSS) and “Cycle N” (CCAHS), so `"Series 3"`,
`"Cycle 4"`, and `"CPSS 6"` resolve to the number; CCAHS additionally
accepts its reference year `"2022"`. A bare year is *not* a CPSS alias,
since several CPSS cycles share a calendar year.

## Related packages

The [**cansim**
package](https://mountainmath.github.io/cansim/index.html) is designed
to retrieve and work with public Statistics Canada data tables.
**cansim** prepares retrieved data tables as analysis-ready tidy
dataframes and provides a number of convenience tools and functions to
make it easier to work with Statistics Canada data. It is available on
CRAN and on [Github](https://github.com/mountainMath/cansim).

The [**cancensus**
package](https://mountainmath.github.io/cancensus/index.html) is
designed to retrieve and work with public Statistics Canada census data
via the [CensusMapper API](https://censusmapper.ca/api). It is available
on CRAN and on [Github](https://github.com/mountainMath/cancensus).

## Cite **canpumf**

If you wish to cite the `canpumf` package in your work:

von Bergmann, J. (2026), canpumf: Import StatCan PUMF data into R.
v0.7.0. DOI 10.32614/CRAN.package.canpumf

A BibTeX entry for LaTeX users is

      @Manual{canpumf,
        author = {Jens {von Bergmann}},
        title = {canpumf: Import StatCan PUMF data into R},
        year = {2026},
        doi = {10.32614/CRAN.package.canpumf},
        note = {R package version 0.7.0},
        url = {https://mountainmath.github.io/canpumf/},
      }

### Statistics Canada Attribution

Subject to the Statistics Canada Open Data License Agreement, licensed
products using Statistics Canada data should employ the following
acknowledgement of source:

    Acknowledgment of Source

    (a) You shall include and maintain the following notice on all licensed rights of the Information:

      - Source: Statistics Canada, name of product, reference date. Reproduced and distributed on an "as is" basis with the permission of Statistics Canada.

    (b) Where any Information is contained within a Value-added Product, you shall include on such Value-added Product the following notice:

      - Adapted from Statistics Canada, name of product, reference date. This does not constitute an endorsement by Statistics Canada of this product.
