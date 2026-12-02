# List the PUMF datasets available to canpumf

One entry point for the catalogues canpumf knows: the curated collection
it has tested download wrappers for, the live Statistics Canada PUMF
listing, the Borealis Dataverse collection, and the Labour Force Survey
releases. Each source returns its own columns (below); pass the series
and version a row names to \[get_pumf()\]. All of them need an internet
connection, and each degrades gracefully when its site is unreachable.

## Usage

``` r
list_pumf_catalogue(
  source = c("canpumf", "statcan", "borealis", "lfs"),
  refresh = FALSE,
  verbose = TRUE,
  cache_path = getOption("canpumf.cache_path"),
  ...
)
```

## Arguments

- source:

  Which catalogue: \`"canpumf"\` (default), \`"statcan"\`,
  \`"borealis"\` or \`"lfs"\`.

- refresh:

  For \`"statcan"\` and \`"borealis"\`: re-fetch the catalogue instead
  of using the session or persisted copy.

- verbose:

  For \`"statcan"\` and \`"borealis"\`: report crawl progress.

- cache_path:

  For \`"statcan"\` and \`"borealis"\`: directory for the persisted
  catalogue. Defaults to \`getOption("canpumf.cache_path")\`; when unset
  only the in-session cache is used.

- ...:

  For \`"statcan"\` only: \`prefer\` (format tokens in order of
  preference; the default puts CSV / flat text ahead of
  statistical-package formats), \`max_surveys\` (crawl only the first N
  surveys, for a quick look) and \`surveys\` (catalogue ids to restrict
  the crawl to).

## Value

A tibble; its columns depend on \`source\` (see the sections above).

## Statistics Canada's browser check

Statistics Canada's web pages sit behind a Cloudflare browser check that
refuses plain HTTP clients (the download files are not affected).
canpumf avoids the pages where it can: the LFS file list is guessed from
the file naming scheme and checked, and the GSS list falls back to the
catalogue snapshot shipped with the package. A page that is still needed
is read through headless Chrome when the suggested package
\[safeconduct\](https://github.com/mountainMath/safeconduct) is
installed (it needs Chrome or Chromium); \`options(canpumf.browser =
FALSE)\` turns that off. When a download fails, the error says which URL
to open in a web browser and where to save the file so that
\[get_pumf()\] picks it up.

## \`source = "canpumf"\`

The series and versions canpumf has download wrappers for. Census
versions are scraped from the StatCan website; the other series are
hard-coded. Columns: \`Title\`, \`Acronym\`, \`Version\`, \`Survey
Number\` and \`url\`. The \`url\` column holds the download URL,
\`"(EFT)"\` for versions distributed via the Research Data Centre (EFT
only), or the Borealis dataset page for versions canpumf loads from
Borealis. Pass \`Acronym\` and \`Version\` to \[get_pumf()\].

## \`source = "statcan"\` (experimental)

Crawls the live StatCan "Public use microdata" listing and follows each
survey to its product page to discover every PUMF series, its editions,
and direct-download URLs, including surveys canpumf has not tested. The
StatCan markup is irregular and the crawler is best-effort: surveys
distributed only by Electronic File Transfer (EFT) report \`url =
"(EFT)"\`, and some products may not be parsed. When an edition is
offered in several formats the one highest in \`prefer\` is kept
(CSV/flat-text first).

A full crawl issues a few hundred requests, so its result is cached: in
memory for the session, and (for a full crawl, no
\`max_surveys\`/\`surveys\`) persisted to
\`\<cache_path\>/pumf_catalogue.rds\`. A persisted catalogue older than
\`getOption("canpumf.catalogue_max_age_days", 30)\` days triggers a
staleness warning. If StatCan is unreachable the last persisted copy (or
the snapshot shipped with the package) is returned with a warning.

Columns, one row per discovered edition: \`catalogue_id\`, \`Acronym\`,
\`SeriesTitle\`, \`Title\`, \`survey_url\`, \`edition\`, \`format\`,
\`url\`, and \`product_url\`. \`SeriesTitle\` is the plain-language
series name matching the acronym (the catalogue title with the
edition-specific tail and "Public Use Microdata File" boilerplate
stripped). \`Title\` is edition-specific: StatCan's own per-edition
catalogue title where it carries one, otherwise – for \*umbrella\*
products whose catalogue title is only the series name (e.g. the
consolidated General Social Survey, or a census year's
individuals/hierarchical pair) – a synthesised \`"\<series\> –
\<edition\>"\`, where the structural edition descriptor disambiguates
colliding years (GSS \`"Cycle 16 (2002)"\`, census \`"2021
(individuals)"\`). \`edition\` remains the reference period/variant.
\`survey_url\` is the survey's catalogue overview page;
\`url\`/\`product_url\` point at the individual edition's download and
product page. \`Acronym\` and \`SeriesTitle\` are derived from the title
since StatCan exposes no such field; they match the \`"canpumf"\` values
for most surveys but are best-effort (Census \`Acronym\` is hard-coded
to \`"Census"\`). Surveys with no downloadable file get a single row
with \`url = "(EFT)"\`.

## \`source = "borealis"\`

The Statistics Canada PUMF datasets held in the
\[Borealis\](https://borealisdata.ca) Dataverse (the ODESI PUMF
collection and the Census PUMFs), together with the census microdata
Statistics Canada has never published: the historical census samples
deposited by ODESI (1871, 1881, 1891, 1901 and the CCRI 1911 sample) and
the open complete-count censuses of The Canadian Peoples project
(dataverse \`TCPCensusData\`; 1881 at the time of writing, the other
years are restricted and left out). Borealis also carries vintages that
Statistics Canada no longer posts, such as the 1971–1986 Census PUMFs.
Any dataset listed here can be loaded with \`get_pumf(series, version,
borealis = \<doi or row\>)\`; see \[list_borealis_pumf_files()\] to
inspect a dataset's files first.

Where Statistics Canada also posts a dataset for direct download, the
\`statcan\` column is \`TRUE\`. Prefer StatCan's copy in that case (via
\`get_pumf(series, version)\` without \`borealis =\`): the Borealis
files are re-deposits and can carry transcription errors. \`get_pumf()\`
warns when an explicitly requested Borealis dataset is flagged this way.
The flag is a heuristic match on catalogue number, series title, years
and cycle number against the \`"statcan"\` catalogue, so check
\`statcan_title\` before relying on it.

The catalogue is fetched from the public Dataverse search API. There are
several thousand datasets and Borealis renders them slowly, so pages are
requested concurrently (\`getOption("canpumf.borealis_parallel", 8)\`),
and a full fetch takes about a minute. The result is cached for the
session and persisted to \`\<cache_path\>/borealis_catalogue.rds\`, with
the same staleness warning and offline fallback as the \`"statcan"\`
catalogue.

Columns, one row per dataset: \`title\`, \`year\` (the first year in the
title), \`language\` (\`"eng"\`/\`"fra"\`, guessed from the title),
\`statcan\` (logical, the dataset is also available from Statistics
Canada), \`statcan_series\` and \`statcan_title\` (the matching StatCan
catalogue entry, \`NA\` when none), \`series\` (the Borealis series
name), \`doi\`, \`dataverse\`, \`file_count\`, \`published_at\` and
\`url\`. English and French versions of a PUMF are separate datasets.

## \`source = "lfs"\`

The annual and monthly Labour Force Survey PUMF releases on the StatCan
LFS publication page. Columns: \`Date\` (the label on the StatCan page),
\`version\` (\`"YYYY"\` for annual versions, \`"YYYY-MM"\` for monthly
ones) and \`url\` (direct download link). If the StatCan website is
unreachable the result is an empty tibble with a warning.

## See also

\[get_pumf()\], \[list_borealis_pumf_files()\], \[pumf_registry()\]

## Examples

``` r
# \donttest{
collection <- list_pumf_catalogue()
#> Statistics Canada's web pages now sit behind a Cloudflare browser check; reading them through a headless browser (safeconduct).
# Show all SFS versions
collection[collection$Acronym == "SFS", c("Acronym", "Version")]
#> # A tibble: 6 × 2
#>   Acronym Version
#>   <chr>   <chr>  
#> 1 SFS     1999   
#> 2 SFS     2005   
#> 3 SFS     2012   
#> 4 SFS     2016   
#> 5 SFS     2019   
#> 6 SFS     2023   

tail(list_pumf_catalogue("lfs"))
#> # A tibble: 6 × 3
#>   Date  version url                                                             
#>   <chr> <chr>   <chr>                                                           
#> 1 2011  2011    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2011-…
#> 2 2010  2010    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2010-…
#> 3 2009  2009    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2009-…
#> 4 2008  2008    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2008-…
#> 5 2007  2007    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2007-…
#> 6 2006  2006    https://www150.statcan.gc.ca/n1/pub/71m0001x/2021001/hist/2006-…

# Quick look at the first 5 surveys of the live StatCan listing
tryCatch(head(list_pumf_catalogue("statcan", max_surveys = 5)),
         error = function(e) message(conditionMessage(e)))
#> Warning: Forbidden (HTTP 403).
#> Warning: Forbidden (HTTP 403).
#> Warning: Statistics Canada catalogue unreachable; returning the last cached PUMF catalogue (fetched 2026-06-23). Could not read 'https://www150.statcan.gc.ca/n1/en/type/data?count=200' through a browser: HTTP status 403
#> # A tibble: 6 × 9
#>   catalogue_id Acronym SeriesTitle         Title survey_url edition format url  
#>   <chr>        <chr>   <chr>               <chr> <chr>      <chr>   <chr>  <chr>
#> 1 62M0004X     SHS     Survey of Househol… Surv… https://w… 2017    NA     http…
#> 2 62M0004X     SHS     Survey of Househol… Surv… https://w… 2019    NA     http…
#> 3 62M0004X     SHS     Survey of Househol… Surv… https://w… 2021    NA     http…
#> 4 62M0004X     SHS     Survey of Househol… Surv… https://w… 2023    NA     http…
#> 5 14250001     CSWC    Canadian Survey on… Cana… https://w… 2024-2… NA     http…
#> 6 71M0001X     LFS     Labour Force Survey Labo… https://w… 2006    CSV    http…
#> # ℹ 1 more variable: product_url <chr>

# needs internet access; fails gracefully when Borealis is unreachable
bor <- tryCatch(list_pumf_catalogue("borealis"), error = function(e) NULL)
#> Warning: Cached Borealis PUMF catalogue is 70 days old (fetched 2026-09-23) and may be out of date. Regenerate with list_pumf_catalogue("borealis", refresh = TRUE).
if (!is.null(bor)) dplyr::filter(bor, grepl("1971 Census", title))
#> # A tibble: 6 × 8
#>   title              year language doi   dataverse file_count published_at url  
#>   <chr>             <int> <chr>    <chr> <chr>          <int> <date>       <chr>
#> 1 1971 Census of P…  1971 eng      doi:… odesi-19…         13 2023-10-12   http…
#> 2 1971 Census of P…  1971 eng      doi:… odesi-19…         13 2023-10-12   http…
#> 3 1971 Census of P…  1971 eng      doi:… odesi-19…         13 2023-10-12   http…
#> 4 1971 Census of P…  1971 eng      doi:… odesi-19…         13 2023-10-12   http…
#> 5 1971 Census of P…  1971 eng      doi:… odesi-19…         13 2023-10-12   http…
#> 6 1971 Census of P…  1971 eng      doi:… odesi-19…         12 2023-10-12   http…
# }
```
