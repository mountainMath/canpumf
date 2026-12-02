# Parse an ODESI-generated SAS setup file

The Borealis/ODESI deposits of older StatCan PUMFs (e.g. the monthly
Labour Force Survey 1976-2005, catalogue 71M0001XCB) ship one
machine-generated SAS program per language:

## Usage

``` r
parse_sas_odesi(eng_path, fra_path = NULL, encoding = "CP1252")
```

## Arguments

- eng_path:

  English SAS program.

- fra_path:

  Optional French SAS program for the same dataset.

- encoding:

  Encoding of the programs (ODESI writes Windows-1252).

## Value

\`list(variables, codes, layout)\` in the canonical schema. Variables
read with \`\$\` or carrying a value label are typed \`"character"\`,
the rest (including those whose format labels special missing values
only) \`"numeric"\`.

## Details

“\` PROC FORMAT LIBRARY=LIBRARY ; Value V4_F 1='Employed, at work' ;
DATA OUT.x; INFILE 'x.txt' LRECL = 134; INPUT REC_NUM 1-5 SURVYEAR 6-9
... FWEIGHT 131-134 ; FORMAT LFSSTAT V4_F. ; LABEL LFSSTAT='Respondent
Labour Force Status' “\`

Formats are tied to variables by the \`FORMAT var fmt.\` statements, so
a French program (same format names, same variables) supplies
\`label_fr\` by position-independent \`(name, val)\` matching.

A program may also declare missing values the SAS way (the CCRI census
samples): the format labels special missing values (\`.D='Blank'\`) and
the DATA step recodes the data value to them:

“\` Value V37_F 1='Male' .D='Blank' ; IF SEX = 99999001 THEN SEX = .D ;
“\`

Each recode becomes a code row under the data value (\`99999001\`,
"Blank"), and the span of a variable's recoded values its missing range.
A recode whose target has no label (a variable without a format)
contributes to the range only.
