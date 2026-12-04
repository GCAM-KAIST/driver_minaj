# Write low / mid / high (or any) versions of one XML file

Each variant replaces one or more CSV inputs or data objects; only the
chunks between those inputs and the XML run, and each variant's results
are stored under their own fingerprints (they never mix with the base).
Files are named \<stem\>\_\<variant\>.xml.

## Usage

``` r
variants_minaj(xml, variants, dest = NULL, ask = interactive())
```

## Arguments

- xml:

  XML file name, e.g. "electricity.xml".

- variants:

  Either a named list, one element per variant, each a named list of
  overrides (input name = a number that scales every year column, or the
  value column; a function(table) returning a table; a table; or, for a
  CSV input, the path of a CSV file with the same columns), or a data
  frame / CSV path with columns variant, input, op (scale, add or set),
  value, and optionally column (default: every year column, else value;
  several separated by ;) plus filter columns named like the table's
  columns (e.g. region, technology; empty or \* = all rows; several
  values separated by ;). Columns note, family, mode and file are
  ignored. Relative paths are taken from the working directory.

- dest:

  Folder for the variant files (default: variants/ in the minaj XML
  folder). A relative path is taken from the working directory.

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, a data frame with one row per variant: variant, file, status
and identical_to_base, or invisibly NULL when the run is declined.
