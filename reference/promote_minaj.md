# Copy XML files from the minaj folder into the tree's xml/ folder (where configurations usually point)

Refuses a file that is not the current base result (a variant or
override, or out of date).

## Usage

``` r
promote_minaj(files, from = NULL)
```

## Arguments

- files:

  XML file names, e.g. "electricity_water.xml".

- from:

  Folder holding the files (default: the open_minaj() destination). A
  relative path is taken from the working directory.

## Value

Invisibly, a named logical vector: TRUE for each file copied.
