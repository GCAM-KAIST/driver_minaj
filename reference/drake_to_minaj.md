# Adopt the tree's drake cache as starting values

Needs the drake package. Adopts a stored drake value only when it
matches the current code, inputs and package data. Nothing is adopted
when R/constants.R differs from the one the cache was built with, the
cache holds user-modification targets, it was written in the last 3
minutes, or a spot check (chunks without inputs re-run, 25 CSV files
re-read) gives values other than the cache holds. Everything not adopted
is recomputed when needed.

## Usage

``` r
drake_to_minaj(cache = NULL)
```

## Arguments

- cache:

  The drake cache folder (default: .drake in the gcamdata folder).

## Value

Invisibly, a list: csv, chunks and xml (counts adopted or already
stored) and skipped (a table of reasons).
