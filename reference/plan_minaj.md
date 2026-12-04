# What would run, and why, without running anything

What would run, and why, without running anything

## Usage

``` r
plan_minaj(..., override = list())
```

## Arguments

- ...:

  Targets, as in make_minaj().

- override:

  Named list replacing CSV inputs or data objects for this call, as in
  make_minaj().

## Value

Invisibly, a list with chunks (chunks that would run), reads (CSV inputs
that would be read), secs (estimated seconds), why (reason per chunk)
and ctx (the planning context, for internal use).
