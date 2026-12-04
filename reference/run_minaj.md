# Run one chunk and return its outputs

Reuses the stored result when nothing the chunk depends on changed.

## Usage

``` r
run_minaj(chunk, override = list(), force = FALSE, ask = interactive())
```

## Arguments

- chunk:

  Chunk name (full, or a unique suffix such as
  "energy_L223.electricity").

- override:

  Named list replacing CSV inputs or data objects for this call, as in
  make_minaj().

- force:

  Run the chunk even if its stored result is current; the result is then
  not stored.

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, a named list of the chunk's outputs, or invisibly NULL when
the run is declined.
