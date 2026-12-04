# Run one chunk in the debugger (browser at its first line)

Run one chunk in the debugger (browser at its first line)

## Usage

``` r
debug_minaj(chunk, override = list(), ask = interactive())
```

## Arguments

- chunk:

  Chunk name (full, or a unique suffix such as
  "energy_L223.electricity").

- override:

  Named list replacing CSV inputs or data objects for this call, as in
  make_minaj().

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, the chunk's outputs (not stored), or invisibly NULL when the
run is declined.
