# Put a chunk's inputs in the workspace as \`all_data\`, to run its code line by line

Open the chunk's R file and run the lines inside its MAKE branch
(Ctrl+Enter), skipping its first line \`all_data \<-
list(...)\[\[1\]\]\`; \`get_data(all_data, ...)\` then returns the real
inputs.

## Usage

``` r
inputs_minaj(
  chunk,
  override = list(),
  envir = globalenv(),
  ask = interactive()
)
```

## Arguments

- chunk:

  Chunk name (full, or a unique suffix such as
  "energy_L223.electricity").

- override:

  Named list replacing CSV inputs or data objects for this call, as in
  make_minaj().

- envir:

  Environment that receives \`all_data\` (default: the global
  environment).

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, \`all_data\`, or invisibly NULL when the run is declined.
