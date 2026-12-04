# Load stored objects into an environment, like drake::loadd()

Each object is assigned under its drake target name (make.names of the
gcamdata name), holding the same value drake::loadd() would.

## Usage

``` r
loadd(..., list = character(0), envir = globalenv(), ask = interactive())
```

## Arguments

- ...:

  gcamdata names, drake target names or bare symbols.

- list:

  Character vector of further names.

- envir:

  Environment to assign into (default: the global environment).

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, the names assigned, or invisibly NULL when the run is
declined.
