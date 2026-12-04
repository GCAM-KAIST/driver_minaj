# Read one stored object, like drake::readd()

Returns the same value drake::readd() would (a one-element named list),
computed or taken from the store so that it is current. Accepts gcamdata
names ("L223.StubTechCapFactor_elec"), drake target names, or bare
symbols. get_minaj() returns the table itself.

## Usage

``` r
readd(target, character_only = FALSE, ask = interactive())
```

## Arguments

- target:

  gcamdata name, drake target name, or a bare symbol.

- character_only:

  If TRUE, \`target\` is evaluated and must give the name as a character
  string.

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

A one-element named list holding the value, or invisibly NULL when the
run is declined.
