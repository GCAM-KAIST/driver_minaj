# One data object (a table), computed or taken from the store

One data object (a table), computed or taken from the store

## Usage

``` r
get_minaj(name, override = list(), ask = interactive())
```

## Arguments

- name:

  Data name ("L223.StubTechCapFactor_elec") or CSV input name
  ("energy/A23.globaltech_capacity_factor").

- override:

  Named list replacing CSV inputs or data objects for this call, as in
  make_minaj().

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

The table, or invisibly NULL when the run is declined.
