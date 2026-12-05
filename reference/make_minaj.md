# Build XML files, data objects or chunks, re-running only what changed

Build XML files, data objects or chunks, re-running only what changed

## Usage

``` r
make_minaj(..., override = list(), dest = NULL, ask = interactive())
```

## Arguments

- ...:

  XML file names ("electricity.xml"), data names
  ("L223.StubTechCapFactor_elec"), CSV input names
  ("energy/A23.globaltech_capacity_factor") or chunk names
  ("module_energy_L223.electricity").

- override:

  Named list replacing CSV inputs or data objects for this call (see
  variants_minaj()). The XML is then written as \<stem\>\_override.xml,
  never under the base name.

- dest:

  Folder for XML files (default: the folder set in open_minaj(),
  xml_minaj/ in the gcamdata folder). A relative path is taken from the
  working directory.

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, a data frame with one row per target, or invisibly NULL when
the run is declined.
