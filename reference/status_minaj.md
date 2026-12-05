# Are the XML files current?

With a GCAM configuration, checks the exact gcamdata XML files that
configuration loads (paths resolved from the configuration's folder).
Otherwise checks the given files (default: all) in \`where\`. With a
configuration, it also prints a line for each add-on the configuration
loads that addon_minaj() wrote with the open store (add-ons are
recognised by its records; one written with another store is not
reported): universal or configuration-specific, current or stale (files
loaded before its base file changed since it was written), or not loaded
directly after its base file.

## Usage

``` r
status_minaj(config = NULL, files = NULL, where = NULL)
```

## Arguments

- config:

  Path to a GCAM configuration file.

- files:

  XML file names to check when config is NULL (default: all XML files of
  the tree).

- where:

  Folder holding the files when config is NULL (default: the
  open_minaj() destination). A relative path is taken from the working
  directory.

## Value

A data frame, one row per XML file: xml, results ("current" or "stale"),
chunks_to_run, file ("current", "differs", "missing" or "unknown"), est
(estimated run time) and path.
