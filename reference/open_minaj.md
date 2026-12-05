# Open a gcamdata tree for this R session

Loads gcamdata from the tree with pkgload::load_all and reads or builds
the chunk graph. All later calls work on this tree. Calling it again for
the same tree and store picks up saved edits without reloading.

## Usage

``` r
open_minaj(
  tree,
  store = nm_opt("store", file.path(tools::R_user_dir("minaj", "cache"), "minaj_store")),
  dest = nm_opt("dest", "xml_minaj")
)
```

## Arguments

- tree:

  GCAM tree (folder holding input/gcamdata) or the gcamdata folder
  itself.

- store:

  Folder for stored results, shared by all trees (default: option
  minaj.store, else file.path(tools::R_user_dir("minaj", "cache"),
  "minaj_store")). Created if missing. Another store than the one in use
  opens the tree again with that store.

- dest:

  Folder (relative to the gcamdata folder, or absolute) where
  make_minaj() writes XML files (default: option minaj.dest, else
  "xml_minaj").

## Value

Invisibly, the list info_minaj() returns.
