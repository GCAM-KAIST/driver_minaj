# driver_minaj()

minaj is a lightweight GCAM input-file maker for quick testing. It
builds gcamdata outputs one chunk or one XML file at a time from an open
R session, reusing every result whose code and inputs are unchanged. Its
XML files are byte-identical to `driver_drake()`’s.

**Manual:**
<https://gcam-kaist.github.io/driver_minaj/articles/minaj.html>, or
[`vignette("minaj")`](https://gcam-kaist.github.io/driver_minaj/articles/minaj.md)
in R.

## Install

``` r

remotes::install_github("GCAM-KAIST/driver_minaj")
```

Needs R 4.1 or later, a GCAM source tree with `input/gcamdata`
(<https://github.com/JGCRI/gcam-core>) and the R packages gcamdata
needs, and a C++17 compiler
([Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows).
Java is optional.

## Quick start

``` r

library(minaj)
open_minaj("path/to/gcam-core")          # load gcamdata from that tree
driver_minaj()                           # build every XML file into input/gcamdata/xml_minaj/
# ... edit a CSV input or a chunk file, save ...
make_minaj("electricity_water.xml")      # re-run only what the edit reaches
promote_minaj("electricity_water.xml")   # copy the finished file into xml/
```

| To | Use |
|----|----|
| Build only the files a configuration loads | `driver_minaj(config = "path/to/configuration_ref.xml")` |
| See what would run, and why | [`plan_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/plan_minaj.md), [`why_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/why_minaj.md) |
| Get any table, or run one chunk | [`get_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/get_minaj.md), [`run_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/run_minaj.md), [`debug_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/debug_minaj.md) |
| Write low / mid / high versions of one file | [`variants_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/variants_minaj.md) |
| Write only what an override changes | [`addon_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/addon_minaj.md) |
| Keep gcamdata loaded for an AI assistant or scripts | [`persistent_minaj()`](https://gcam-kaist.github.io/driver_minaj/reference/persistent_minaj.md) |

The
[manual](https://gcam-kaist.github.io/driver_minaj/articles/minaj.html)
covers each of these, the mapping from `driver_drake()`, overrides and
variant tables, add-on files, the XML writers, what counts as a change,
all options, and timing results.

## License

ECL-2.0, KAIST IAM Group.
