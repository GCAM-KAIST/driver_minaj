# Write an add-on XML file: what an override changes, to load directly after the base file

Writes the base XML file and \<stem\>\_override.xml as make_minaj()
does, compares the two the way GCAM parses them, and writes
\<stem\>\_addon.xml with only what differs. A GCAM configuration that
loads this exact base file and, directly after it, a universal add-on
builds the same model as one that loads \<stem\>\_override.xml in place
of the base file, whatever else the configuration loads; a
configuration-specific add-on (see below) does so only in its
configuration, while the files loaded before the base file keep their
content. Both apart from the entry order in some lists, which is
reported. Each call that writes an add-on replaces \<stem\>\_addon.xml
in its folder; load one add-on per base file, and pass overrides
together to combine them. Changes an add-on cannot carry on its own (for
example, without config=, removals, values set only in the base file,
type changes, rule lists that are not extended, new regions, modeltime
and solver changes) stop with each place and reason (the first 2000 when
there are more; a list longer than option warning.length allows is
printed as a message, and the error keeps the first place); use
\<stem\>\_override.xml for those. Places marked "config= can decide it
from the configuration's earlier files" depend on what the files loaded
before the base file set; with config= they are decided from those
files, and an add-on that needs them is configuration-specific: valid
directly after the base file while the files loaded before it keep their
content (status_minaj(config) checks this). A value with no default is
un-set by writing -0; with option minaj.addon_neg0 = FALSE the element
holding it is rebuilt instead where possible, else the change is
refused. The base file's path and md5, the number of defaults restored
from the rules file (with the first 5) and the configuration line for
the add-on are printed. GCAM's parse rules come from
inst/extdata/gcam_parse_rules.csv, built from the GCAM 9.1 C++ code;
when the tree has cvs/objects and its parse code differs, the call is
refused. Only the blocks (regions and other top-level parts) that differ
are compared.

## Usage

``` r
addon_minaj(xml, override, config = NULL, dest = NULL, ask = interactive())
```

## Arguments

- xml:

  XML file name, e.g. "electricity_water.xml".

- override:

  Named list replacing CSV inputs or data objects, as in make_minaj().

- config:

  Path to a GCAM configuration that loads the base file exactly once, in
  its ScenarioComponents (not only through its batch file). Read as GCAM
  9.1 reads it: its xmlInputFileName, then its ScenarioComponents values
  in order (and the batch file's in batch mode); paths with surrounding
  spaces, & or a drive-relative form (C:x.xml) are refused. Checks that
  the base file it loads is the current base result, names each listed
  file that does not exist, and refuses when another add-on to the same
  base file is loaded after it. Where a place depends on the files
  loaded before the base file, the first call that needs them reads each
  of them once in full to index it (minutes for a base file late in a
  full configuration); after that only the blocks needed are read (a
  file not laid out as gcamdata writes it: whole). Indexes and answers
  are kept in the store per file version (without a store, every call
  indexes again); a changed earlier file is indexed again. The check of
  a configuration-specific add-on reads the earlier files in full once
  per R session and refuses when one of them sets a name or year with a
  child element. When the base file's path is relative, prints the
  add-on's line relative to the configuration's folder. Relative paths
  in it are read from the configuration's folder, which must be the
  folder GCAM runs in (usually exe/).

- dest:

  Folder for the add-on (default: addon/ in the minaj XML folder). A
  relative path is taken from the working directory. Use one folder per
  override to keep add-ons for several overrides.

- ask:

  Ask before starting when the estimated time exceeds option
  minaj.ask_secs (default 120 s).

## Value

Invisibly, a data frame with one row: target, kind, status ("written",
"unchanged" or "no change") and file (the add-on), or invisibly NULL
when the run is declined.
