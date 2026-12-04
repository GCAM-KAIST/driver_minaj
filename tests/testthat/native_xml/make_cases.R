# Writes the made-up cases of test-native-xml.R: <case>.txt (input file of the form gcamdata writes for Java) and
# hdr.txt (header file), into the folder given as the first argument (default: this folder). The expected <case>.xml
# and <case>.msg are what CSVToXML.jar (gcamdata, OpenJDK 17) wrote and printed for each, stack traces left out:
#   java -cp CSVToXML.jar ModelInterface.ModelGUI2.csvconv.CSVToXMLMain <case>.txt hdr.txt <case>.xml > <case>.msg
# Several cases are errors on purpose (badcol, nest, nest_false), so that the error output is checked too.
# Run: Rscript make_cases.R [folder]
args <- commandArgs(TRUE)
out_dir <- if (length(args)) args[1] else "."

hdr <- c("##, test header (first line is ignored)",
         "$NICK, world/+{name}region",
         "$SEC, region/+{name}sector",
         "T_BASIC, $NICK, $SEC, sector/+{year}period, period/+value, scenario, scenario/world",
         "T_ESC, $NICK, $SEC, sector/+note, scenario, scenario/world",
         "T_MULTI,$NICK,region/+{name}supplysector,{name=a}info/+value,{name=b}info/+value,@supplysector/info,scenario,scenario/world",
         "T_TWOATTR, $NICK, region/+{name}sector, sector/+{year}period, sector/+{vintage}period, period/+value, scenario, scenario/world",
         "T_FIXEDPARENT, $NICK, region/+{name}sector, {name=fixed}sector/+{name}tech, tech/+value, scenario, scenario/world",
         "T_GP, $NICK, region/+{name}sector, sector/+{name}tech, region/x/{name=gpsector}sector/+{name}gptech, scenario, scenario/world",
         "T_NEST, $NICK, region/+{name}sector, sector/+{name}subsector, subsector/+value, scenario, scenario/world",
         "T_MAP, MAP, region",
         "T_DELETE, $NICK, region/+{name;nocreate=1}sector, sector/+{name;delete=1}tech, scenario, scenario/world",
         "T_ROOTONLY, scenario, scenario/+{name}world",
         "NodeRename, NODE_RENAME",
         "EQUIV_TABLE,NODE_EQUIVALENCE",
         "T_BADCOL, $NICK, $SEC, sector/+{year}period, period/+value, period/+other, scenario, scenario/world")

# One table as gcamdata writes it; rows is a list of character vectors.
table <- function(id, cols, rows) c("INPUT_TABLE", "Variable ID", id, "", paste(cols, collapse = ", "),
                                    vapply(rows, paste, "", collapse = ", "), "")
rws <- function(...) list(...)

regions <- c("USA", "China", "EU")
many <- sprintf("s%03d", 0:39)
g <- expand.grid(y = c("1975", "1990", "2005"), s = many, r = regions, stringsAsFactors = FALSE)
basic <- lapply(seq_len(nrow(g)), function(i) c(g$r[i], g$s[i], g$y[i], format((i - 1) * 0.5)))
basic <- c(basic, list(c("USA", "s001", "1990", "999")))      # text overwrite, last row wins
bcols <- c("region", "sector", "year", "value")

cases <- list()
cases$basic <- table("T_BASIC", bcols, basic)
cases$escape <- table("T_ESC", c("region", "sector", "note"), rws(c("USA", "a&b", "x<y>z\"q"), c("USA", "tab", "it's"), c("EU", "e", "&amp;")))
cases$multi <- table("T_MULTI", c("region", "supplysector", "a", "b"), rws(c("USA", "elec", "0.1", "0.2"), c("USA", "elec", "0.3", "0.4"), c("EU", "elec", "1", "2")))
cases$twoattr <- table("T_TWOATTR", c("region", "sector", "year", "vintage", "value"),
                       rws(c("USA", "s", "2005", "1990", "1"), c("USA", "s", "2005", "1990", "2"), c("USA", "s", "2010", "1990", "3")))
cases$fixedparent <- table("T_FIXEDPARENT", c("region", "sector", "tech", "value"), rws(c("USA", "s1", "t1", "1"), c("USA", "s2", "t2", "2"), c("EU", "s1", "t1", "3")))
cases$gp <- table("T_GP", c("region", "sector", "tech", "gptech"), rws(c("USA", "s1", "t1", "g1"), c("USA", "s1", "t2", "g2"), c("EU", "s1", "t1", "g3")))
cases$nest <- c("INPUT_TABLE", "Variable ID", "T_NEST,subsector/nesting-subsector/2/TRUE", "", "region, sector, n0, subsector, value",
                "USA, s1, nA, sub1, 5", "USA, s1, nA, sub2, 6", "USA, s1, nB, sub1, 7", "")
cases$nest_false <- c("INPUT_TABLE", "Variable ID", "T_NEST,subsector/nesting-subsector/3/false", "", "region, sector, n0, n1, subsector, value",
                      "USA, s1, nA, mA, sub1, 5", "USA, s1, nA, mB, sub2, 6", "")
cases$map <- c(table("T_MAP", c("from", "to"), rws(c("nameUSA", "United_States"), c("USA&&namesX", "sectorX"))),
               table("T_BASIC", bcols, rws(c("USA", "sX", "2005", "1"), c("EU", "sX", "2005", "2"), c("USA", "s1", "2005", "3"))))
cases$rename <- c(table("T_BASIC", bcols, rws(c("USA", "s1", "2005", "1"))),
                  table("NodeRename", c("from", "to"), rws(c("period", "time-period"), c("sector", "supplysector"))),
                  table("T_BASIC", bcols, rws(c("USA", "s1", "2005", "2"), c("USA", "s2", "2005", "3"))))
eq <- table("EQUIV_TABLE", c("group", "t1", "t2"), rws(c("grp", "sector", "supplysector")))
cases$equiv <- c(table("T_BASIC", bcols, lapply(many, function(s) c("USA", s, "2005", "1"))),
                 table("NodeRename", c("from", "to"), rws(c("sector", "supplysector"))), eq,
                 table("T_BASIC", bcols, c(lapply(many, function(s) c("USA", s, "2010", "2")), rws(c("USA", "new", "2010", "3")))))
cases$equiv_overlap <- c(eq, table("EQUIV_TABLE", c("group", "t1", "t2"), rws(c("grp2", "sector", "pass-through-sector"))),
                         table("T_BASIC", bcols, lapply(many, function(s) c("USA", s, "2005", "1"))),
                         table("T_MULTI", c("region", "supplysector", "a", "b"), rws(c("USA", "s005", "0.1", "0.2"))))
cases$delete <- table("T_DELETE", c("region", "sector", "tech"), rws(c("USA", "s1", "t1"), c("USA", "s1", "t2")))
cases$rootonly <- table("T_ROOTONLY", c("scenario", "world"), rws(c("x", "w1"), c("x", "w2"), c("x", "w1")))
cases$unknown_table <- c(table("T_NOPE", "a", rws("1")), table("T_BASIC", bcols, rws(c("USA", "s1", "2005", "1"))))
cases$badcol <- table("T_BADCOL", bcols, rws(c("USA", "s1", "2005", "1")))
cases$empty <- "nothing here"
cases$crlf <- cases$basic[1:30]
cases$comma_end <- c("INPUT_TABLE", "Variable ID", "T_BASIC", "", "region, sector, year, value", "USA, s1, 2005, 1", ",,,", "USA, s2, 2005, 2", "")
cases$blank_fields <- c("INPUT_TABLE", "Variable ID", "T_BASIC", "", "region, sector, year, value", "USA, , s1, 2005, 1", "")

put <- function(lines, file, eol = "\n") writeBin(charToRaw(paste0(paste(lines, collapse = eol), eol)), file.path(out_dir, file))
put(hdr, "hdr.txt")
for (k in names(cases)) put(cases[[k]], paste0(k, ".txt"), if (k == "crlf") "\r\n" else "\n")
cat(length(cases), "cases written to", normalizePath(out_dir), "\n")
