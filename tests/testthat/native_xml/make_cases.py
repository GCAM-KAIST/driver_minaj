# Writes the made-up cases of test-native-xml.R: <case>.txt (input file of the form gcamdata writes for Java) and
# hdr.txt (header file). The expected <case>.xml and <case>.msg are what CSVToXML.jar (gcamdata, OpenJDK 17) wrote and
# printed for each, stack traces left out:
#   java -cp CSVToXML.jar ModelInterface.ModelGUI2.csvconv.CSVToXMLMain <case>.txt hdr.txt <case>.xml > <case>.msg
# Several cases are errors on purpose (badcol, nest, nest_false), so that the error output is checked too.
import os
hdr = """##, test header (first line is ignored)
$NICK, world/+{name}region
$SEC, region/+{name}sector
T_BASIC, $NICK, $SEC, sector/+{year}period, period/+value, scenario, scenario/world
T_ESC, $NICK, $SEC, sector/+note, scenario, scenario/world
T_MULTI,$NICK,region/+{name}supplysector,{name=a}info/+value,{name=b}info/+value,@supplysector/info,scenario,scenario/world
T_TWOATTR, $NICK, region/+{name}sector, sector/+{year}period, sector/+{vintage}period, period/+value, scenario, scenario/world
T_FIXEDPARENT, $NICK, region/+{name}sector, {name=fixed}sector/+{name}tech, tech/+value, scenario, scenario/world
T_GP, $NICK, region/+{name}sector, sector/+{name}tech, region/x/{name=gpsector}sector/+{name}gptech, scenario, scenario/world
T_NEST, $NICK, region/+{name}sector, sector/+{name}subsector, subsector/+value, scenario, scenario/world
T_MAP, MAP, region
T_DELETE, $NICK, region/+{name;nocreate=1}sector, sector/+{name;delete=1}tech, scenario, scenario/world
T_ROOTONLY, scenario, scenario/+{name}world
NodeRename, NODE_RENAME
EQUIV_TABLE,NODE_EQUIVALENCE
T_BADCOL, $NICK, $SEC, sector/+{year}period, period/+value, period/+other, scenario, scenario/world
"""
open("hdr.txt","w").write(hdr)

def table(id_, cols, rows):
    out = ["INPUT_TABLE", "Variable ID", id_, "", ", ".join(cols)]
    out += [", ".join(str(x) for x in r) for r in rows]
    out += [""]
    return out

cases = {}
regions = ["USA", "China", "EU"]
many = [f"s{i:03d}" for i in range(40)]
basic = [(r, s, y, f"{i*0.5:g}") for i, (r, s, y) in enumerate((r, s, y) for r in regions for s in many for y in (1975, 1990, 2005))]
basic += [("USA", "s001", 1990, "999")]                     # text overwrite, last row wins
cases["basic"] = table("T_BASIC", ["region","sector","year","value"], basic)
cases["escape"] = table("T_ESC", ["region","sector","note"], [("USA", "a&b", 'x<y>z"q'), ("USA", "tab", "it's"), ("EU", "e", "&amp;")])
cases["multi"] = table("T_MULTI", ["region","supplysector","a","b"], [("USA","elec",0.1,0.2),("USA","elec",0.3,0.4),("EU","elec",1,2)])
cases["twoattr"] = table("T_TWOATTR", ["region","sector","year","vintage","value"], [("USA","s",2005,1990,1),("USA","s",2005,1990,2),("USA","s",2010,1990,3)])
cases["fixedparent"] = table("T_FIXEDPARENT", ["region","sector","tech","value"], [("USA","s1","t1",1),("USA","s2","t2",2),("EU","s1","t1",3)])
cases["gp"] = table("T_GP", ["region","sector","tech","gptech"], [("USA","s1","t1","g1"),("USA","s1","t2","g2"),("EU","s1","t1","g3")])
cases["nest"] = ["INPUT_TABLE","Variable ID","T_NEST,subsector/nesting-subsector/2/TRUE","","region, sector, n0, subsector, value",
                 "USA, s1, nA, sub1, 5", "USA, s1, nA, sub2, 6", "USA, s1, nB, sub1, 7", ""]
cases["nest_false"] = ["INPUT_TABLE","Variable ID","T_NEST,subsector/nesting-subsector/3/false","","region, sector, n0, n1, subsector, value",
                 "USA, s1, nA, mA, sub1, 5", "USA, s1, nA, mB, sub2, 6", ""]
cases["map"] = table("T_MAP", ["from","to"], [("nameUSA","United_States"),("USA&&namesX","sectorX")]) + \
               table("T_BASIC", ["region","sector","year","value"], [("USA","sX",2005,1),("EU","sX",2005,2),("USA","s1",2005,3)])
cases["rename"] = table("T_BASIC", ["region","sector","year","value"], [("USA","s1",2005,1)]) + \
                  table("NodeRename", ["from","to"], [("period","time-period"),("sector","supplysector")]) + \
                  table("T_BASIC", ["region","sector","year","value"], [("USA","s1",2005,2),("USA","s2",2005,3)])
eq = table("EQUIV_TABLE", ["group","t1","t2"], [("grp","sector","supplysector")])
cases["equiv"] = table("T_BASIC", ["region","sector","year","value"], [("USA",s,2005,1) for s in many]) + \
                 table("NodeRename", ["from","to"], [("sector","supplysector")]) + eq + \
                 table("T_BASIC", ["region","sector","year","value"], [("USA",s,2010,2) for s in many] + [("USA","new",2010,3)])
cases["equiv_overlap"] = eq + table("EQUIV_TABLE", ["group","t1","t2"], [("grp2","sector","pass-through-sector")]) + \
                 table("T_BASIC", ["region","sector","year","value"], [("USA",s,2005,1) for s in many]) + \
                 table("T_MULTI", ["region","supplysector","a","b"], [("USA","s005",0.1,0.2)])
cases["delete"] = table("T_DELETE", ["region","sector","tech"], [("USA","s1","t1"),("USA","s1","t2")])
cases["rootonly"] = table("T_ROOTONLY", ["scenario","world"], [("x","w1"),("x","w2"),("x","w1")])
cases["unknown_table"] = table("T_NOPE", ["a"], [(1,)]) + table("T_BASIC", ["region","sector","year","value"], [("USA","s1",2005,1)])
cases["badcol"] = table("T_BADCOL", ["region","sector","year","value"], [("USA","s1",2005,1)])
cases["empty"] = ["nothing here"]
cases["crlf"] = cases["basic"][:30]
cases["comma_end"] = ["INPUT_TABLE","Variable ID","T_BASIC","","region, sector, year, value","USA, s1, 2005, 1",",,,", "USA, s2, 2005, 2", ""]
cases["blank_fields"] = ["INPUT_TABLE","Variable ID","T_BASIC","","region, sector, year, value","USA, , s1, 2005, 1", ""]
for k, lines in cases.items():
    nl = "\r\n" if k == "crlf" else "\n"
    open(f"{k}.txt", "w", newline="").write(nl.join(lines) + nl)
print(len(cases))
