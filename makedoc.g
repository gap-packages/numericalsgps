##  this creates the documentation, needs: GAPDoc and AutoDoc packages, pdflatex
##  
##  Call this with GAP from within the package directory.
##

if fail = LoadPackage("AutoDoc", ">= 2016.01.21") then
    Error("AutoDoc 2016.01.21 or newer is required");
fi;

AutoDoc(rec(
    scaffold := rec(
        TitlePage := false,
        includes := [ "chapters.xml" ],
        appendix := [
            "generalstuff.xml",
            "random.xml",
            "contributions.xml",
        ],
        bib := "NumericalSgps",
    ),
    gapdoc := rec( LaTeXOptions := rec(EarlyExtraPreamble:="\\usepackage{graphicx}") ),
));
PrintTo("version", GAPInfo.PackageInfoCurrent.Version);
#
QUIT;
