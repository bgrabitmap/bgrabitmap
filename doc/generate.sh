DOCSPATH=web
if [ ! -d "$DOCSPATH" ]; then
	mkdir $DOCSPATH
else
	echo Removing previously generated pages...
	rm $DOCSPATH/*.html
	rm $DOCSPATH/*.dot
	rm $DOCSPATH/*.svg
	if [ -d "$DOCSPATH/tipuesearch" ]; then
		rm $DOCSPATH/tipuesearch/*
	fi
fi

# Link source positions to the exact commit being documented
REV=$(git rev-parse HEAD 2>/dev/null || echo master)
SOURCEURL="https://github.com/bgrabitmap/bgrabitmap/blob/$REV/bgrabitmap"

./pasdoc @pasdoc.cfg -X --graphviz-uses --link-gv-uses=svg --graphviz-classes --link-gv-classes=svg \
	--show-source-position --source-url-pattern="$SOURCEURL/{FILE}#L{LINE}"

echo Generating graphs...
testcmd () {
    command -v "$1" >/dev/null
}
if testcmd dot; then
	DOT="dot"
else
	DOT="./dot.bat"
fi
perl -ni -e 'print unless /"(SysUtils|Classes|BGRAGraphics|BGRAClasses|BGRABitmapTypes|Math|Types|FPImgCanv|FPImage|fgl)"/i' $DOCSPATH/GVUses.dot
perl -ni -e 'print unless /"(TObject)"/i' $DOCSPATH/GVClasses.dot
$DOT -Grankdir=LR -T svg $DOCSPATH/GVUses.dot > $DOCSPATH/GVUses.svg
$DOT -Grankdir=LR -T svg $DOCSPATH/GVClasses.dot > $DOCSPATH/GVClasses.svg

echo Formatting HTML...
cp navigation.js $DOCSPATH
SOURCEURL="$SOURCEURL" perl -i -pe '
($filename) = $ARGV =~ m|([^/]+)\.html$|;
s|Classes, Interfaces, Objects and Records|Structures|;
s|(<h2 class="description">Description</h2>)|<script type="text/javascript" src="navigation.js"></script>\n$1|;
s|(<h1 class="allitems">[\w ]+</h1>)|$1\n<script type="text/javascript" src="navigation.js"></script>|;
s|(<h1 class="unit">Unit ([A-Za-z][A-Za-z0-9_]+))</h1>|$1\n<p class="float-boton"><a class="boton" href="$ENV{SOURCEURL}/\L$2\E.pas">📄 Source code</a></p></h1>|;
s{<li class="nav-item"><a class="nav-link px-2 py-1" href="GV(Uses|Classes)\.svg">[^<]*</a></li>}{}g;
s|(href="AllIdentifiers\.html">)Identifiers<|$1All Identifiers<|;
s|This item has no description\. Showing description inherited from |Description inherited from |g;
s|"pasdoc\.css"|"pasdoc.css?v=4"|;
s|href="\Q$filename\E.html#([^"]+)"|href="#$1"|g;
' $DOCSPATH/*.html

echo Adding buttons for graphs...
perl -i -pe 's|(<h1 class="allitems">All Units)</h1>|$1\n<p class="float-boton"><a class="boton" href="GVUses.svg">🔍 Dependency graph</a></p></h1>|' $DOCSPATH/AllUnits.html
perl -i -pe 's|(<h1 class="allitems">Class Hierarchy)</h1>|$1\n<p class="float-boton"><a class="boton" href="GVClasses.svg">🔍 Hierarchy graph</a></p></h1>|' $DOCSPATH/ClassHierarchy.html