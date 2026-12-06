#!/usr/bin/env bash
# Build the closed-form paper on a LOCAL directory (the Z: share is an SMB drive on
# which xelatex/dvipdfmx fails intermittently), then copy the PDF back.
# Usage: bash build.sh            (run from anywhere)
set -u
SRC="$(cd "$(dirname "$0")" && pwd)"
TEX="C:/Users/atindame/AppData/Local/Programs/MiKTeX/miktex/bin/x64"
BUILD="${BUILD_DIR:-$LOCALAPPDATA/Temp/ecr_closed_form_build}"
mkdir -p "$BUILD/figs" "$BUILD/tables"
cp "$SRC"/ecr_closed_form.tex "$SRC"/ecr_refs.bib "$SRC"/WileyNJDv5.cls "$SRC"/WileyNJD-AMA.bst \
   "$SRC"/NJDnatbib.sty "$SRC"/NJDapacite.sty "$SRC"/LETTERSP.STY "$BUILD"/
cp -r "$SRC"/Fonts "$BUILD"/
cp "$SRC"/figs/*.pdf "$BUILD/figs/"
cp "$SRC"/tables/*.tex "$BUILD/tables/"
cd "$BUILD"
rm -f ecr_closed_form.aux ecr_closed_form.bbl ecr_closed_form.blg
"$TEX/xelatex.exe" -interaction=nonstopmode -file-line-error ecr_closed_form.tex > pass1.txt 2>&1
echo "pass1 exit $?"
"$TEX/bibtex.exe" ecr_closed_form > bib.txt 2>&1
grep -iE "warning|error" bib.txt | grep -v "MiKTeX updates"
for i in 2 3 4; do
  "$TEX/xelatex.exe" -interaction=nonstopmode -file-line-error ecr_closed_form.tex > pass$i.txt 2>&1
  echo "pass$i exit $?"
done
echo "--- errors:";   grep -E "\.tex:[0-9]+: " ecr_closed_form.log | head -20
echo "--- overfull: $(grep -c 'Overfull .hbox' ecr_closed_form.log)"
grep -E "Overfull .hbox .* in paragraph" ecr_closed_form.log | head -20
echo "--- warnings:"; grep -E "LaTeX Warning: .*(undefined|multiply)" ecr_closed_form.log | head
grep -E "Output written" ecr_closed_form.log
cp ecr_closed_form.pdf "$SRC"/ecr_closed_form.pdf && echo "PDF copied to $SRC"
