#!/usr/bin/env bash
# Word files of FSharp.Wasm.Documents opened by LibreOffice (needs soffice and python3-uno).  `build/office.sh [dir]` keeps the files in dir.
set -euo pipefail
cd "$(dirname "$0")/.."
work=${1:-$(mktemp -d)}
mkdir -p "$work/foreign"
[ $# -gt 0 ] || trap 'rm -rf "$work"' EXIT

dotnet build tools/office -c Release --nologo -v quiet
docx() { dotnet tools/office/bin/Release/net10.0/Office.Docx.dll "$@"; }
for side in original revised; do
  docx write "tools/office/$side.md" "$work/$side.docx"
  # the same file as LibreOffice saves it: its XML, not ours
  soffice --headless --norestore "-env:UserInstallation=file://$(realpath "$work")/profile" --convert-to docx:"MS Word 2007 XML" --outdir "$work/foreign" "$work/$side.docx" >/dev/null
done
# both ways, so that what comes in one is what goes in the other
for pair in "original revised" "revised original"; do
  read -r old new <<<"$pair"
  docx revise "$work/$old.docx" "tools/office/$new.md" "$work/$old-to-$new.docx"
  docx revise "$work/foreign/$old.docx" "tools/office/$new.md" "$work/foreign-$old-to-$new.docx"
done
"${PYTHON:-/usr/bin/python3}" -I tools/office/check.py "$work"
