#!/bin/bash
NAME=markdown VERSION=0.1.0 REVISION=1
SUMMARY="Markdown, a reader and editor of Markdown files"
DESCRIPTION="Opens a Markdown file as a page to read, and edits it as it is \
written, its headings, lists and emphasis shown as they will look."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run on Haiku from sente-os/packages, which has lib.sh: this folder is its
# packages/markdown, and this repository its src/markdown.
ocaml_libraries
opam exec -- dune build --profile release bin/markdown.exe > "$WORK/build.log" 2>&1
APP=$STAGE$PREFIX/apps/Markdown
mkdir -p "$(dirname "$APP")"
cp _build/default/bin/markdown.exe "$APP"
chmod 755 "$APP"
rc -o "$WORK/Markdown.rsrc" "$REPO/packages/markdown/Markdown.rdef" \
	"$REPO/packages/markdown/Icon.rdef"
xres -o "$APP" "$WORK/Markdown.rsrc"
mimeset -f "$APP"

MENU=$STAGE$PREFIX/data/deskbar/menu/Applications
mkdir -p "$MENU"
ln -s ../../../../apps/Markdown "$MENU/Markdown"
# PDFHummus is in the program: the static library in the disks it is built in.
create_package lib:libcurl
