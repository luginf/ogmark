#!/bin/bash
NAME=markdown VERSION=0.2.0 REVISION=1
SUMMARY="Markdown, a reader and editor of Markdown files"
DESCRIPTION="Opens a Markdown file as a page to read, and edits it as it is \
written, its headings, lists and emphasis shown as they will look."
CATEGORIES="productivity"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/markdown, and this repository its src/markdown.
ocaml_program bin/markdown.exe apps/Markdown Markdown.rdef Icon.rdef

deskbar_menu Markdown
# PDFHummus is in the program: the static library it is built with.
create_package
