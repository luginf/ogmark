#!/bin/bash
NAME=markdown VERSION=0.2.5 REVISION=1
SUMMARY="A Markdown reader and editor"
DESCRIPTION="Markdown lets you read and edit Markdown documents without any \
clutter. It is small and simple, yet has everything you need, including \
export to PDF."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/markdown https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/markdown, and this repository its src/markdown.
ocaml_program bin/markdown.exe apps/Markdown Markdown.rdef Icon.rdef

deskbar_menu Markdown
# PDFHummus is in the program: the static library it is built with.
create_package
