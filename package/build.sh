#!/bin/bash
NAME=ogmark VERSION=0.3.1 REVISION=1
SUMMARY="A reader and editor of Markdown, txt2tags and other documents"
DESCRIPTION="ogmark lets you read and edit plain text documents without any \
clutter: Markdown, txt2tags, and the syntaxes you describe in a text file. It \
exports them to PDF."
LICENSE="MIT" # Each holder on a line of its own.
COPYRIGHT=$'2026 Sente"\n\t"2026 luginfo10'
HOMEPAGE="https://github.com/luginf/ogmark"
# Who publishes the package, where lib.sh lets a recipe say it.
PACKAGER="luginfo10"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/ogmark, and this repository its src/ogmark.
ocaml_program bin/markdown.exe apps/ogmark ogmark.rdef Icon.rdef

deskbar_menu ogmark
# PDFHummus is in the program: the static library it is built with.
create_package
