# AGENTS.md

Markdown is in OCaml: a program for Haiku on guitype.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system: what only Haiku has is stubs elsewhere
(`pdf/elsewhere_stubs.c`).

## Layout

```
document/  what a text says, its layout, what the tools do
pdf/       a page on paper, with PDF-Writer
screens/   the window, given what it reaches outside itself: other programs,
           the clipboard, a file's type, PDF-Writer
bin/       the program: its start, and the type each Markdown file is given
test/      tests: test_document is the libraries', test_pdf the PDF file's,
           written on Haiku alone, and test_editor the window's, on
           guitype's headless screen
package/   its package's build, icons and file types; sente-os/packages builds
           it, on Linux
```

## Rules

- A document is a window, and a window is a process (`B_MULTIPLE_LAUNCH`).
- A link to a web address opens in the browser and one to a Markdown file in
  Markdown; any other file is only shown in Tracker, as it may be a program.
- The system takes a `.md` file for plain text, as it looks at a file's
  extension only when it cannot tell its contents: Markdown gives each the
  type `text/markdown` as it starts.
- PDF-Writer puts a link in the file at once, so a page's are written after
  its content, which they would break.
- The program follows Haiku's Human Interface Guidelines, through guitype's
  components.

## Releasing

A release is made by hand, *Release Markdown* in its Actions, at the version
`package/build.sh` names: semantic, `0.2.0`, and new, the About's too.
`CHANGES.md` has an entry for it, which is its notes: a sentence saying what
the release is, then `### New`, `### Fixed` or `### Upgrading`. A change a
user meets adds its line there in the same commit, under `## Unreleased`
until the version is set.
