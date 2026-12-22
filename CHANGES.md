# Changes

## 0.2.4 (2026-12-22)

Its package links to its source.

### Changed

- The package names its repository on GitHub as its homepage first, which
  HaikuDepot links to, and getsente.io second.

## 0.2.3 (2026-12-21)

A document opened while Markdown runs brings it to the front.

### Fixed

- Markdown comes to the front when a document is opened in it while it runs: it
  stayed behind the program it was opened from.
- About shows the version that is installed: it showed the one before.

## 0.2.2 (2026-12-21)

The window answers while a document is exported.

### Fixed

- The window no longer stands still while a long document is exported as a PDF.
- Text stands in the middle of its buttons and fields, whatever its font.
- Markdown says so and stops when the system names no folder for its settings,
  and no longer goes on without one.

## 0.2.1 (2026-12-19)

A full disk no longer loses a document.

### Fixed

- A full disk loses nothing: a document that could not be saved was cut to
  nothing, and Markdown took it for saved. It says so now, and the file stays
  as it was.
- A page with a link whose address is not all ASCII is exported as a PDF.
- Code of more than one word within a line keeps the space after it.

## 0.2.0 (2026-12-16)

A new icon, and one library fewer to install.

### New

- A new icon, Markdown's own mark, drawn to Haiku's guidelines.
- Markdown needs no libcurl.

## 0.1.0 (2026-12-13)

First public release.

### New

- A Markdown file opens as a page to read.
- It is edited as it is written, its headings, lists and emphasis shown as
  they will look.
- A task is ticked on the page.
- A file is exported as a PDF.
