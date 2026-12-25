# Changes

## 0.3.2 (2026-12-25)

### Fixed

- reStructuredText: an admonition followed by indented lines, as `.. note::`,
  is a quote and no longer code.
- reStructuredText: a comment of several lines and the options of a picture are
  no longer shown.

A folder of syntaxes made by 0.3.1 keeps its `rst.syntax`: replace it with the
one of `syntaxes` in the source.

## 0.3.1 (2026-12-25)

### Added

- AsciiDoc, MediaWiki, Gemtext and reStructuredText among the syntaxes that
  come with ogmark. A folder of syntaxes made before does not get them by
  itself: copy them from `syntaxes` in the source.
- In a syntax of one's own: titles underlined, code that is indented, and a
  link or a picture with no closing mark.

### Fixed

- A comment written `<!-- -->` in a syntax of one's own is no longer taken for
  a tag.

## 0.3.0 (2026-12-24)

The first release of ogmark.

### Changed

- A long document is shown much sooner.
- Markdown's HTML comments are not shown.
- A new icon.
- The program is ogmark, a fork of Markdown.

### Added

- Larger or smaller text and narrow or wide margins for the page read, in View.
- Plain text, which reads a text as it is written.
- Syntaxes described in text files, with Org, DokuWiki and Typst to begin
  with, in the folder `ogmark_syntaxes` of the settings.
- Documents in txt2tags (`.t2t`), with its comments: View, Syntax chooses how
  a text is read, without converting it. Its settings, includes and filters
  are not run.

## 0.2.5 (2026-12-24)

What is typed after a style changes looks as it should.

### Changed

- Its description in Bento and HaikuDepot is the one on its page at
  getsente.io.

### Fixed

- The menu of styles is as wide as its longest style, and the buttons are
  beside it: it took up all of the toolbar.
- What is typed after a heading's mark, or once one is deleted, looks as it
  should. The first letter did, and the rest could keep the look from before.

## 0.2.4 (2026-12-22)

Its link in HaikuDepot opens its source on GitHub.

### Changed

- Markdown's link in HaikuDepot opens its page on GitHub, where its source is.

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

A new icon.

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
