# ogmark

**A reader and editor of plain text documents for [Haiku](https://www.haiku-os.org).**

ogmark is a fork by luginfo10 of Sente's [Markdown](https://github.com/sente-os/markdown).
It reads and edits Markdown, txt2tags, and the syntaxes you describe in a text
file, and exports them to PDF.

This page in txt2tags, [README.t2t](README.t2t), as ogmark shows it:

![README.t2t in ogmark](screenshots/readme.png)

## Features

- **Ready to read**: a document opens as a finished page, and you tick off its tasks with a click.
- **No symbols to learn**: press Edit, and the toolbar puts in headings, lists, links and tables for you.
- **One document leads to another**: click a link between two of them, and the next opens in a window of its own.
- **Your syntax**: Markdown, txt2tags, plain text, Org, DokuWiki, Typst, AsciiDoc, MediaWiki, Gemtext and reStructuredText, chosen in View, Syntax; the one last chosen is that of a new document.
- **A PDF to send**: export a document, and its links, pictures and headings come with it.

## Syntaxes of your own

A syntax is a file whose name ends in `.syntax`, in the folder `ogmark_syntaxes`
of Haiku's settings (`~/config/settings`). The folder is made the first time,
with [Org](syntaxes/org.syntax), [DokuWiki](syntaxes/dokuwiki.syntax),
[Typst](syntaxes/typst.syntax), [AsciiDoc](syntaxes/asciidoc.syntax),
[MediaWiki](syntaxes/mediawiki.syntax), [Gemtext](syntaxes/gemtext.syntax) and
[reStructuredText](syntaxes/rst.syntax): `org.syntax` says how one is written. Change
them, remove them or add yours; windows opened afterwards read them.

## Install

Download the package of the [latest release](https://github.com/luginf/ogmark/releases) (x86_64) and open it:
HaikuDepot installs it.

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

PDF files are written by [PDFHummus](https://github.com/galkahana/PDF-Writer),
© 2011–2026 Gal Kahana, under the Apache License 2.0.

## Licence

MIT.

- Copyright 2026 Sente, for Markdown.
- Copyright 2026 luginfo10, for what ogmark changes.

 See [LICENSE](LICENSE).
