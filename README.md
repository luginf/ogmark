# Markdown

**A Markdown reader and editor for [Haiku](https://www.haiku-os.org).**

Markdown lets you read and edit Markdown documents without any clutter. It is
small and simple, yet has everything you need, including export to PDF.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/markdown/ci.yml?branch=main&label=ci)](https://github.com/sente-os/markdown/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/markdown?label=release)](https://github.com/sente-os/markdown/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/markdown/screenshot-1.png" width="820" alt="A document in Markdown, as a page to read"></p>

## Features

- **Ready to read**: a document opens as a finished page, and you tick off its tasks with a click.
- **No symbols to learn**: press Edit, and the toolbar puts in headings, lists, links and tables for you.
- **One document leads to another**: click a link between two of them, and the next opens in a window of its own.
- **A PDF to send**: export a document, and its links, pictures and headings come with it.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/markdown/screenshot-2.png" width="820" alt="The same document, being edited"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install markdown
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install markdown
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

PDF files are written by [PDFHummus](https://github.com/galkahana/PDF-Writer),
© 2011–2026 Gal Kahana, under the Apache License 2.0.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
