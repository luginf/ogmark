# Markdown

**A Markdown reader and editor for [Haiku](https://www.haiku-os.org).**

Markdown opens a file as a formatted page, with its headings, lists, quotes and
tables, and tasks you can tick. Press Edit, and the text is formatted as you
write. Any document can be exported to PDF.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/markdown/ci.yml?branch=main&label=ci)](https://github.com/sente-os/markdown/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/markdown?label=release)](https://github.com/sente-os/markdown/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/markdown/screenshot-1.png" width="820" alt="A document in Markdown, as a page to read"></p>

## Features

- **A page to read**: headings, lists, quotes and tables, set as they should look.
- **Edited as it is written**: the Markdown stays in sight, and its headings, lists and emphasis look as they will.
- **Tasks**: ticked on the page.
- **PDF**: any file exported as one.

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
