# AP TOOLS Free
**Fewer clicks. More engineering.**

[Русский](README.ru.md) · [AP TOOLS website](https://autocad-za-minutu.tuqo.app/) · [Installation](docs/INSTALL.md) · [Command guide](docs/TOOLS.md)

Nine standalone AutoLISP utilities for everyday CAD workflows. Built around practical engineering tasks: drawing annotation, attributes, layouts and numerical text.

> Licensed under the [MIT License](LICENSE).

**[Download AP TOOLS Free v1.0.0 (ZIP)](https://github.com/pnonomarevartem-cloud/AP-TOOLS-Free/releases/download/v1.0.0/AP-TOOLS-Free-v1.0.0.zip)**

## Tools

| Command | Source | Purpose |
| --- | --- | --- |
| `APCOTX` | [AP_CopyText.lsp](lisp/AP_CopyText.lsp) | Copy text values between TEXT, MTEXT, attributes and dimension overrides; keeps the target underline. |
| `APROTMULT` | [AP_RotateMulti.lsp](lisp/AP_RotateMulti.lsp) | Rotate objects around their own insertion point, centre or bounding-box centre; remember the angle. |
| `APEMPTY` | [AP_ShowEmptyAttribs.lsp](lisp/AP_ShowEmptyAttribs.lsp) | Show empty attributes and a per-block tally. Show mode uses transient boxes; Mark and Clear change the temporary marker. |
| `APPURGE` | [AP_PurgeAttribs.lsp](lisp/AP_PurgeAttribs.lsp) | Clear attribute values across the drawing by one or more wildcard tag masks, e.g. MARK*,REV*. |
| `APSLA` | [AP_SmartLeader.lsp](lisp/AP_SmartLeader.lsp) | Create a leader and fit annotation text; configure arrow size, text style, and optional counters. |
| `APLAYOUTS` | [AP_CountLayouts.lsp](lisp/AP_CountLayouts.lsp) | List and count paper-space layouts, select several to rename sequentially or delete. |
| `APFIELDS` | [AP_UpdateFields.lsp](lisp/AP_UpdateFields.lsp) | Update fields in Model, Layouts or Both; repeat until attribute-value snapshots settle or eight passes are reached. |
| `APSUM` | [AP_SumText.lsp](lisp/AP_SumText.lsp) | Add numeric values by clicking text, MTEXT, attributes or dimensions; skip repeat picks; print or place the result. |
| `APROUND` | [AP_RoundNumbers.lsp](lisp/AP_RoundNumbers.lsp) | Round selected numeric TEXT, MTEXT and block attributes to decimal precision or positive step; skips compound strings. |

## Quick start

1. [Download the release ZIP](https://github.com/pnonomarevartem-cloud/AP-TOOLS-Free/releases/download/v1.0.0/AP-TOOLS-Free-v1.0.0.zip). Extract the `lisp/` folder to a permanent, trusted location.
2. In AutoCAD for Windows enter `_APPLOAD`, choose the required LSP file and load it.
3. Enter the command from the table. Use a disposable copy first, especially for bulk changes.

For optional auto-loading and removal, see [installation](docs/INSTALL.md). No installer, external DLL, Excel, network service or API key is required. Some commands store their own settings locally; APLAYOUTS and APSLA generate temporary DCL dialog files.

## Compatibility and care

The prior Free distribution specifies AutoCAD 2010+ and AutoCAD LT for Windows 2024+ (with restrictions). The source uses AutoCAD's internal ActiveX/Visual LISP functions; macOS/Web are not supported as a collection. Older releases, LT and non-English builds require functional confirmation; see [test status](docs/TESTING.md). Do not disable AutoCAD security settings to load a script.

APPURGE can clear many attribute values; APLAYOUTS can immediately remove layouts. Always use a backup and inspect the result. AutoCAD is a separate Autodesk product; AP TOOLS is an independent project.

## Contributing

See [CONTRIBUTING](CONTRIBUTING.md) and [SECURITY](SECURITY.md). This package contains only the nine Free utilities; no proprietary products or source dependencies are included.

## License

This repository's nine Free utilities and documentation are available under the [MIT License](LICENSE). Existing website downloads remain governed by their own distribution terms.
