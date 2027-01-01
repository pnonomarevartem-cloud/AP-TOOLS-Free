# Contributing

## Before contributing
The nine Free utilities and documentation are licensed under MIT. By submitting a contribution, make sure you have the right to contribute it under the repository's [MIT License](LICENSE). The maintainer reviews changes before merging.

- Use issues for reproducible requests and bug reports. Include AutoCAD edition/version, OS, locale, relevant settings, command, expected and actual behavior.
- Provide minimal synthetic examples. Never include employer drawings, client data, access tokens, logs containing paths or private identifiers, or code you do not have the right to contribute.
- Keep changes scoped to the nine Free tools. Use ASCII in LSP source to preserve older AutoLISP encoding compatibility. Preserve copyright notices; document changed behavior and maintain the AP command names.
- Test on a spare copy of a drawing. Provide real results separately from static checks. For destructive/bulk changes, test cancellation, unaffected objects and recovery where applicable.
- Run `python tools/check_sources.py`. A release maintainer verifies the packed source hashes using `--verify-release` and updates the manifest for approved changes.
- Submit focused changes with a changelog entry and a short test matrix. Do not claim test coverage of environments you did not run.

No proprietary tool or external dependency is part of this repository.
