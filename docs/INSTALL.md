# Installation (Windows)
[Русский](INSTALL.ru.md)

1. Use a normal writable folder under your own documents or another CAD-admin-approved location. Extract the nine `.lsp` files from the release. Do not run downloaded scripts blindly.
2. Review their source and the release notes. In AutoCAD, use `_APPLOAD` to select the file you need. If trusted-location policy prevents loading, consult your CAD administrator and add only the vetted folder under Options > Files > Trusted Locations if authorized. Do not disable SECURELOAD, permit untrusted folders or edit system startup scripts.
3. Load the file, close APPLOAD and type its command. A new drawing may require loading again.
4. Optional: use APPLOAD > Startup Suite > Contents > Add to register the chosen LSP files. Restart AutoCAD and confirm normal loading. Do not overwrite any existing acad.lsp/acaddoc.lsp or load duplicate versions.
5. For removal, remove the files from Startup Suite and restart AutoCAD. If replacing a prior AP TOOLS release, remove its old entries first. Keep a backup of your DWG, not of someone else's confidential files.

No installer is provided here. The standalone LSP files do not require downloaded DLLs or network access to run. Temporary DCL resources and tool-specific local settings are normal for APLAYOUTS/APSLA and other noted commands.
[Autodesk: automatic loading and trusted locations](https://help.autodesk.com/cloudhelp/2024/ENU/AutoCAD-LT-WhatsNew/files/GUID-5FB57480-C9BE-4E3D-BEDF-D86035928FFA.htm).
