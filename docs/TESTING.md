# Compatibility and testing
## Current evidence
On 2027-01-01 all nine reviewed source files passed ASCII, bracket/quote balance, command declaration, and SHA-256 checks. All nine loaded in an isolated AutoCAD 2022 Windows EN Core Console session (ACADVER 24.1) on an expendable copy of a sample drawing. DBMOD remained 0 and the on-disk DWG hash was unchanged. The test only loaded the files; it did **not** run the engineering commands, exercise DCL interactions or prove safety. The session's pre-existing SECURELOAD was 0; no security settings were changed. Secure-mode loading remains unverified.

The historic Free package documentation mentions AutoCAD 2010+ and LT 2024+ for Windows. These are legacy claims, not a new verification matrix. LT introduced AutoLISP in 2024 but has API restrictions. Full release compatibility with LT, 2010-era AutoCAD, 2021/2022 localized UI, macOS/Web and newer releases is not certified here. See [Autodesk LT AutoLISP information](https://help.autodesk.com/cloudhelp/2024/ENU/AutoCAD-LT-WhatsNew/files/GUID-5FB57480-C9BE-4E3D-BEDF-D86035928FFA.htm) and [Autodesk ActiveX restrictions](https://help.autodesk.com/cloudhelp/2024/ENU/AutoCAD-AutoLISP/files/GUID-7D4E0D6B-5714-4D2F-B124-545FCB3EFD75.htm).

## Manual smoke matrix (synthetic drawings; pending)
| Command | Example | Expected result |
| --- | --- | --- |
| APCOTX | TEXT A and TEXT B, MTEXT and a block attribute | Selected target gets source's value; underlying dimension measurement remains; verify undo |
| APROTMULT | Two blocks at different points, rotate 90 degrees | Both rotate, insertion points stay fixed |
| APEMPTY | Block with one empty and one filled attribute | Show identifies empty and leaves values unchanged; Mark/Clear checked only on a copy |
| APPURGE | Blocks with MARK and REV tags, use MARK* | Only matching values cleared; other tags unchanged; backup first |
| APSLA | Two leader endpoints and sample note | Leader/note created, arrow/text settings checked, cancel handled |
| APLAYOUTS | Three fictitious paper-space layouts | Selected layouts renamed; delete a single selected layout on copy; last layout protected |
| APFIELDS | Two layouts with sample dependent fields | Update reaches selected scope; verify final field values, not just status |
| APSUM | Numeric text and dimension, reselect one | Correct sum and repeat pick not double-counted; inspect measurement/text mode |
| APROUND | Numeric strings and a mixed label | Correct rounded text; compound string and unrelated entities unchanged |

Run static checks with `python tools/check_sources.py --verify-release`. These checks are not functional validation. Use explicit expected/actual results for each AutoCAD environment; no client or employer files are needed.
