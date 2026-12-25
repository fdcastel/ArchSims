# The original simulators (1997–2002)

These are the Delphi sources of the Windows simulators used in the computer architecture courses at UFRGS: **Neander**, **Ahmes**, **Ramses** and **Cesar**. They were thought to be lost, and were found and added here on 2026-12-25.

Authors, from the About windows: Raul Fernando Weber, Taisy Silva Weber and Fabio Augusto Dal Castel.

| Folder | Contents | Version | CPU code |
|---|---|---|---|
| `Neander/` | Neander | 2.1, July 2002 | [Neander.pas](Neander/Neander.pas) |
| `Ahmes/` | Ahmes | 2.1, July 2002 | [Ahmes.pas](Ahmes/Ahmes.pas) |
| `Ramses/` | Ramses | 1.0, March 1998 | [Ramses.pas](Ramses/Ramses.pas) |
| `Cesar16/` | Cesar | 1.0.0.43, March 2002 | [Cesar16.pas](Cesar16/Cesar16.pas) |
| `SimArq_v1/`, `SimArq_v2/` | Delphi 4 packages with the LED and LCD display components | 2002, 1999 | |
| `Componentes/` | An older copy of the `SimArq_v1` components | 1999 | |

## Do not edit these files

They are kept byte for byte as they were found: Windows-1252 text, CRLF line endings, binary `.dfm` forms. `.gitattributes` turns off line-ending conversion for this folder. If accented letters look wrong, open the file as Windows-1252.

Compiled files (`.exe`, `.dcu`, `.bpl`, `.dcp`), editor backups (`.~pa`, `.~df`, `.~dp`) and desktop files (`.dsk`) were in the archive too, and were left out.

## How ArchSims uses them

The [oracle](../oracle/) compiles the CPU code in this folder and records what it does. The F# and TypeScript tests check ArchSims against those records.
