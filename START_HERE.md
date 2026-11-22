# 256-beeb: start here

A BBC Micro 256-byte demo framework (6502, beebasm). The `kefrens-bars` branch is the Kefrens bars 256b intro released as "bar-beeb" for LoveByte 2021.

| | |
|---|---|
| GitHub | https://github.com/kieranhj/256-beeb (public) |
| Local path | D:\beeb\mine\256-beeb (moved from OneDrive\BEEB\Repos\256-beeb in the 2026-11 tidy) |
| Branch | kefrens-bars (checked out); others: master (2021-02-03, "Add genuine stable raster option"), wip/2026-11-tidy |
| Last commit | 2021-03-12: Tweak. |

## What's in here
- `256-beeb.asm`: the source (on this branch, the Kefrens bars).
- `bar-beeb.ssd`, `256-beeb.ssd`, `256beeb`, `barbeeb`: built disc images/binaries (gitignored).
- `file_id.diz`: release text. `tobot.py`: helper script (untested here).
- `run.bat`, `jsbeeb.bat`, `runme.url`: run in a local jsbeeb.

## Build and run
- `make`: runs `make.bat` (Makefile added 2026-11-22): beebasm (`..\..\Bin\beebasm.exe`) builds `bar-beeb.ssd` (listing in `compile.txt`) and assembles `256-beeb.asm` again without a disc. Works.
- `make help` lists targets.
- Run: `run.bat` copies `256-beeb.ssd` into `..\jsbeeb-kieranhj\discs` and opens `runme.url`; `jsbeeb.bat` serves jsbeeb with `python -m http.server`. Note `run.bat` copies `256-beeb.ssd`, while `make.bat` now writes `bar-beeb.ssd`.
- `jsbeeb.bat` still has the old path `C:\Users\khcon\OneDrive\BEEB\Repos\jsbeeb-kieranhj` (now D:\beeb\mine\jsbeeb-kieranhj). Not changed.

## Local changes
- Untracked: `barbeeb.txt`, one line of text that looks like the 256-byte binary packed into Unicode characters (perhaps from `tobot.py`). The same file is saved on branch `wip/2026-11-tidy` (pushed), the snapshot taken before the move.
- `kefrens-bars` is 5 commits on top of master (`make.bat` and `file_id.diz` changes, the bars code).

## Status and next steps
- Released (LoveByte 2021). No TODO/plan notes found. Decide whether `kefrens-bars` should be merged to master, and whether to keep `barbeeb.txt`.

## See also
- README.md (one line). D:\beeb\mine\jsbeeb-kieranhj.
