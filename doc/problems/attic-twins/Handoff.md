# attic-twins - Handoff
Updated 2026-12-31.  Status: **solved; D collected sigil1 and star1 in play, 2026-12-31**, without candidate locations and without the
engine.

## Next step
None for the puzzle.  The solution as played, a shorter one not played, and the advisor's measurements are in `exploration-record.md`.
What it taught in general is in `doc/talos-knowledge.md`: T29, T30, T16 and E9, approved by D on 2026-12-31.

## Open items
- D has not explicitly confirmed the object names, but played by them throughout.
- Not known, and not needed here: whether control passes through fences, screens and closed gates, and whether two lit beams of the same
  color stop each other where they cross.

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 0; rectangle -600 3000 -7000 -4600; attic floor at Z 2254.4 cm.
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `attic-twins-level-build.py` in this folder.  It overwrites the names file, the check list and the diagram, so names
  and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- The locations script has not been run.  Without the locations report, the four `-level` files are three.
