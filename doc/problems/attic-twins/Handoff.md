# attic-twins - Handoff
Updated 2026-12-30.  Status: **mapped without candidate locations** (`doc/diagram-advisor.md`, Stages 1 to 3); not yet explored.

## Next step
`doc/exploration-advisor.md`, by agreement with D to try the puzzle without locations.  First agree the goal and the known rules with D
and settle the table of limits (its Section 3).  Then propose the first trial.

## Open items
- D has not yet confirmed the object names.
- Control passes through barred windows, fences, screens and closed gates: D thinks so; confirm it the first time it is used.
- That a pressed plate keeps its lowering fence down is inferred from the file, not seen.

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 0; rectangle -600 3000 -7000 -4600; attic floor at Z 2254.4 cm.
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `attic-twins-level-build.py` in this folder.  It overwrites the names file, the check list and the diagram, so names
  and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- The locations script has not been run.  Without the locations report, the four `-level` files are three.
- Left changed in the game: nothing; agent1 was turned to face north-east at the entrance.
