# garden-paradox - Handoff
Updated 2026-12-28.  Status: **solved; D reached sigil1 in play, 2026-12-28**; mapped (`doc/diagram-advisor.md`, Stages 1 to 5); description agreed by D in `problem-analysis.txt`.

## Next step
None for the puzzle.  The solution as played, a shorter one not played, and the advisor's measurements are in `exploration-record.md`.

## Open items
None.  location9, location17 and location18 were removed on 2026-12-28 (D); the other locations keep their numbers.

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2850 7250 2100 5850 (turned frame).
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `garden-paradox-level-build.py` in this folder.  It overwrites the names file, the check list, the
  diagram and the locations report, so names and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- Console: opened by the grave key.  A whole command sent at once works after a click in the game (2026-12-27).
- Clicks in the game: after a pointer move the first click is lost, so double-click.  Moving the pointer turns the agent 0.117 degrees
  a pixel; one tap of an arrow key turns it 4.5.
- The patrolling mine, locked gate, key and gun are now in the general documents (`doc/talos-object-rules.md`,
  `doc/simulation/talos-objects.md`).
- What the solution taught about planning with the ghost is in `doc/talos-knowledge.md`, T26 to T28.  The solution in `exploration-record.md` has a
  table *What must hold* for each cycle.
