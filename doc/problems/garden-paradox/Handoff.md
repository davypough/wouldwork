# garden-paradox - Handoff
Updated 2026-12-27.  Status: mapped (`doc/diagram-advisor.md`, Stages 1 to 5); description agreed by D in `problem-analysis.txt`.

## Next step
The exploration advisor (`doc/exploration-advisor.md`), on D's own go-ahead, preferably in a new session.  It opens
`exploration-record.md`.  Do not ask again what `problem-analysis.txt` and `Briefing.md` settle.

## Open items
None.  The 13 locations are confirmed by D (2026-12-27).

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2850 7250 2100 5850 (turned frame).
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `garden-paradox-level-build.py` in this folder.  It overwrites the names file, the check list, the
  diagram and the locations report, so names and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- The game may not be in its starting state (Briefing, *Limits*): restart the puzzle before the first trial.
- Console: opened by the grave key.  A whole command sent at once works after a click in the game (2026-12-27).
- Clicks in the game: after a pointer move the first click is lost, so double-click.  Moving the pointer turns the agent 0.117 degrees
  a pixel; one tap of an arrow key turns it 4.5.
- The patrolling mine, locked gate, key and gun are now in the general documents (`doc/talos-object-rules.md`,
  `doc/simulation/talos-objects.md`).
- The changes of the problem advisor's session (2026-12-27) are not committed.
