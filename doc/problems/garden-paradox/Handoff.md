# garden-paradox - Handoff
Updated 2026-12-28.  Status: being explored; mapped (`doc/diagram-advisor.md`, Stages 1 to 5); description agreed by D in `problem-analysis.txt`.

## Next step
Exploration advisor (`doc/exploration-advisor.md`).  D restarts the puzzle from the beginning.  First task: trial 3 in
`exploration-record.md`, whether a mine that detonates on the ghost is destroyed.  D plays steps 1 to 8 of *The route on paper*;
step 8 gives the answer.  If yes, go on with steps 9 to 15, to sigil1.  If no, see the end of trial 3.
Record the answer at once in `exploration-record.md`, and in `doc/talos-object-rules.md` (*Mine*, *Recorder*), as it holds for
other puzzles.  Do not ask again what `problem-analysis.txt`, `Briefing.md` and the record settle.

How D wants the discussion (dave-style skill, Section 9; exploration advisor, Sections 6 and 7): places by location name; every
step complete, with pairings, targets and which gates open or close; do and result together; steps numbered through and grouped
by cycle and phase; recordings as short as possible, with their pauses; the whole route checked before it is shown.

## Open items
Whether to remove location9 (4.5,30), now that location14 (3.5,33) does its work (`Briefing.md`, *Candidate locations*).  The other 12
first locations are confirmed by D (2026-12-27).

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2850 7250 2100 5850 (turned frame).
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `garden-paradox-level-build.py` in this folder.  It overwrites the names file, the check list, the
  diagram and the locations report, so names and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- The game is restarted by D before step 1.
- Console: opened by the grave key.  A whole command sent at once works after a click in the game (2026-12-27).
- Clicks in the game: after a pointer move the first click is lost, so double-click.  Moving the pointer turns the agent 0.117 degrees
  a pixel; one tap of an arrow key turns it 4.5.
- The patrolling mine, locked gate, key and gun are now in the general documents (`doc/talos-object-rules.md`,
  `doc/simulation/talos-objects.md`).
- The changes of the exploration session (2026-12-28) are not committed.
