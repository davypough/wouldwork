# garden-paradox - Handoff
Updated 2026-12-27.  Status: mapping, Stages 1 to 5 of `doc/diagram-advisor.md` done; the check list is empty.

## Next step
The problem advisor (`doc/problem-advisor.md`), on D's own go-ahead, preferably in a new session.

## Open items
1. D has not yet looked over the diagram with its 17 locations and five fences.

## State
- Level file: `2.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2850 7250 2100 5850 (turned frame).
  Do not read the sign text in the file.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `garden-paradox-level-build.py` in this folder.  It overwrites the names file, the check list, the
  diagram and the locations report, so names and settled items are changed in the script, and any edit of D's to the diagram is carried over first.
- The game: connector1 put back about 0.7 m from its starting place, with no links; the agent stands beside it.
- Console: opened by the backtick key.  Text sent as a whole does not reach it; the up arrow recalls earlier commands.
- Clicks in the game: after a pointer move the first click is lost, so double-click.  Moving the pointer turns the agent 0.117 degrees
  a pixel; one tap of an arrow key turns it 4.5.
- Not yet in the general documents: that console note (`doc/diagram-advisor.md`), and the patrolling mine, locked gate and
  key (closed, its bars stop beams, jamming and selection; `doc/simulation/talos-objects.md`).  Propose these to D before editing.
- Nothing in this folder is committed.
