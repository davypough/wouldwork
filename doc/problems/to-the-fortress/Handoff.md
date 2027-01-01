# to-the-fortress - Handoff
Updated 2027-01-01.  Status: **mapping finished.  `doc/diagram-advisor.md` Stages 1 to 3 are done; D does not need Stages 4 and 5
(candidate locations, sightlines) for this puzzle.  Solving has not begun.**

## Next step
Read the Briefing and look at the diagram, then ask D how to go on: solving together in the game (`doc/simulation/operations.md`, session
flow from step 2) seems the natural next step.

## Open items
None.  D has confirmed the object names.

## State
- Level file: `0.level` of Workshop episode 3542495881; `frame_yaw` -45; rectangle -187 2313 6699 9699; courtyard floor at game Z 8184.3 cm.
  Do not read the sign text in the episode's files.
- `full.json` comes from `talos-level-actors.py` and `talos-level-traits.py`, run in a temporary folder outside wouldwork.
- Rebuild with `to-the-fortress-level-build.py` in this folder.  It overwrites the names file, the check list and the diagram, so names and
  settled items are changed in the script.  Labels moved by hand are kept; any other edit of D's is carried over first.
- In the game nothing has been moved.  The agent was left at (15.5, 11.4), beside the stream, facing wall-gears1.
