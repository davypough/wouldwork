# guillotine — Handoff
Updated 2026-12-24.  Status: mapping done; **problem advisor finished, conditionally ready for the exploration advisor**.

## Next step
Ask D whether to start the exploration advisor (`doc/exploration-advisor.md`).  It has not been authorized.  The
description is agreed and the limits are checked; do not ask about them again.

Two measurements wait for play, and no step may rely on them before they are made (`problem-analysis.txt`, issues 2 and 5):
1. the height at which floor-blower1's stream holds the agent's feet;
2. whether gun3 kills at the north side of the gatehouse's mouth, about (40.8, 16.1).

## State
- Console readings: done 2026-12-24, read-only.  Results in Briefing, *Limits*.
- **terrace5 is at 6.85 m, not 6.6 m.**  Corrected in the Briefing and in `problem-analysis.txt`.  The diagram, the names
  file, the locations file and `guillotine-level-build.py` still say 6.6 m, and the locations were computed with it.
- Diagram: D reviewed and saved it (2026-12-24) with nothing moved; rebuilt since, without location18 and location19
  (Briefing, *Sightline review*, item 10).  If D edits it again, carry his changes over before running the build script,
  which overwrites the diagram.
- Sightline review: done, all 14 items confirmed by D (2026-12-24).
- Level file: `1.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2100 6900 2000 8800 (turned frame).
  Do not read the sign text in the file.
- `full.json`, which the build script needs, comes from `talos-level-actors.py` and `talos-level-traits.py` run on the level
  file in a temporary folder outside wouldwork.
- Rebuild with `guillotine-level-build.py` in this folder, not with the two shared scripts alone: they would drop the
  floors, stairs, fences and the tower's upper floor, and turn gate2 the wrong way.  It overwrites the names file, so
  names and settled items are changed in the build script.  Its docstring says why it exists.
- The game: the agent stands in the courtyard at (13.0, 21.9), north of the guillotine; jammer1 still jams its target.
  The console readings moved nothing.

## Reading the console (found 2026-12-24)
- Typed text now reaches the console, so whole commands can be sent at once.
- Everything `getall` and `listprops` print is saved in `%LOCALAPPDATA%\Talos1\Saved\Logs\Talos1.log`.  Read it there, not
  from the screen.

## Open items
- floor-blower1's hover height, and gun3's kill range: see *Next step*.
- The exact height at which a jammer's jam leaves: below 1.31 m, default 1 m.
- With D's approval: the 6.85 m in the build script and diagram; the jammer's size, the 0.42 s and the console notes in the
  general documents.
- The recess under gun3.
- Two flagged jam lines not yet put to D: location18 to gun1, and location12 to gun2 through gate4 (Briefing,
  *Sightline review*).
