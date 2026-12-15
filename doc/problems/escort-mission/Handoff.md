# escort-mission Handoff

**Status (2026-12-14).**  Diagram advisor done: **Diagram complete and ready for the problem
advisor.**  All five stages are done: the level file is read; `escort-mission-level.drawio` is drawn
with D's label layout, and its check list reads "No unsettled items"; the frame is confirmed in game;
names are A's proposals, used and corrected by D throughout; 37 ground candidate locations and 3
hover locations (location38-40, added 2026-12-14) are on the diagram and in
`escort-mission-level-locations.txt`; the sightline review (Briefing items 1-18) is
answered by D, every flag resolved.

**Next step.**  The problem advisor's problem definition (needs its own authorization), starting
from the Briefing and the diagram.

**State.**
- Level file: Workshop episode 3718130504, `10.level`; entrance screen ActorID 73.
- `frame_yaw` -90; rectangle x -1100..900, y -5700..5700 (frame cm).
- VM working folder `~/escort` (actors.json, full.json), rebuilt 2026-12-13 from the level file
  (Workshop folder 3718130504 connected read-only); rebuild if lost.
- Run the diagram script from `~/escort`:
  `python3 ~/mnt/wouldwork/doc/simulation/talos-level-drawio.py full.json <problem dir>/escort-mission-level.drawio -1100 900 -5700 5700 <problem dir>/escort-mission-level-names.json`,
  then `talos-level-locations.py escort-mission-level.drawio escort-mission-level-names.json` from
  the problem dir.
- Nothing changed in the game; the position readout is off; the agent is at the entrance.

**Notes for the problem advisor.**
- The Briefing's *What the rules leave out* lists where a candidate may be missing or useless
  (buzzer1's patrol, tree1 and beams, blower streams, heights, gate19's hidden logic).
- location16 (10, 2) holds nothing at rest unless wall-blower1 is jammed; its line to transmitter1
  never carries a beam (Briefing, Sightline review item 4).
- Lines tagged "through fence3" in the report are selection-only (items 8, 10, 14).
- The *New objects* list (buzzer1, tree1, axe1) awaits discussion with D for tech/ (advisor
  Section 12).
