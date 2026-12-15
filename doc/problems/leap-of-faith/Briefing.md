# leap-of-faith — Briefing

Talos Workshop puzzle *Leap of Faith*, episode *Escape from the Pit Reawakened*.  Opened
2026-12-06.  Method: `doc/diagram-advisor.md`.
Facts are marked *file* (level file), *seen* (screenshot), *told* (D) or *assumed*.

## Level file (opened 2026-12-06)
Source: Workshop episode *Escape from the Pit Reawakened* (3718130504), `5.level` (World 5),
entrance screen Puzzle Name "Leap of Faith" (Plasma Barrier 16, ActorID 1761).  Diagram:
`leap-of-faith-level.drawio` with `leap-of-faith-level-names.json`; frame_yaw 45 (built at 45
degrees to the game axes; the agent enters walking game yaw 45, so up = the direction of entry;
the respawn checkpoint stands outside, south of the entrance), rectangle 5517 10517 -710 3090
in that frame.  Diagram metres below.  All facts are *file* unless marked.  Names: screen1-4,
pressure-plate1, lowering-fence1 and sigil1 confirmed by D (2026-12-06); the others are A's
proposals.
- Enclosure 36 x 48 m (x 1-37, y 1-49), outer walls 3 m with iron fences on top to 6 m.  No
  connectors anywhere in the puzzle.
- Areas, by this frame: entrance strip (y 1-7, full width; entrance at x 17.4-20.6 on the
  south wall); west corridor (x 1-7) and east corridor (x 31-37), each open to the entrance
  strip at its south end; central area (x 7-31, y 7-49), walled from the strip and both
  corridors by 6 m fences (two 3 m fences stacked).
- Screens inside the puzzle (agent passes, objects do not): screen1 strip -> central area
  (y 7, x 7.1-8.9); screen2 central area -> east corridor (x 31, y 27.1-28.9); screen3
  central area -> west corridor (x 7, y 47.1-48.6); screen4 central area -> plate corridor
  (y 33, x 18.1-19.9).
- gate3 (east corridor) and gate4 (west corridor), both at y 41, 5.2 m and 6 m tall, span
  their corridors and have no controller in the file.
- Box in the central area (x 14-24, y 15-23, walls and fences 3 m), split at y 19 by a wall
  holding gate1 (x 14.4-18.6), which opens on receiver1.  North half: transmitter1 red
  (14.24,21) on the west wall facing east, receiver1 red (23.8,21) on the east wall facing
  west, both 1.0 m high; gate2 (x 22, y 19.4-22.9) between them opens on pressure-plate1.  South half:
  sigil1 (16.3,17.0); lowering-fence1 (y 15, x 20-24) out to the central area, lowered by
  sigil1.
- Plate corridor (x 18-20, y 23-33): from the box's north half (gap at y 23, open:
  in-game check 3) to screen4.  Its sides are a 1.1 m fence with a 1 m fence hung upside down above it
  (2.1-3.1 m), so an open band 1.1-2.1 m high; pressure-plate1 at (19,24).
- wall-blower1 on the north wall at (19,48.8), 1 m high, on pressure-plate1 alone; stream 24 m (Stream Size
  2400 x 148 x 148 cm), push speed 900, launch air control 0.4, oscillates vertically.  It
  faces south, down x 19 toward pressure-plate1; 24 m reaches y 24.8 (in-game check 1).
- stationary-mine1 at (19,47), in front of wall-blower1; detonation range 5 m; its two path markers stand on it.
- jammer1 (4,48), west corridor beyond gate4; pedestal1 (34,47.8), 1.36 m up, east corridor
  beyond gate3; recorder1 (time recorder) at (19,8), central area just inside screen1's wall.
- Not part of the puzzle (settled from the file): the invisible walls are horizontal bars on
  the outer wall tops; the path markers (above).

## In-game checks (2026-12-06)
A drove the photo-mode camera from the entrance (ShowDebug: agent at game (3204, 4946), yaw 46.8 =
diagram (19.4, 2.5) facing north, so the frame is confirmed).
1. wall-blower1 faces south, *seen*: a square orange-grilled housing on the north wall, grille toward
   the central area; its cable runs south along x 19 to the plate corridor.  The rotation's
   local Z axis gives this direction (local X gave west), so the stream runs along local +Z.
2. stationary-mine1, *seen*: a dark sphere with a red light on the floor just in front of wall-blower1.
3. Plate corridor mouth (18-20, 23), *seen*: open; pressure-plate1 (a red square) lies in it, and the
   box's north wall is iron fence on both sides of it.
4. Box north half, *seen*: transmitter1 lit, its beam ends in a spark at gate2 (closed, x 22),
   so receiver1 is dark; gate1 closed (blue field); sigil1 in the south half.
5. gate3 and gate4, *seen*: closed (blue fields across both corridors at y 41).
6. pedestal1, *seen*: a small grey stand on a low base against the north wall of the east
   corridor, beyond gate3, with two short posts in front (the 0.3-scale wall pieces).
7. Screens seen: screen2 (east fence), screen3 (north-west corner), screen4 (north end of
   the plate corridor), all purple fields.
8. Told by D (2026-12-06):
   - pedestal1 is a rectangular pedestal about 0.8 m high; tray1 rests on it (no separate actor
     in the file).
   - gate3 and gate4 open only with the jammer.
   - wall-blower1, on while pressure-plate1 is pressed, blows any object in front of it south, in its airstream,
     toward pressure-plate1.  The airstream does not block beams.
   - stationary-mine1 explodes when the agent comes within about 5 m, sending the agent back to the last
     checkpoint; the jammer disables it.
   - recorder1 is fixed in place; jammer1 can be picked up and relocated.  A jammer or the agent
     in the right place blocks a beam.
   - The plate corridor's two sides are long windows (x 18 and x 20, y 23-33): beams and jamming
     signals pass.  talos-level-drawio.py now draws a low fence with a hung fence above it as a
     window.  They are open windows: the agent can reach through them, though this problem has no
     object to pass through (*told*, D, 2026-12-13).
   - screen1-4 let the agent through but not objects.
   The check list is now empty.
9. Told by D (2026-12-07), on stationary-mine1:
   - It is a movable object anchored to location11 (19,47), its starting place, and returns there
     whenever it is moved from it.
   - While active, the agent cannot come within 5 m of its current position along a clear line
     (it explodes); jammer1 deactivates it while jamming it.
   - While pressure-plate1 is pressed, wall-blower1 blows it straight to pressure-plate1 at
     (19,24), through screen4; nothing in between stops it, and an agent in its way is killed.
     Its weight then keeps pressure-plate1 pressed, so wall-blower1 stays on and it stays there.
     When the blower stops it returns to location11.
   - Its body blocks beams; it never blocks the movement of the agent or an object through its
     location.
   - Later the same day: it kills only an agent at its own elevation level (an agent on a box is
     immune), at any time while active, including on its way out or back; only a box can ride it;
     out of jammer1's sight it reactivates, and deactivates again back in sight.  pressure-plate1
     holds one object: if the agent stands on it when wall-blower1 starts, the mine stops at
     location10 beside it, and is blown onto the plate as soon as the agent steps off.
10. Told by D (2026-12-07), on screens in a stream:
   - A screen blocks all objects except mines, buzzers and agents.  An object blown into a
     screen stays at the location in front of it, whether the blower is on or off; a box riding
     a mine is stopped there too.
   - An agent and the deactivated mine, both in wall-blower1's stream, are both blown to
     pressure-plate1's location, one of them on the plate.
   - In this puzzle no object but the mine can reach the stream (every way into the central area
     passes a screen), so only the mine and the agent ever ride it; this will cull some
     candidate locations and sightlines in the problem definition.
   - Modelled 2026-12-07 (approved by D): `(screen-stop wall-blower1 location2)`, location2
     (19,34) being in front of screen4 on the blower's side.
   - Superseded 2026-12-08 (problem advisor): SCREEN-STOP is now optional; no location in front
     of screen4 is walkable (stream band), and nothing but agents and the mine reaches the stream,
     so location2 was dropped and the spec authors no screen-stop for wall-blower1.
11. Told by D (2026-12-07): wall-blower1 cannot be jammed in this puzzle.  Modelled with the
   new static property `(shielded wall-blower1)` in `jammer.lisp` (A's proposal, approved by
   D); its name stays wall-blower1.
12. Told by D (2026-12-09 and 2026-12-11): screen4 is specially marked recorder-impassable:
   the recording stops at once if the ghost or the agent passes through it -- by the ghost,
   as its stop; by the live agent, as a cancellation of playback.  The other screens leave
   the recording running.  Modelled as `(recording-barrier screen4)` (`-recorder-core`;
   technology review, Missing 1, fixed 2026-12-11).
13. Told by D (2026-12-09, technology review Ask 1): an agent standing on the ground cannot
   put an object on a tray the ghost is holding; it must be raised -- on pedestal1, or on
   the held tray itself, dropping to the ground after placing (Differs 4).
14. Told by D (2026-12-11): one recording was only a default; this puzzle allows two
   (problem-analysis.txt: one cannot solve it).

## Goal (told, 2026-12-06)
The agent collects sigil1 by standing at its location, location13 (16.5,17).  lowering-fence1,
which sigil1 lowers, plays no part in the goal.

## Candidate locations (2026-12-06)

*Note (2026-12-13, escort-mission):* the locations rules have changed since this mapping: a
screen's sides are now anchors only at the entrance and where a stream stops an object, open windows
built from fences get a candidate on each side, and new anchors cover wall-blower fronts and stream
ends.  A re-run here would drop the screen1-3 sides and screen4's inside and move location19
(16,28); this record stands as mapped.
`talos-level-locations.py` in jammer mode: 20 candidates, listed in
`leap-of-faith-level-locations.txt` and drawn on `leap-of-faith-level.drawio`.  Targets: gate1-4
and stationary-mine1; a gate is jammed if a sightline reaches any point of its span, and jamming passes
windows and screens (*told*).  Every gate and mine is jammed from some candidate.  Anchors: each
side of every screen (location1-9), pressure-plate1 (location10), stationary-mine1's start (location11, since it can
be blown elsewhere), jammer1's start (location12), sigil1 (location13), pedestal1 with tray1
(location14), recorder1 (location15).
- West corridor beyond gate4: location12 (4,48) and location3 (6,48): gate4, and stationary-mine1 through
  screen3.
- East corridor beyond gate3: location14 (34,48): gate3.
- Entrance strip and corridors: location18 (6,17): gate4 from the south; location9 (32,28):
  gate3; location7 (8,6): stationary-mine1 through screen1; location5 (19,2) jams nothing.
- Central area: location2 (19,34): gate1 through screen4, stationary-mine1; location19 (16,28): gate2
  through the plate corridor's west window, stationary-mine1; location20 (29,23): gate3 through screen2,
  stationary-mine1; location11 (19,47): stationary-mine1, gate1 through screen4; location4 (8,48), location6 (8,8):
  stationary-mine1; location8 (30,28) and location15 (19,8) jam nothing.
- Box north half and plate corridor: location1 (19,32), location10 (19,24): gate1 and stationary-mine1
  through screen4, location10 also gate2 (flagged near the mouth's east post); location16
  (19,21), on the fixed beam: gate1, gate2, stationary-mine1.
- Box south half: location13 (16.5,17): gate1, and gate2 via gate1.  Behind gate2: location17
  (23,21), on the fixed beam: gate2.
- Not modelled: wall-blower1's stream, stationary-mine1's 5 m radius, where a jammer can actually be
  carried (it cannot pass screens).
- Told by D (2026-12-06): no connectors and only one fixed beam (transmitter1 -> receiver1), so
  the sightlines that matter run from a jammer location to a gate or a mine.  The script's
  fixture and fed-receiver rules therefore do not fit this puzzle.

## Sightline review (2026-12-06)
Told by D, on A's list of jam lines and the fixed beam:
1. A location is needed to block transmitter1 -> receiver1 before gate2.  Added by a new rule
   (jammer mode: each fixed beam gets a location on it in every area it crosses):
   location16 (19,21) in the box's north half; location17 (23,21) behind gate2 is on it too.
2. A closed gate blocks a jamming signal; any visible part of a distant gate can be jammed.
3. Walls and fences block jamming; windows and screens pass it.
4. The long jam lines into the box are confirmed: location2 -> gate1 through screen4 and the
   plate corridor; location19 (16,28) -> gate2 through the corridor's west window.
5. The two grazing lines are clear: location10 -> gate2 past the mouth's east post;
   location13 -> gate2 via gate1 past gate1's east post.
6. A jammer has no range limit.
7. location16 -> stationary-mine1 is clear of the plate-corridor mouth's west post (*told*).  The fixed-beam
   rule now prefers the beam point that jams the most targets with the fewest flagged lines,
   which moved location16 from (18,21) to (19,21).
Candidates now 20 (numbers from location16 on moved up by one).  Location labels are movable in
draw.io (drag handle); labels D placed are kept across re-runs.

## New objects
Objects with no tech type, for discussion and later addition to tech/.  The tech type each
might join is A's suggestion.  Status: stationary-mine1 done (tech type `stationary-mine`); pedestal1 done (tech type
`pedestal`); lowering-fence1 and sigil1
are no-ops in the puzzle, kept for reference only (*told*, D, 2026-12-06).
- **stationary-mine1** (`Mine`): its operation is item 9 of the in-game checks (*told*, D,
  2026-12-07).  Agreed (A's proposal, D, 2026-12-07): a new tech type `stationary-mine`, a
  `threat` whose lethal locations follow its current position, rather than a patroller.  Done
  2026-12-07: `tech/stationary-mine.lisp`, tested by `test/talos/problem-stationary-mine-test.lisp`
  (which also reproduces this puzzle's plate sequence).  A spec authors
  `(anchored-at stationary-mine1 location11)` with its starting `has-location`; the range
  defaults to 5 m and needs `location-coords>` on every location and the visibility technology.
  The mine moves itself (wall-blower1's sweep skips it); not modelled: dropping a box onto it
  mid-ride.  Its danger along a walking route is modelled since 2026-12-11 (Missing 5).
- **lowering-fence1** (`EditorLoweringFence`, ActorID 1759): sinks while its controller,
  sigil1, is active; raised, it acts as an iron fence (*file*, *told*).  A no-op, for reference.
- **pedestal1** (`EditorPlatform`): a pedestal about 0.8 m high that holds tray1 (*told*).  Told
  by D (2026-12-07): like a box with a fixed location and height, jumped onto and off within a
  box's height limits.  Done 2026-12-07: tech type `pedestal` (`tech/pedestal.lisp`, tested by
  `test/talos/problem-pedestal-test.lisp`).  A spec authors `(has-position pedestal1 <location>)`
  and `(on tray1 pedestal1)` with tray1's `has-location`.  Its height is simplified to the
  default 1 rather than 0.8 (D, 2026-12-07).
- **sigil1**: the goal, collected by standing at it; it lowers lowering-fence1 (*told*).  A
  no-op, for reference: the goal is reaching its location.
