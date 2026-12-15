# escort-mission Briefing

**Puzzle:** Escort Mission, in "In the Realm of Misfit Adventures" (Escape from the Pit
Reawakened).  Opened 2026-12-13.  Mapping follows `doc/diagram-advisor.md`.

Fact marks: *file* (level file), *seen* (screenshot), *told* (D), *assumed*.  Every fact
below is *file* unless marked otherwise.  All object names are A's proposals until D
confirms or renames them.


## Level file

**Source.**  Workshop episode 3718130504 (Escape From The Pit Reawakened; level list includes
"Realm of Misfit Adventures"), level file `10.level`.  Entrance screen: Plasma Barrier,
ActorID 73, Puzzle Name "Escort Mission".  The level holds only this puzzle.

**Frame.**  `frame_yaw` -90: the agent starts at game (0, 2300) facing game yaw -90 and
walks game -Y through the entrance, so diagram north is game -Y and diagram east is game +X.
Rectangle (frame cm) x -1100..900, y -5700..5700, so diagram (dx, dy) m =
((game x + 5700)/100, (1100 - game y)/100).  Confirmed in game: at the entrance, facing in, the readout
gave game (6, 739), diagram (57.1, 3.6), yaw -93.1 (*seen*, 2026-12-13).

**Enclosure.**  One corridor 112 m long (diagram x 1 to 113) and 16 m wide (y 3 to 19).  Its
outer wall is a thick mass of back-to-back Big Wall Tiles, which the script does not draw; their
inner faces lie where the cross walls end and the invisible bars stand, so the names file records
that line, x 1 and 113, y 3 and 19, as `walls` ("outer wall"; *file*, A, 2026-12-13).  The
entrance passage runs 1.6 m through the south wall, from the corridor (53.4..60.6, 3) to the
entrance screen.  Cross walls are 5 m high, with invisible bars standing on all wall tops.

**Blower strip.**  Behind the south wall, at x 9..25, a strip runs from y 3 out to y 0.5.  Its south side
(an iron fence in the file) is an outer wall, and its north side at y 3 an inner wall (*told*, D,
2026-12-13); the names file draws them so.  wall-blower1 at its west end blows an object along
it to its east end.  Openings at both ends of its north wall (window3, x 9..10.75, and window4, x
23.25..25, each under a hung iron fence) block passage, but objects can be placed through them, to
the location in front of wall-blower1 and the location at the end of the strip (*told*, D,
2026-12-13).  Each opening is clear from the floor to 1.7 m, where the hung fence ends (it hangs
from 5 m), and ends at the face of a 0.5 m pillar (x 11, x 23) between it and the inner wall
(*file*, A, 2026-12-13).  wall-blower1 can be jammed, which stops it (*told*, D, 2026-12-13).  Horizontal lintels lying along that wall are ignored in the names file: the script
read them as tall walls over the openings.  The entrance screen
(53.4..60.6, 1.4) opens into the central hall (x 49 to 65), at its south side.

**Cross walls.**  Cross walls at x 9, 17, 25, 33, 41, 49, 65, 73, 81, 89, 97 and 105 divide
the corridor into bays 8 m long (the central hall 16 m).  Each cross wall has an 8 m opening
in its middle (y 7 to 15).  The iron fences standing on the wall tops are accessories (*told*,
D, 2026-12-13).  The opening at x 81 has no
gate (an open arch, *file*, to confirm in game).  At the east end, gate19 and screen1 together
close a 6 m opening at x 110.2 in front of the goal bay (x 110 to 113).

**Side strips.**  Lines at y 7 and y 15 run between some cross walls and close off side
strips 4 m deep:
- north strip x 9..17: gate3 on its mouth (no controller, jammer only); holds receiver1 and
  transmitter1;
- north strip x 17..25: open to the corridor (only pillars and lintels above 3.6 m,
  *file*, to confirm in game);
- north strip x 25..33: gate8 on its mouth; holds jammer1;
- south strip x 73..81: gate15 on its mouth; holds connector1;
- south strip x 41..49: gate11 crosses it at x 45.
The pools (two in the west bay's side strips, one round at (93, 5)) and the low rims along their
edges, torches, lights, the sign, the iron fences on the wall tops, the edges of the pedestals and
the invisible blocks on the floor and wall tops are accessories (*told*, D, 2026-12-13); the names
file's `ignore` key keeps their wall and fence pieces off the diagram.

**Gates and their controllers.**  "not" marks an inverted controller: the gate opens while
the controller is off.
- gate1 and gate2 (x 8.9 and 9.1, a double gate): not receiver1;
- gate3 (north strip x 9..17), gate4 and gate5 (x 16.9 and 17.1, a double gate): no controller;
- gate6 and gate7 (x 24.9 and 25.1, a double gate): switch1;
- gate8 (north strip x 25..33): pressure-plate1 AND pressure-plate2;
- gate9 (x 33): not receiver2;
- gate10 (x 41): receiver3;
- gate11 (x 45, south strip): pressure-plate3;
- gate12 (x 49): pressure-plate4;
- gate13 (x 65): receiver4;
- gate14 (x 73): pressure-plate5;
- gate15 (south strip x 73..81): pressure-plate6 AND pressure-plate7;
- gate16 (x 89): pressure-plate8;
- gate17 (x 97): pressure-plate9 AND pressure-plate10;
- gate18 (x 105): pressure-plate11;
- gate19 (x 110.2): not (pressure-plate12 AND not pressure-plate13), through hidden logic
  300 m below the level: a red transmitter feeds a red receiver through two gates, one open
  while pressure-plate12 is pressed, one open while pressure-plate13 is empty; gate19 opens
  while that receiver is unlit.  So gate19 closes only while pressure-plate12 is pressed and
  pressure-plate13 is empty.  A sign beside gate19 reads "Emergency Door Override".

**Fixed beams.**  Three transmitters are linked in the file to a receiver (`Actor Links`):
- transmitter1 (16.7, 17) red, faces west -> receiver1 (9.3, 17), along the north strip;
- transmitter2 (40.7, 17) red at 3.1 m, faces west -> receiver2 (33.3, 17) at 3.1 m;
- transmitter3 (41.3, 5) blue, faces east -> receiver4 (64.7, 5), through gate11, over
  pressure-plate3, and through the window at x 49.  Closed, gate11 stops it, so receiver4 is lit
  only while gate11 is open (*told*, D, 2026-12-13).
window5 (x 73, y 15..19) is an open window west of pressure-plate5: from bay 65..73 the agent can
place an object on pressure-plate5 through it, but cannot pass (*told*, D, 2026-12-13).
receiver3 (41.3, 16.5) blue, faces east, has no linked transmitter.  window1 (x 17) and window2
(x 49), grated, stand in the cross walls at y 5 (each 4.2 m: Grate Size 6 m times Scale3D Y 0.7).  tree1 blocks any beam in its path (*told*).

**Other objects.**
- buzzer1 (57, 11), in the central hall (class `PassiveMine`).  It patrols its path back and
  forth: (57, 11) -> (3, 11) -> (111.5, 11) on pressure-plate12 -> back (*file*), rebounding
  from a closed gate or from tree1 while it stands.  A box placed on it rides it and is a support
  for other objects (*told*, D, 2026-12-13).
- floor-blower1 (3, 11), on while pressure-plate12 is pressed; sigil2, a collectible (Nexus Z
  piece), floats 10 m above it (named by D, 2026-12-13).
- floor-blower2 (69, 11): always on; box1 starts on it.  floor-blower1, floor-blower2 and
  wall-blower1 have Cover Type Fixed.
- floor-gears1 (18.5, 11): bare floor gears, not a blower (no Cover Type set); it blows upward
  (5 m stream in the file) only with fan1 mounted on it (*told*, D, 2026-12-13).  No controller,
  so its gears always turn.
- wall-blower1 (9.2, 1.8), height 1 m, outside the corridor's south wall, always on, blows
  east 15 m.
- fan1 (100, 11): a carryable fan, tech type `fan` (class `EditorFanCover`; *told*, D,
  2026-12-13), on the floor.
- switch1 (24.3, 7.4), height 2 m, on the wall beside gate6 (placement confirmed, *told*).
- pedestal1 (45, 17.5), elevated, top about 2.7 m (its edges; translation 2.9 m); tray1 rests
  on it (*told*).
- pedestal2 (29, 17.7), elevated, top 1.4 m, with no actor in the file (its edges are wall
  pieces); jammer1 rests on it (*told*).
- jammer1 (29, 17.5), connector1 (77, 5), box1 (69, 11; a box, *told*).
- ladder1 (16.7, 5) crosses x 17 eastward; ladder2 (32.7, 5) crosses x 33 eastward; ladder3
  (104.7, 5) and ladder4 (105.3, 5) cross x 105 both ways.  The invisible blocks on the wall
  tops there do not stop the crossings (*told*, D, 2026-12-13).
- tree1 (85, 11), a pine (class `PineDestruction`) in the middle of bay 81..89: while it stands
  it blocks buzzer1, as a gate does, and a beam in its path, not the agent or objects; cut down
  with axe1 (*told*, D, 2026-12-13).
- axe1 (21.4, 16.4), on the ground in the open north strip x 17..25: it cuts down tree1 (*told*).
- sigil1 (111.4, 11), the goal tetromino at 2 m above pressure-plate12, in the goal bay with
  pressure-plate13 (111.4, 6).
- pressure-plates: 1 (27.5, 11), 2 (30.5, 11), 3 (46.5, 5), 4 (51, 11), 5 (75, 17),
  6 (75.5, 11), 7 (78.5, 11), 8 (87, 11), 9 (91.5, 17), 10 (94.5, 17), 11 (103, 11),
  12 (111.4, 11), 13 (111.4, 6).

**Script changes for this puzzle** (each with D's approval, Section 12):
- Inverted controllers (2026-12-13, approved by D): the legend and gate tooltips now show
  "not <controller>" (gate1, gate2, gate9, gate19).  Corner-topo, intersect and leap-of-faith
  diagrams and check lists are unchanged by it.
- Floor blowers (2026-12-13, approved by D): a fan whose stream points up is drawn as a floor
  blower, with its stream, controller and cover type in the tooltip; and an object of a class
  with no catalog entry (buzzer1, box1, switch1, fan1) is now on the check list.
  The three other diagrams are unchanged by it.
- Hover locations (2026-12-14, approved by D): each floor blower and floor gears also gets a
  location in the air above it, at its stream's height, numbered after the ground locations, with
  no sightlines, a `has-elevation` spec line, and an ordinary location square 2.5 m beside its
  point with a callout line to it (D: a larger region over the ground location would confuse the
  objects held there).  An object in the names file's `hover` is drawn inside its hover location,
  keeping its own point (box1, sigil2; D, 2026-12-14).
- Icons and wall notes (2026-12-14, D): a floor blower is a plain orange circle, floor gears the
  gears alone; a settled wall's note goes in its tooltip only (the inner wall showed its whole
  note as a label).  Applied to the current diagram directly and to talos-level-drawio.py for
  later runs; that script is not re-run until the working folder `~/escort` is rebuilt.  The
  other puzzles have no floor blowers and no wall notes.  escort-mission gains location38-40; the other three puzzles have no floor blowers
  and are unchanged.
- Window sides (2026-12-13, D): a window side is not anchored where another anchor lies within
  1 m (window5's east side, 1 m from pressure-plate5's location).
- Sigils and ladder locations (2026-12-13, D): a sigil is drawn on top (sigil1 had been hidden under
  pressure-plate12); a location holding a ladder keeps the usual size.
- Screens (2026-12-13, D): the agent passes a screen only empty-handed (tech/ already has it), so
  a screen's sides are anchors only at the entrance's inside and where a wall-blower stream stops an
  object.  leap-of-faith, if remapped, would lose its screen1-3 sides and screen4's inside.
- Trees and location dots (2026-12-13, D): a tree is an anchor; location icons have no centre dot.
- Switches, reach-through windows, held ladders, 0.5 m grid (2026-12-13, D): a switch and each side
  of a window the agent reaches through are anchors; a location holds the ladder or switch used
  from it.  The other puzzles' candidates are unchanged by these.
- Fixed beams (2026-12-13, approved by D): each transmitter wired to a receiver in the file is
  drawn as a thin line in its colour, its height in the tooltip, with a legend line.  The other
  diagrams' check lists and candidate locations are unchanged; leap-of-faith's diagram gains its
  fixed beam (transmitter1 -> receiver1) when next regenerated.  A fixed beam crossing a gate is
  solid up to the first gate and dashed beyond it (transmitter3 at gate11; leap-of-faith's at
  gate2).
- Floor gears (2026-12-13, approved by D): an upward fan with no Cover Type is drawn as floor
  gears (grey square with a gear ring), blowing only with a fan mounted (floor-gears1).
- Thinner gates, tree and axe (2026-12-13, D): a gate is a 2 px line, so a double gate shows as
  two parallel lines; tree1 is a green triangle and axe1 an orange diamond.
- Window length (2026-12-13, D): a window is Grate Size m times its Scale3D Y (window1 and
  window2: 4.2 m), since a window's length matters for beams through it.  Candidate locations of
  the other three puzzles are unchanged.
- Frame extended 1 m south (2026-12-13, D), to take in the blower strip: rectangle x -1100..900;
  every diagram y rose by 1.
- Labels kept (2026-12-13, D): a label moved by hand in draw.io stays where it was put through
  later runs of both scripts, while its object keeps its name and point.
- Locations rules (2026-12-13, D): areas reaching the frame's edge are outside; areas under 0.5 m
  across get no location; new anchors for boxes, fans, axes, trays, floor blowers and gears, and a
  wall blower's front and stream end.  corner-topo and intersect unchanged; leap-of-faith gains two
  (in front of its wall-blower1 and at its stream's end), losing none.
- Gates reach their walls (2026-12-13, D): a gate end is extended to a wall end within 25 cm of
  its line (was 10 cm), so the double gates, 10 cm off their wall's line, reach their walls; the
  names file's settled walls and windows now count, so gate11 reaches the outer wall.  The other
  puzzles' candidate locations are unchanged.
- Pedestals (2026-12-13, D): a pedestal is a translucent 1 m diamond, and what rests on it is
  drawn inside it (tray1 in pedestal1, jammer1 in pedestal2).  An `extra` object "on" a host is
  now drawn at the host's point.  The other puzzles' candidate locations are unchanged.
- Names-file keys (2026-12-13): `ignore` (wall and fence pieces not drawn), `windows` (spans drawn
  as windows), and `at` for an `extra` object standing by itself.  The other diagrams are
  unchanged.
- Fences on walls (2026-12-13, approved by D): a fence overlapping a wall with its base within
  0.3 m of the wall's top stands on it, and is no longer put on the check list.  This removes
  escort-mission's 26 fence items, and leap-of-faith's 5 (its check list again reads "No
  unsettled items").


## In-game checks

1. fan1 (`EditorFanCover`) is a carryable fan, tech type `fan` (*told*, D, 2026-12-13).
2. floor-gears1 (`EditorFan` with no Cover Type, ActorID 388) is bare floor gears that fan1
   mounts on to blow upward (*told*, D, 2026-12-13).
3. buzzer1 (`PassiveMine`) is a buzzer: it patrols its path back and forth, rebounding from a
   closed gate; a box can ride on it and support other objects (*told*).
4. box1 (`Cube`) is a box (*told*).
5. switch1 is correctly placed; the torch at its place is an accessory (*told*).
6. The pools, torches and all invisible blocks (on the floor, beside tree1, at the ladder
   crossings) are accessories; the ladder crossings are not stopped (*told*).
7. tree1 (`PineDestruction`), while it stands, blocks buzzer1 as a gate does and a beam in its
   path; axe1 (21.4, 16.4) cuts it down (*told*).
8. The iron fences on the wall tops are accessories (*told*).
9. The low rims along the pool edges are accessories (*told*).
10. The blower strip: wall-blower1 blows an object from one end to the other; window3 and
    window4 block passage but let objects be placed through (*told*).
11. pedestal1 supports tray1; pedestal2 (no actor) supports jammer1; the low walls around them
    are their edges, accessories (*told*).

All told by D, 2026-12-13.  The check list reads "No unsettled items".

In game, 2026-12-13 (*seen*; position readout and photo-mode camera from above):
12. Frame: at the entrance, facing in, yaw -93.1 at game (6, 739) = diagram (57.1, 3.6), so
    `frame_yaw` -90 holds.
13. The north strip x 17..25 is open to its bay; the arch at x 81 has no gate, and the path runs
    on under tree1 (its middle is hidden by the tree).
14. The layout and objects seen from above match the diagram: the thick south outer wall and the
    entrance passage; gate3 and gate8 across their north strips; receiver1 and receiver2 lit by
    their fixed beams (so gate1, gate2 and gate9 closed); pedestal2 with jammer1, pedestal1;
    floor-blower1, floor-gears1, box1 on floor-blower2, fan1; the plates; tree1; the goal bay's
    screen and plates.  The blower strip is hidden under the south wall's walkway.
15. axe1 lies on the ground at (21.4, 16.4); the block under it (`Floor 2x2` mesh) is an
    accessory (*told*, D, 2026-12-13).


## Candidate locations

Connector mode (the level has connector1), 37 ground candidates (2026-12-13) and 3 hover
locations (2026-12-14); the current list, with each
one's reason and sightlines, is `escort-mission-level-locations.txt`, and locations are named there
by name and point, since a re-run can renumber them.

By area (every gate closed):
- West bay x 1..9: floor-blower1 (3, 11).
- Bay 9..17 and its north strip: window3's near side (10, 4), ladder1's foot (16, 5); (13, 9) sees transmitter1 through gate3;
  (13, 17) in the north strip sees receiver1 and transmitter1.
- Blower strip x 9..25: in front of wall-blower1 (10, 2) and the end of its stream (24, 2), which
  are also the strip sides of window3 and window4.
- Bay 17..25 with its open north strip: ladder1's landing (18, 5), floor-gears1 (18.5, 11), axe1
  (21.5, 16.5), window4's near side (24, 4), switch1 (24, 7.5).
- Bay 25..33: pressure-plate1 (27.5, 11), pressure-plate2 (30.5, 11), ladder2's foot (32, 5);
  north strip: pedestal2 with jammer1 (29, 17.5).
- Bay 33..41: ladder2's landing (34, 5).
- Bay 41..49: pressure-plate3 (46.5, 5), pedestal1 with tray1 (45, 17.5); the south strip
  x 41..45: (43, 5) sees transmitter3 and receiver3.
- Central hall: entrance side (57, 2.5), pressure-plate4 (51, 11).
- Bay 65..73: floor-blower2 with box1 (69, 11), window5's west side (72, 17).
- Bays 73..89 (one area through the open arch): tree1 (85, 11), pressure-plates 5 to 8 (75, 17), (75.5, 11),
  (78.5, 11), (87, 11); connector1 in the south strip (77, 5).
- Bay 89..97: pressure-plate9 (91.5, 17), pressure-plate10 (94.5, 17).
- Bay 97..105: pressure-plate11 (103, 11), fan1 (100, 11), ladder3's foot (104, 5).
- Bay 105..113: ladder3's landing (106, 5), pressure-plate13 (111.5, 6); goal bay: pressure-plate12
  (111.5, 11).  screen1's sides are not anchors: the agent passes a screen empty-handed.
- In the air (2026-12-14): location38 (69, 11) at 4 m above floor-blower2, where box1 starts,
  held by the always-on stream (told, D, 2026-12-14); location39 (3, 11) at 10 m above floor-blower1, where sigil2
  is; location40 (18.5, 11) at 5 m above floor-gears1, with fan1 mounted.  box1 and sigil2 are
  drawn in their hover locations (names file `hover`).  No sightlines are
  computed from them.
The outside ring and the slivers between the twin gates get none.

What the rules leave out (so a candidate may be missing or useless):
- buzzer1: its patrol, its rebound at closed gates and at tree1, and a box riding it.  Its path
  ends happen to be candidates (3, 11) and (111.5, 11).
- tree1 blocks beams in its path; the sightline rules do not know it.
- Blower streams: the floor blowers launch upward; wall-blower1 carries an object along the strip.
  Nothing rests at location16 (10, 2) while wall-blower1 is on: it is blown on to location18
  (24, 2), so it rests there only while jammer1 jams wall-blower1.  Its line to transmitter1 also
  needs gate3 open, which only jamming does, and a jammer jams one target at a time (*told*, D,
  2026-12-14): the line never carries a beam.
- Heights: pedestal1 (top about 2.7 m) and pedestal2 (1.4 m), and what the agent reaches from a box.
- The hidden logic behind gate19.


## Sightline review

A's list (2026-12-13), from `escort-mission-level-locations.txt` (37 candidates; numbers as of
the last run); a * line passes
within 0.3 m of a barrier end.  D's answers (2026-12-13, *told*): items 1-3 and 6-8 confirmed;
items 4 and 5 settled below (the window spans corrected, both scripts re-run; locations unchanged).
Part 2 (2026-12-14, *told*): items 9, 11-13 and 15-18 confirmed; items 10 and 14 blocked by fence3.
Every listed line is confirmed or corrected, and every flag resolved.

Relay (blue: transmitter3 by way of connector1 to receiver3, which opens gate10):
1. location2 (46.5, 5), on pressure-plate3: sees receiver3 directly and transmitter3 through gate11,
   which pressure-plate3 opens.  The only candidate where a connector relays transmitter3 to
   receiver3: location32 (45, 17.5), location37 (43, 5) and location4 (51, 11) see one of the two
   only through fence3, which stops beams.

Lines through windows:
2. location5 (75, 17) on pressure-plate5: transmitter3 through window5,
   then gate13, gate12 and gate11 *near (45, 6.6).
3. location19 (72, 17): transmitter3 through gate13, gate12 and gate11 *near (45, 6.6), (65, 14.6).
4. location16 (10, 2), in the blower strip: transmitter1 through window3 and gate3.  D: not in the
   game.  Settled (A, file; D, 2026-12-13): the line is clear, passing window3 0.3 m inside the
   pillar at x 11 (now flagged *near (10.8, 3)) at about 1 m, below the hung fence (1.7 m);
   transmitter1 is at 1.05 m.  But wall-blower1 blows anything at location16 on to location18, so
   the line carries a beam only while wall-blower1 is jammed, and gate3 opens only by jamming too.
   A jammer jams one target at a time (D, 2026-12-14), so the line never carries a beam.
   Recorded under *What the rules leave out*; no rule added.
5. location18 (24, 2), in the blower strip: receiver1 through window4, gate5, gate3 and gate4
   *near (23, 3).  D: not in the game.  Settled (A, file, 2026-12-13): a geometry error.  The
   line crosses y 3 at x 23.02, inside the pillar at x 23; window3 and window4 had been entered
   to the pillars' centres.  The names file now ends them at the pillar faces (x 10.75, 23.25), and
   the re-run drops this line and location16's lines to location29 and location35.  It newly
   flags location35 (18.5, 11) and location36 (13, 17) -> location18 *near (23.2, 3) (item 18).

Transmitters through a gate:
6. location15 (10, 4): transmitter1 through gate3; location33 (3, 11): transmitter1 through gate2,
   gate1 and gate3.
7. location3 (27.5, 11) and location6 (30.5, 11): transmitter2 through gate9; location20 (24, 7.5)
   and location24 (18, 5): transmitter2 through gate9 and gate6/gate7.
8. location4 (51, 11): transmitter3 through gate12 and fence3 (selection only; fence3 stops the
   beam).

Other flagged lines:
9. location1 (57, 2.5): receiver2 through gate12 and gate10 *near (49, 7.3).
10. location2 (46.5, 5): receiver2 through gate11, gate10 and fence3 *near (45, 6.6).  *D: blocked
    by fence3* (no beam; the report's "through fence3" tag marks a selection-only line).
11. location3 (27.5, 11): receiver1 through gate4..gate7 and gate3 *near (16.9, 14.6), (17.1, 14.6);
    receiver4 through gate12, gate9 and gate10 *near (49, 7.3).
12. location4 (51, 11): receiver2 through gate12 and gate10 *near (41, 14.6).
13. location26 (34, 5): receiver2 *near (33, 14.6).
14. location37 (43, 5): receiver2 through gate10 and fence3 *near (41, 7.4).  *D: blocked by
    fence3*, as item 10.

Rules the review depends on:
15. tree1 blocks a beam in its path (told), but the sight rules do not know it; no listed line
    crosses bay 81..89, so nothing above depends on it.
16. Heights: transmitter2 and receiver2 stand at 3.1 m; the rules treat every fixture as seen and
    reached from the floor.
17. Jamming: the level has jammer1 as well as connector1, so the rules ran in connector mode and
    checked no jam lines.  gate3, gate4 and gate5 open only by jamming.
18. location35 (18.5, 11) and location36 (13, 17) -> location18 (24, 2) through window4
    *near (23.2, 3), just clear of the pillar at x 23 (location36's line also through gate4, gate3
    and gate5).


## New objects

Each object with no tech type, for discussion with D once the mapping is done:
- buzzer1 (`PassiveMine`): patrols its path back and forth, rebounding from a closed gate or a
  standing tree; passes screens; a box can ride on it and support other objects (*told*).  No
  tech type yet; not a threat as far as told.
- tree1 (`PineDestruction`): while it stands it blocks a buzzer, as a gate does, and a beam in
  its path; cut down with an axe (*told*).
- axe1 (`TalosAxe`): carried; cuts down a tree (*told*).
