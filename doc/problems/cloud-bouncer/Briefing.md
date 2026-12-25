# cloud-bouncer Briefing

**Puzzle:** A4: Cloud-Bouncer, World A: Island Stronghold, episode Enter the Void (Workshop).
Opened 2026-12-21.  Mapping follows `doc/diagram-advisor.md`.

Fact marks: *file* (level file), *seen* (screenshot or position readout), *told* (D), *assumed*.
Every fact below is *file* unless marked otherwise.  All object names are A's proposals until D
confirms or renames them.

**Spoiler warning.**  `1.level` holds signs (QRCodePlaceholder) with the designer's notes on this
puzzle, which hint at its solution.  A text search showed A part of one (2026-12-21).  It is not
used here; do not search the file's sign text.


## Result

**sigil1 reached in the game by D, 2026-12-23**, without the engine.  A stack in the stream (ghost box1, the
ghost with its tray, agent1 holding tray1 with both real boxes) lifts agent1 high enough to cut the red beam
by jumping in place.  It then jumps to terrace2 and walks through gate1 before receiver1 lights again.  One
recording is enough.  The action list, the trials and the facts learned are in `exploration-record.md`.

**sigil2 reached in the game by D, 2026-12-23**, also without the engine.  The ghost rides both ghost boxes up the stream
with agent1 on both real boxes on its tray; as the ghost flies toward terrace2, agent1 makes a running jump to
terrace3.  See `exploration-record-sigil2.md`.


## Level file

**Source.**  Workshop episode 3542495881 (Enter the Void), level file `1.level`.  Entrance screen:
"Cloud-Bouncer Entry", ActorID 123, Puzzle Name "A4: Cloud-Bouncer".  The file holds all of World A.

**Frame.**  `frame_yaw` 0: the agent enters walking game +X.  Rectangle (cm) x 2200..6000,
y 100..2900, so diagram (dx, dy) m = ((game y - 100)/100, (game x - 2200)/100).

**Enclosure.**  The outer walls are castle buildings with no size in the file; their lines were
measured in game (*In-game checks*), then simplified by D in the diagram (2026-12-21), which closes the
narrow strips beside the north blocks.  The courtyard, x 2.1 to 26 and y 5.9 to about 28, is entered from the
south by a passage x 12..16 from screen1 (y 1.5).

**Floor levels** (heights above the ground):
- terrace1 (11.8..16.2, 24..27.4), 2.6 m (*seen*), reached by stairs1 (7.2..11.8) from the west and
  stairs2 (16.2..20.8) from the east; the feet of the stairs are worked out from the agent's height on them.
- terrace2 (named by D), about 5.5 m (5.51 m by the readout, *seen*, D, 2026-12-22): x 10..18, y 27.4..33, then on behind gate1 at the same level, truly
  x 12..16, y 33..36.6, where sigil1 stands.
- terrace3 (named by D), about 11.4 m (*seen*, to about 0.3 m; 11.5 m by the file): truly x 12..16,
  y 33..36.6, **directly above** the part of terrace2 behind gate1, behind battlements in the same wall face
  as gate1 (*seen*, photo-mode camera, 2026-12-21).  sigil2 is on it.  The red beam, at 13.8 m, crosses about
  2.4 m above its floor.
- In the diagram, following D's layout, terrace3 is drawn just north of that part of terrace2 (y 34.5..36.6,
  and y 33..34.5), with sigil1 at y 33.8 and sigil2 at y 35.4, so that both levels show.  True places: sigil1
  (14, 35), sigil2 (14.1, 33.9).

**Edges** (tech type `edge`):
- edge1 (10..18, 23.9): ground to terrace1, 2.6 m, low parapet to 3 m.
- edge2 (10..18, 27.4): terrace1 to terrace2, 2.9 m, low parapet to 5.9 m.
- edge3, drawn at (12..16, 34.5), truly at y 33 above gate1: terrace2 to terrace3, about 5.9 m.  **A drop
  from terrace3 lands on terrace2 south of gate1, never beside sigil1**: a solid floor lies between them.
- The agent drops down any of them but jumps up at most 1 m (`*vertical-reach-limit*`).  It can jump off the
  blower's stream at various heights, by stacking boxes in the stream, and by using the ghost agent holding
  the tray with the agent or boxes stacked on top (*told*, D, 2026-12-21).

**Pedestals** (*told*, D, 2026-12-21; heights and footprints from the file, checked in game): pedestal1 under
floor-blower1, top 2 m, 1.8 m across; pedestal2 under box1, top 6.85 m, and pedestal3 under box2, top
4.7 m, both 4.1 by 2.1 m against the south building.

**Wiring.**
- gate1 (12..16, 33), base 5.5 m, top 10.5 m: its only controller is receiver1, inverted (`Invert
  Expression`), so it is open while receiver1 is **not** lit, that is, while the red beam is interrupted.
  In game it is closed with the beam lit (*seen*) and open at the start while receiver1 is still dark (*told*).
- receiver1 and receiver2 each have `Charge Duration` 4 s, the time a beam takes to light them: D saw
  the delay on receiver1 (*told*, 2026-12-22; the 4 s itself is *file*).
- floor-blower1 (14, 20): on while receiver2 is lit; stream 3.6 m up from the top of pedestal1; fixed.
- lowering-fence1 (y 36), hung at 15 m, above terrace3: works on sigil1; not part of solving.

**Fixed beams** (both receivers lit at the start, *seen*):
- transmitter1 (14, 6.4) red -> receiver1 (14, 36.5), at 13.8 m, high over the whole courtyard and
  3.3 m above the top of gate1, so gate1 never cuts it.
- transmitter2 (14, 23.7) blue -> receiver2 (14, 20.9), at 1.2 m, a 2.8 m gap an agent or object can
  stand in.

**Other objects.**
- recorder1 (14, 18.5), just south of pedestal1.
- tray1 (14, 17), a tray lying directly on the ground (class `EditorPlatform`; *told*).
- box1 (6.7, 6.8) and box2 (21.2, 6.8), on pedestal2 and pedestal3.
- sigil1 (14, 35), the goal, behind gate1 on terrace2.
- sigil2 (14.1, 33.9) at 12.3 m, on terrace3 (named by D; class `PuzzleEditorStar`, a star).
- Two guided jump areas steer the launch: one above floor-blower1, leading to one at terrace2's south
  edge (14, 27.8), 5.95 m up.  So the blower is meant to carry the agent to terrace2.

**Accessories:** torches, flower beds, bushes, signs, the light, checkpoints and detector areas.


## In-game checks

2026-12-21 (*seen*; position readout and photo-mode camera).  The agent stops 0.4 m from a wall
(its radius: checked against pedestal2 and pedestal3, whose size is in the file).
1. Frame: at the entrance, facing in, the readout gave game (2450, 1499.65) = diagram (14, 2.5),
   facing north (yaw 7.5 after A's click moved the view), so `frame_yaw` 0 holds.
2. South building: face at game x 2792 (diagram y 5.9).  West building: face at game y 310 (x 2.1).
   East building: face at game y 2695 (x 26).
3. pedestal2 and pedestal3 (box1, box2): solid; measured faces match the invisible blocks of the file to 1 cm.  box1 and box2
   are ordinary boxes on top.
4. North-east block: front at game x 4967, west side at game y 2093.  The recess between it and
   terrace2 is 1.6 m wide; behind the stairs a bush stops the agent after 0.9 m.  The agent can jump out.
5. North-west block: front at game x 5003, west side at game y 499.  The strip between it and the west
   building is walkable to the wall at y 32.  Its east side (game y 953) is estimated, not measured.
6. terrace1: floor 2.6 m; terrace2's south wall stops the agent there; its front can be walked off.
7. gate1 fills an arch in a solid gatehouse front, closed at the start; terrace2 is open up to it.
8. terrace3: receiver1, sigil2, sigil1 and the red beam, seen in four photo-mode views, fix the camera
   (fit to about 1 pixel for most points); the foot of the back wall below receiver1 then lies at 11.3 to
   11.6 m in two of the views.  sigil2 appears about 1 m above the point the file gives it.

The check list reads "No unsettled items".  Still *assumed*: the sides of the goal doorway behind
gate1 (x 12 and 16, y 33..36.4), which cannot be reached while gate1 is closed.


## Open questions

None for sigil1.  receiver1 goes dark on a momentary cut, and gate1 then stays open long enough to jump to
terrace2 and walk through (*told*, played by D, 2026-12-23).

Settled: tray1 is a tray lying directly on the ground, with no pedestal (*told*, D, 2026-12-21).


## Candidate locations

Placed on the diagram 2026-12-21, updated 2026-12-22 with the edge pairs: 13 on floors and 1 in the air.  The current list, with each one's reason,
level and sightlines, is `cloud-bouncer-level-locations.txt`; numbers can change on a re-run.
- Ground: (14, 2.5) inside screen1; (14, 17) tray1; (14, 18.5) recorder1; (14, 22) on the blue beam, where a body
  stops floor-blower1; it sees both blue fixtures.
- Pedestal tops: (14, 20) pedestal1; (7, 7) pedestal2, box1; (21, 7) pedestal3, box2.
- terrace1 (14, 24.5), moved south from (14, 25.5) by D, 2026-12-24; terrace2 (14, 28), (14, 32) in front of gate1, and (14, 34) behind gate1 at sigil1;
  terrace3 (14, 35).
- Edge pairs: edge1 (13, 23.5) and (14, 24.5); edge2 (14, 24.5) and (14, 28); edge3 (14, 32) and (14, 35).
  (13, 23.5) is on the ground beside the blue beam, where a body does not cut it.
- In the air above floor-blower1: 4.7 m, where the stream holds the agent's feet (*seen*); drawn beside it with a
  callout line.

What the rules leave out:
- Heights in the stream between pedestal1's top and 4.7 m, reached by stacked boxes or the ghost's tray.
- No agent standing bare on a floor cuts the red beam: it runs 2.4 m above terrace3 and 8.3 m above terrace2.
  What an agent holds, or a stack, can (`problem-analysis.txt`, S5 and J3).
- terrace3's battlements are not measured and are taken as no obstacle, so the lines to receiver1 from (14, 17)
  and (14, 20), which clear edge3 by under 0.5 m, need a look in game.


## Sightline review

With no connectors or jammers nothing is aimed, so only the two fixed beams matter.
1. An agent standing at location8 (14, 22), between transmitter2 and pedestal1, cuts the blue beam and stops
   floor-blower1: confirmed (*told*, D, 2026-12-22).
2. Nobody standing on the ground, a terrace or a pedestal top reaches the red beam (13.8 m): by the measured
   heights (*seen*, *file*); not tried in game.  In the stream (*seen*, 2026-12-22; D held tray1 with box1 and box2
   on it): the readout settles at Z 5.74 m, so the agent's feet are at about 4.7 m, not the 5.6 m the file
   suggests: the stream holds the middle of the body near its top.  In a photo-mode view the tray is at about
   6.6 m and the top of the upper box at about 8.7 m (to about 0.2 m), 5.1 m below the beam.
3. gate1 is open while receiver1 is dark: confirmed (*told*, D, 2026-12-22, at the start of the puzzle, while the red
   beam is lighting receiver1 after a delay).  The delay fits receiver1's `Charge Duration`, 4 s.


## Hints for downstream advisors

Noticed during the mapping, not developed (`doc/diagram-advisor.md`, Section 11).
- Problem advisor: tech/ holds a stream's load at one height, and does not allow a jump in place from a hover
  (`tech/jump-in-place.lisp`).  D says the agent can jump off at various heights in the stream, by stacking
  boxes in it and by using the ghost agent holding the tray with the agent or boxes on top (*told*, 2026-12-21).
- Solving advisor: D suspects the red beam is broken by the agent in the blower stream, possibly by jumping while
  on a box (2026-12-22).  Confirmed in play, 2026-12-23, with agent1 jumping from the ghost's tray (*Result*).
  The beam runs straight over floor-blower1.  Without the ghost, agent1 with tray1, box1 and box2 stacked above
  it reaches only 8.7 m, 5.1 m short (*seen*).


## Script changes

Done, each approved by D (2026-12-21); the other four puzzles' diagrams and check lists are unchanged but for
the grid:
- Edges (names file `edges`) and the 0.1 m grid.
- Facing from the file: a transmitter or receiver faces along its rotated local +Z axis, and one with no
  wall right behind it is drawn at its own point.  The script draws all four of this puzzle's fixtures
  correctly.
- Floor heights in the locations script, and at least one candidate on every terrace (advisor, Section 6).
  Location markers are drawn just above the raised floors, and a pedestal's sides count for clearance.
- The fixed-beam rule also runs in levels with neither jammers nor connectors (2026-12-22).
- Measured hover heights in the names file (`hover-height`, 2026-12-22): location14 is at 4.7 m, not 5.6 m.
- The diagram script gives a raised gate's base and top in its tooltip.
- Edge pairs (2026-12-22): two locations at each edge; the other four puzzles' reports are unchanged.

Proposed, not made:
1. A fixed beam meets a gate only if its height at the gate lies between the gate's base and top.  Until
   then a re-run would show gate1 stopping the red beam.
2. An `EditorPlatform` named tray<n> is drawn as a tray, not a pedestal.
3. Raised floors and stairs, drawn here by hand beneath the walls, need a names-file key.


## New objects

None.
