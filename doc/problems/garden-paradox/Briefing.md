# garden-paradox Briefing

**Puzzle:** B4: Garden Paradox, World B: Coastal Villa, episode Enter the Void (Workshop).
Opened 2026-12-27.  Mapping follows `doc/diagram-advisor.md`.
**Solved in play by D, 2026-12-28.**  The solution is in `exploration-record.md`, *Solution as played*.

Fact marks: *file* (level file), *seen* (photo-mode camera with its position readout), *told* (D), *assumed*.
The object names are confirmed (*told*, D, 2026-12-27).  Positions are diagram metres (x east, y north).

**Spoiler warning.**  `2.level` holds signs (QRCodePlaceholder) with the designer's notes.  A has not read them.


## Level file

**Source.**  Workshop episode 3542495881 (Enter the Void), level file `2.level`.  Entrance screen: "Paradox Entry",
ActorID 1842, Puzzle Name "B4: Garden Paradox".

**Frame.**  `frame_yaw` 180: the agent enters walking game -X.  Rectangle in the turned frame (cm) x 2850..7250,
y 2100..5850, so diagram (x, y) = (-game Y/100 - 21, -game X/100 - 28.5).

**Areas.**  All on the ground.  Walls are *seen* unless marked, objects *file*.
1. **Garden** (0.5..20.5, 0..15.3).  Entered from the south through screen1 (y 0).  Holds connector1 (17.0, 11.5) and
   recorder1 (15.6, 15.3).  transmitter1 (0.8, 5.7) and receiver1 (0.8, 11.9), both red, are on its west wall and face
   east.  A wall at y 8.2, x 0.5 to 7.3 and 2.4 m high, stands between them.  It is opaque throughout, the barred niche in
   it included (*told*, D, 2026-12-27); for beams only, see *Sightline review*.
2. **Jammer enclosure** (14.3..18.2, 2..8), in the garden: jammer1 (17.0, 5.0) behind iron fences 2 m high (*file*), a
   solid stone block, and locked-gate1 (x 14.3, y 3.9 to 5.9), iron bars 3.2 m high; closed, it stops beams,
   and neither a jammer nor a connector can be aimed through its bars (*told*, D, 2026-12-27).
3. **West strip** (0.5..6, 16..34.4), north of the garden through gate1 and gate2 (y 15.9 and 16.1).  receiver2, red
   (5.6, 26.5), is on its east wall and faces west.  gun1 is 5 m up over the arch at its north end and faces south.
4. **Key yard** (0.9..6.1, 38.1..43.1), through that arch (x 2.0 to 5.2), which is open.  Holds key1 (3.5, 40.8).
5. **North court** (6.5..23.2, 28.6..33.6), east of the strip through gate3 and gate4 (x 6.3 and 6.5).
6. **Sigil garden** (27.6..36.5, 27.2..34.7), east of the court through an arch that holds gate5 and gate6 (x 24.5 and
   25.5).  Holds sigil1 (32.0, 31.0), the goal.  ladder1 (30.1, 34.6) on its north wall crosses north to the way out,
   which ends at screen2 (y 40.5) (*file*; ladder *seen*).

The block between the garden and the north court is solid; the buildings on top of it are not part of the puzzle.

**Wiring** (*file*).
- receiver1 opens gate1 and gate2.  `Charge Duration` 0.8 s.
- receiver2 opens gate3 and gate4.  `Charge Duration` 1.6 s.
- key1 opens locked-gate1, and is used up (*told*, D, 2026-12-27).  It leaves the hands free: the agent can also carry
  connector1, and can start the recorder, while it has the key (*told*, D, 2026-12-27; this corrects "carried like any
  other object").  The ghost's copy opens locked-gate1 for the live agent too, and the gate then stays open after playback
  (*told*, D, 2026-12-27).
- gate5 and gate6 have no controller.  A jammer opens each of them (*played*, D, 2026-12-28).
- gun1 has no controller.  It turns 30 degrees each way, fires within 12 m, and kills at any distance within that
  (*told*, D, 2026-12-27).

**Patrolling mines.**  Paths are drawn as dotted black lines.
- mine1 goes between (3.5, 9.3) and (3.5, 33.5).
- mine2 goes between (22.5, 31.0) and (3.0, 31.0).
- Both kill an agent within 5 m (setting `KillDistance`).  gun1 shoots mine1 within 5 m and mine2 within 5.5 m, measured straight
  (`TurretDetonationRange`; the meaning is inferred).  Corrected 2026-12-28: these were given as the distances at which they kill.
- A closed gate turns a mine back, and a jammer stops a mine (*told*, D, 2026-12-27).
- mine1 cuts the beam to receiver1 as it rolls through it (*told*, D, 2026-12-27).

**Accessories:** paint bucket (*told*), statues, trees, bushes, the iron fence over transmitter1.
The file also has a window high in the south-east tower; there is no window in the puzzle (*told*, D, 2026-12-27).


## In-game checks

2026-12-27, A, by photo-mode camera, with `ShowDebug CAMERA` for the camera's position and angles.
1. Frame: the agent stood at game (-3613, -3204), diagram (11.0, 7.6), yaw 140, and the view agreed with the diagram.
   gate1's west end measured (1.5, 15.8) against (1.3, 15.9) in the file.
2. All walls with no size in the file: read from four straight-down pictures laid over the diagram, good to about 0.3 m.
3. The two arches and locked-gate1: worked out from pixels in views from the side.
4. gate1 to gate6 and locked-gate1 were closed; mine1 and mine2 were patrolling.
A picked up nothing and moved nothing in the puzzle.

Simplified: buttresses, niches and statue recesses under about 1.5 m are left out.  ladder1: see *Sightline review*.

receiver1 and receiver2 are drawn against their walls, like transmitter1 (*told*, D, 2026-12-27).


## Limits

Opened 2026-12-27 by the problem advisor.  The player's own limits are in `doc/talos-object-rules.md`, *Limits*.
**Checked here 2026-12-27**: A read them from the game's console with `getall`.  This is a second level file (`2.level`), and
all that were read agree with the general table: jump speed 8.66 m/s, step 0.60 m, slow walk 3.19 m/s, reach up 1.75 m and
down 3.00 m, set down 2.00 m, body 0.40 m by 1.95 m.  Not read: gravity, running speed.

*setting*: read from the console.

| limit of this level | value | basis |
|---|---|---|
| receiver1's, receiver2's charging delay | 0.8 s, 1.6 s | file, setting |
| mine1, mine2: speed | 3.0 m/s | setting |
| mine1, mine2: kills an agent within | 5 m | setting |
| mine1, mine2: shot by gun1 within, measured straight | 5 m, 5.5 m | file, setting; meaning inferred |
| mine1, mine2: one way along the whole path, gates open | about 8 s, 6.5 s | calculated |
| Mine: body | 1.44 m high, radius 0.45 m | setting |
| gun1: height, turn, fires and kills within | 5 m, 30 degrees each way, 12 m | setting; kill told |
| Picked up from at most: connector1; jammer1 | 4.25 m; 3.00 m | setting |
| key1: zone in which it is picked up | radius 0.76 m | setting; that walking into it is enough is inferred, not seen |
| transmitter1, receiver1; receiver2: height | 1.2 m; 1.4 m | file |
| Walls: garden wall (y 8.2); iron fences of the enclosure; locked-gate1 | 2.4 m; 2 m; 3.2 m | seen; file; told |

Close to a limit: none of the walls or fences.  The lowest, the 2 m fences, is 0.55 m above the highest landing of a vertical
jump from the ground (1.45 m).

mine1 in receiver1's beam (*calculated*): from a connector at (12,8) the beam crosses mine1's path at about (3.5,11), roughly
1 to 1.4 m up.  Each pass keeps it dark for about 0.3 s, and receiver1 then needs 0.8 s, so gate1 and gate2 close for about 1.1 s.

When the settings were read, mine1 was at (3.5,33), in the strip, so the game was not in its starting state.  Two readings 79 s
apart gave mine1 the same position while mine2 moved, so gun1 had most likely shot it, which destroys both (2026-12-28; rule
*told*, D; `doc/talos-object-rules.md`, *Turret*).


## Candidate locations

2026-12-27.  17 locations: 12 approved by D (*told*); location19 and location20, proposed by A on 2026-12-28 and used in the solution D played; and three added on 2026-12-28, since every object must always have a location (*told*, D): location14, where gun1 and mine1 are destroyed; location15, where mine2 is stopped; location16, where mine1 starts; numbers, reasons and sightlines are in `garden-paradox-level-locations.txt`.
location9, location17 and location18 were removed on 2026-12-28 (D), and the others keep their numbers, so those three are missing.
Reduced from 17 the same day, and renumbered.
Connector mode.  The script has no jammer coverage in a level that also has a connector, and does not know the key, the gun
or the patrols, so most of the locations and the jam lines are added by `garden-paradox-level-build.py`.
- Garden: (15.5,15), (17,11.5), and added (13,5), (12,8), (3,14).  Jammer enclosure: (17,5).
- Strip and key yard: added (2,20), (3.5,41), and (3.5,33), where mine1 stops in front of gun1 and both are
  destroyed.  Its place is from the game's log.  Added too (3,31), the west end of mine2's path.
- Garden, added again on 2026-12-28: (3.5,9.5), where mine1 starts.
- Garden, proposed by A, 2026-12-28, and used in the solution: (5,14), beside mine1's path in front of gate1; and (9,14.5), at the stone
  block's wall east of gate1, out of mine1's reach, where the agent waits to pass gate1.
- North court: (22.5,31), and added (8,31).  Between gate5 and gate6: added (25,31), in a space 1 m wide.
- Sigil garden: (32,31).

Removed on review (D, 2026-12-27):
- (30,33.5) and (30,35.5), the foot and landing of ladder1: used only after the goal.
- (10.5,1), beside screen1, where the agent enters: (13,5) does the same work.  Its one extra, selecting receiver1 through
  fence5, is not needed, since (12,8) sees receiver1 directly.
- (3.5,9.5), where mine1 starts: (3,14) sees and jams all that it does, and more.  Put back on 2026-12-28 (above).
Removed after the solution (D, 2026-12-28):
- location17 (2,26.5), across from receiver2, where the ghost stood in trial 3; and location18 (3.5,12), on mine1's path in front of
  receiver1, where the ghost's connector stood in trial 5.
- location9 (4.5,30).  (3.5,33) sees receiver2 and jams all that it does; its one extra, seeing receiver1 (hidden from (3.5,33) by gate1's west post, *calculated*), is had from (3,14) too.

(2,20) stays: it is the only location in the strip out of mine2's reach, 11 m from the west end of its path.
(22.5,31) and (8,31) see and jam the same things.  Both are kept, because mine2 patrols between them.

Left out of the script's own list: (19.5,9), inside the solid stone pier; and (16,7) in the jammer enclosure, which sees
receiver1 through fence3 (selection only); left out with D's approval.  After the sightline review (9,8) was moved to (12,8), and the
script's own (3,30) to (4.5,30) (approved by D, 2026-12-27).

What the rules leave out:
- Every standing place in the strip is within mine1's 5 m, and every one in the north court within mine2's 5 m, unless
  the mine is jammed or kept away by a closed gate.  The report reads each mine at its starting place only.
- gun1 reaches the strip north of about y 22.4.


## Sightline review

Checked by A in the game, 2026-12-27, with the photo-mode camera and with connector1 (*seen*).  Lines not named here are from the
diagram, with no doubtful corner on them.  The diagram and the locations report show the corrections (approved by D); the bars are
fence5.

**The garden wall (y 8.2).**
- The barred niche is an opening, about x 1.5 to 4.5 and 0.95 to 1.95 m high.  It works as a fence: receiver1 was selected
  through it from (8.9,2.6), and a beam sent through it from (6,2.5) stopped at the bars.  "Opaque" (*told*) holds for beams only.
- The wall's east end is a block about 1.2 m thick, y 7.65 to 8.85, reaching x 7.3 to 7.8.  It is wider at the foot.

**Corrected.**
1. transmitter1 is not seen from (17,11.5): it could not be selected from (16.7,11.2), but could from (16.95,10.5).
2. transmitter1 does not reach (9,8): its beam to a connector at (9.2,8.0) stopped at the wall's end.  From (12.1,8.3) a connector
   passed the beam on to receiver1.
3. receiver1 is not seen from (13,5): the line crosses the wall's end (*calculated*).
4. receiver1 (centre x 0.85) is hidden by gate1's west post from (2,20) (*seen*), (3,30) and (3.5,41) (*calculated*; the post's inner
   edge is at x 1.4 to 1.55).  It is seen from (2.5,20.3), and by calculation from (4.5,30).
5. (9,8) and (3.5,9.5) do not see each other: the wall's end is between them (*calculated*).

**Confirmed.**
6. receiver2 and gate3's near post are seen from (3.7,41.1), through the arch.  gate3 is seen past the corner (6,28.6) from the south.
7. receiver1 is selected from (16.7,11.2).
8. ladder1 is on the sigil garden's north wall and leads north to the way out and screen2.

**Rules.**
9. gate5 and gate6 have no controller, so only a jammer opens them; a jammer disarms gun1 (`doc/talos-object-rules.md`).
10. Whether a jammer opens locked-gate1 does not matter: the only jammer is behind it until key1 opens it.
11. The agent can stand between gate5 and gate6, 1 m apart (*told*, D, 2026-12-27).


## New objects

- **Patrolling mine** (class `Mine` with separate path markers): tech/ has only `stationary-mine`.
- **Locked gate and key** (`EditorLockedGate`, `EditorGateKey`): no tech type.
