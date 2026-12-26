# guillotine Briefing

**Puzzle:** A5: Guillotine, World A: Island Stronghold, episode Enter the Void (Workshop).
Opened 2026-12-24.  Mapping follows `doc/diagram-advisor.md`.
**Solved in play by D, 2026-12-26.**  The solution is at the end of `exploration-record.md`.

Fact marks: *file* (level file), *seen* (photo-mode camera with its position readout), *told* (D), *assumed*.
The object names are confirmed (*told*, D, 2026-12-24).  Positions are diagram metres
(x east, y north); heights are metres above the courtyard ground.

**Spoiler warning.**  `1.level` holds signs (QRCodePlaceholder) with the designer's notes.  A has not read them.


## Level file

**Source.**  Workshop episode 3542495881 (Enter the Void), level file `1.level`, the same file as cloud-bouncer.
Entrance screen: "Guillotine Entry", ActorID 397, Puzzle Name "A5: Guillotine".

**Frame.**  `frame_yaw` 180: the agent enters walking game -X.  Rectangle in the turned frame (cm) x 2100..6900,
y 2000..8800, so diagram (x, y) = (-game Y/100 - 20, -game X/100 - 21).

**Areas**, from the entrance on.  Walls are *seen*, objects *file*.
1. **Courtyard** (2..23.5, 3.5..27), ground level.  Entered from the south through screen1 (y 2).  Holds
   recorder1 (4.5, 13.5), and the guillotine (10.5..12.5, 12.5..20).  Its north wall has an archway closed by
   lowering-fence1 (y 27).
2. **The guillotine.**  stairs2 climb from the south to a step, terrace2 (1.1 m).  From the step, switch1 is
   within reach through window1, a 1 m opening, with gate1 just in front of it.  On top, 5.4 m up, transmitter1
   sends a red beam north to receiver1, over the archway.  gate2, the blade, hangs across that beam (4.4 to 6.6 m).
3. **Tray room** (19.5..23.5, 3.5..8.5), terrace1, 0.9 m, up stairs1 from the courtyard, behind gate3.  Holds
   tray1 (21.5, 5).  gun1 on its south wall faces north, 4.5 m up.  window2 is in its west wall.  No roof.
4. **Outer yard**, ground level: north of the courtyard (y 27..36.4) and on round its east side (x 23.5..33) to
   y 2.  Entered under lowering-fence1, which hangs in the upper part of the archway until switch1 is pressed.  pressure-plate2 (36.6, 9) and pressure-plate3 (36.6, 6) are on a block
   0.3 m high in its south-east corner.
5. **Jammer tower** (19.5..23.5, 23..27).  Its ground floor is open to the outer yard by a north and an east
   doorway, and closed to the courtyard.  floor-blower1 (20.6, 24.1), always on, blows up 6.5 m.  The upper floor,
   terrace5 (6.85 m; the diagram says 6.6), is two solid quarters, north-west and south-east, which touch at one corner.  The other two
   quarters are holes filled by screen2, which lies flat: the south-west hole is over floor-blower1, the
   north-east one is over bare ground.  jammer1 stands on the south-east quarter.  Windows, all grated (*told*), as window2 is: window3 south, window4
   north, window5 east; the west opening holds iron bars (fence5).
6. **Raised walkway**, terrace3 (3.5 m), above the outer yard's north and east sides.  gate4 (x 25.9) and gate5
   (y 28.5) divide it into three parts:
   - west part, x 8..26: edges edge1 and edge2 to the yard, no fence;
   - corner part: pressure-plate1 (37.1, 40.8), and gun2 on the corner wall facing south-west; fenced from the yard;
   - south part, down to y 11: fenced from the yard; stairs3 lead up to terrace4.
7. **Upper landing**, terrace4 (5.7 m), open to the west over edge3 and guarded by gun3, which faces north-west.
   It runs east through a gatehouse closed by lowering-fence2 (x 43).
8. **Bridge**, terrace6 (8 m), up stairs4: sigil1 (58.3, 14.5), the goal, and screen3, a way out to the south.

**Drawn off their true places:** the guns, just inside the walls they hang on (D, 2026-12-24); and terrace5 with its windows, screen2 and jammer1, at x 49.5..53.5, 30 m east of the
tower.  The tooltips give the true places.

**Wiring** (*file*).
- switch1 closes gate1 and gate2 together; both are open at the start (*seen*).  So pressing switch1 drops the
  blade across the beam, and also shuts gate1 in front of the switch.
- receiver1, red, holds lowering-fence1 up while lit.  The fence lowers while receiver1 is dark.  `Charge Duration` 0.5 s.
  **Corrected (*told*, D, 2026-12-25):** while up, it hangs in the upper part of the archway, and the agent and the ghost
  pass under it.  Lowered, it blocks the lower half and leaves the upper half free.  So pressing switch1 closes the way on
  foot; it does not open it.  The file agrees: this fence's base is 2.2 m above the ground, and lowering-fence2's is at
  its floor's level (5.75 m on 5.7 m), so that one does bar the way until it sinks.
- lowering-fence2 lowers while all three pressure plates are pressed.
- gate3, gate4 and gate5 have no controller: only a jammer opens them (*told*, D, 2026-12-24).
- At the start jammer1 is jamming gate3 through window3 (`JammableActor`); gate3 is seen open.
- The guns have no controller; a jammer disarms them (*told*, D, 2026-12-24).  Their settings: gun1 turns 40 degrees each way, fires within 6 m, kills within
  4 m; gun2 75 degrees each way, 7.5 m and 6 m; gun3 -22.5 to 75 degrees, 10 m and 6 m.

**Accessories:** benches, vases, bushes, torches, signs, cables, invisible bars on the outer walls.


## In-game checks

2026-12-24, A, by photo-mode camera.  `ShowDebug CAMERA` gave the camera's position and angles, and points were worked
out from their pixels.  Objects of known place came out within about 4 pixels (some 10 cm).
1. Frame: at the entrance, facing in, the view shows the guillotine straight ahead and the yaw read 171, near 180.
2. All outer walls, both yards, the tower's doorways and holes, and the terraces' outlines: measured from above.
3. Heights: guillotine step 1.1 m; ledge along edge1 3.4 m, parapet behind it 4.2 m; edge2 parapet 4.1 m, merlons
   about 5.5 m; walls under the walkway's fences 4.7 m, fences to 6.7 m.
4. The recorder building is solid; its arch is barred.
5. gate1, gate2 and gate3 are open; gate4, gate5 and lowering-fence2 are closed.  lowering-fence1 was read as closed too;
   it was hanging above the way through (*Wiring*, corrected).
A pressed nothing and moved nothing.

Simplified: corner buttresses under 1.5 m are left out.  Not measured on foot: terrace3's floor (3.5 m), terrace4
(5.7 m) and terrace6 (8 m) are from the file and agree with the pictures.  terrace5 was first taken as 6.6 m, the middle
of its slab; its surface is at 6.85 m (*Limits*).


## Limits

Opened 2026-12-24 by the problem advisor.  The player's own limits are in `doc/talos-object-rules.md`, *Limits*.
**Checked here 2026-12-24**: A read them from the game's console with `getall`, with the agent standing in the courtyard.
Every one agrees with the general table: jump speed 8.66 m/s, gravity 30 m/s2, step 0.60 m, walk 3.19 and sprint 12.75 m/s,
reach up 1.75 m and down 3.00 m, set down 2.00 m, use 4.25 m, eye 0.67 m above the body's middle, body 0.40 m by 1.95 m;
pick up 4.25 m for the tray and 3.00 m for the jammer.  guillotine and cloud-bouncer are in one level file, so this shows
that nothing changes between the two puzzles; it is not a check in a second level.

*setting*: read from the console.

| limit of this level | value | basis |
|---|---|---|
| Floors: terrace1, 2, 3, 4, 6 | 0.9, 1.1, 3.5, 5.7, 8 m | file, agree with pictures; surfaces recalculated from the pieces' sizes (*setting*), within 0.15 m |
| Floor: terrace5 | 6.85 m, **not 6.6 m** | setting: slab 0.49 m thick, centred on 6.60 m; jammer1 rests on it at 6.84 m |
| Top at edge1: ledge, then parapet | 3.4, 4.2 m | seen, by camera |
| Top at edge2: parapet, raised parts | 4.1, about 5.5 m | seen, by camera |
| Tray room: top of west wall; gate3 | 3.4; 0.9 to 3.5 m | seen, by camera |
| Guillotine's top; red beam | 4.1; 5.4 m | seen, by camera; file |
| pressure-plate1, on a block 4.06 m high; pressure-plate2 and 3 | 4.0; 0.3 m | file |
| floor-blower1: stream, speed | 6.5 m, 9 m/s | file |
| Stream: where it holds the agent's feet | about 5.6 m | calculated from cloud-bouncer; needs a readout |
| receiver1's charging delay | 0.5 s | file |
| gun1: height, turn, fires within, kills within | 4.5 m, 40 degrees each way, 6 m, 4 m | file, setting |
| gun2: the same | 9.2 m, 75 degrees each way, 7.5 m, 6 m | file, setting |
| gun3: the same | 9.5 m, -22.5 to 75 degrees, 10 m, 6 m | file, setting |
| Each gun: nearest range (`MinRange`) | 1 m | setting; what it does is not known |
| A gun's kill, from first hit to death | 0.42 s: 5 hits of 20, 0.1 s apart, against a health of 100 | seen, in the game's log, two deaths on 2026-12-24 at 14:08; which gun is not recorded |
| Jammer: height; radius | 1.31 m; 0.40 m | setting (its model and its collision shape agree) |
| Jammer: where its jam leaves | on its tilting head, 0.28 m from the pivot, below 1.31 m; exact height not known | setting; the console does not give the pivot's height.  1 m is still the engine's default |
| Jammer: farthest pick up | 3.00 m | setting |

Close to a limit (*calculated*):
- A vertical jump from a held tray whose holder stands still on the ground lands at most about 3.5 m up (2.05 + 1.45).
  The ledge at edge1 is 3.4 m, and so is the tray room's west wall.
- From the stream to terrace5 is a rise of about 1.25 m (5.6 to 6.85), not 1 m as first written.  A jump raises the feet
  1.25 m and lands at most about 1.45 m up, so only about 0.2 m is to spare, and it rests on the hover height, which is not
  measured.
- pressure-plate1 is about 0.5 m above terrace3; the agent steps up 0.6 m without jumping.
- The north side of the gatehouse's mouth on terrace4 is 6.0 m from gun3 measured flat, 6.3 to 7.1 m in a straight line;
  its kill range is 6 m.  How the game measures it is not known (`problem-analysis.txt`, issue 5).  These distances are from
  the gun's mount.  Its body reaches 1.26 m out from the wall and 0.97 m down, so measured from the body they are shorter,
  about 5.7 m flat and 5.9 to 6.7 m straight from a point 0.5 m out and 0.3 m down.


## Candidate locations

Jammer mode.  19 on floors and 1 in the air; the list, with reasons and jam lines, is
`guillotine-level-locations.txt`.  Numbers can change on a re-run.

What the rules leave out:
- the guns' reach and turning; the lists only say from where each can be jammed;
- floor-blower1 can be jammed too, and no location was added for that;
- where the blower's stream really holds the agent's feet: the 6.5 m is the file's stream length, and cloud-bouncer's
  stream held them lower than the file says;
- how the agent gets from the stream onto terrace5, and the step across its corner;
- dropping through the north-east hole; the locations there are joined to nothing in the report;
- the recess under gun3, south of terrace4, which was not examined.


## Sightline review

A's list (2026-12-24), from `guillotine-level-locations.txt`, with the location numbers of the last run.  D's answer
(2026-12-24, *told*): all 14 items confirmed.  Two flagged jam lines were not on the list and are
unchecked: location18 to gun1 through window3 (0.2 m inside the window's west end, by the measured geometry), and
location12 to gun2 through gate4 while open (0.3 m inside the gate's south end).  The shares are A's estimates, from the
measured heights, of how much of the target a jammer 1 m above the floor sees; D confirmed the lines, not the figures.

From the tower's upper floor (true places in brackets):
1. location8 (22, 23.5), where jammer1 starts, through window3: gate3 and gun1.
2. location8 and location18 (21, 26), through window4: gate4, nearly all of it.
3. location8, location18 and location19 (23, 24), through window5: gate5, only its top, about 30%, above the iron fence.
4. gun2: from location18 through window4, from location8 and location19 through window5.
5. gun3: from location18 and location19 through window5.  location8 does not see it.

From the outer yard, on the ground:

6. location16 (19, 29), over edge2: gate4, about 30%.
7. location7 (20.5, 24), beside floor-blower1, through the tower's north doorway and over edge2: gate4, about half.
8. location16: gun3, about half, close to the top of a fence.

From the raised walkway and the upper landing:

9. location17 (10, 42): gate5, less than 10%, through the opening of gate4.
10. From (17, 38), gun2 only while gate4 is open; from (34, 38), gun3 only while gate5 is open.  The report had both
    lines as clear.  Settled (A, 2026-12-24): the locations script reads a gate's ends to 5 cm, which left a crack of 2 to
    5 cm between the gate and its cross wall, and both lines passed through it.  `guillotine-level-build.py` now runs
    both gates up to their cross walls.  Those clear lines were the only reason for the two places, so the re-run drops
    them (then location18 and location19) and renumbers the last three.  gun2 is still jammed directly from location4,
    and gun3 from location12 and location13.
11. location15 (38, 14): gate4, about 15%; gate5, gun2 and gun3 fully.

From the courtyard:

12. location5 (11.5, 15), location6 (4.5, 13.5) and location10 (21.5, 5): gate3 and gun1.

Rules the review depends on:

13. A jammer cannot jam through an iron fence, or through another gate while that gate is closed.
14. Nobody standing on a floor cuts the red beam, 5.4 m up; only gate2 cuts it.


## Hints for downstream advisors

None recorded; solving has not been considered.


## New objects

- **gun** (class `EditorAutoTurret`): first met in a level file.  A gatling gun on a yellow wall bracket with a red
  aiming line (*seen*).  Tech type `gun`.
- **Horizontal screen** (screen2): an `EditorPlasmaBarrier` turned flat to fill floor holes.  Tech type `screen`; the
  agent passes it empty-handed, up and down (*told*, D, 2026-12-24).
- **Gate in a window** (gate1 with window1): stops reaching, not walking.
