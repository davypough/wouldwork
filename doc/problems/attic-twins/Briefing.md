# attic-twins Briefing

**Puzzle:** B5: The Attic Twins, World B: Coastal Villa, episode Enter the Void (Workshop).
Opened 2026-12-30.  Mapping follows `doc/diagram-advisor.md`.

**Solved in play by D, 2026-12-31,** both goals.  The solution is in `exploration-record.md`, *Solution as played*.

Fact marks: *file* (level file), *seen* (in the game, photo-mode camera with its position readout), *told* (D), *inferred* (A),
*assumed*.  The object names are A's proposals.  Positions are diagram metres (x east, y north), heights are above the attic floor.

**Spoiler warning.**  `2.level` holds signs (QRCodePlaceholder) with the designer's notes.  A has not read them.  A's search for the
puzzle's name printed two short remarks from other level files that mention this puzzle; neither gives away a solution.


## Goal

Two goals: first sigil1, then star1, which is harder (*told*, D, 2026-12-30, "not sure").  Both are there (*seen*).


## Level file

**Source.**  Workshop episode 3542495881 (Enter the Void), level file `2.level`, the same file as garden-paradox.  Entrance screen
"The Attic Twins Entry", ActorID 975, Puzzle Name "B5: The Attic Twins".

**Frame.**  `frame_yaw` 0: the agent enters walking game +X.  Rectangle x -600..3000, y -7000..-4600 cm, so diagram
(x, y) = (game Y/100 + 70, game X/100 + 6).  The floor is at game Z 2254.4 cm.

**Areas** (*file*, checked in the game where the next section says so).
1. **Hall** (7..17, 1..25).  Entered from the south through screen1 (y 1).  Holds connector1 (12.0, 7.5).  transmitter1, red
   (9.6, 1.4), and transmitter2, blue (14.4, 1.4), stand at its south end and face north.  Each is in a cage: two gates, on the north
   side and on the side toward the entrance, and an iron fence on the outer side.  The hall's north mouth (10..14, y 25) leads on to
   lowering-fence1 (y 28).
2. **Sigil room** (10..14, 28..32), behind lowering-fence1.  Holds sigil1 (12.0, 30.0).
3. **Star alcove** (10..14, 32..35), behind lowering-fence2 (y 32).  Holds star1 (12.0, 34.0).  Fenced all round.
4. **East corridor** (17..23, 1..33), cut by gate1 (y 9), gate2 (y 17) and gate3 (y 25) into four parts:
   - south of gate1: switch1 (21.8, 2.2), in a niche of the corner wall, reached from the corridor, and connector2 (21.0, 5.2);
   - gate1 to gate2: receiver1, blue (21.2, 13.0), faces west;
   - gate2 to gate3: receiver2, red (21.2, 21.0), faces west, and connector3 (19.0, 22.5);
   - north of gate3: receiver3, blue (18.5, 31.2), faces south.  Open to the **east bay** (14..17, 25..28), which holds ladder2.
     screen2 (x 16.2, y 28.4 to 32) leads to the **east plate room** (14..16, 28..33) with pressure-plate1 (15.0, 30.0).
5. **West corridor** (1..7, 1..33), the mirror image with the colors swapped, cut by gate4 (y 9), gate5 (y 17) and gate6 (y 25):
   - south of gate4: agent2 (6.2, 5.5);
   - gate4 to gate5: receiver4, red (2.7, 13.0), faces east, and connector4 (5.0, 14.5);
   - gate5 to gate6: receiver5, blue (2.7, 21.0), faces east;
   - north of gate6: receiver6, red (5.5, 31.2), faces south; the **west bay** (7..10, 25..28); and through screen3 (x 7.8) the
     **west plate room** (8..10, 28..33) with pressure-plate2 (8.9, 30.0).

**Differences between the sides,** besides the colors: the west has no ladder and no switch; the east has two connectors, one of
them south of gate1, and the west has one, between gate4 and gate5.

**Windows.**  window1 to window6 are in the hall's side walls, window7 to window14 around the bays, the plate rooms and the sigil room.  All are
taken to be barred: they pass beams and sight, not the agent, reach or objects (*told*, D, 2026-12-30, of the hall's; the others
look the same, *seen*).

**Ladders.**  Each is a one-way crossing with empty hands.
- ladder1 (16.7, 5.0) goes from the hall east into the corridor south of gate1.  It stands on a post in the middle of window1.
- ladder2 (14.2, 25.2) goes from the east bay south-west into the north end of the hall.

**Wiring** (*file*).
- receiver1 to receiver6 open gate1 to gate6, each its own number.  No charging delay is set in the file.
- switch1 works gate7 and gate8 (transmitter2's cage) and gate9 and gate10 (transmitter1's cage), all together.
- lowering-fence1 lowers once pressure-plate1 has been pressed, and stays down.  lowering-fence2 lowers once both plates have been
  pressed at the same moment, and stays down.  *Inferred* from hidden devices far below the puzzle: pressing opens a trapdoor, and a box falls
  onto a button and stays there.  Both confirmed in play (*told*, D, 2026-12-31).


## In-game checks

2026-12-30, A.
1. Frame: the agent just inside the entrance read game (-381, -5794), diagram (12.1, 2.2), and looked north up the hall.
2. gate1 to gate4 and gate7 and gate8 were closed at the start, and so were both lowering fences.  gate7 to gate10 share one controller.
3. The hall's windows are barred.  Each has a wall of logs below it, about 0.8 m high.  Above the top rail, at about 2.7 m, the
   walls are open to the roof timbers.
4. The east bay is open to the corridor's north end; screen2 closes only the plate room.  The west bay is the same (*seen* from above).
5. Each receiver is on the face of a stone block standing against the wall, 1.6 m wide (measured at receiver3, 17.6 to 19.2).
6. ladder1 stands in the hall.  sigil1 and star1 are both there.
A moved nothing in the puzzle; the agent was only turned.


## The two agents

- agent2 is a robot body, "Attic Clone" in the file (*file*, *seen*).
- The player can change control from one agent to the other whenever the two are in line of sight of each other (*told*, D, 2026-12-30).

- That line of sight passes barred windows, iron fences, screens and closed gates (*told*, D, 2026-12-30, "I think": test it the first
  time a plan depends on it).
- The agent left behind keeps its current state (*told*, D, 2026-12-30).  So it goes on holding its object, pressing its plate and
  blocking a beam where it stands (*inferred* from that).


## Candidate locations

None drawn: the puzzle is first tried without them (D, 2026-12-30).  If they are needed, return to `doc/diagram-advisor.md`, Section 6.
Until then a place is named by the object, gate or window beside it.


## Hints for downstream advisors

Noticed by A while mapping, not developed or confirmed.
- Objects do not pass screens, so each plate must be pressed by an agent: star1 needs both agents, one on each plate.
- agent1 comes back from the east corridor only by ladder2, so gate1, gate2 and gate3 must each be open when it passes.
- The west corridor has no way out except into its plate room.  So agent2 seems never to reach the hall, and agent1 collects both goals.


## New objects

- **Second agent** (`TalosCharacter`): control changes between bodies.  tech/ has several agents but no line-of-sight rule for control.
