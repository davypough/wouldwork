# corner-topo: exploration record, second half

Opened 2026-12-24.  The puzzle is *Around the Corner*, Workshop episode Purgatory, World 2.  The first half, with the SE
and SW rooms, its four trials and its solution, is in `exploration-test-record.md`.  The engine's records in this folder
cover the first half only.

Marks: *file* (level file), *seen* (in the game), *told* (D), *inferred* or *calculated* (A).  Positions are diagram
metres (x east, y north); heights are above the ground.


## Goal

agent1 collects the sigil, tetromino 586, in the NE room at about (35, 25).


## Start of this half (*told*; the route has not been reported as played)

- agent1 is in the SW room at about (11.4, 14.3), holding connector2, last paired with transmitter1 only.
- connector3 at (19, 13), in the SE room, is paired with transmitter1, receiver2 and connector1.  It is red.
- connector1 at (16, 11), in the SE room, is paired with transmitter2, connector3, receiver1 and receiver3.  It is blue.
- receiver2 is lit red and receiver3 blue, so gate2 is open.  receiver1 needs red and gets blue, so gate1 is closed.
- receiver4 and receiver5 are dark, so gate3 is closed.


## What this half adds (*file* unless marked)

| item | at | notes |
|---|---|---|
| NW room | x 1 to 26.6, y 17 to 32 | entered from the SW room through gate2 (y 17, x 5 to 10) |
| NE room | x 26.6 to 41, y 17 to 32 | entered from the NW room through gate3 (x 26.6, y 21 to 29) |
| receiver4 | (25.9, 19.0), 1.0 m up | red, faces west into the NW room |
| receiver5 | (25.9, 30.4), 1.0 m up | blue, faces west into the NW room |
| gate3 | | open while receiver4 and receiver5 are both lit |
| window2 | y 17, x 13.3 to 19.3 | grated, between the SE and NW rooms: passes beams and sight only |
| ladder2 | (11.4, 17.3) | one way, NW room to SW room, empty-handed only (*told*) |
| ladder1 | (12.7, 2.9) | one way, SW room to SE room, empty-handed only (*seen*) |
| lowering fence | y 17, x 33 to 37 | between the NE and SE rooms; it lowers when the sigil is taken |

There are only two transmitters and three connectors.  There is no box, tray, jammer, recorder, plate or blower.


## Limits

From *Limits* in `doc/talos-object-rules.md`, not checked in this level.
- The heights of receiver4 and receiver5 are 1.0 m, read from `corner-topo-level.drawio` (*file*).  So every beam of
  this half runs level at 1 m too, and heights play no part.
- Setting a connector down: 2.00 m at most (*setting*).
- Missing: how far away a connector can be picked up; the receivers' charging delays.  Trial 1 needs neither.
- Missing: how wide a connector is where it blocks a beam.  Trial 1 passes a beam 0.66 m from connector1's centre.


## Known behavior

As in `exploration-test-record.md`, with the rules in `doc/talos-object-rules.md` and G1 to G5 of `doc/talos-knowledge.md`.


## Not known

- Whether D knew a solution of this half beforehand (asked 2026-12-24, not answered).


## Trials

### Trial 1: one red connector for receiver2 and receiver4

- Question: are receiver2, receiver3 and receiver4 all lit with connector3 at (14.2, 16.3), paired with transmitter1,
  receiver2 and receiver4, and connector1 at (14.5, 12), paired with transmitter2, connector3, receiver1 and receiver3?
  connector2 is unpaired at (12.4, 15).
- Calculated: the beam to receiver4 leaves window2 0.1 to 0.2 m north of the wall's north face, at the window's east end;
  the beam to receiver2 comes in about 10 degrees off the wall.  No live beams cross, except between the two connectors.
- Result: **stopped at step 3** (*seen*, D, 2026-12-24).  With connector3 in hand at about (14.2, 16.3), agent1 cannot
  see receiver4 through window2, so it cannot select it.
- Learned: the calculated 0.15 m past the east end of window2 is not there.  The level file's reading of that wall end, or
  of receiver4's place, is off by at least that much, or agent1 stood a little off the spot.
- Not covered: other places in the SE room; the beams to receiver2 and receiver3, which were not reached.
- Error by A: a line with 0.15 m of margin was built into a four-step trial, when a look from the spot would have tested it.


### Trial 2: receiver4 from anywhere in the SE room

- Question: can agent1 see receiver4 through window2 from any place in the SE room?
- Calculated: the best place is the NW corner of the room.  From (13.7, 16.4) the line clears the wall's north face by
  about 0.27 m, against 0.15 m in trial 1.
- Result: **no** (*seen*, D, 2026-12-24).
- Learned: no connector in the SE room can be paired with receiver4 from that room.  With gate2 open, connector1 and
  connector3 must both stay outside the NW room, so only connector2 can be brought in.  It has to be the red one.
- Dropped: connector3 lighting receiver2 and receiver4 together; connector2 as the blue one, fed through gate2.
- Not covered: receiver4 from the SW room's NE corner, through both windows (*file*, near the wall ends).


### The route after trial 2 (*inferred*)

gate2 need not stay open once agent1 is in the NW room.  So connector3 can light receiver2 red for the way in, and
receiver5 blue afterwards:
1. connector3, in the SE room, is paired with transmitter1, receiver2, connector1 and receiver5.  Fed by transmitter1 it
   is red (rule G3), and receiver2 lights.
2. connector2, in the NW room, is paired with transmitter1, transmitter2 and receiver4.  transmitter2's beam to it and
   transmitter1's beam to connector3 stop each other.  connector2 stays red and lights receiver4.
3. connector3 has lost its red, takes blue from connector1, and lights receiver5.  gate2 closes and gate3 opens.

Calculated places: connector1 (14.6, 11.9); connector3 (15, 14.9); connector2 as the switch (12.4, 15), then in the NW room
(18.6, 18.3).  Crossings: switch at (14.8, 8.6); transmitter2 to connector2 with transmitter1 to connector3 at (16.5, 7.3).
Every beam passes wall ends by 0.6 m or more, and other connectors' centres by about 0.95 m or more.


### Trial 3: the new places in the SE room

- Question: is gate2 open with connector3 at (15, 14.9), paired with transmitter1, receiver2, connector1 and receiver5,
  and connector1 at (14.6, 11.9), paired with transmitter2, connector3, receiver1 and receiver3?  connector2 is unpaired.
- Result: **yes** (D, 2026-12-24).
- Learned: receiver5 can be selected from (15, 14.9), and connector3's red beam to it does not disturb the first half's
  arrangement.  receiver2 and receiver3 are both lit from the new places.
- Not covered: the switch in the SW room with these places; connector3's change of color.


### Trial 4: the way in, and the change of color

- Question: does gate3 open after the route below?
- Actions: (1) connector1 set back at (14.6, 11.9) from the gate1 side, paired with connector3 and receiver1 only; (2)
  through gate1; (3) connector2 set at (12.4, 15), paired with transmitter1 only; (4) ladder1; (5) connector1 set back in
  the same place from about (13.6, 10.4), paired with transmitter2, connector3, receiver1 and receiver3; (6) through
  gate1; (7) connector2 picked up; (8) through gate2; (9) connector2 set at (18.6, 18.3), paired with transmitter1,
  transmitter2 and receiver4.
- Sources: 1 to 7 told in the first half, with other places; the sightlines of 9 *file*; the change of color by G3 and
  the switch of the first half.
- Result: **yes** (D, 2026-12-24).  gate3 is open with agent1 in the NW room.
- Learned: a connector paired with two transmitters of different colors keeps one color while the other's beam to it is
  cut on the way.  A connector that loses its transmitter's color takes the color passed on by another connector.
- Afterwards agent1 walked through gate3 and collected the sigil in the game (D, 2026-12-24).  **Goal reached.**


## Solution, from the entrance to the sigil

Both halves together, with the places of the second half from the start.  Played in the game from trial 1 on, ending
with the sigil (D, 2026-12-24).  Steps 1 and 2 are calculated, not played: they give connector3 its final place at once,
instead of moving it later, and connector2 a place to wait.

In the SE room:
1. Set connector3 at (15, 14.9), paired with transmitter1, receiver2, connector1 and receiver5.  It is red, and receiver2 lights.
2. Leave connector2 unpaired at (13.5, 9.5), just east of gate1: by calculation 0.7 m clear of the beam from connector1
   to receiver1, so agent1 need not cross that beam in step 4.
3. Set connector1 at (14.6, 11.9), from the gate1 side, paired with connector3 and receiver1.  gate1 opens.

The switch:
4. Carry connector2 through gate1.  Set it at (12.4, 15), paired with transmitter1 only.  gate1 closes.
5. Go back to the SE room by ladder1.
6. Pick up connector1.  From about (13.6, 10.4) set it back at (14.6, 11.9), paired with transmitter2, connector3,
   receiver1 and receiver3.  The beams of the two transmitters stop each other at about (14.8, 8.6); connector1 is red,
   and gate1 opens.
7. Walk through gate1.
8. Pick up connector2.  connector1 turns blue and lights receiver3; gate1 closes and gate2 opens.

In the NW room:
9. Walk through gate2, between the beams to receiver2 and receiver3.
10. From about (18.6, 18.3) select transmitter1, transmitter2 and receiver4.
11. From about (19.6, 19.6) set connector2 down at (18.6, 18.3).
12. transmitter2's beam to connector2 and transmitter1's beam to connector3 stop each other at about (16.5, 7.3).
    connector2 stays red and lights receiver4.
13. connector3 turns blue, fed by connector1, and lights receiver5.  receiver2 goes dark and gate2 closes; gate3 opens.
14. Walk through gate3 to the sigil at (35, 25).


## Measuring the advisor

| | |
|---|---|
| Goal reached | yes: sigil collected in the game (D, 2026-12-24) |
| Questions D answered | 4: two no (trials 1 and 2), two yes (trials 3 and 4).  D did not say which were played before answering; the sigil was collected in the game |
| Trials that failed | 2 of 4, both on the same sightline |
| Hints from D | none |
| Key ideas | all A's: (1) gate2 need not stay open once agent1 is in the NW room; (2) only one connector can be brought in, and it must be the red one; (3) connector3 does two jobs in turn, red to receiver2 and then blue to receiver5; (4) connector2's pairing with transmitter2, which gives it no light, cuts connector3's red |
| Errors by A | trial 1 put a line with 0.15 m of margin into a four-step trial, when a look from the spot would have tested it.  Section 6, *Heights, distances and times*, asks for the margin to be compared with the measuring error |
| Knowledge used | G3 and T15 (first half, holding-the-trigger); *two lit beams that cross both stop* (corner-topo) |
| Stuck | no.  Not a difficulty of combinations: trials 1 and 2 left one way to divide the colors.  A program chose the places with the widest margins, from the level file; no search engine was used |


## Changes made after this half

Approved by D 2026-12-24, and entered in `Handoff.md`, `Briefing.md`, `doc/talos-knowledge.md` (G4, T15, T16, T17 and the
indexes), `doc/talos-object-rules.md` (*Connector*) and `doc/exploration-advisor.md` (Sections 4, 6 and 12).
