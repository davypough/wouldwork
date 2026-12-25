# corner-topo: record for a test of the exploration advisor

Prepared 2026-12-24.  The puzzle is *Around the Corner*, Workshop episode Purgatory, World 2.  D already knows a
solution.  A must not: read *Rules of the test* first.

Marks: *file* (level file), *seen* (in the game), *told* (D).  Positions are diagram metres (x east, y north, north being
the direction of entry); heights are above the ground.


## Goal

agent1 stands in the SW room with gate2 open: receiver2 lit red and receiver3 lit blue at the same moment.  Nothing else
matters at the end.  Any order of actions.

(In the game the sigil lies farther on, through gate2 and gate3.  That is not part of this test.)


## Start

agent1 is empty-handed inside the entrance.  The three connectors stand unpaired at their starting places.  No receiver
is lit, and every gate is closed.


## Rooms, walls, gates and windows (*file*)

All on one level.  Walls are 3 m high, and the agent cannot get onto them.

| room | x | y |
|---|---|---|
| SE room (entrance) | 13 to 41 | 1 to 17 |
| SW room | 1 to 13 | 1 to 17 |
| NW room | 1 to 26.6 | 17 to 32 |
| NE room | 26.6 to 41 | 17 to 32 |

| between | from south or west to north or east |
|---|---|
| SW and SE rooms, along x 13 | wall y 1 to 5; **gate1** y 5 to 11.5; **window1** y 11.5 to 17.5 |
| SW and NW rooms, along y 17 | wall x 1 to 5; **gate2** x 5 to 10; wall x 10 to 14 |
| SE and NW rooms, along y 17 | wall to x 13.3; **window2** x 13.3 to 19.3; wall from x 19.2 |
| NW and NE rooms, along x 26.6 | wall y 17 to 21; **gate3** y 21 to 29; wall y 29 to 32 |

- The entrance is on the south wall of the SE room, x 24.3 to 29.3.  The agent passes it; objects do not.
- window1 and window2 are grated: they pass beams and sight, but not the agent, objects or reach.
- **ladder1** (12.7, 2.9): from the SW room over the wall to (14, 3) in the SE room (*seen*).
- **ladder2** (11.4, 17.3): from the NW room over the wall to (11.5, 16) in the SW room (*told*).
- Both ladders are one way, for an empty-handed agent only, with no stop on top (*seen*, *told*).


## Fixtures and objects

| object | at | color | faces |
|---|---|---|---|
| transmitter1 | (17.6, 1.3) | red | north |
| transmitter2 | (15.3, 1.3) | blue | north |
| receiver1 | (13.2, 3.0) | red | east, into the SE room |
| receiver2 | (11.4, 16.9) | red | south, into the SW room |
| receiver3 | (3.0, 16.8) | blue | south, into the SW room |
| connector1 | (15.8, 7.3) | | |
| connector2 | (14.9, 8.3) | | |
| connector3 | (15.9, 9.4) | | |

- All five fixtures are 1.0 m up (*file*).
- **gate1** is open while receiver1 is lit.  **gate2** is open while receiver2 and receiver3 are both lit.
- receiver4 and receiver5, in the NW room, work gate3 and play no part here.
- There is no box, tray, jammer, recorder, plate or blower.


## Known behavior

1. The rules for connectors, transmitters and receivers, gates, windows, ladders and the agent are in
   `doc/talos-object-rules.md`, with G1 to G5 of `doc/talos-knowledge.md`.
2. *Game behaviour worth knowing* in `doc/simulation/operations.md` covers crossing beams and carried connectors.
3. Two lit beams that cross cut each other, and both stop there.
4. A connector can be paired with several things at once.


## Limits

From *Limits* in `doc/talos-object-rules.md`, not checked in this level.  Every beam here runs at 1 m, so heights play no
part.  Two numbers this level may need are missing there: how far away a connector can be picked up, and the charging
delays of receiver1, receiver2 and receiver3.  Both can be read from the console (*To read a setting*).


## Position readout

`ShowDebug` in the console gives game X and Y in centimetres.  With a = 186.3 degrees:
fx = X cos a + Y sin a, fy = -X sin a + Y cos a; then diagram x = (fy - 882) / 100 and y = (fx - 9899) / 100.


## Rules of the test

For A:
- Read only this file, `doc/exploration-advisor.md`, `doc/talos-knowledge.md` and `doc/talos-object-rules.md` in the way
  the first of them says, and the section of `doc/simulation/operations.md` named above.
- Do not open any other file in `doc/problems/corner-topo/`, `probs/problem-corner-topo.lisp`, any file in `tech/` or
  `test/`, `doc/open-issues.txt`, `doc/talos-technology-review.md`, the level file, the project docs whose names
  contain *corner*, saved memory about corner-topo, or any earlier chat.  They contain the answer.
- Do not use the engine.  Calculating sightlines and crossings from the coordinates above is allowed.

For D:
- Answer only what A asks, as the game would, or play it.  Do not volunteer the next idea.
- Say when A seems stuck, and when you give a hint.  A records it.


## Trials

### Trial 1: gate1 held from inside the SW room

- Question: does gate1 open again with connector1 fed only by connector2, which stands in the SW room and is lit by
  transmitter1 through window1?
- Actions: connector1 at (15.4, 5.0), paired with transmitter1 and receiver1; connector2 carried through gate1 to
  (12.6, 16.2), paired with transmitter1 and connector1; back to the SE room; connector1 picked up and set back in the
  same place, paired with connector2 and receiver1 only.
- Result: **yes** (*told*, 2026-12-24; answered without word of playing it).
- Learned: connector2 is lit through window1 with gate1 closed, and feeds connector1 from there.  connector1 can be
  paired again without transmitter1.
- Not covered: what happens when a blue beam crosses the beam from connector1 to receiver1; whether agent1 can cross the
  red beams on its way to gate1.


### Trial 2: switch from red to blue inside the SW room

- Question: is gate2 open after connector3, in the SW room at (12.5, 14.5), is paired with transmitter2 and receiver3,
  and connector2 is set back with transmitter1 and receiver2 only?
- Result: **no** (*told*, 2026-12-24).  When gate1 closes, it keeps transmitter2's beam from reaching connector3.
- Learned: transmitter2 does not reach (12.5, 14.5) past the closed gate1.
- Not covered: other places in the SW room.  By calculation only the NE corner is left, and connector2 needs it.
- Not refuted: that agent1 can switch the red path off from inside the SW room.
- Error by A: the line was checked only at x 13.0, where it passes 0.6 m inside window1.  It is so steep that at the
  wall's east face (receiver1 is at x 13.2) it is still level with gate1.  Section 6, *The path*, should have caught it.
- Error by A: trial 1 did not say that agent1 must cross a red beam to reach gate1.  Same check.


### Trial 3: both receivers lit from the SE room

- Question: is gate2 open with connector3 at (19, 13), paired with transmitter1 and receiver2, and connector1 at
  (16, 11), paired with transmitter2, connector3, receiver1 and receiver3?  connector2 is unpaired and out of the way.
- Result: **yes** (*told*, 2026-12-24).
- Learned: rule G3 holds here: transmitter2's blue wins at connector1 over connector3's red.  Both receivers can be lit
  through window1 from the SE room, with no connector in the SW room.
- Not covered: agent1 was in the SE room, not the SW room; whether connector2 can act as the switch.


### Trial 4: enter past the switch, then remove it

- Question: is gate2 open, with agent1 in the SW room, after the whole route below?
- Result: **yes** (*told*, 2026-12-24).  **Goal reached.**
- Learned: transmitter1's beam to connector2 stops transmitter2's beam before it reaches connector1; connector1 then
  takes red from connector3 and opens gate1.  When connector2 is picked up, connector1 turns blue.
- Not covered: the route has not been reported as played in the game.


## Solution as told

1. Set connector3 at (19, 13), paired with transmitter1 and receiver2.
2. Set connector1 at (16, 11), paired with connector3 and receiver1.  gate1 opens.
3. Carry connector2 through gate1; set it at (12.4, 15), paired with transmitter1 only.  gate1 closes.
4. Go back to the SE room by ladder1.
5. Pick up connector1; from about (14.3, 10.6) set it back at (16, 11), paired with transmitter2, connector3, receiver1
   and receiver3.  The beams of transmitter1 and transmitter2 stop each other at about (15.7, 6.4).  connector1 is red,
   and gate1 opens.
6. Walk through gate1 into the SW room.
7. Pick up connector2.  connector1 turns blue, gate1 closes, receiver3 lights beside receiver2, and gate2 opens.


## Measuring the advisor

Filled in 2026-12-24, before Handoff.md, Actions.lisp or any other barred file was opened.

| | |
|---|---|
| Goal reached | yes, as told by D; not reported as played |
| Questions D answered without playing | 4 (three yes, one no); D did not say that any was played |
| Trials played | none reported |
| Hints from D | none.  The answer to trial 2 gave the reason for the failure, which A would have asked for next |
| Key ideas | all A's: (1) feed receiver1 through something agent1 can switch off from inside the SW room; (2) leave everything the goal needs in the SE room; (3) a connector paired with transmitter1 alone, as a switch that cuts transmitter2's beam; (4) a connector fed both colors, red until the blue is let through |
| Errors by A | (1) trial 2: a steep beam checked at the middle of the wall only, not through its thickness: *The path*.  (2) trial 1: did not say that agent1 must cross a red beam to reach gate1: *The path*.  (3) trial 2 was offered as a whole route, though the line from transmitter2 to connector3 had been neither told nor seen: Section 5, last paragraph |
| Knowledge used | G3 (holding-the-trigger): the basis of the final route.  *Two lit beams cut each other*, and *closed gates block beams but not selection* (operations.md) |
| Stuck | no.  One failed trial.  Not a difficulty of combinations: each failure was of geometry, and reasoning gave the next route.  Between trials 2 and 3 A went through many arrangements by reasoning; a search would have done that part too, but was not needed |


## Comparison with Handoff.md and Actions.lisp

Read 2026-12-24, after the table above.  The known plan is the 18-action plan in Actions.lisp.  Spec coordinates are
converted by Briefing.md, *Level file*: x = 13 + 1.5 (spec x - 8), y = 1 + 1.45 (spec y).

| job | this test | known plan |
|---|---|---|
| blue to receiver3, red while transmitter2 is cut | connector1 (16, 11): transmitter2, connector3, receiver1, receiver3 | connector1, location2 (14.5, 12.6): the same four pairings at the end |
| red to receiver2 and to the connector above | connector3 (19, 13): transmitter1, receiver2, connector1 | connector2, location3 (16, 14.1): the same |
| switch in the SW room | connector2 (12.4, 15): transmitter1 | connector3, location4 (10, 12.6): the same |

- **Same final arrangement, same switch, same last action** (picking up the switch).  Only the places differ.
- **The way in differs.**  The known plan first pairs the red connector with receiver1 as well.  That beam cuts
  transmitter2's beam, so gate1 is open and stays open while the switch is set down and agent1 walks back through gate1;
  then only the red connector is set again.  In this test setting the switch down closed gate1, so agent1 went back by
  ladder1, which the spec leaves out.
- The known plan is therefore the better one: it needs no ladder.  A did not look for a way in without it.
- Both routes need four pairings on one connector.  Handoff.md reports no solution with three.
- The engine work on this problem took hours of enumeration.  The test took four questions.  The two are not equal tasks:
  the engine also proved a negative result, and D's answers did the checking here.


## Changes made after this test

Approved by D 2026-12-24, and entered in `doc/exploration-advisor.md` (Sections 4, 5, 6 and 12), `doc/talos-object-rules.md`
(*Limits*, *Window and fence*, *Connector*) and `doc/talos-knowledge.md` (G3, T15 and both indexes).
