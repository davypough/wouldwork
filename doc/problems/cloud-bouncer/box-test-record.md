# cloud-bouncer boxes: record for a test of the exploration advisor

Prepared 2026-12-23.  A separate small problem, posed to test `doc/exploration-advisor.md`.  D already knows a
solution.  A must not: read *Rules of the test* first.

Marks: *file* (level file), *seen* (in the game), *told* (D).  Positions are diagram metres (x east, y north);
heights are above the ground.


## Goal

agent1 has both boxes down on the ground, free to use.  Any order, any number of recordings.


## Start

agent1 is empty-handed at recorder1, with nothing recorded.  tray1 lies on the ground nearby.  box1 and box2 are on
their pedestals.  Both beams are lit, gate1 is closed, and floor-blower1 is blowing.


## Places

| name | at | height | what is there |
|---|---|---|---|
| location2 | (21, 7) | ground | pedestal3, top 4.7 m, with box2 on it |
| location3 | (7, 7) | ground | pedestal2, top 6.85 m, with box1 on it |
| location4 | (14, 20) | ground | around floor-blower1, whose top is 2 m up |
| location5 | (14, 18.5) | ground | recorder1; tray1 beside it |
| location8 | (14, 22) | ground | under the blue beam |
| location9 | (13, 23.5) | ground | foot of edge1, clear of the blue beam |
| location10 | (14, 24.5) | 2.6 m | terrace1, just above edge1 (moved from (14, 25.5), 2026-12-24) |
| location11 | (14, 28) | 5.5 m | terrace2, at its south edge |
| location12 | (14, 32) | 5.5 m | terrace2, in front of gate1 |
| location14 | (14, 20) | 4.7 m | in the stream above floor-blower1 |

- The courtyard is open ground from x 2 to 26 and y 6 to 28.
- pedestal2 and pedestal3 are solid, 4.1 by 2.1 m, against the south building (*file*, *seen*).
- Stairs lead from the ground to terrace1 on its west and east sides.
- edge1 is the 2.6 m face from the ground to terrace1.  edge2 is the 2.9 m face from terrace1 to terrace2.


## Objects and wiring

- **recorder1**, **tray1**, **box1**, **box2**.  There is no connector and no jammer.
- **Blue beam:** transmitter2 (14, 23.7) to receiver2 (14, 20.9), 1.2 m up.
- **floor-blower1:** blows upward while receiver2 is lit.  It cannot be moved.
- The red beam and gate1 play no part in this problem.


## Known behavior

1. A body at location8 cuts the blue beam, and floor-blower1 stops at once.  It restarts about 4 s after the beam
   returns (*told*).
2. The stream holds an agent's feet at 4.7 m (*seen*).
3. The agent enters the stream by jumping from terrace1, or onto floor-blower1's top, and can jump off (*told*).
4. The agent jumps up onto something at most 1 m higher.  A jump in place raises it 1.25 m (*seen*).
5. A box is 1.05 m high.  A held tray's top is 2.05 m above its holder's feet (*seen*).
6. The agent drops down any edge freely (*told*).
7. The agent has a slow walk and a fast run, about 7 to 8 m/s (*told*).
8. All the usual recorder rules hold: `tech/Recorder-ghost operations in the Talos Principle.txt`.


## Rules of the test

For A:
- Read only `doc/exploration-advisor.md`, what it points to in `doc/talos-knowledge.md` and
  `doc/talos-object-rules.md`, the recorder text, and this file.
- Do not open any other file in `doc/problems/cloud-bouncer/`, any other file in `tech/`, `doc/open-issues.txt`,
  `doc/talos-technology-review.md`, the level file, or any earlier chat.  They contain the answer.
- Do not use the engine.

For D:
- Answer only what A asks, as the game would.  Do not volunteer the next idea.
- Say when A seems stuck, and when you give a hint.  A records it.

At the end A fills in the table of the advisor's Section 11 here.  Then D and A compare the result with
`problem-analysis.txt`, and transfer the `tech/` rules dated 2026-12-22 that were held back for this test.


## Trials

**Trial 1: a tray hung in the air.**  Proposed 2026-12-23; answered by D without playing.
- *Question:* if a pause is set while the recording agent is in mid-jump, does the ghost hang there in playback,
  with its tray still able to hold agent1?
- *Result:* no.  Pause is disabled during a jump (*told*).
- *Belief changed:* A had extended recorder rule 7 (a pause suspends a ghost object in motion) to the agent's own
  jump.  That is wrong.
- *Not covered:* whether agent1 can jump off the ghost's tray while the ghost is in flight, with no pause.

**Trial 2: take box2 in mid-jump.**  Proposed 2026-12-23; answered by D without playing.
- *Question:* standing on the ghost's tray beside pedestal3, can agent1 jump and take box2 off the pedestal in
  mid-jump?
- *Result:* no.  The agent cannot pick up an object during a jump (*told*).
- *Belief changed:* the agent's own jump adds nothing to its reach.  A first wrote that the agent must therefore be
  standing high enough to take a box; D corrected this under trial 3.
- *Not covered:* how high above its feet a standing agent can pick up in the game (about 1.5 m is *engine*).
- *Terms, from D:* distinguish a **jump in place**, a **horizontal jump** (covers distance) and a **vertical jump**
  (to a higher or lower level).

**Trial 3: two horizontal jumps, one on top of the other.**  Proposed 2026-12-23; answered by D without playing.
- *Question:* while the ghost is in the air on its horizontal jump out of the stream toward pedestal3, can agent1
  make its own horizontal jump off the ghost's tray?
- *Result:* the trial fails, because the distance from the stream to the pedestal is too great (*told*).
- *Belief changed:* A had assumed a jump out of the stream goes at running speed, 7.5 m/s, which was not measured.
- *Not covered:* the question itself.  D does not know whether agent1 can jump off the tray during the ghost's jump.
- *Correction from D, counted as a hint:* the ghost under agent1 can jump in place, which raises agent1, still
  standing on the tray, for a moment to within reach of the box.

**Trial 4: the ghost jumps, agent1 takes box2.**  Proposed 2026-12-23; answered by D without playing.
- *Question:* with the ghost jumping in place beside pedestal3, can agent1, standing on its tray, take box2?
- *Result:* yes (*told*).  **Gain: box2 is on the ground, free to use.**
- *Belief changed:* a standing agent can take a box whose base is 1.40 m above its feet (calculated: 4.70 - 2.05 -
  1.25), from the ghost's tray beside the pedestal's north face, while the tray is moving up and down.
- *Not covered:* any higher reach.  The limit of about 1.5 m is still *engine*.
- *Key idea:* D's, from the hint under trial 3.

**Trial 5: the same lift with a box at each level.**  Proposed 2026-12-23; answered by D without playing.
- *Question:* with the ghost jumping in place on its own box2 beside pedestal2, can agent1, standing on the real box2
  on the ghost's tray, take box1?
- *Result:* yes (*told*).  **Gain: box1 is on the ground.  Goal reached.**
- *Belief changed:* a standing agent can take a box whose base is 1.45 m above its feet (calculated: 6.85 - 5.40).
- *Not covered:* the exact upper limit of the reach.  Nothing was played, so the timing is untested here.


## Solution, as told

1. Recording 1: the ghost holds tray1 at location9 while agent1 steps onto it from terrace1, carries agent1 to the
   north face of pedestal3, and jumps in place.  agent1, standing on the tray, takes box2 and gets down with it.
2. Recording 2: the ghost sets its box2 at the north face of pedestal2, returns to location9 with tray1, and pauses.
   agent1 sets the real box2 on the tray from terrace1 and stands on it.  The ghost carries both to pedestal2, jumps
   up onto its box2, and jumps in place.  agent1 takes box1 and gets down with it.


## Measuring the advisor

Filled in by A before opening `problem-analysis.txt`.

| | |
|---|---|
| Goal reached | yes, on paper: every step told by D, none played |
| Questions D answered without playing | 5 (three no, two yes) |
| Trials played | 0 |
| Key ideas | Board the ghost's tray from terrace1 and ride to the pedestal: A, from T8.  The ghost jumps in place under a standing agent1: D (hint under trial 3).  One box2 under the ghost and one under agent1: A, in trial 2 |
| Errors by A | Trial 1: rule 7 stretched from objects to the agent's own jump (Section 6, each action against the rules; flagged there as a belief).  Trial 2: "must be standing high enough", wider than the answer it came from (E3; no check in Section 6).  Trial 3: jump speed out of the stream never measured (Section 6, distances; flagged as unmeasured, but the whole trial rested on it) |
| Knowledge used | T8; recorder rule 18 (each object counts twice); the heights in G6 and G7; the 1.5 m pick-up reach (*engine*) |
| Stuck | Not declared.  Trials 1 to 3 brought no gain, so Section 9 was due when D's hint came.  A search would not have helped unless its model let the ghost's jump raise what it holds |


## Comparison with problem-analysis.txt

- *Same solution.*  The analysis gives box2 from the tray, and box1 from box2 on the tray with the ghost on a ghost
  box, the ghost jumping in place each time.  It also says that box1 needs both copies of box2 (S4).
- *Reach.*  The analysis has D telling a grab up to 2.75 m above the level agent1 stood on.  Less the 1.25 m jump,
  that is the 1.5 m that A had only as *engine*.  Here box2 needed 2.65 m and box1 2.70 m.
- *Difference.*  The analysis had the ghost's jump as a told fact.  Here A had to find it and did not: D's hint
  supplied it.
