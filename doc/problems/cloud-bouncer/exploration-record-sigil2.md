# cloud-bouncer sigil2: exploration record

**Solved by D in the game, 2026-12-23** (*Solution*, near the end).  Opened the same day for
`doc/exploration-advisor.md`.  The places, objects, wiring and known behavior are in `exploration-record.md`; only what
is new or special to sigil2 is here.  When it was opened, neither D nor A knew a solution.

Marks: *file*, *seen*, *told* (D), *inferred* (A).  Heights are above the ground.


## Goal

agent1 collects sigil2, on terrace3 above gate1.  Any number of recordings.


## Where things stand

- terrace3's floor is at 11.4 m, to about 0.3 m (*seen*).  Its front is the gatehouse face at y 33, 5.9 m above
  terrace2, with battlements along the top (*seen*).
- sigil2 is at (14.1, 33.9), 12.3 m up by the file; it looks about 1 m higher in the game (*seen*).
- agent1, tray1, box1 and box2 are all on the ground (*told*, 2026-12-23).


## First obstacle

agent1's feet must reach about 10.4 m at the gatehouse face: 1 m, the highest vertical jump, below terrace3's floor.
The battlements have no sill to add (trial 1).


## Heights available on terrace2 (*inferred* from readings)

A box is 1.00 m high, not 1.05 m (2026-12-23).  The old reading compared a box with ground 5 cm lower than the ground it
stood on.  The stack at location9 gives (4.06 - 2.05) / 2 = 1.00 m, and recorder1's ground level gives the same.

The ghost holds its tray, standing on 0 to 2 ghost boxes; agent1 stands on 0 to 2 real boxes on the tray.
agent1's feet are at 5.51 + 2.05 + 1.00 for each box, ghost or real:

| boxes in all | feet | with the ghost's jump in place (+1.25) | rise from standing to terrace3 (11.4 m) |
|---|---|---|---|
| 2 | 9.57 m | 10.82 m | 1.83 m |
| 3 | 10.57 m | 11.82 m | 0.83 m |


## How many boxes can be on terrace2 (*inferred*)

At most two, it seems, both real:
- Each recording starts at recorder1, on the ground, and the ghost must climb to terrace2 within it.
- Every climb known so far takes both boxes: two stacked on terrace1, or two under it in the stream.
- So both boxes start the recording below, and both ghost boxes stay below when the ghost has climbed.
This falls if the ghost can climb with one box or none, or can pull a box up after it.


## Not known

- Whether a vertical jump can rise between 1.43 m (yes) and 1.88 m (no).
- How trial 10 failed: whether agent1's feet rose as high as the opening's floor.
- What lowering-fence1 does as it works.


## location10, moved

location10 is now about (14, 24.5), on terrace1 at its south edge, just above edge1 (D, 2026-12-24; the coordinates are
A's).  It was at (14, 25.5), the middle of terrace1.  During the session the new place was called location15.
Two boxes stacked there have their top at 4.63 m.


## Route set aside after trial 13 (*inferred* unless marked)

1. As in trial 7 (played): both boxes stacked at location10; the ghost at location9 with its tray; agent1 loads both
   real boxes, jumps onto them, and the ghost climbs to terrace2 with the load.
2. The ghost puts its tray down.  agent1 and the real boxes drop to terrace2.
3. The ghost takes its upper box from location10 (*told*, trial 12) and sets it at location12, below the opening.
4. The ghost takes its tray again and stands on terrace2's floor.  agent1, standing on one real box, sets the other on
   the tray and climbs onto the tray.  From there it takes the first box up and sets it on the second.
5. The ghost jumps in place; agent1 jumps from the tray onto the two boxes.  **Least certain.**
6. The ghost steps up onto its box at location12.  agent1's feet are at 10.56 m, with everything still.
7. agent1 aims at leisure and jumps to terrace3, a rise of about 0.84 m.


## How high a vertical jump lands (settled 2026-12-23)

- agent1 on two real boxes on the ghost's tray, ghost at location9: Z 505.94 cm (*seen*), so 4.06 m above the ground,
  which fits a held tray of 2.05 m and boxes of 1.00 m.
- agent1 jumps there from terrace1's floor, 2.63 m (*told*, *seen*): a rise of 1.43 m.  So a vertical jump lands higher
  than the 1.25 m a jump in place raises the feet, and than the 1 m of `exploration-record.md`, item 11.
- 2.0 m, from terrace1's floor to two boxes on it, is too much (*told*, trial 3).
- At the gatehouse face, by the measured stack: agent1's feet at 9.57 m, and 10.82 m at the top of the ghost's jump.


## Trials

**Trial 1: look at the battlements.**  Proposed and answered 2026-12-23.
- *Question:* is there an opening in the battlements, wide enough for agent1, that goes down to terrace3's floor?
- *Result:* yes (*told*).
- *Belief changed:* the unmeasured battlements are no obstacle.  agent1's feet need about 10.4 m.
- *Not covered:* terrace3's floor height, still known only to about 0.3 m.

**Trial 2: a jump on top of a jump.**  Proposed and answered 2026-12-23.
- *Question:* when the ghost jumps in place beside pedestal3, can agent1, standing on box2 on its tray, jump from there
  onto pedestal3?
- *Result:* yes (*told*; whether played was not said).
- *Belief changed:* agent1's vertical jump adds to the ghost's jump in place.  Two boxes are therefore enough at the
  gatehouse face: 9.65 m standing, 10.90 m at the top of the ghost's jump, 11.4 m to land on.
- *Not covered:* the same jump from two boxes on the tray; the 0.5 m agent1 must add there, against 0.35 m here.

**Trial 3: climb to terrace2 with the tray.**  Proposed and answered in part 2026-12-23.
- *Question:* can agent1, alone and holding tray1, get up to terrace2 with the help of the two boxes?
- *Result:* not by way of the stack from terrace1: the agent cannot get onto a stack of two boxes from there (*told*).
- *Belief changed:* `exploration-record.md`, item 13 (terrace2 from two stacked boxes on terrace1) holds only for an
  agent already on the stack.  How it gets there is not told.
- *Not covered:* reaching the stack from somewhere higher; the stream, riding on both boxes with the tray in hand.

**Trial 4: from the stream onto the stack.**  Proposed and answered 2026-12-23.
- *Question:* can agent1, holding tray1, jump from the stream onto the two stacked boxes on terrace1?
- *Result:* not with the stack in the middle of terrace1 (14, 25.5).  Yes with it farther south, just above edge1, and
  from there on to location11 (*told*).
- *Belief changed:* A's estimate of 5.5 to 6.2 m for a level jump out of the stream is too long: 5 m is already too
  far.  The gap to a stack at location10 is about 4 m.
- *Key idea:* the stream to the stack, A; the place that works, D.
- *Not covered:* the climb with a loaded tray.

**Trial 5: the whole route to sigil2.**  Proposed 2026-12-23; to be played.
- *Question:* can the ghost make the climb from the stream to location10 to location11 with agent1 and both real boxes
  on its tray?
- *Result:* yes (*told*).  A load on a held tray does not change the jumping of the ghost or of agent1, in general.
- *Error by A:* the question was already settled by trial 4, but for the load, and did not say that the stack at
  location10 is the two ghost boxes.
- *Not covered:* the last jump, from two boxes on the tray to terrace3.

**Trial 6: measure terrace1.**  Played by D, 2026-12-23.
- *Question:* is terrace1's floor about 2.9 m high, not 2.6 m?
- *Result:* no.  Z reads 99.78 cm on the ground and 362.78 cm on terrace1's floor: 2.63 m (*seen*).
- *Belief changed:* A suspected terrace1's height, because no readout was on record for it.  It was right.
- *Not covered:* the height of two boxes on the ghost's tray; how high a vertical jump can land.

**Trial 7: play the route to sigil2.**  Played by D, 2026-12-23.
- *Question:* does agent1 reach terrace3?
- *Result:* not yet.  The route works as far as the gatehouse face, with the full load (*seen*).  The last jump, through
  the opening, misses by a little each time, and agent1 falls to terrace2 and must start over (*told*).
- *Belief changed:* the difficulty of the last step is aim during the jump.  It looks possible, but needs excessive
  precision.
- *D's intuition:* there may be another way through the battlements, since this looks like the only approach.
- *Not covered:* whether agent1 must stand on terrace3 at all to collect sigil2.

**Trial 8: reach through the battlements.**  Proposed and answered 2026-12-23.
- *Question:* can agent1 collect a sigil from a short distance, as it picks up a box, without touching it?
- *Result:* no.  The agent must walk or run over a sigil, that is, go to its place (*told*).
- *Belief changed:* agent1 has to get onto terrace3.
- *Not covered:* getting there from a higher standing position, which D asks for.

**Trial 9: one box to terrace2.**  Proposed and answered 2026-12-23.
- *Question:* can agent1 get from terrace1 to terrace2 by jumping from a single box?
- *Result:* no, it is too high (*told*): a rise of 1.88 m.
- *Belief changed:* the limit of a vertical jump lies between 1.43 and 1.88 m.  The ghost needs both boxes to climb.
- *Not covered:* rises between those two.

**Idea from D: the ghost pulls its upper box up from location10 to terrace2.**  2026-12-23, worked out on paper only.
- The ghost's hands are full: to take the box it must put its tray down, and what the tray carries falls to terrace2.
- Reloading there, agent1 gets only one real box under itself: the top of two boxes on the tray is 2.0 m above the tray.
  One ghost box and one real box give 9.56 m, the height we have now (*inferred*).
- If the ghost pulls the box up first and then goes back for the load, it has only one box left to climb with (trial 9).
- So the idea gains height only with a new way to load two boxes and agent1 on terrace2.

**Trial 10: aim first, then jump.**  Answered 2026-12-23.
- *Question:* lined up at pause 2, touching the face below the opening, does agent1 get through the opening?
- *Result:* no (*told*).  Whether it was played, and how it failed, was not said.
- *Belief changed:* D turns from the gatehouse face to a jump from the stream.

**Idea from D: both boxes in the stream under the ghost.**  2026-12-23.
- Before recording, both boxes are put in the stream.  The ghost takes tray1 to location8, which stops floor-blower1,
  and pauses.  It then runs to terrace1 and jumps onto the two boxes before the blower restarts, rises, and jumps to
  terrace2.
- Heights (*inferred*): the two boxes on the stopped blower have their top at 4.0 m, 1.37 m above terrace1, within the
  1.43 m known to work.
- agent1's part, proposed by A: at the pause, move the two real boxes from the blower onto the ghost's tray and jump
  onto them from terrace1 (4.06 m, a rise of 1.43 m).  In the stream agent1's feet are then at about 11.8 m, 0.4 m
  above terrace3's floor.  terrace3's front is 13 m away.

**Trial 11: does agent1 keep the ghost's speed?**  Proposed and answered 2026-12-23.
- *Question:* when agent1 jumps straight up from the tray of a running ghost, does it keep moving along with the ghost?
- *Result:* no.  The ghost runs out from under agent1, which falls (*told*).
- *Belief changed:* the leap from the ghost's flight to terrace3 falls short, by about 0.4 to 2.5 m (*inferred*).
- *Not covered:* another use for the 11.8 m reached in the stream.


## Stuck, 2026-12-23: what the dead end rests on

Trials 8 to 11 brought no gain.  Weakest belief first:
1. *Two boxes cannot be reloaded under agent1 on terrace2* (A, on paper, against D's idea of pulling a ghost box up).
   This takes the tray to be still.  If agent1, on the tray beside the two stacked boxes, jumps at the top of a ghost's
   jump, the tray falls while agent1 rises: after 0.4 s agent1 has gained about 2 m on the tray, enough to land on the
   stack.  So the objection does not stand as written.
2. *The ghost cannot get a third box to terrace2.*  Never tried: whether the upper box at location10 can be taken from
   terrace2.
3. *terrace3's floor is at 11.4 m.*  Never read with the readout.
4. *A vertical jump cannot rise 1.83 m.*  Known only to lie between 1.43 and 1.88 m.

Route if 1 and 2 give way: the ghost climbs loaded as in trial 7 and puts its tray down; it pulls its upper box up and
sets it at location12; it takes its tray again, agent1 reloads both real boxes, and the ghost steps up onto its box.
agent1 then stands at 10.56 m, needing a rise of 0.84 m, with the ghost still.


## Trials, continued

**Trial 12: pull the upper box up.**  Proposed and answered 2026-12-23.
- *Question:* standing on terrace2, can the agent pick up the upper box of the stack at location10?
- *Result:* yes (*told*).  **Gain: the ghost can bring one of its boxes to terrace2 after its climb.**
- *Belief changed:* an agent reaches down much farther than the 1 m of the rules (*engine*): here the box's base is
  1.88 m below its feet and about 2.4 m away.
- *Key idea:* D's.
- *Not covered:* the lower box; how far up or out an object can be set down.

**Trial 13: up onto your own load.**  Proposed and answered 2026-12-23.
- *Question:* can agent1, standing on the ghost's tray beside two stacked boxes, get onto the upper box while the ghost
  jumps?
- *Result:* no.  There is no room on the tray beside a box (*told*).
- *Belief changed:* a tray holds one stack and nothing beside it.
- *What it rules out* (*inferred*): on terrace2 agent1 cannot get onto a tray that carries any box.  From one box on the
  floor the rise is 2.05 m to one box on the tray, and more to two.  With no box on the tray, and the ghost on its own
  box, agent1 stands at 8.56 m, lower than the 9.57 m of trial 7.  So the ghost must arrive with the load and keep it,
  and then has no hand free to bring up its box.
- *Not covered:* a ghost box brought up by some way that leaves the load on the tray.

**Trial 14: how did the last jump fail?**  Proposed 2026-12-23; not answered.  Overtaken by the result below.

**D returns to the leap from the stream.**  2026-12-23.
- *Result:* agent1, running and jumping forward off the ghost's tray while the ghost flies toward terrace2, **does reach
  terrace3**, and collects sigil2 (*told*, played by D).  **Goal reached.**
- *D's explanation:* agent1's speed is added to the ghost's.
- *Check by A* (*inferred*): from 11.8 m at the hover, agent1 needs a forward speed of about 6.2 to 7.2 m/s after leaving
  the tray.  My estimate of 5 to 6 m/s came from jumps begun without a run.  A full run is 7 to 8 m/s
  (`exploration-record.md`, item 19).  So the result fits D's explanation, about 10 to 12 m/s, and also a full run
  alone.  It does not decide between them.
- *Trial 11 does not contradict it:* there agent1 jumped straight up with no direction pressed.
- *Error by A:* after trial 11, A dropped the leap altogether, though the answer covered only a jump with no forward
  movement, and the reach rested on a speed nobody had measured.


## Solution

Put together by A from D's plan and reports; D confirmed the result, not each step.

Before recording
1. Put box1 and box2 in the stream, one on the other.  Leave tray1 near recorder1.

Recording (the ghost's part)
2. Take tray1 to location8: floor-blower1 stops, and the boxes drop onto it.  Pause.
3. Run up the stairs to terrace1 and jump onto the two boxes before the blower restarts.  Rise to the hover.
4. Jump to terrace2.  Put the tray down, return to recorder1 and stop.

Playback (agent1's part)
5. At the pause, stack both real boxes on the ghost's tray and stand on them.
6. Resume, and ride up: agent1's feet are at about 11.8 m at the hover (*inferred*).
7. As the ghost flies toward terrace2, run and jump forward off the stack to terrace3.
8. Run over sigil2.


## Measuring the advisor

| | |
|---|---|
| Goal reached | yes, sigil2 collected in the game; no solution was known beforehand |
| Trials proposed | 14 |
| Known to be played | trials 6 and 7, and the winning leap; for most others D did not say whether the answer came from play |
| Key ideas | Both boxes in the stream under the ghost: D.  Both real boxes on the ghost's tray under agent1: A.  Leaving the tray during the ghost's flight: A, trial 11, then dropped by A.  Going back to it with a running jump: D.  Pulling a ghost box up to terrace2: D (works; not needed) |
| Errors by A | Trial 5: asked what was already settled, and did not say whose boxes were meant.  Trial 6: suspected the wrong height.  Trial 10: accepted "no" without asking how it failed.  Trial 11: tested a jump straight up where the route needed a running jump, then dropped the route.  Range estimates of 5 to 6 m/s taken from jumps without a run |
| Knowledge used | T8; the ghost's jump in place, from the box test |
| Stuck | Declared after trial 11.  The way out was the route A had just dropped.  A search would not have helped: `tech/` models neither running speed nor a leap from a moving tray |


## Checked against the game's settings, 2026-12-24

The limits are in `doc/talos-object-rules.md`, *Limits*.
- Gravity is 30 m/s2, not the 9.8 A assumed, so every time worked out above is too long.  A jump lasts 0.58 s.  The window
  for the jump on a jump at the gatehouse was about 0.5 s, not 0.8 s.
- Calculated reach against what was seen: hover to a box 5 m away, borderline (failed); 4 m, yes (worked); one box in the
  stream to terrace2, about 1 m short (failed); two boxes, borderline (worked).
- The winning leap: a full run alone reaches about 12.8 m of the 13 m; with the ghost's speed added, about 21 m.  The game
  is set to add a moving support's speed, which favors D's explanation.  It does not fit trial 11, where agent1 jumping
  straight up was left behind.
