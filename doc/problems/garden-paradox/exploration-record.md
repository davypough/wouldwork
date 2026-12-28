# garden-paradox: exploration record

Opened 2026-12-27.  The description, the wiring and the table of limits are in `Briefing.md` and `problem-analysis.txt`;
they are agreed, and are repeated here only as far as the trials need them.

Marks: *file* (level file), *setting* (the game's console), *seen* (in the game), *told* (D), *inferred* or *calculated*
(A).  Positions are diagram metres (x east, y north).


## Goal

agent1 collects sigil1 at (32, 31), in the sigil garden.  Any plan will do.


## Where things stand

D starts the puzzle over from the beginning (2026-12-28), to test whether the ghost can destroy mine2 (trial 3).  Known to
work from a restart: steps 1 and 2 of the route below (played).


## First obstacle: key1

The needs seemed to form a circle: gate5 and gate6 need a jammer; jammer1 is behind locked-gate1, which needs key1; key1
is behind gun1; and only a jammer disarms gun1.  The last link gives way: gun1 can be destroyed with mine1.  (*told*, D,
2026-12-28)


## Known behavior

1. An armed gun always kills.  It cannot be outrun.  (*told*, D, 2026-12-28)
2. A gun shoots a mine that comes within about 2 m of it, measured flat, and both explode.  (*told*, D, 2026-12-28)
3. mine1's own path ends at (3.5, 33.5), 0.9 m from gun1 measured flat.  (*file*)
4. In the last session mine1 stood at (3.5, 33.0), 1.40 m from gun1, in two readings 79 s apart, while mine2 moved.  So
   gun1 had most likely shot it, and mine1 gets there by itself once gate1 and gate2 are open.  (*seen* in the log;
   *inferred*)
5. With connector1 at location8 (12, 8), mine1 reached gun1 on its first pass, and both were destroyed.  (*game*, played by
   D, 2026-12-28)  By calculation mine1 cuts receiver1's beam on its way north, and the gates are open again about 0.5 s
   before it reaches gate1.  (*calculated*)
6. The real connector1 at location10, paired with the ghost's connector at location8 and with receiver2, opens gate3 and
   gate4.  (*game*, played by D, 2026-12-28)
7. mine2, jammed near location15 from location11, stays frozen after the playback ends.  (*game*, played by D, 2026-12-28)
8. To pick up an object the agent always walks to it first, so it cannot take jammer1 from location13: it would go back
   through gate5.  (*told*, D, 2026-12-28)
9. Neither an agent nor a cargo object blocks a jam.  (*told*, D, 2026-12-28)


## Not known

1. Whether a mine that detonates on the ghost is gone afterwards (trial 3).


## The route on paper (*inferred*, 2026-12-28)

From a restart.  It depends on trial 3: that mine2 is destroyed when it detonates on the ghost.  It replaces the route of
trial 2, which failed at its step 11.

Places: location1 (22.5, 31), location2 (15.5, 15), location3 (17, 11.5), location4 (17, 5), location5 (32, 31),
location6 (3.5, 41), location7 (13, 5), location8 (12, 8), location10 (3, 14), location11 (2, 20), location14 (3.5, 33),
location15 (3, 31), location16 (3.5, 9.5).

### Part A, no recorder: destroy gun1, free jammer1 (played, worked)

1. Take connector1 from location3 to location8, paired with transmitter1 and receiver1.  Wait there.  gate1 and gate2 open.
   mine1 rolls from location16 to location14, where it and gun1 are destroyed.
2. Pick up key1 at location6 and use it from location7.  locked-gate1 opens.  Leave jammer1 at location4.

### Cycle 1: destroy mine2 with the ghost (the test, trial 3)

Recording:

3. At location2 start the recorder.  Walk to location14 and pause there.  Walk back to location2 and stop the recorder.  It
   is safe: gun1 and mine1 are gone, and mine2 is behind gate3 and gate4, which stay closed.

Playback:

4. The ghost walks to location14 and stops there.  Do not resume it.  Meanwhile take the real connector1 from location8 to
   location10, paired with the ghost's connector and receiver2, and stay at location10.  gate3 and gate4 open; mine2 rolls
   west and detonates on the ghost.  The playback ends, and gate1 to gate4 close.

### Cycle 2: jam gate5

Before recording:

5. Take connector1 from location10 to location8, paired with transmitter1 and receiver1.  gate1 and gate2 open.

Recording:

6. At location2: start the recorder, pause, stop.  The ghost's connector at location8 holds gate1 and gate2.

Playback:

7. Take the real connector1 from location8 to location10, paired with the ghost's connector and receiver2.  gate3 and gate4
   open.
8. Go to location11 and watch location15 for 15 seconds.  **This answers the test:** if mine2 does not come, it is destroyed.
   location11 is out of its reach either way.  If it comes, stop here.
9. Take jammer1 from location4 to location1 and set it down, aimed at gate5.  gate5 opens.  Crossing the beam from location10
   to receiver2 closes gate3 and gate4 for about 2 s; wait for them.
10. Return empty-handed to location2 and end the playback at the recorder.  gate1 to gate4 close; gate5 stays open.

### Cycle 3: go through to sigil1

Before recording:

11. Take connector1 from location10 to location8, paired with transmitter1 and receiver1.  gate1 and gate2 open.

Recording:

12. At location2: start the recorder, pause, stop.  The ghost's connector at location8 holds gate1 and gate2, and its jammer
    at location1 holds gate5.

Playback:

13. Take the real connector1 from location8 to location10, paired with the ghost's connector and receiver2.  gate3 and gate4
    open.
14. Go to location1.  Pick up the real jammer1 and set it down there again, aimed through the open gate5 at gate6.  gate6
    opens; the ghost's jammer keeps gate5 open.
15. Walk through gate5 and gate6 to sigil1 at location5.

Checked (*calculated*): mine2 reaches the ghost at location14 from x 8.6 westward, in clear sight through gate3 and gate4.
location1 sees gate6 through gate5 (locations report).  location10 and location11 are 17 m and 11 m from location15.


## Trials

### Trial 1: outrun gun1

- Question: can agent1, at a full run along the strip's west wall, get past gun1 alive?
- Result: **no** (*told*, D, 2026-12-28; not played).  The gun always kills.
- Learned: fact 1; and with the answer D gave fact 2, which breaks the circle.
- Error by A: the rule in `doc/talos-object-rules.md` already said that there is no gap to slip through.

### Trial 2: the whole route

- Question: does the route on paper reach sigil1?
- Actions: the steps above.  First written with "start and stop the recorder"; the pause was missing (corrected after D's
  question, 2026-12-28).
- Errors by A in presenting it, each found by D: no pause; no pairings when connector1 returned to location8; no location
  for jammer1 in front of gate5, then a needless new one; no location for mine2 when frozen.  Found by A on a full check:
  the beam crossed in step 5, and the jam line in step 10.
- Least certain: taking jammer1 in between gate5 and gate6.
- Result, part A (steps 1 and 2): **worked**, on mine1's first pass (played by D, 2026-12-28).
- Result, cycle 1 (steps 3 to 6): **worked**; mine2 stayed frozen near location15 (played by D, 2026-12-28).
- Result, cycle 2: **step 11 is impossible** (*told*, D, 2026-12-28; fact 8).  The caution in step 10 about blocking the ghost's
  jammer was needless (fact 9).
- Error by A: it took the pickup range for the distance at which the agent can stand still and take an object.


### Trial 3: destroy mine2 with the ghost

- Why: gate5 and gate6 must both be jammed at once (T21), by the ghost's jammer and the real one.  None is then left for
  mine2, and agent1 cannot get past an active mine2 in the north court.  So mine2 has to go.
- Question: when a mine detonates on the ghost, is the mine gone afterwards?  The recorder rules say only that the ghost's
  death ends the playback and that everything else stays in its current condition (rules 16, 24).  D is not sure
  (2026-12-28), and plays it.
- Actions: steps 1 to 8 of the route above.
- Each result: mine2 gone, go on with step 9; mine2 still there, drop this route.
- Not covered: whether the ghost's death does anything else, such as sending the agent back to a checkpoint.
- Result: not played yet.

If mine2 is not destroyed.  Looked at by A and not found to work:
- one jammer for gate5 and gate6 from location13: ruled out by fact 8;
- the ghost's jammer first on mine2 and then on gate5: the ghost cannot aim at gate5 during the recording, because gate3 and
  gate4 are closed then (only one connector);
- passing an active mine2: its reach is 5.5 m, the north court is 5 m wide, and there is no cover in it.
Not looked into: whether an object or a ghost object on mine2's path turns it back, as it does a buzzer.


## Key ideas

- Destroying gun1 with a mine: D.
- Keeping mine2 frozen by the ghost's jammer; one jammer for gate5 and gate6: A.
