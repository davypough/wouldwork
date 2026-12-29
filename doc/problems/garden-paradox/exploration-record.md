# garden-paradox: exploration record

Opened 2026-12-27.  The description, the wiring and the table of limits are in `Briefing.md` and `problem-analysis.txt`;
they are agreed, and are repeated here only as far as the trials need them.

Marks: *file* (level file), *setting* (the game's console), *seen* (in the game), *told* (D), *inferred* or *calculated*
(A).  Positions are diagram metres (x east, y north).


## Goal

agent1 collects sigil1 at (32, 31), in the sigil garden.  Any plan will do.


## Where things stand

**Solved: D reached sigil1 in play, 2026-12-28.**  The steps are under *Solution as played*, the advisor's measurements at the end.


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
10. A closed gate, a wall or a fence always shields the agent from a mine.  (*told*, D, 2026-12-28)
11. During playback a mine does not notice the ghost, since the ghost follows a script.  (*game*, trial 3; *told*, D, 2026-12-28)
    During the recording the agent is live, and a mine kills it.
12. Both mines kill an agent within 5 m.  mine2's 5.5 m is the distance, measured straight, within which gun1 shoots it.  mine2
    comes that near to gun1 from x 4.24 to the west end of its path and back: 0.83 s, against the 0.42 s the gun needs.  With the
    usual 5 m it would never come near enough.  So gun1 can destroy mine2.  (*setting*; *calculated*; not yet seen)
13. An object in the path of a mine turns it back, as it does a buzzer.  (*told*, D, 2026-12-28)  A ghost's object does not: the mine
    ignores it completely.  (*game*, trial 5, played by D, 2026-12-28; by extension also buzzers, *told*, D)
14. Standing in transmitter1's beam at location8 keeps the ghost's connector there dark, so gate1 and gate2 stay closed and mine1 stays in the
    garden.  (*game*, trial 5: mine1 was there to roll through the ghost's connector)
15. During playback gun1 ignores the ghost, as the mines do, and the ghost walks through the closed gate1 and gate2.  (*game*, trial 6, played
    by D, 2026-12-28)
16. locked-gate1, opened by the ghost with its key, stays open after the playback.  (*game*, trial 6, played by D, 2026-12-28)
17. gun1 destroys mine2 at the west end of its path, and is destroyed with it.  (*game*, trial 7, played by D, 2026-12-28)
18. A connector at location19, paired with the ghost's connector at location8 and receiver2, opens gate3 and gate4.  (*game*, trial 8, played
    by D, 2026-12-28)
19. The ghost's jammer holds gate5 while the real one, at location1, opens gate6 through it.  (*game*, trial 9, played by D, 2026-12-28)
20. agent1 gets through gate1 to gate4 ahead of mine1, starting when mine1 is level with receiver1 and rolling south.  (*game*, trial 9,
    played by D, 2026-12-28)


## Solution as played

D reported each trial's result; the single steps are taken as played as they were given (*inferred*).  The trials below call this the *route on
paper*, as it was when they were written.
Shorter, found afterwards and not played: in step 18 set connector1 down at location19 at once, paired as in step 21.  Steps 20 and 21 then fall
away, and 34 steps are left.

From the start of the puzzle.  gate5 and gate6 need the ghost's jammer and the real one, so no jammer is left for mine2, and mine2 has to be
destroyed.  Only gun1 can do that, and only if mine1 does not take gun1 first.  So jammer1 must be had while gun1 is intact: gun1 is destroyed
in the recording only, where the ghost then fetches key1 and opens locked-gate1.  jammer1 then holds mine1 while gun1 takes mine2.
One number is one action: location, action -> expected result.
The tables *What must hold* were added after the solution (2026-12-28).  They show the reason for the steps: what must be true for the cycle's
decisive action, and what makes it true.

### Cycle 1: the ghost opens locked-gate1, gun1 stays intact (**done**, trial 6)

What must hold.  Decisive action: in playback the ghost uses key1 at location7 (step 10).

| Must be true | Made true by |
|---|---|
| in the recording: gate1 and gate2 open | connector1 at location8 |
| in the recording: gun1 gone, so that key1 can be fetched | mine1, which rolls through the open gates to location14 |
| in playback: the ghost gets key1 to location7 | the ghost itself; its script takes it past gun1 and through the closed gates |
| in playback: gate1 and gate2 closed, so that mine1 stays in the garden and gun1 stays intact | agent1 at location8, in the beam to the ghost's connector |

What remains: locked-gate1 open; gun1, mine1 and mine2 intact.

Recording:
1. location2: start the recorder, and pause.  -> The recording begins.
2. location3: pick connector1 up.  -> Nothing changes yet.
3. location8: set connector1 down, paired with transmitter1 and receiver1.  -> gate1 and gate2 open; mine1 rolls north.
4. location8: wait for the explosion.  -> mine1 and gun1 are destroyed (in the recording only).
5. location6: pick key1 up.  -> Nothing changes yet.
6. location7: use key1.  -> locked-gate1 opens.
7. location2: stop the recorder.  -> Playback begins; mine1, gun1, key1 and connector1 are back, and locked-gate1 is closed.

Playback:
8. location8, on the side towards transmitter1: stand in the line of its beam.  -> The ghost waits at location2.
9. location8: resume.  -> The ghost sets its connector down at location8; it stays dark.
10. location8: stay in the beam until the playback ends.  -> gate1 and gate2 stay closed, and mine1 stays in the garden.  The ghost walks through
    the closed gates, takes its key past gun1 and opens locked-gate1, which stays open.

### Cycle 2: gun1 destroys mine2 (**done**, trial 7); jam gate5

What must hold.  Decisive action: agent1 sets the real jammer1 down at location1, aimed at gate5 (step 23).

| Must be true | Made true by |
|---|---|
| gate1 and gate2 open | the ghost's connector at location8 |
| gate3 and gate4 open | the real connector1, at location10 and then at location19 |
| mine1 stopped, so that it neither takes gun1 before mine2 does nor meets agent1 | the ghost's jammer at location3 |
| mine2 gone from the north court | a lasting change: gun1 destroyed it at location15 (step 19) |

The recording is empty: the ghost's objects only hold what was set up in steps 12 and 14.
What remains: mine2 and gun1 gone; jammer1 at location1, aimed at gate5; connector1 back at location8 (step 25).  Cycle 3 needs both there.

Before recording:
11. location4: pick jammer1 up.  -> Nothing changes yet.
12. location3: set jammer1 down, aimed at mine1 when it is at location16, or level with receiver1 and up to 1 m north of that.  -> mine1 stops.
13. location3: pick connector1 up.  -> Nothing changes yet.
14. location8: set connector1 down, paired with transmitter1 and receiver1.  -> gate1 and gate2 open; mine1 stays stopped.

Recording:
15. location2: start the recorder, and pause.  -> The recording begins.
16. location2: stop the recorder.  -> Playback begins.  The ghost's connector holds gate1 and gate2, its jammer holds mine1.

Playback:
17. location8: pick the real connector1 up.  -> Nothing changes.
18. location10: set connector1 down, paired with the ghost's connector at location8 and receiver2.  -> gate3 and gate4 open; mine2 rolls to
    location15.
19. location10: wait for the explosion.  -> mine2 and gun1 are destroyed (**done**).
20. location10: pick connector1 up.  -> gate3 and gate4 close.
21. location19: set connector1 down, paired with the ghost's connector at location8, receiver1 and receiver2.  -> gate3 and gate4 open again
    (**done**, trial 8).
22. location3: pick the real jammer1 up.  -> mine1 stays stopped by the ghost's jammer.
23. location1: set jammer1 down, aimed at gate5.  -> gate5 opens.
24. location19: pick connector1 up.  -> gate3 and gate4 close.
25. location8: set connector1 down, paired with transmitter1 and receiver1.  -> Nothing changes.
26. location2: stop the playback.  -> mine1 rolls again, along its whole path, since connector1 holds gate1 and gate2.

### Cycle 3: go through to sigil1

What must hold.  Decisive action: agent1 walks to sigil1 at location5, through all six gates (steps 33 to 36).

| Must be true | Made true by |
|---|---|
| gate1 and gate2 open | the ghost's connector at location8, and the real connector1 at location19 while mine1 cuts the ghost's beam to receiver1 |
| gate3 and gate4 open | the real connector1 at location19 |
| mine1 out of reach of agent1 | agent1's timing: it starts when mine1 is level with receiver1, rolling south (step 32) |
| gate5 open | the ghost's jammer at location1 |
| gate6 open | the real jammer1 at location1, once agent1 is there (step 35) |

The recording is empty: the ghost's objects only hold what cycle 2 left behind.

Recording:
27. location2: start the recorder, and pause.  -> The recording begins.
28. location2: stop the recorder.  -> Playback begins.  The ghost's connector holds gate1 and gate2, its jammer holds gate5.

Playback:
29. location8: pick the real connector1 up.  -> Nothing changes.
30. location20: wait until mine1 has rolled north through gate1, and 2 seconds more.  -> mine1 is far up the strip; location19 is safe for about
    8 seconds.
31. location19: set connector1 down, paired with the ghost's connector at location8, receiver1 and receiver2.  -> gate3 and gate4 open.
32. location20: wait until mine1 has come back and is level with receiver1, rolling south.  -> The way through gate1 is safe for a moment.
33. location1: run there through gate1 to gate4, ahead of mine1.  -> Out of mine1's reach.  gate3 and gate4 close for about 2 s.
34. location1: pick the real jammer1 up.  -> gate5 stays open: the ghost's jammer holds it.
35. location1: set jammer1 down, aimed through the open gate5 at gate6.  -> gate6 opens.
36. location5: walk there.  -> sigil1 is collected.

Checked (*calculated*, unless marked):
- Cycle 1: steps 2 to 4 worked in trial 2.  In the recording every other mine is behind a closed gate (fact 10).  The ghost passes closed gates
  (*game*, guillotine).  Its key opens locked-gate1 for good (*told*).  In the beam the agent is 7.6 m or more from mine1.
- Step 12: jammed south of y 10.2 (location16) or between y 11.7 and 12.9, mine1 clears all three beams of cycle 2 by 0.19 m or more.
  location3 does it as well as location2, and connector1 is there.  In between, mine1 stands in the beam to receiver1, and gate1 stays closed in
  step 14; at y 13.2 to 14.1 it stands in the beam to location10, and gate3 stays closed in step 18.
- Step 19: location10 is 20 m from gun1, 17 m from location15, and sees it.  mine2 needs at most 14 s, charging included.
- Beams from location8 to location10 and on to receiver2 clear the wall's end and the gate posts by 1.6 m or more; gate3 and gate4 were opened
  this way in trial 2 (fact 6).
- Why location19 and not location10 in cycle 3: mine1 rolls loose there, and would cut both beams at location10 (y 13.2 to 14.2 and 14.2 to 18.1).
  At location19 it cuts none to or from it but the one to receiver1 (y 12.7 to 13.6), never together with the one from location8 (y 10.5 to 11.4).
- Why not location18 (3.5, 12), on mine1's path, shutting mine1 in (asked by D, 2026-12-28).  In cycle 2 it would have done location10's work, with mine1 jammed at
  location16.  In cycle 3 not: connector1 must stand at location8 when the recording starts, so that the ghost's copy is there, and both
  jammers are on gate5 and gate6.  So mine1 is loose when agent1 brings connector1 from location8.  With mine1 in the garden agent1 is
  killed at location18; with mine1 in the strip, the connector would shut it in there, on agent1's way.
- Steps 20 and 21 cost nothing extra: connector1 has to leave location10 for location8 anyway, and location19 is on the way.
- Steps 22 to 26 rest on facts told or played: the ghost's jammer goes on holding mine1 (guillotine), gate5 is jammed from location1 with nothing in
  between, and nothing dangerous is left but mine1, which is stopped until step 26, when agent1 is 12 m from its path.
- Step 30: from 2 s after gate1, mine1 needs 8.7 s to the north end and back to y 19.
- Step 32 (corrected 2026-12-28): the run must start while mine1 is between about y 12 and y 11, that is level with receiver1, at a run or at the
  faster walk.  "Nearly at location16", as written before, is too late: mine1 would come within 4 to 5 m.


## Trials

The diagram no longer has two places named below, removed on 2026-12-28 (D): location17 (2, 26.5), across the strip from receiver2, and
location18 (3.5, 12), on mine1's path in front of receiver1.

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
- Actions: an earlier route.  The ghost walks to location17 and pauses; agent1 opens gate3 and gate4 with the real connector1 at
  location10; then an empty recording, and a look from location11.
- Corrected by A on the check before play (2026-12-28).  The ghost first waited at location14, called safe because gate3 and gate4
  are closed.  But mine2 turns 4 m from location14, and that a closed gate shields from a mine is only *engine*, not told.
  location17 is out of reach either way, and makes the recording 6 m shorter each way.  And connector1 must not be set down
  before the ghost stands still, or mine2 meets the ghost at a place not planned.
- If the playback ends without an explosion, that is no result: the game breaks off a playback when its memory runs out, twice on
  2026-12-28 (*seen* in the log).
- Each result: mine2 gone, go on to gate5 and gate6; mine2 still there, drop this route.
- Not covered: whether the ghost's death does anything else, such as sending the agent back to a checkpoint.
- Result: **no** (played by D, 2026-12-28).  mine2 went on patrolling and did not notice the ghost at location17, though within range.
  So the question itself, whether the mine would be gone, was never reached.  It never will be: in playback a mine does not notice the ghost (fact 11).
- With fact 10, A's reason for leaving location14 falls away: the closed gates did shield it.

### Trial 4: does an object turn a mine back

- Question: does an object standing on mine2's path turn it back?
- Result: **yes**, for mines and buzzers (*told*, D, 2026-12-28; not played).
- Not covered: a ghost object.

### Trial 5: does a ghost's connector turn a mine back

- Question: does mine1 turn back at the ghost's connector, as it does at a real object?
- Actions: in the recording the ghost let mine1 out of the garden, closed gate1 and gate2 behind it, and set connector1 down at location18.  In
  playback agent1 stood in transmitter1's beam at location8, so that mine1 stayed in the garden, and watched.
- Result: **no** (played by D, 2026-12-28).  mine1 ignored the ghost's connector completely.  Facts 13 and 14.
- Errors by A, each found by D: two questions in one trial of sixteen steps; connector1 brought to location8 before the recording; no pause for
  agent1 to reach the beam; two needless targets; in the ten steps left, a needless pause at location19, since no action followed it.
- Ruled out: every use of a ghost's object to turn a mine back.  Not ruled out: a real object, which the live agent sets down.

### Trial 6: does gun1 ignore the ghost

- Question: does the ghost get past the armed gun1 in playback?
- Why: if so, jammer1 is had while gun1, mine1 and key1 are intact.
- Actions: cycle 1 of the route above, steps 1 to 10.  The walk to key1 is the walk into gun1's range; using the key is the one action more that
  lets the answer be seen from location8, and leaves locked-gate1 open.
- Result: **yes** (played by D, 2026-12-28).  gun1, mine1, gate1 and gate2 ignored the ghost, since its actions are a script, and locked-gate1
  was open after the playback.  Facts 15 and 16.

### Trial 7: does gun1 destroy mine2

- Question: does gun1 shoot mine2 when it comes to location15?
- Actions: steps 11 to 19 of the route above.
- Each action is needed: jammer1 keeps mine1 from taking gun1 first (11, 12); gate3 and gate4 need two connectors, so the ghost's is one of
  them (13 to 18).  The pause holds the ghost's connector and jammer while the agent does 17 to 19.
- Each result: yes, go on with step 20 in the same playback.  No (mine2 comes to location15 and rolls back), gun1 cannot be used against mine2.
- Result: **yes** (played by D, 2026-12-28).  Fact 17.

### Trial 8: does a connector at location19 light receiver2

- Question: do gate3 and gate4 stay open when connector1 stands at location19 instead of location10?
- Why now: cycle 3 needs it with mine1 loose.  Here mine1 is stopped, and it can be tried without danger.
- Actions: steps 20 and 21 of the route above.
- Each result: yes, steps 22 to 26, which hold no open question.  No, look for a better place near location19 while mine1 is stopped.
- Result: **yes** (played by D, 2026-12-28).  Fact 18.

### Trial 9: run past mine1, to sigil1

- Question: does agent1 get through gate1 to gate4 ahead of mine1?
- Actions: steps 27 to 36 of the route above, after steps 22 to 26.
- Each result: yes, the steps after the run follow from the rules for jammers, and sigil1 is collected.  No, note where mine1 was at the
  start of the run and where it killed the agent, and correct the signal.
- Result: **yes, sigil1 is collected** (played by D, 2026-12-28).  Facts 19 and 20.  How many attempts the run took was not told.


## Key ideas

- Destroying gun1 with a mine: D.
- Letting gun1 take mine2, from its changed range in the level file: A.
- Destroying gun1 in the recording only, so that the ghost opens locked-gate1 while gun1 stays intact: A.
- Keeping mine2 frozen by the ghost's jammer; one jammer for gate5 and gate6: A.


## Measuring the advisor

| | |
|---|---|
| Goal reached | yes, 2026-12-28 |
| Questions D answered without playing | 2 trials (1 and 4), and several rules on the way: mines destroy guns, closed gates shield, no jam is blocked by a body, picking up means walking there, no pause between selecting and setting down |
| Trials played | 7 (2, 3, 5 to 9).  Trial 2 worked in part, 3 and 5 brought a no, 6 to 9 all worked |
| Key ideas | D: a mine destroys the gun.  A: gun1 for mine2, from the changed range in the level file; gun1 destroyed in the recording only; the ghost's jammer for gate5; location19 beside mine1's path |
| Errors by A | Trial 1 against a told rule.  jammer1 taken from a distance (trial 2).  A setting read by its name.  Actions without number, location or pairing.  A pause where none can be set.  Sixteen steps and two questions in one trial, with an extra phase, two targets and a pause too many.  A race with the ghost.  The checks that should have caught them are now in the exploration advisor, Sections 5 and 6.  A's own review caught the ghost's body in a beam, and a signal for the last run that came too late |
| Knowledge used | guillotine: the empty recording, the ghost's copies going on with their jobs, the ghost walking through closed gates |
| Stuck | twice: at the circle of needs behind gun1 (D's hint), and after trial 5, where going back from the goal gave the new route.  A search would hardly have helped: the rules for mines, guns and the ghost were the unknowns |
