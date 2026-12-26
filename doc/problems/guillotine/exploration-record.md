# guillotine: exploration record

**Solved: D reached sigil1 in play** (*told*, 2026-12-26).  See *Solution as played*, at the end.

Opened 2026-12-25.  The puzzle is *A5: Guillotine*, Workshop episode Enter the Void, World A.  The description, the
wiring and the table of limits are in `Briefing.md` and `problem-analysis.txt`; they are agreed, and are repeated here
only as far as the trials need them.

Marks: *file* (level file), *setting* (the game's console), *seen* (in the game), *told* (D), *inferred* or *calculated*
(A).  Positions are diagram metres (x east, y north); heights are above the courtyard ground.


## Goal

agent1 collects sigil1 at (58.3, 14.5), on terrace6, 8 m up.  Any plan will do.


## Where things stand

As last seen, 2026-12-24.  D may have played since; not yet confirmed.
- agent1 is in the courtyard at (13.0, 21.9), empty-handed.
- jammer1 is on terrace5, jamming gate3.  tray1 is in the tray room.
- switch1 has not been pressed: gate1 and gate2 are open, receiver1 is lit, and lowering-fence1 hangs above the way
  through the archway.


## Places and objects

| item | at | notes |
|---|---|---|
| courtyard | x 2 to 23.5, y 3.5 to 27 | recorder1 (4.5, 13.6); terrace2, the guillotine's step, 1.1 m |
| tray room | x 19.5 to 23.5, y 3.5 to 8.5 | terrace1, 0.9 m, up stairs1; gate3; tray1 (21.5, 5.0); gun1 |
| outer yard | north and east of the courtyard | entered by the archway of lowering-fence1, on foot only while switch1 is unpressed; pressure-plate2 (36.6, 9.0), pressure-plate3 (36.6, 6.0) |
| tower, ground floor | x 19.5 to 23.5, y 23 to 27 | open to the outer yard; floor-blower1 (20.6, 24.1), always on |
| terrace5, the tower's upper floor | above it, 6.85 m | solid in the north-west and south-east quarters; the two holes hold screen2; jammer1 (21.9, 23.6) |
| terrace3, the raised walkway | 3.5 m | west part, gate4, corner part with pressure-plate1 (37.1, 40.8) and gun2, gate5, south part |
| terrace4 | 5.7 m | up stairs3; gun3; the gatehouse with lowering-fence2 |

Wiring:
- switch1 pressed: gate1 and gate2 close, receiver1 goes dark, and lowering-fence1 comes down over the lower half of the
  archway.  It cannot be undone, since gate1 covers the switch.
- pressure-plate1, 2 and 3 all pressed: lowering-fence2 sinks.
- gate3, gate4, gate5 and the three guns: a jammer only.


## Known behavior

1. Neither jammer1 nor its ghost copy ever leaves terrace5: the agent passes screen2 only empty-handed, the windows are
   grated and the west opening is barred.  (*inferred*, from *told* 2026-12-24)
2. From terrace5 a jammer reaches gate3, gate4, gate5, gun1, gun2 and gun3, one at a time.  (*told*, sightline review,
   2026-12-24)
3. In playback there are two jammers, two trays and two bodies.  (recorder rules)
4. agent1 gets from floor-blower1's stream onto terrace5, empty-handed.  (*told*, D, 2026-12-25, trial 1)
5. Before switch1 is pressed, the agent and the ghost pass under lowering-fence1.  Afterwards the fence blocks the lower half
   of the archway, and an agent standing on the tray a ghost carries can jump over it through the upper half.  (*told*,
   D, 2026-12-25)
6. A ghost always follows its recorded path, whatever the environment is in playback.  (*told*, D, 2026-12-25)
7. A tray held overhead passes under lowering-fence1 while the fence hangs.  (*told*, D, 2026-12-25, trial 6)
8. From the tray of a ghost jumping in place at edge1, agent1 gets onto terrace3 holding tray1.  (*told*, D, 2026-12-25,
   trial 7)


## Not known

1. The height at which floor-blower1's stream holds the agent's feet (estimated 5.6 m).  The way onto terrace5 no longer
   depends on it (trial 1).
2. Whether gun3 kills at the north side of the gatehouse's mouth, about (40.8, 16.1).
3. Whether tray1 can be picked up from a step or two inside gate3 with gun1 armed.  Not from the top of stairs1 (trial 2).
4. Whether a doorway of the tower lets through a ghost holding a tray with the live agent on it, about 4.0 m high in all.
   The archway does not (trial 3).  No longer needed by the route.
5. Whether agent1, after jumping the lowered fence, lands on the ghost's tray again.  A pause of the ghost right under the
   fence may make it easier: the tray would then stand on both sides of it.


## The route on paper (*inferred*, 2026-12-25)

lowering-fence2 needs three weights while agent1 stands before it.  There are three: tray1, its ghost copy, and the
ghost itself.  Both jammers are then free for the gates and guns, but someone must be on terrace5 to change their targets.

Reworked after D's correction under trial 3.  switch1 stays unpressed until the second playback.

1. A first recording, with the ghost's jammer on gun1, lets agent1 fetch tray1.
2. jammer1 is turned on gun2 for good.
3. In a second playback the ghost carries agent1 out over the lowered fence and lifts it, with tray1, onto terrace3.  tray1
   goes on pressure-plate1.
4. The ghost sets its tray on pressure-plate3, turns its jammer from gate4 to gate5 and then to gun3, and stands on
   pressure-plate2.  agent1 walks through to sigil1.

Written out step by step, with the source of each, under trial 8.


## Trials

### Trial 1: up to jammer1

- Question: riding floor-blower1 empty-handed, can agent1 get onto terrace5?
- Why first: every route needs it, since no other place reaches a jammer, and it rests on an unmeasured height.
- Actions: (1) press switch1 from the guillotine's step; (2) through the archway and into the tower by its north doorway;
  (3) into the stream; (4) jump north from the stream onto terrace5's north-west quarter; (5) leave jammer1 alone, since
  gate3 must stay open until tray1 is out.
- Calculated: the edge of that quarter is 0.9 m from the stream's middle.  The rise is about 1.25 m from 5.6 m, against a
  highest landing of about 1.45 m: 0.2 m to spare, on an estimated height.  Straight east, jammer1 is in the way.
- Result: **yes** (*told*, D, 2026-12-25; D did not say whether it was played).
- Learned: agent1 can reach jammer1 and turn it on any gate or gun that terrace5 sees.
- Not covered: the height at which the stream holds the feet; riding it with something in hand; crossing between the two
  quarters of terrace5.


### Trial 2: tray1 from the top of stairs1

- Question: can agent1 pick up tray1 from just outside gate3, without gun1 killing it?
- Why now: it is the first step of the route, and its answer decides whether one recording is enough.
- Actions: (1) with gate3 still held open by jammer1, climb stairs1 slowly toward tray1; (2) stop as soon as the tray can
  be picked up, before the gate's line at y 8.5; (3) pick it up; (4) back down stairs1 with it.
- Calculated: between y 8.8 and 9.0, on the top of stairs1, the tray is 4.06 to 4.21 m from the eye, against a reach of
  4.25 m.  gun1's kill range is 4 m; it is 5.3 m or more away measured flat from its mount, and 4.04 m or more from the
  front of its body, the least favorable way.  So a strip of about 0.2 m is safe however the game measures.  A step into the
  room may be deadly.
- Result: **no** (*told*, D, 2026-12-25).  D did not say how it fails, whether gun1 kills or the tray is out of reach, nor
  whether it was played.
- Learned: tray1 cannot be fetched from the top of stairs1 with gun1 armed.
- Not covered: picking it up from a step or two inside gate3.  That idea is set aside, not dropped: it would save a
  recording, but the route does not need it.
- What it changes: tray1 is fetched in a first recording, in which the ghost's jammer stops gun1.


### Trial 3: the archway

- Question: is the archway of lowering-fence1 tall enough for a ghost holding a tray with agent1 standing on it?
- Why now: it rests on a height that nobody has measured, and agent1 can board the ghost's tray most easily in the
  courtyard.  Steps 6 and 7 are untested too, but by calculation they have a clear margin.
- Needed: 4.0 m (2.05 + 1.95), or 4.1 m if agent1 holds tray1 above its head, in the middle of the arch.
- Looked up: the level file does not give the opening's height.  The arch is a decorative piece whose size is not in the
  file; receiver1 hangs above it at 5.45 m.  (*file*, 2026-12-25)
- Result: **no** (*told*, D, 2026-12-25), **then put right by D the same day**: D had been confused by the question.  Known
  behavior 5 is what holds.  With the fence hanging, the ghost cannot carry agent1 through; with it down, agent1 can jump
  over it from the ghost's tray.
- Error by A: the description had the fence the wrong way round, and D had agreed to it.  The base height, 2.2 m against
  the ground, was in the level file and should have raised the question.
- What follows was written before the correction:
- Learned: agent1 cannot ride the ghost's tray from the courtyard to the outer yard.  It must board beyond the archway.
- Not covered: the ghost walking through with the empty tray, about 2.15 m, which the route still needs; the tower's
  doorways.
- Looked for, other places to board (*file*, *calculated*, 2026-12-25).  agent1 must start at least 0.6 m above the
  ghost's feet (2.05 - 1.45):
  - on the outer yard's ground: nothing found in the level file to stand on.  The block under pressure-plate2 and 3 is 0.3 m.
  - over the courtyard's north wall, 5.5 m: a ghost jumping on the ground lands agent1 at most 4.75 m up.
  - the tower's ground floor: agent1 comes down through screen2's north-east hole onto the ghost's tray.


### Trial 4: out of the tower on the ghost's tray

- Question: is either doorway of the tower's ground floor tall enough for the ghost to carry agent1 out standing on its
  tray, 4.0 m in all?
- Why now: of the places looked at, the tower is the only one left to board beyond the archway.  The north-east hole, over
  bare ground, would fit that use.
- agent1 comes through the hole empty-handed.  It can take tray1 from the yard's ground afterwards, from the tray: its
  eye is then 3.7 m up, and it picks up a tray from 4.25 m (*calculated*).
- Doubt: the level file uses the same arch piece in the tower's doorways as in the archway, set 2 m lower.  So the doorways
  may well be lower than the archway.  (*file*; the piece's own size is not in the file)
- Result: **withdrawn** without an answer, 2026-12-25: it rested on the fence read the wrong way round.  It stays open as a
  fallback.


### Trial 5: the ghost and the lowered fence

- Question: does the ghost, recorded walking through the archway with lowering-fence1 up, walk through it in playback when
  the fence is down?
- Why now: the new route rests on it, and it is the one step that is neither told nor seen.  For gates the rule is told: in
  playback a gate can be open to the ghost, as it was when recorded, and closed to live things.
- Actions, without the tray: (1) switch1 unpressed; record: walk to the archway, set a pause, walk through into the yard,
  come back to recorder1 and stop.  (2) In playback go to the guillotine's step and press switch1.  (3) Resume the ghost,
  and watch it at the fence.
- Afterwards the puzzle has to be reset, since switch1 cannot be pressed again.
- Result: **yes** (*told*, D, 2026-12-25, as a general rule): a ghost always follows its recorded path, whatever the
  environment is in playback.
- Learned: with its tray the ghost walks through the lowered fence, and through any gate that was open when it was
  recorded.
- Not covered: agent1's landing on the tray beyond the fence; whether the tray fits under the hanging fence when the ghost
  is recorded.


### Trial 6: fetch tray1, and carry it under the hanging fence

- Question: does a tray held overhead fit under lowering-fence1 while the fence hangs?
- Why now: the ghost must carry its tray through while it is being recorded, and the route has no other way.  By the file
  the fence's base is at 2.2 m, and the tray's top is 2.05 to 2.15 m up: 0.05 to 0.15 m to spare.  The rest of the trial is
  the route's first recording, and brings tray1 out.
- Recording: (1) under the fence and up floor-blower1 to terrace5; (2) jammer1 from gate3 to gun1, set down where it stood;
  (3) a pause; (4) down through a hole, back to recorder1, stop.
- Playback: (5) wait until the ghost's jammer holds gun1; (6) through gate3, held by the live jammer1, take tray1 and
  bring it out; (7) carry it through the archway into the yard and back.  switch1 stays unpressed.
- Sources: the ride, trial 1; both jam lines, *told* in the sightline review; the two jammers, recorder rules.
- Result: **yes** (*told*, D, 2026-12-25; D did not say whether it was played, so tray1 may still be in the tray room).
- Learned: a tray held overhead passes under the hanging fence, for agent1 and for the ghost while it is recorded.
- Not covered: the first recording as a whole, if it was not played.


### Trial 7: from the ghost's tray onto the raised walkway

- Question: standing on the tray the ghost holds at edge1, and holding tray1, can agent1 get onto terrace3 as the ghost
  jumps in place?
- Why now: every plan needs agent1 on terrace3 with tray1, and nobody has been up there on foot.
- Calculated: the tray's top is 2.05 m up, and 3.30 m at the top of the ghost's jump.  agent1's own jump then lands it at
  most about 4.75 m up.  At edge1 there is a ledge at 3.4 m and a parapet at 4.2 m, with the floor at 3.5 m behind.
- Not known: whether something unseen bars the way over the parapet.  D confirmed only that the edge can be dropped down.
- Steps, written out at D's request.  Before: switch1 off, the fence hanging, tray1 in the yard close to edge1.
  - Recording, switch1 off throughout: (1) fetch the tray from the yard, under the fence, into the courtyard; (2) stand on
    the ground beside the guillotine's step; pause 1; (3) walk to the archway and stop right under the fence; pause 2; (4)
    walk on to edge1 and stop close to the wall, beside where tray1 lay; pause 3; (5) jump in place several times; (6) set
    the tray down, go back under the fence to recorder1, stop.
  - Playback: (1) agent1 waits on the step until the ghost stands beside it; (2) it presses switch1, and the fence comes down
    for good; (3) it jumps onto the ghost's tray and resumes; (4) at pause 2 it hops over the lowered fence onto the front
    of the tray, and resumes; (5) at pause 3 it picks up tray1, and resumes; (6) it jumps toward terrace3 at the top of one
    of the ghost's jumps.
  - Pause 2 is A's suggestion, untested.  Without it agent1 jumps the fence while the ghost walks.
- Sources: the two heights add, and the agent on the tray picks up a loose object with its usual reach (*told*,
  cloud-bouncer).
- Result: **yes** (*told*, D, 2026-12-25; D did not say whether it was played).
- Learned: agent1 gets onto terrace3 with tray1.
- Not covered: the hop over the lowered fence and the landing on the tray (*not known* 5).


### Trial 8: the whole route

- Question: does every step look right to D, before it is played?
- Part 1, fetch tray1: trial 6, steps 1 to 6.  Skip it if tray1 is already out.
- Part 2, set up, switch1 off: (1) leave tray1 in the yard close to edge1; (2) on terrace5 turn jammer1 on gun2 through the
  east window, set down where it stood; (3) down through a hole, back to recorder1.
- Part 3, recording, switch1 off:
  1. up to terrace5's north-west quarter; ghost jammer on gate4 through the north window, set at about (21, 26);
  2. down, fetch the tray, under the fence, to the ground beside the guillotine's step; pause 1;
  3. under the fence; pause 2;
  4. edge1, beside where tray1 lay; pause 3; several jumps in place;
  5. set the tray on pressure-plate3; up to the north-west quarter again; pause 4;
  6. jammer from gate4 to gate5, through the east window; pause 5;
  7. jammer from gate5 to gun3, through the east window; down; stand on pressure-plate2; pause 6;
  8. back to recorder1, stop.
- Part 4, playback, agent1:
  1. on the guillotine's step; at pause 1 press switch1, jump onto the ghost's tray, resume;
  2. at pause 2 hop over the fence onto the front of the tray, resume;
  3. at pause 3 pick up tray1, resume, and jump onto terrace3 with one of the ghost's jumps;
  4. through gate4; set tray1 on pressure-plate1; wait at gate5 until pause 4, resume;
  5. at pause 5 walk through gate5, stop at the foot of stairs3, resume;
  6. at pause 6 climb stairs3, through the gatehouse over the sunk lowering-fence2, up to sigil1.
- Sources:
  - gate4, gate5 and gun3 from about (21, 26), and gun2 from jammer1's place: *told*, sightline review.
  - picking up the ghost jammer from the north-west quarter: 2.3 to 2.95 m, against 3.00 m (*calculated*).
  - the three weights: rules for *Pressure plate*, and the recorder rules.
  - the hop over the fence: *told*.  **The landing on the tray: neither told nor seen.**
- Checked (*calculated*): the foot of stairs3 is 10 m from gun3, so agent1 can wait there; the top of stairs3 and the
  mouth of the gatehouse are deadly until gun3 is jammed.  The ghost walks about 250 m, some 40 s at the faster walk, 80 s at the
  slower, plus the jamming and jumping, against a limit of 5 minutes.
- D's answer: **yes**, every step looks right (*told*, 2026-12-25).  That is agreement to the route, not a report of play.
- Result: replaced by trial 9 before it was reported as played.

### Trial 9: the same route with a shorter second recording

- Asked by D (2026-12-25): can the recordings be made shorter, for instance by more cycles?  Long ones are hard to follow
  accurately in the game.
- More cycles do not help (*inferred*).  Every recording starts with agent1 at recorder1, so agent1 cannot stay on terrace3
  from one cycle to the next.  tray1 could stay there on pressure-plate1, but then no tray is left on the ground for the
  ghost to lift agent1 with, or to put on pressure-plate3.  After switch1 is pressed nobody walks out to the yard, so the
  ride over the fence cannot be a cycle of its own either.
- What does help: a different use of jammer1, and a different place for tray1.  Two changes to trial 8:
  1. Part 2: jammer1 goes on **gate4** (north window, set down where it stood), not on gun2.  The ghost then need not
     visit the tower before the ride.
  2. Part 2: tray1 is left **just beyond the archway**, a step to the side, not at edge1.  agent1 picks it up from the
     ghost's tray at pause 2.
- Part 3, recording, switch1 off: (1) under the fence, take the tray, back to the ground beside the guillotine's step;
  pause 1; (2) under the fence; pause 2; (3) edge1; pause 3; several jumps in place; (4) tray on pressure-plate3; (5) up
  the tower, jammer from its place to gun2 through the north window, set at about (21, 26); pause 4; (6) jammer to gate5,
  east window; pause 5; (7) jammer to gun3, east window; down; pressure-plate2; pause 6; (8) recorder1, stop.
- Part 4, playback: as trial 8, except: at pause 2 agent1 hops over the fence and then picks up tray1; it waits on the
  west side of gate4, which is open throughout, until pause 4; it goes through, sets tray1 on pressure-plate1, walks to
  gate5, and only then resumes.  gun2 is armed again from then on.
- Saved: one walk to the tower, one ride up, one aiming of the jammer, and the walk to edge1 and back for the tray.
- Checked (*calculated*): gun2 is about 13 m from gate5 and 12 m from gate4, and kills within 6 m, so both waiting places
  are safe.  The jam lines are *told*: gate4 from jammer1's place; gun2, gate5 and gun3 from about (21, 26).
- Not known, as before: the landing on the tray after the hop.  New: picking up tray1 at pause 2 (within reach by
  calculation).
- Result: **yes, sigil1 reached** (*told*, D, 2026-12-26), with one change by D: in the last recording the ghost's jammer
  took gate4, gun2, gate5 and gun3, in that order, from the tower.  Trial 9 had left gate4 to jammer1.
- Learned: one ghost jammer is enough for all four targets of the last playback.
- Not covered: the rest of D's play was not described, neither where jammer1 stood, nor where the pauses were, nor how the
  hop over the fence went.


## Solution as played

*Told* by D: sigil1 was reached, and the order of the four jams.  The other steps are those of the printed sheet,
`play-sheet.pdf`; D named no other change, so they are taken as played (*inferred*).

Cycle 1
1. Recording: up the tower, jammer1 on gun1; pause; back to recorder1.
2. Playback: agent1 takes tray1 out through gate3 and leaves it in the yard beyond the archway.  The sheet then has jammer1
   turned on gate4.  With the ghost jamming gate4 itself, that step is not needed (*inferred*); whether D did it is not known.

Cycle 2, recording, switch1 off
1. Tray1 to the guillotine's step, under the fence, to edge1; several jumps in place; tray on pressure-plate3.
2. Up the tower: jammer on **gate4, then gun2, then gate5, then gun3** (*told*).
3. Down; stand on pressure-plate2; back to recorder1.

Cycle 2, playback
1. agent1 presses switch1 from the step, boards the ghost's tray, jumps over the lowered fence, takes tray1, and gets onto
   terrace3 at edge1.
2. Ghost on gate4: agent1 goes through and waits just beyond, about 12 m from gun2, which kills within 6 m (*inferred*,
   since the same jammer then leaves gate4 for gun2).
3. Ghost on gun2: tray1 goes on pressure-plate1, and agent1 walks to gate5.
4. Ghost on gate5: agent1 goes through to the foot of stairs3.
5. Ghost on gun3 and then on pressure-plate2: up stairs3, over the sunken lowering-fence2, to sigil1.


### Simpler recordings, found afterwards

- Cycle 1 needs no walk in the recording (*told*, D, 2026-12-26): start the recorder, pause, stop.  In playback the ghost's
  jammer holds gate3 from the start, and agent1 goes up the tower in its own time and turns the real jammer1 on gun1.
- Cycle 2, by the same idea (*inferred*, not played): start with jammer1 on gate4.  At pause 1, before pressing switch1,
  agent1 goes up and turns the real jammer1 on gun2.  The ghost's copy holds gate4 from the start, so the ghost has only
  gate5 and gun3 left to jam.  The rest must stay in the recording: the ride, the lift, the tray and the ghost on their
  plates, and those two jams, which come after agent1 has left the tower for good.


## Measuring the advisor

| | |
|---|---|
| Goal reached | yes, 2026-12-26 |
| Questions D answered without playing | at most 7 (trials 1, 2, 3, 5, 6, 7, 8); D did not say which were played |
| Trials played | 1 known, trial 9, the whole route; it succeeded.  How many attempts it took was not told |
| Key ideas | A: the three weights are tray1, its ghost copy and the ghost; a first recording to fetch tray1; the ghost's tray as the lift onto terrace3; pauses to hand over between ghost and agent.  D: jumping the lowered fence from the ghost's tray; shorter recordings; all four jams by the ghost; the empty recording |
| Errors by A | lowering-fence1 read the wrong way round, which spoiled the first order of trial 1 and trials 3 and 4: the fence's base height in the level file, 2.2 m above the ground, should have caught it.  Agreement by D to a description is not a check of it.  Cycle 1 was given a longer recording than it needed: asking of each recorded step whether the agent could do it during a pause should have caught it |
| Knowledge used | recorder rules: two of everything, and standing on a tray the ghost holds.  cloud-bouncer: the height of a held tray, and that the two jumps add |
| Stuck | at trial 3, over boarding the ghost's tray beyond the archway; D's correction ended it.  A search would not have helped, since the fence would have been modelled wrongly |
