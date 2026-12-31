# Talos Knowledge

What earlier puzzles have taught us that could change what we try in the next one.  For the
exploration advisor.  Plain language, allowed to be incomplete: an entry suggests a trial, and the
game decides.

Status: first version, 2026-12-23, drafted by A from the problem records.  **Approved by D,
2026-12-23: G12, T12, T13, and the cloud-bouncer evidence in T4 and T8; 2026-12-24: T15 to T17, and the
corner-topo evidence in G3 and G4; 2026-12-26: T18, T19, and the guillotine evidence in T8; 2026-12-28: T20, T26;
2026-12-31: T29, T30, E9, and the attic-twins evidence in T16.  Every other entry is still proposed.**


## 1. How to read this file

Never read the whole collection.  Read in this order:

1. This section and the two indexes (Sections 2 and 3).
2. The rules for the kinds of object the present level contains, and no others: from
   `doc/talos-object-rules.md`, and the G rules the index names.
3. T27, for every level, before choosing what to try; any other technique only when its obstacle is the one now met.
4. Section 6 (reasoning errors), before calling anything impossible.

So what is read depends on the level, not on how large the collection has become.

How objects behave is in `doc/talos-object-rules.md`, one section per object, named as in the index's
first column.  To print chosen sections, run from the project root:

    awk -v want='Box|Floor blower' '/^## /{p=($0 ~ "^## (" want ")$")} p' doc/talos-object-rules.md

Always print `Limits` and `Agent` too.  How objects look, and how the level file describes them, is in
`doc/simulation/talos-objects.md`, needed only when that is the question:

    awk -v want='Box|Floor blower' '/^- \*\*/{p=($0 ~ "^- \\*\\*(" want ")\\*\\*")} /^#/{p=0} p' doc/simulation/talos-objects.md


## 2. Index by object

| Section in talos-object-rules.md | Entry in talos-objects.md | Also read |
|---|---|---|
| Window and fence | Wall, Iron fence, Window | T7, T8 |
| Gate | Gate | T3, T4, T6, T17, T18, T21 |
| Locked gate and key | Locked gate, Key | |
| Screen | Entrance screen, Screen inside a puzzle | |
| Transmitter and receiver | Transmitter, Receiver | rules G1, G2; T1 to T4, T13 |
| Connector | Connector | rules G3 to G5; T1, T2, T15, T16, T29 |
| Jammer | Jammer | T6, T18, T19, T21, T22 |
| Pressure plate | Pressure plate | T6, T10 |
| Box | Box | rules G6 to G8; T5 |
| Tray, Pedestal | Platform | rules G7, G9, G11, G12; T4, T8, T12 |
| Floor blower | Floor blower | rule G10; T11 to T13 |
| Wall blower | Wall blower | T10 |
| Recorder | Time recorder | `tech/Recorder-ghost operations in the Talos Principle.txt`; T8, T9, T18, T19, T24, T26, T28 |
| Mine | Mine | T10, T20, T22 to T25 |
| Buzzer | Buzzer | T5, T23, T25 |
| Sigil | | |
| Second agent | Second agent | T30 |
| Fan | Fan | T11 |
| Angled blower, Repeater, Switch, Ladder, Axe, Tree, Turret | the same name, where there is one | Turret: T18, T20, T24; Ladder: T30 |


## 3. Index by obstacle

| Obstacle | Technique |
|---|---|
| Two beams cross and only one survives | T1, T2 |
| No spot is clear to both the transmitter and the receiver | T29 |
| The way ahead is one-way, and other goals remain | T30 |
| The way in needs an arrangement that the goal must undo | T15, T17 |
| There are too few connectors for the receivers | T16, T17 |
| A gate is open only while I stand somewhere else | T3, T4, T13 |
| A beam that must be cut is out of a body's reach | T4 |
| An object is needed where I cannot carry it | T5, T7, T10 |
| Objects must go on a tray I am holding | T12 |
| A blower must be off, or a gate open, for a few seconds | T13 |
| An object is needed for two jobs at once | T6, T9, T19 |
| There are too few jammers for the gates, guns and mines | T18, T19, T21, T22 |
| A gun guards the way and no jammer can reach it | T20, T24 |
| A patrolling mine or buzzer is in the way and no jammer is free | T20, T23, T25 |
| The needs form a circle: each thing needs another first | E6, T20, T27 |
| A gate or fence closes the way for the agent, but was open during the recording | T8 |
| A recording is long or hard to carry out | T19 |
| It is unclear what the ghost should do, and what the agent | T26 |
| Two things must hold at once, and it is unclear which one the ghost should hold | T28 |
| It is unclear which subgoal to work on, or how to break one down | T27 |
| A place or an object is too high | T5, T8, T11, T14 |
| One moment needs more bodies than there are | T9 |


## 4. General rules that go with several objects

Marks: *seen*, *told* (D), with the puzzles they come from.  A rule from one puzzle only is tested
in the present level before a plan depends on it.

- G1. A receiver can have a charging delay: its beam must rest on it for a time before it lights.
  The time is set by the level.  Check each receiver.  (told, cloud-bouncer)
- G2. A controller can work the other way round: a gate that opens when its receiver goes dark.
  Check which way each one works.  (seen, cloud-bouncer; told, escort-mission gate9)
- G3. A connector fed directly by a transmitter takes that color over a color passed on by another
  connector, whichever came first.  (seen by D, holding-the-trigger; told, corner-topo)
- G4. A connector reached by two transmitters of different colors is dark, unless one of the two
  beams is cut on the way; then it takes the other color.  (told, holding-the-trigger; the
  exception game, corner-topo)
- G5. A connector standing on a launched box keeps its pairings and its beam in flight.  (told,
  holding-the-trigger)
- G6. The agent can jump up onto something about 1.45 m higher.  A jump in place raises its feet 1.25 m.  All the
  measured limits are in `doc/talos-object-rules.md`, *Limits*.
- G7. A held tray's top is about 2.05 m above its holder's feet; a box is 1.00 m high.  (seen, cloud-bouncer)
- G8. The agent can jump straight from one box top to another.  (told, 2026-12-10)
- G9. An axe is too light to press a pressure plate; a box, tray, connector, jammer and fan are
  heavy enough.  (axe told, the others used in escort-mission)
- G10. A floor blower's stream holds a box by its base higher than it holds an agent by its feet, by
  about 1 m, and a stack rides whole.  (seen and told, cloud-bouncer)
- G11. From the ground, the agent can neither put an object on a tray someone is holding nor take one
  off it.  It must be raised.  (told, 2026-12-09)
- G12. A tray must be held before objects can be put on it.  It cannot be loaded on the ground and
  then picked up.  (told, cloud-bouncer)

Beams, crossings and carried connectors: `doc/simulation/operations.md`, *Game behaviour worth
knowing*.


## 5. Techniques

*Game*: worked in the game.  *Told*: D's account of the game.  *Engine*: a validated plan, not
recorded as played.

**T1. Switch which beam survives.**
When two beams cross and the wrong one is cut.  Stand in the surviving beam for a moment, wait for
the other to establish itself, and step out.  It holds only if the other then protects itself, for
example by cutting the first one nearer its source.  Game: intersect.

**T2. Take one beam out of the other's area.**
When two needed beams compete at every crossing.  Look for a route for one of them through another
room or window, by moving the connector that feeds it.  Game: intersect.

**T3. Replace your body with something that stays.**
When a gate is open only while you stand in a beam or on a plate.  Find an object or a beam
arrangement that does the same job after you leave.  Game: intersect gate2.

**T4. A moment may be enough.**
When a condition cannot be held.  Ask whether it needs to hold or only to happen once.  Example: the
agent holding a tray with a box on it jumped in place, the box broke a beam above its head, and the
gate opened long enough to pass.  Told: escort-mission gate9.  Game: cloud-bouncer gate1, from a stack
in a stream.

**T5. Use a moving thing as a carrier.**
When an object or the agent must get past something.  A buzzer carried a box, and the agent on that
box could jump over a closed gate.  To stop a buzzer where it is wanted, jam it or set an object on
its line.  Told: escort-mission.

**T6. Hand a job over.**
When an object is needed elsewhere but is holding something open.  Put a second object on the same
job first, then take the first away.  One jammer can hold a gate while its own weight presses a
plate.  Engine: claustro-topo.

**T7. Treat walking, reaching and seeing separately.**
When a boundary stops the agent.  Ask of each opening whether the agent, an object, a beam and a
sightline pass.  An object can often be set down or taken through a window.  Engine: claustro-topo.
Told: leap-of-faith, escort-mission.

**T8. Let the ghost lift you.**
When a place is out of reach and there is a recorder and a tray.  The live agent can stand on a tray
the ghost holds, and is carried with it.  Game: leap-of-faith; cloud-bouncer, where the ghost carried
the agent, its tray and two boxes up a stairway and up a stream.
The ghost can also jump in place, which raises the agent on its tray another 1.25 m for a moment: enough to
take an object, with its usual reach.  Told: cloud-bouncer's two boxes.
It can take the agent past a barrier as well.  Record the ghost while the barrier is open; in playback it walks through
the closed one, and the agent jumps over it from the tray.  A pause right at the barrier may make the landing easier.
Game: guillotine, a fence across the lower half of an archway.

**T9. Count each object twice.**
When there are too few objects and there is a recorder.  In playback, every object has a ghost copy
that has weight, blocks beams and works.  The live agent cannot stand on a copy or move it.  If one
recording is not enough, make another from the improved position.  Game: leap-of-faith (two
recordings).

**T10. Send a weight to a plate.**
When a plate cannot be held by anything you carry there.  See whether a blower's stream ends at it,
and what the stream could push.  Game: leap-of-faith (a mine).

**T11. Move the lift.**
When a high place has a fan mount or gears beneath it.  Take a removable fan from where it is and
mount it there.  Engine: phobia-topo.

**T12. Load a held tray in a stream.**
When objects must go on a tray the agent is holding and nobody else can put them there.  Put the boxes
in a floor blower's stream, then jump onto the blower holding the tray: the tray comes up under them.
Game: cloud-bouncer.

**T13. Use the charging delay.**
When something must stay dark, off or open for a few seconds after you leave a beam.  A receiver with a
charging delay (G1) stays dark for that time after its beam returns.  Cut the beam, then run.  Measure
the delay and the distance first.  Game: cloud-bouncer, used twice: to board a box on a stopped blower,
and to reach gate1.

**T14. Leap from a flying ghost.**
When a high place is too far from the lift.  Ride up on the ghost's tray, standing on boxes.  As the ghost
jumps toward the place, run and jump forward off the tray.  Game: cloud-bouncer sigil2.

**T15. A connector as a switch.**
When the way in needs an arrangement that the goal must undo.  Pair a connector with a transmitter only so
that its beam cuts another beam, and place it where the agent will be at the end.  Picking it up lets the
other beam through.  With G3, a connector fed both colors then changes color: it carries the passed-on color
while its transmitter is cut, and the transmitter's own color afterwards.  Told and engine: corner-topo.
Setting a connector down can work the switch too: pair it with a second transmitter only for the beam that
this draws.  Where that beam crosses another, both stop, and the connector keeps its first color (G4).  Game:
corner-topo, second half.

**T16. One connector, two jobs in turn.**
When there are too few connectors.  Pair one with receivers of both colors.  It lights the first while it has
one color; once that job is done, change its color (T15) and it lights the second.  Game: corner-topo, where
connector3 was red for gate2 and then blue for gate3.  Also attic-twins, where connector3 stood at one spot, blue for gate5 and then red
for gate6.

**T17. Let the way in close behind you.**
When everything seems needed at once.  Ask which conditions must still hold after the agent has passed, and
use what held the others for the next obstacle.  First check that the way back is not needed.  Game:
corner-topo, where gate2 closed as gate3 opened.

**T18. One jammer, several jobs in turn.**
When there are more gates and guns on the way than jammers, and one place sees them all.  Each needs to be jammed only
while the agent passes it.  The ghost stays at the jammer and turns it from one to the next, with a pause after each;
the agent resumes the ghost when it stands at the next one, clear of what is about to come back on.  Game: guillotine,
gate4, gun2, gate5 and gun3 with one ghost jammer.

**T19. Record as little as possible.**
For every recording.  A long recording is hard to carry out accurately, while playback under a pause has no hurry.  So
begin with the shortest recording there is: start, pause, stop.  It already gives a second copy of every object, each
still doing its job, and frees the real ones.  Then add to the recording only what the ghost itself must do, such as
lifting the agent, standing on a plate, or acting while the agent is out of reach; the agent does the rest during
a pause.  Told: guillotine's first cycle, where the ghost's jammer would hold gate3 while the agent turned the real one on
gun1.


**T20. Let a mine destroy the gun.**
When a gun guards the way.  A mine that comes within about 2 m of a gun, measured flat, is shot by it, and the explosion
destroys both.  So look for a mine that can be brought there: one whose patrol path ends near the gun once a gate on the
path is opened, or one that a blower can push.  Two dangers go at once.  Game: garden-paradox, where opening
gate1 and gate2 was enough: mine1 rolled to gun1 by itself, on its first pass.
With two mines and one gun, ask first which mine the gun should take: the gun can remove one danger only.  Read each mine's
`TurretDetonationRange` in the level file; one that the designer has changed is a hint.  Game: garden-paradox, where a jammer held mine1 while gun1
destroyed mine2.


**T21. Two gates in a row need two jammers.**
When two gates that only a jammer opens stand one behind the other.  One jammer cannot do it from in between: to fetch it,
the agent walks back through the first gate, which closes (told, garden-paradox).  Jam the first gate, make an empty recording
(T19), and let the ghost's jammer hold it.  Then aim the real one through the open first gate at the second.  Game:
garden-paradox gate5 and gate6.

**T22. Freeze a patrol with a ghost jammer.**
When a patrolling mine or buzzer must stay stopped while the only jammer is needed elsewhere.  Jam it where it is harmless,
from out of its reach, then make an empty recording (T19): the ghost's jammer keeps it stopped, and the real one is free.
Game: garden-paradox, mine2 and later mine1.

**T23. Shut a patrol in with an object.**
When a patrolling mine or buzzer must stay out of part of its path.  A real object standing on the path turns it back, so one object can
keep it in a harmless stretch for good.  It must be a real one: a mine ignores a ghost's object (played, garden-paradox trial 5).  So
the live agent has to set it down, while the mine is out of reach or jammed.  Told: garden-paradox.

**T24. Let only the recording remove a danger.**
When a danger must be out of the way for one errand but is needed afterwards, such as a gun that is to destroy another mine.  Destroy it
during the recording and do the errand there.  When the recording stops, the danger is back, but the ghost still does the errand in
playback, through closed gates too.  The agent must keep the ghost from destroying the danger again, for example by standing in the beam
that would let the mine out.  Ask what the errand leaves behind: a locked gate opened by the ghost's key stays open.  Mines and guns
ignore the ghost in playback, so no danger stops it.  Game: garden-paradox gun1.

**T25. Run behind a patrol, with the beams out of its way.**
When a mine or buzzer patrols the very way the agent must take, and nothing is left to stop it.  Set the connector beside its path, where
none of the beams that matter crosses the path, while the patrol is at the far end.  Feed a receiver whose beam it must cut from two connectors,
so that it never cuts both at once.  Then wait out of its reach until it has come back past the way in and is still rolling away, and run
ahead of it.  Give the start by a landmark the agent can see.  Game: garden-paradox, mine1.

**T26. Plan a recording cycle from what must hold, not from who acts next.**
For every cycle.  The ghost can contribute in three ways, and only the third is taking turns:
- *Its objects hold something.*  Each ghost object keeps doing what the real one was doing when the recording started.  The ghost
  itself need not act, and the real object is free for another job (T9, T19).
- *It runs an errand.*  It repeats its script whatever has changed since, past dangers and through closed gates (T8, T24).
- *It takes turns with the agent.*  An action of one needs something the other does first (T18).

So plan in this order:
1. Name the decisive action, the one the cycle is made for, and list what must be true for it (T27).
2. For each item, name what makes it true: a real object, a ghost object, the ghost or the agent itself, or a lasting change such as an
   opened locked gate.  Where one real object and its ghost copy share two jobs, T28 says which does which.
3. Set up before the recording what the ghost's objects are to hold.  This is also what the cycle before must leave behind.
4. Record only the errands, and the turns, that the agent cannot do itself in playback.
5. Work out the order last.  Put a pause only where an action of the ghost must wait for the agent.
6. Check what remains when the playback ends: real objects and lasting changes stay, ghost objects vanish.

Example, garden-paradox cycle 3, with the walk to sigil1 as the decisive action.  The gates are four jobs, for two real
objects and their two ghost copies; the recording is empty.

| Must be true | Made true by |
|---|---|
| gate1 and gate2 open | the ghost's connector at location8, and the real connector1 at location19 while mine1 cuts the ghost's beam |
| gate3 and gate4 open | the real connector1 at location19 |
| mine1 out of reach | the agent's timing (T25) |
| gate5 open | the ghost's jammer at location1 |
| gate6 open | the real jammer1 at location1 |

Drawn from garden-paradox after it was solved; not yet used to find a plan.

**T27. Work backward to choose subgoals, forward to reach them.**
For every puzzle.  A subgoal is a condition on the way to the goal: only what matters, not the whole situation.  Break the goal down
into subgoals, and ask of each one:
- *Is it enough to achieve it once?*  Then it stays done, such as a locked gate opened with its key.  Such subgoals can be taken one after
  another.  But what is achieved during a recording is undone when the recording stops, unless the ghost does it again in playback.
- *Or must it be held?*  Then it lasts only while some object keeps doing its job, such as a gate that a jammer opens.  Subgoals that
  must be held at the same time compete for the objects, so count the objects.  A shortage is where a ghost copy is needed (T9).

Then use both directions, each for what it does best:
1. *Backward first, briefly.*  Near the goal only a few things must be true, while at the start many things can be done and most lead
   nowhere.  List what the last steps need, count the objects, and note what must not be used up early (E7).  With a recorder, what one
   cycle needs at its start is the subgoal of the cycle before it.
2. *Then forward.*  Work out the actual steps from where things stand.  This shows whether a subgoal can be reached at all.  When the
   objects run out, start a new recording from there.
3. *When backward leads to a circle or a dead end, stop.*  It uses only the ways already known to achieve a subgoal.  Ask what each object
   and danger in the level can do (E6), and test it in play.

Forward alone is often enough when the obstacles stand in a row and nothing can be used up for good.  Backward is the harder of the two:
it means imagining a situation not yet reached and keeping several subgoals in mind at once, and a subgoal can look reasonable and still
be out of reach.
Example, garden-paradox.  Backward first gave a circle: gate5 and gate6 need jammer1, which needs key1, which is behind gun1, which only
a jammer disarms.  D's idea of what mine1 can do to gun1 ended it.  Forward then used gun1 up on mine1.  Backward again showed that
gate5 and gate6 take both the real jammer and its ghost copy, so that none is left for mine2, and gun1 must be saved for it.
From a discussion with D, 2026-12-29.  A's judgment, mainly from this one puzzle: a guideline, not a tested rule.

**T28. Which of two jobs the ghost's object holds.**
When one real object and its ghost copy must hold two things at once.  Ask of each job whether it can be set up while the other is not
yet done:
1. *One depends on the other.*  The ghost's object holds the one that can be set up first, and the real object the one that depends on
   it.  Until playback there is only the one object, so the ghost's job must be possible with that one alone.  Game: garden-paradox.
   gate5 can be jammed from location1 with gate6 closed, but gate6 only through the open gate5: gate5 is the ghost's.  The connector at
   location19 gets its beam from the one at location8: location8 is the ghost's.
2. *Neither depends on the other.*  If the agent must be elsewhere when a job is needed, that job is the ghost's, and is recorded.
   Game: guillotine, where the ghost stayed in the tower and jammed for the agent below (T18).  If the agent can do either, the ghost's
   object holds what the real one is already doing, since that needs only an empty recording (T19).  Told: guillotine's first cycle,
   where the ghost's jammer would hold gate3 and the real one go on gun1.  As played it was the other way round; that worked too, but
   the recording was longer.
3. *Each depends on the other.*  Neither can be set up first with that object.  Look for another place to stand, another object, or
   something the ghost can do during the recording.

Working forward gives the same answer to case 1: the last job done before the objects ran out is the ghost's, and the next one the
real object's.

Then check:
- Can the agent get to the real object in playback?  It starts where its ghost copy starts.  In garden-paradox cycle 3 jammer1 was at
  location1, so gate1 to gate4 had to be opened first.
- Must the job still be done after the playback ends?  Then it needs the real object, since the ghost's vanish.
- Must the object stop a mine or buzzer with its body?  Then it must be real (T23).

When a check fails in case 1, do not swap the two, since the dependency remains.  Change the plan, for example by adding a cycle.
From a discussion with D, 2026-12-29.  Derived from the recorder rules, and checked afterwards against garden-paradox and guillotine;
not yet used to find a plan.

**T29. Feed a connector from another connector.**
When no spot is clear to both the transmitter and the receiver.  Let a second connector take the color and pass it on.  The first then has
to clear only its receiver and the second connector, and can stand where the transmitter is hidden.  Check that the second connector,
which may have to stay behind, does not send a beam across one needed later.  Game: attic-twins, gate3.

**T30. Do what can be done here before a one-way passage.**
When a ladder or a closing gate lies ahead and another goal remains.  Before going on, ask what that goal needs from this side, above all
what this agent can open for the other one.  Game: attic-twins, where agent1 stayed above ladder2, though the first goal was already open
below, and let agent2 through gate5 and gate6 from there.


## 6. Reasoning errors

- E1. **"Only from here."**  Intersect was stuck on a belief that a beam had only one route.  Nobody
  had checked every walkable area.  Check all of them before relying on an "only".
- E2. **A plan on untested beliefs.**  In holding-the-trigger, plan after plan failed on a belief that
  could have been tested by itself first.
- E3. **A rule wider than its evidence.**  In escort-mission A turned one case into a general rule about
  loads on a tray, and it hid the plan.
- E4. **A number nobody measured.**  Escort-mission had five wrong heights, found only after searches
  failed.  Check each height that decides a climb, a reach or a beam.
- E5. **"One object short."**  A shortage usually means a job has been missed that one object can do
  twice, or that need not be done at that moment.  Example: crelay-topo, escort-mission.
- E6. **"Only a jammer stops a gun."**  In garden-paradox the needs formed a circle, because A saw only one way to deal with a
  gun.  When needs form a circle, take each obstacle in it and ask what else in the level could remove it, the other
  dangers included: a mine can destroy a gun (T20).
- E7. **The first way that works.**  In garden-paradox gun1 was destroyed with mine1, and the gun was then no longer there for
  mine2, the harder danger.  When something can be used once, ask what else needs it before using it.
- E8. **A setting read by its name only.**  A took `TurretDetonationRange` for the distance at which a mine kills an agent.  That is
  `KillDistance`, a setting of its own.  List all settings of an object before giving one a meaning.
- E9. **"This object must be used before I leave it."**  In attic-twins A listed three places for connector1 before the one-way ladder,
  and not the choice of leaving it alone.  D pointed that out, and by calculation it was the better choice: the connector beyond the
  ladder can do the same job, and can still be moved.  When listing moves, include leaving each object as it is.


## 7. Adding to this file

Whenever something new is learned about a puzzle, from D, from play or from a file, A asks at once, without being told:
could this matter in another puzzle, or is it a case of something more general?  If so, A adds it to the right file in the
same turn and tells D, who corrects it (D, 2026-12-28).  Every entry carries its mark (*told*, *game*, *engine*, or *on
paper* when it is not yet tried), and an entry that D has not reviewed counts as proposed.

1. A fact true of one level only stays in that problem's record.  How a kind of object behaves goes in
   `doc/talos-object-rules.md`; a general rule, technique or reasoning error goes here.
2. A new entry must be able to change what we would try in another puzzle.  Otherwise leave it out.
3. Look for an existing entry first.  A second case adds a puzzle's name to that entry, not a new entry.
4. When a rule fails, add the condition that explains the failure.  Keep the rule if the rest holds.
5. When several rules turn out to be cases of one, replace them with the one.
6. Every entry is reached from an index.  When a section outgrows a comfortable read, split it by object
   or by obstacle into its own file, and let the index point there.
