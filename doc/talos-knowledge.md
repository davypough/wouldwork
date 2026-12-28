# Talos Knowledge

What earlier puzzles have taught us that could change what we try in the next one.  For the
exploration advisor.  Plain language, allowed to be incomplete: an entry suggests a trial, and the
game decides.

Status: first version, 2026-12-23, drafted by A from the problem records.  **Approved by D,
2026-12-23: G12, T12, T13, and the cloud-bouncer evidence in T4 and T8; 2026-12-24: T15 to T17, and the
corner-topo evidence in G3 and G4; 2026-12-26: T18, T19, and the guillotine evidence in T8; 2026-12-28: T20.  Every other entry is still proposed.**


## 1. How to read this file

Never read the whole collection.  Read in this order:

1. This section and the two indexes (Sections 2 and 3).
2. The rules for the kinds of object the present level contains, and no others: from
   `doc/talos-object-rules.md`, and the G rules the index names.
3. A technique, only when its obstacle is the one now met.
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
| Connector | Connector | rules G3 to G5; T1, T2, T15, T16 |
| Jammer | Jammer | T6, T18, T19, T21, T22 |
| Pressure plate | Pressure plate | T6, T10 |
| Box | Box | rules G6 to G8; T5 |
| Tray, Pedestal | Platform | rules G7, G9, G11, G12; T4, T8, T12 |
| Floor blower | Floor blower | rule G10; T11 to T13 |
| Wall blower | Wall blower | T10 |
| Recorder | Time recorder | `tech/Recorder-ghost operations in the Talos Principle.txt`; T8, T9, T18, T19 |
| Mine | Mine | T10, T20, T22 |
| Buzzer | Buzzer | T5 |
| Sigil | | |
| Fan | Fan | T11 |
| Angled blower, Repeater, Switch, Ladder, Axe, Tree, Turret | the same name, where there is one | Turret: T18, T20 |


## 3. Index by obstacle

| Obstacle | Technique |
|---|---|
| Two beams cross and only one survives | T1, T2 |
| The way in needs an arrangement that the goal must undo | T15, T17 |
| There are too few connectors for the receivers | T16, T17 |
| A gate is open only while I stand somewhere else | T3, T4, T13 |
| A beam that must be cut is out of a body's reach | T4 |
| An object is needed where I cannot carry it | T5, T7, T10 |
| Objects must go on a tray I am holding | T12 |
| A blower must be off, or a gate open, for a few seconds | T13 |
| An object is needed for two jobs at once | T6, T9, T19 |
| There are too few jammers for the gates, guns and mines | T18, T19, T21, T22 |
| A gun guards the way and no jammer can reach it | T20 |
| The needs form a circle: each thing needs another first | E6, T20 |
| A gate or fence closes the way for the agent, but was open during the recording | T8 |
| A recording is long or hard to carry out | T19 |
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
connector3 was red for gate2 and then blue for gate3.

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


**T21. Two gates in a row need two jammers.**
When two gates that only a jammer opens stand one behind the other.  One jammer cannot do it from in between: to fetch it,
the agent walks back through the first gate, which closes (told, garden-paradox).  Jam the first gate, make an empty recording
(T19), and let the ghost's jammer hold it.  Then aim the real one through the open first gate at the second.  On paper:
garden-paradox gate5 and gate6.

**T22. Freeze a patrol with a ghost jammer.**
When a patrolling mine or buzzer must stay stopped while the only jammer is needed elsewhere.  Jam it where it is harmless,
from out of its reach, then make an empty recording (T19): the ghost's jammer keeps it stopped, and the real one is free.
On paper: garden-paradox mine2.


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
