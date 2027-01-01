# Wouldwork Diagram Advisor

> **Purpose:** Map a Talos puzzle's layout, objects and wiring into one accurate draw.io
> diagram, with a list of candidate standing locations, as the supplied problem for the
> [problem advisor](problem-advisor.md).  The diagram is built from the puzzle's Workshop
> level file where one exists, and settled by a few targeted checks in the game.
>
> **Entry:** Invoke this standalone procedure directly, for a new Talos puzzle or to resume
> one whose mapping is unfinished.  It covers mapping only: problem definition, spec writing
> and solving belong to the other advisors and need their own authorization.

> **Status:** Written 2026-12-06 from the method used on corner-topo, intersect and
> leap-of-faith, previously spread over `doc/simulation/operations.md`, `mapping-design.md`
> and the problem Briefings.  First followed from start to finish on a new puzzle with
> escort-mission (2026-12-13/14); followed again on cloud-bouncer and, through Stage 4, on guillotine (2026-12-24).

**Companion documents.**  `doc/simulation/talos-objects.md`, the object catalog: how each
kind of object looks, how the level file gives its place and size, and how it treats walking,
reach and beams.  The script docstrings in `doc/simulation/`: the exact rules (grid,
tolerances, tie-breaks).  `doc/simulation/mapping-design.md`: why the method has its shape,
and its open questions.  `doc/simulation/operations.md`: setting up computer use, and the
in-game solving session that follows.  `tech/`: how an item operates in a puzzle.


## 1. Purpose and entry

When starting after reading this advisor, make the first response exactly the following
greeting unless the opening prompt already names the puzzle:

> Welcome to the Wouldwork Diagram Advisor. Please give the Talos puzzle's name, its episode, and the problem name to use.

If the opening prompt names the puzzle or points to an existing problem directory, skip the
greeting and begin.  For a resumed problem, read its `Handoff.md` and continue from its next
step.  Do not precede the greeting with a summary of this document.

**Place among the advisors.**  This advisor comes first, and only for Talos puzzles.  It
establishes the facts of a level: where every wall, opening and object stands, what controls
each gate, and from where each fixture can be seen.  To solve the puzzle by playing it, the
[exploration advisor](exploration-advisor.md) follows directly.  To solve it with the engine, the
problem advisor turns those facts into an agreed problem description, and chooses which candidate
locations the model keeps (Section 11).  The later advisors build the spec, search it, and solve by subgoals.

**What it produces.**  All in `doc/problems/<problem-name>/` (Section 10):
- `<problem-name>-level.drawio`: the one diagram of the level, with the candidate locations
  drawn on it;
- `<problem-name>-level-names.json`: D's names and every settled item;
- `<problem-name>-level-checks.txt`: what the level file leaves unsettled, empty when done;
- `<problem-name>-level-locations.txt`: the candidate locations, each with its reason and
  sightlines;
- the Briefing's mapping sections and a current `Handoff.md`.

**Stages.**  A Workshop puzzle goes through five stages, each ending at something D can
check: the level file read (Section 3), the frame and diagram (Section 4), the check list
settled in game (Section 5), candidate locations proposed (Section 6), and their sightlines
checked in game by A and approved by D (Section 7).  A campaign puzzle has no level file, so a visual survey
replaces the first three stages (Section 8).

**Roles.**  A reads the level file, runs the scripts, and drives the photo-mode camera and
the agent for the in-game checks, the sightlines included.  A asks D before first taking control in a
session, says so each time after that, and releases control at the end of every turn.  D confirms or
renames A's proposed names, tells the game rules A cannot see (what a jammer passes, what a gate needs),
and approves the results.  Each fact is marked *file* (level file), *seen* (screenshot), *told* (D) or
*assumed*.  A asks D only about what the file and the screen cannot settle.


## 2. Inputs and setup

**What D supplies.**  The puzzle's name as the game shows it, its episode, and the problem
name: an existing one under `doc/problems/`, or the name to use for a new problem.  D also
says whether it is a Workshop puzzle or a campaign puzzle.  A Workshop puzzle has a level file
(Section 3); a campaign puzzle does not, and is surveyed visually (Section 8).  If D is
unsure, the game's pause menu settles it: a Workshop puzzle shows *View in Workshop*.

**Reading first.**  A reads the project memory preferences, this advisor, and any existing
records in `doc/problems/<problem-name>/`.  A approaches the puzzle as new even when records
exist.  For a new problem, A creates `doc/problems/<problem-name>/` with a `Briefing.md` and
a `Handoff.md` once D has given the name.

**Finding the level file.**  Subscribed Workshop episodes are on disk at
`E:\SteamLibrary\steamapps\workshop\content\2806640\<workshop-id>\`.  Each holds a
`.episode` file, which gives the episode and level names, and one `<n>.level` file per
level, sometimes one folder down (Purgatory: `3461471728\DemoEpisode_0\`).  Names may be
stored as UTF-16 text, so search with both `strings` and `strings -el`.  One level file can
hold several puzzles: intersect is one puzzle in `0.level` of episode 3825368258, which holds
that episode's whole world.  So A first finds the level file containing the puzzle's name
(the Puzzle Name on its entrance barrier), and Section 3 then finds the puzzle inside it.
The Workshop folder lies outside the wouldwork folder, so A asks D to connect it for the
session.

**Where A works.**  The scripts are Python 3 programs in `doc/simulation/` and run in the
Linux VM on D's computer, where the connected folders are mounted.  Their intermediate files
(the actor list and the traits file, Section 3) are kept in a working folder in the VM's home,
such as `~/lof` for leap-of-faith, not in the wouldwork folder; they are rebuilt from the
level file when lost.  Only the four `-level` files go in the problem directory.

**Computer use.**  Only the in-game checks (Section 5) and a campaign survey (Section 8) need
the game.  Set it up as in `operations.md`, *Setup*: D starts the game in the puzzle, and A
loads the computer-use skill, asks for access to both the game and its running program, takes
one screenshot to confirm, and releases the lock at the end of every turn.  Section 5 gives
the game settings the checks need.


## 3. Stage 1: Level file

A Workshop level file uses Unreal's tagged-property serialization.  Two scripts read it, run
in the working folder in the VM (Section 2):

```
python3 talos-level-actors.py <n>.level actors.json
python3 talos-level-traits.py <n>.level actors.json full.json
```

The first lists every placed actor: its class, display name, ActorID, translation, rotation
(a quaternion) and scale.  The second adds each actor's device properties, such as
`Activators` (the ActorIDs of its controllers), `Boolean Operator` and `Puzzle Name`.  The
later scripts read `full.json`.

**Finding the puzzle.**  A level file can hold many puzzles.  The one wanted is found by the
`Puzzle Name` on its entrance screen (an `EditorPlasmaBarrier`, the purple field at the
entrance).  Record the screen's display name and ActorID (leap-of-faith: Plasma Barrier 16,
ActorID 1761).  The puzzle's objects are the actors around it, out to its enclosing walls;
Section 4 fixes the exact rectangle.

**Units and classes.**  Positions are in centimetres on the editor's 100 cm grid, with X and
Y the ground plane and Z the height.  Display names are partly French and unreliable, even
for colour, so an object is identified by its class (`BP_EnergyReceiver_Red_C` is a red
receiver).  How each class gives its place and size, and how it treats walking, reach and
beams, is in `talos-objects.md`.

**What the file settles.**  The file is exact.  It gives the size and place of walls,
fences, windows, gates and screens; the positions of transmitters, receivers, plates and
ladders, and the starting places of movable objects; and the wiring, through each device's
`Activators` and `Boolean Operator` (intersect: gate4 opens on its red receiver AND its
plate).  Where a spec or hand diagram of the puzzle already exists, the file wins:
intersect's hand diagram was stretched about 1.25 times along one axis, and its spec's
apparatus was off by up to 1.9 spec units.

**What it cannot settle.**  Two kinds of fact are left for the check list (Section 5):
- decor standing in a wall line (intersect's altar), which has no size in the file;
- the look and behaviour of a class not met before.

A class with no entry in `talos-objects.md` is new.  The diagram script draws it as an orange
diamond at its translation, and the check list reports it.  Its look and behaviour are settled
in game or told by D; then it goes into the catalog, and onto the Briefing's list of new
objects when tech/ has no type for it (Sections 10 and 12).

**Record.**  The Briefing's *Level file* section opens with the source: the episode name and
Workshop id, the level file, and the entrance screen's Puzzle Name and ActorID.  Every fact
in it is *file* unless marked otherwise.  The areas and apparatus are described once the
frame is fixed, in diagram metres (Section 4).


## 4. Stage 2: Frame and diagram

**The frame.**  Every diagram is a true top view, never mirrored, with 1 drawn square = 1 m.
It is turned so that up (north) is the direction the agent walks when it first enters the
puzzle through its entrance screen.  The turn is `frame_yaw` in the names file, in degrees
(omitted = 0, which puts up along game +X).  The script first turns the level by
`-frame_yaw`, so the rectangle and the spans in the names file are given in the turned frame,
while the check list still prints true game centimetres.  A puzzle built off the game axes
needs its build angle in `frame_yaw`.  Corner-topo's walls are all 6.3 degrees off the axes
and the agent enters walking game -X, so its `frame_yaw` is 186.3; leap-of-faith was built at
45 degrees and entered walking game yaw 45, so its `frame_yaw` is 45.  The check list reports
a frame that breaks the rule, and the in-game checks confirm it from the agent's yaw at the
entrance (Section 5).  Intersect's diagram predates the rule and uses up = game +X.

**The rectangle.**  `gx0 gx1 gy0 gy1` bound the puzzle in the turned frame, in centimetres,
just outside its enclosing walls; the diagram's metres count from (`gx0`, `gy0`).  Turning a
frame by 180 degrees negates the rectangle (corner-topo: 9899 13199 882 5082).  A quick PNG
plan of a region helps choose it:
`python3 talos-level-plan.py full.json out.png x0 x1 y0 y1`.  The plan is a working aid
only, not a record.

**The diagram.**  From the working folder:

```
python3 talos-level-drawio.py full.json <problem-name>-level.drawio gx0 gx1 gy0 gy1 <problem-name>-level-names.json
```

with the output and names file in the problem directory.  It writes the diagram and, beside
it, the check list `<problem-name>-level-checks.txt` (Section 5).  The script:
- merges walls into straight runs of one height, names each run (wall1, wall2, ...) in a
  fixed order, and marks each point where the height changes along a line, so segments of
  different heights can carry different capabilities;
- keeps iron fences apart from walls, since selection sees through a fence but nothing else
  does (D, 2026-12-11): fence runs of one base and top are named fence1, fence2, ... in the
  same order, and a wall with a fence on top becomes a wall run and a fence run whose base is
  the wall's top.  A low fence with a fence hung above it is an open window;
- reads each transmitter's and receiver's facing from its rotation in the file (its rotated local +Z
  axis; D, 2026-12-21), and draws one with no wall right behind it at its own point;
- extends a gate or screen over a gap under 1 m at either end, out to the wall it spans, so
  no separate post is drawn (a post acts as a wall, and the gate or screen now covers it; the
  post lengths go with it, so the locations script still treats the posts as walls).  Windows
  and lowering fences keep separate posts, since extended they would pass beams or open where
  the posts stand;
- places the labels so they overlap nothing where possible, and lists any overlap left at
  the end of the check list.

Its docstring gives the details; what the diagram must look like is in Section 9.  The script is run again whenever
the names file changes, and the candidate locations are added again after each run
(Section 6).

**The names file.**  `<problem-name>-level-names.json` holds what A and D settle, so a
re-run keeps it:
- `title`, and `frame_yaw` (above);
- ActorID to name, for every object of the puzzle;
- `unknown`: spans not yet settled, which block walking and sight until they are;
- `walls`: spans settled as walls by inspection, drawn as walls; a span may carry a note after
  its label, which goes in the tooltip only, so the diagram shows just the short label;
- `open`: spans settled as open, not drawn;
- `settled`: ActorID to a note, for a facing or identity that is settled, so it leaves the
  check list;
- `edges`: the faces between two floor levels, each `[x1, y1, x2, y2, name, note]`, named edge1, edge2, ...
  from the lowest up; the note gives the two levels and any parapet's top (cloud-bouncer);
- `extra`: objects with no actor in the file, each with its name, kind, host ActorID and a
  note (leap-of-faith: tray1, on pedestal1);
- `hover-height`: a blower's measured hover height, `[height of the agent's feet above the ground, note]`, used
  in place of the level file's.  The file's is too high for an agent: cloud-bouncer's stream tops out at 5.6 m but
  holds the feet at 4.7 m, the middle of the body being near the top (*seen*, 2026-12-22);
- `hover`: objects that start in the air above a floor blower or floor gears, each with the
  blower and a note; each is drawn in that blower's hover location (escort-mission: box1, sigil2).

A span is `[x1, y1, x2, y2, "note"]` in frame centimetres.  Every note says what was settled,
by whom (A or D), how, and when, without double quotes, which break the diagram file, for example
`"plate corridor mouth: open, plate1 lies in it (A, photo mode, 2026-12-06)"`.

**Floor levels.**  Where a puzzle has floors at several heights (cloud-bouncer: the ground and
terrace1 to terrace3), each face between two levels is drawn explicitly as an edge, tech type `edge`,
because it decides where the agent can go: the agent drops down any edge, but jumps up at most 1 m
(`*vertical-reach-limit*`).  The level file gives floor heights only roughly, so they are measured in game:
stand on the floor and subtract the ground's Z from the readout's, or, for a floor out of reach, work from
photo-mode views that show fixtures of known position.  Each raised floor is a pale box beneath the
walls, named terrace1, terrace2, ... from the lowest up, its height in the tooltip.  Two floors one above the
other cannot both show in a top view: the upper is drawn beside the lower's true place, with an edge between
them, and the tooltips give the true places of the floors, of the edge, and of whatever stands on them (D,
2026-12-21).  The Briefing says where a drop from the upper floor really lands.

**Names.**  An object is named by its base type in `tech/Talos Technology  Summary.txt`
followed by a number, in full: gate1, transmitter2, screen3, pressure-plate1, toggle-plate1,
wall-blower1, recorder1.  Wall runs are wall1, wall2, ..., fence runs fence1, fence2, ..., and open windows built from fences are
numbered in the same order after any window the names file names.  A fence is a wall in the spec:
it is listed among the `wall` instances, has a `wall-segment>`, and is marked `(fence fence1)`.
These are the names the spec and the later advisors use, so no renaming is needed downstream.
A proposes the names, and the Briefing marks them as proposals until D confirms or renames
them.  An object with no tech type gets a plain descriptive name in the same pattern (as
stationary-mine1 and pedestal1 did, before their tech types existed) and goes on the Briefing's
list of new objects (Section 10).

**Record.**  Once the diagram exists, the Briefing's *Level file* section describes the puzzle
in diagram metres: the frame and rectangle, the enclosure, each area and what joins it, the
openings and what controls each, and every object with its place.  Leap-of-faith's Briefing
is the model.


## 5. Stage 3: Check list and in-game checks

**The check list.**  `<problem-name>-level-checks.txt` lists what the file leaves unsettled,
each item with its place and a check method: a fixture whose facing is in doubt (the file
has it facing a wall within 50 cm, or pointing up or down), a gap in a wall line, a fence run that meets or overlaps a wall
run on its line (a fence on top of the wall, or beside it), unless the file shows it standing on the wall (its base within
0.3 m of the wall's top), an object of a class not met before, a span in the names file's `unknown`, and a frame that breaks the rule of
Section 4.  The in-game work is limited to this list, plus one confirmation of the frame.

A also adds two kinds of question for D, settled by asking rather than in game: for each
object of a class already modelled, whether it behaves differently from others of its kind
(leap-of-faith's screen4 ends a recording, which no other screen does); and each question
under *Ask*, *Waiting until first met in a puzzle*, in `doc/talos-technology-review.md` that
concerns an object in the puzzle.  The answers are marked *told* in the Briefing, and each
one that changes a rule is entered in the review.
A groups the items by place and settles as many as possible in one pass.  Intersect's first
list had four items, all settled in one pass.

**Game settings.**  The developer console must be on (Options -> Gameplay -> Enable
Developer Console), and the game runs in borderless windowed mode so A can take screenshots.
A clicks the game once to give it focus before pressing keys.

**Position readout.**  The grave key (`` ` ``) opens a one-line console at the bottom left.
If typed text does not appear in it, press the letters as single keys (attic-twins, 2026-12-30).  Typed text
usually reaches it, so A sends a whole command at once (found 2026-12-24; before that only
single key presses did); the console lists matching commands as letters are typed.  `ShowDebug` and Return
turn on a readout at the top left that stays on during play.  The line under the
`BP_LevelEditorPawn` instigator gives `Location: V(X=..., Y=..., Z=...)` in game centimetres
(Z is probably the body's centre, not the feet) and `Rotation: R(Y=...)`, the facing in
degrees.  The console closes by itself after Return, so a following Esc opens the pause
menu.  `ShowDebug` again, or `ShowDebug Reset`, turns the readout off.

**Game to diagram.**  To place a game point (x, y) on the diagram, turn it by `-frame_yaw`:
fx = x cos(frame_yaw) + y sin(frame_yaw), fy = -x sin(frame_yaw) + y cos(frame_yaw).  Then
diagram x = (fy - gy0) / 100 and diagram y = (fx - gx0) / 100, in metres.  Leap-of-faith: the
agent at the entrance read game (3204, 4946) and yaw 46.8, which is diagram (19.4, 2.5)
facing north.  This reading is the frame confirmation: at the entrance, facing in, the yaw
should equal `frame_yaw` within a few degrees.

**Moving on the ground.**  The up arrow (or W) walks forward at about 3.4 m/s, S steps back,
and A and D step sideways.  The left and right arrows turn by unpredictable amounts, so turn
with short holds and read the yaw after each: on 2026-12-05 a tap gave 4.5 degrees, 0.05 s
gave 14, 0.09 s 30 and 0.12 s 45.  The view tilts only when the mouse pointer moves (moving it
up tilts up); a still pointer does nothing.  So A aims by arrow holds for direction and
pointer moves for height.

**Handling objects.**  The action prompt just below the screen centre names what the
crosshair is on.  A left click takes a connector; while one is held, a left click selects a
transmitter or receiver and a right click deselects; with selections made, a left click puts
the connector down paired with them ("Connect"), and with none, puts it down ("Drop").  E
climbs a ladder.  A may move objects during the checks, and records in the Handoff what it
leaves changed in the game.

**Photo-mode camera.**  F3 opens the camera at the agent with the agent's facing, H hides its
panel, and Esc closes it.  Set its field of view to the minimum, 30 degrees (drag the slider to its left end), for the
least distortion.  The camera moves relative to its facing: W and S along it, A and D sideways, E
and Q up and down, so when it looks straight down W and S lower and raise it.  About 1.5 s of
A slides it about 6 m; it moves faster on screen as it descends, so use holds of about 1 s
when low.  Slow vertical drags with the mouse button held tilt it (roughly 300 px per 30
degrees), but horizontal drags rarely turn it, so A first turns the agent to face the target
and then opens the camera.  Typical route: face the target, F3, H, E to rise above the walls,
A or D to slide, W to come down and in.
Walls stop the camera, so go over them.  To get a level view again, close the camera and reopen it (Esc, F3): it returns to the
agent, looking level, with a field of view of 100 degrees (to-the-fortress, 2027-01-01).

**Measuring from a picture.**  `ShowDebug CAMERA`, typed after `ShowDebug`, adds the camera's own position, angles
and field of view (`CamLoc`, `CamRot`, `FOV`) to the readout, in photo mode too.  With them any pixel is a line in
space: where it meets a known height, or passes over a known point, gives a position or a height.  Check the sums
on two objects whose place the file gives.  In guillotine such objects came out within about 4 pixels, some 10 cm,
from 70 m up, so castle walls with no size in the file were all measured from five straight-down pictures and a few
slanted ones, without walking (2026-12-24).  A drag done as one action turns the camera both ways, by an amount that
varies, so read the angle after each.

**What each check method settles.**
- From above (photo mode): what a structure spans, and whether a gap in a wall line is open
  or solid.  Measure wall lines, not the edges of roads and paths outside them.  Trees hide
  whole rooms from above, so drop below the canopy, just above wall-top height, and follow
  the wall.  Upright columns look like flat beams from just above, so check them from the
  side.
- Level, at head height (photo mode): openings under a roof, such as an entrance.
- On the ground: the ends of a side opening.  Face it, then side-step into each side and read
  the position where the agent stops (corner-topo's entrance gaps).
- From a screenshot: a point's position from its offset on screen.  With the default field of
  view, a point dy to the side at distance dx appears about 688 * dy/dx pixels from the
  centre of the 1456-pixel-wide frame, which gives positions to about 15 cm.
- From D: how an object works, and anything not visible (what a jammer passes, what opens a
  gate with no controller).  These facts are *told*.

**Recording.**  Each settled item goes into the names file (`settled`, `walls`, `open`, a name,
or removal from `unknown`) with a note saying how and by whom, and into the Briefing's
*In-game checks* section as a numbered item marked *seen* or *told*.  A rule that D tells
about a kind of object also goes into `talos-objects.md`.  A re-runs the diagram script after
each round, until the check list reads "No unsettled items".


## 6. Stage 4: Candidate locations

**Purpose.**  A -topo spec lets the agent stand and place objects only at named locations, so
search sees only the locations the spec names: a missing location looks like an impossible
problem.  This stage proposes candidate locations from the diagram by fixed rules, erring on
the side of extra candidates.  The problem advisor later decides which ones the model keeps
(Section 11).

**Running it.**  From the problem directory's diagram:

```
python3 talos-level-locations.py <problem-name>-level.drawio <problem-name>-level-names.json
```

It writes `<problem-name>-level-locations.txt` beside the diagram and adds the locations to
the diagram itself, replacing those of an earlier run.  It reads a diagram D has opened and
saved in draw.io (uncompressed) as well as one written by the diagram script, and keeps any
location label D has moved, as long as the location keeps its name and point.  Run it again after every
run of the diagram script.  Location numbers can change on a re-run, which is why the
Briefing refers to the report for the current list (Section 10).

**Areas and sightlines.**  The walkable areas are found with every gate closed: walls,
fences, windows, gates, raised lowering fences, screens, edges and unsettled spans block walking.
Areas outside the puzzle get no locations (below).  The report
lists each area, what it contains, and what joins it to others.  A sightline is blocked by
walls, fences, raised lowering fences and unsettled spans, and passes windows and screens; a
sightline through a gate is tagged, since it exists only while the gate is open.  A fence
passes selection sight only (D, 2026-12-11): what a location sees, the fixture coverage and the
locations it sees are read through fences, tagged "through fence<n>", while the gated-transmitter
and fed-receiver rules use beam sight, which a fence stops, as it stops jamming.  A fixture is seen only from the side it faces.  A sightline passing within 0.3 m of a barrier end is
flagged for D to confirm.

**Floor heights.**  In a diagram with raised floors (Section 4, *Floor levels*), and only there, the script
reads the heights from the tooltips and uses them (D, 2026-12-21):
- walking joins only points whose levels differ by at most 0.5 m, so stairs join two levels and the top of a
  pedestal is an area of its own;
- a sightline runs between heights: 1.5 m above the floor for an agent, 1 m for a connector or jammer, and a
  fixture's own height.  A solid floor or pedestal in the way blocks it, and so does an edge passed below its
  top; it meets a gate only between the gate's base and top.  "over edge<n>" marks one that clears an edge by
  under 0.5 m, to confirm in game.  Walls count as full height, and stairs block no sight;
- a floor or edge drawn off its true place is used at its true place, given in its tooltip;
- every raised floor (terrace) gets at least one candidate, near its middle, even when stairs make it part of
  an area already covered (D, 2026-12-21);
- the report adds the floor levels, the drop at each edge and where it lands, each fixed beam's height over
  every floor, and the locations where a standing body cuts it.  Spec lines carry the levels.

**Edge pairs.**  In a diagram with raised floors, every edge gets two locations facing each other across it, one
on each floor, so that the model can offer jumping and reaching from one level to the other (D, 2026-12-22):
1. The two are at most 2.5 m apart (`*horizontal-reach-limit*`), each about 1 m from the edge.  Both are added
   whatever the rise, since boxes or a held tray can make a high edge climbable; the heights decide later what is
   possible.
2. An edge that joins more than one pair of areas gets a pair for each.
3. A location already there is reused if it is close enough, but not one on a plate or a blower, nor one where a
   standing body cuts a fixed beam: using the edge would then have a side effect, so a clear place is added.
4. On a narrow floor between two edges one location can serve both pairs.
5. An edge drawn off its true place is paired by true places.  The spec's coordinates are the drawn ones, so the
   report says when the reach must be authored.
6. A pedestal keeps its single location: it stands for the ground beside it, with the pedestal inside (D,
   2026-12-22).  Stairs need no pair.
The report lists each pair with its distance, its rise and the jump clause for the spec.  A spec that sets
`*derive-edge-jumps*` (`tech/-jump-coordinates.lisp`) needs to write only the clause of a pair drawn too far apart;
it must disallow a pair that the diagram draws side by side but that a solid floor parts (`edge-jump-disallowed>`).
An edge drawn off its true place cannot be an edge in the spec if it is not drawn between its pair, since tech/
rejects the clause: the spec uses a wall of the same base and height, and names that wall in the clause
(cloud-bouncer's edge3, 2026-12-22).  In cloud-bouncer,
terrace1 had one location in its middle, 4 m from the nearest on the ground, which is what led to this rule.

The tooltips must hold these phrases: "floor 2.6 m up"; "footprint of pedestal1, top 2 m; solid"; "from the
ground at its west end up to terrace1, 2.6 m"; "parapet at 3 m"; "base 5.5 m, top 10.5 m" for a gate; "truly
(x1,y1)-(x2,y2) m"; "True place: y 33"; and "overhead" for a lowering fence that hangs clear of the floor.

**Anchors.**  Every object must always have a location (D, 2026-12-28), so some places must be locations whatever the
coverage rules say, because an object starts, stops or acts there.  The anchors are the entrance's inside, the side of a screen where a
wall blower's stream stops an object (the agent passes a screen only empty-handed, as tech/ has
it, so it puts anything down elsewhere first; D, 2026-12-13), each plate, each ladder's foot and landing, the starting place of each movable
object (connectors, jammers, mines, boxes, fans, axes, trays), each floor blower and floor gears
(an object is set on it), each wall blower's front and the end of its stream (cut short 0.5 m
before the first wall), each switch (1 m out from its wall, on the side it faces), each tree (the agent cuts it down there), each side of a
window the agent reaches through (1 m out from its middle, unless another anchor lies within
1 m), each time recorder (the agent starts and
stops a recording standing there), the point where a mine's patrol path comes within about 2 m of a gun,
which destroys both (D, 2026-12-28; the script does not know this one, so A adds it by hand: garden-paradox
location14), each end of a patrol path (a mine or buzzer can be stopped or trapped there), the place between two gates
that only a jammer opens (both also by hand: garden-paradox location15, location16 and location13), the sigil and platforms (pedestals) (D, 2026-12-13, for the
boxes through the windows).

**Hover locations.**  Each floor blower and floor gears also gets a location in the air above its
point, at its stream's height from the level file (floor gears blow only with a fan mounted): the
place where the stream holds the agent or a box, and where something floating above it, such as a
sigil, is taken (D, 2026-12-14, for escort-mission's sigil2).  They are numbered after every ground
location, so adding them leaves the ground numbers alone.  They get no sightlines, since the
floor-level sight rules do not hold in the air (the agent sees over walls there); a plan that needs
one is checked in game.  Each takes a `has-elevation` spec line beside its coordinates.

**Outside and narrow areas.**  An area south of the entrance, or reaching the frame's edge, lies
outside the puzzle and gets no locations; so does an area under 0.5 m across, such as the sliver
between twin gates (D, 2026-12-13).

**Connector mode** (the level has connectors).  After the anchors, locations are added area
by area until three rules hold:
1. Every fixture an area sees directly is seen from one of its locations.
2. Every transmitter an area sees through exactly one gate is seen through that gate from one
   of its locations.  A beam through an open gate can cut beams on the far side: corner-topo's
   plan needed location4 -> transmitter1 through gate1 only to cut two other beams.
3. Every receiver an area sees is seen *fed* from one of its locations, where possible.  A
   receiver is fed at a location that sees a transmitter of its colour, or sees another
   location that does.  Fixture coverage alone missed intersect's blue relay through window4
   until this rule was added.

**Jammer mode** (the level has jammers and no connectors, so every beam is fixed).  The
targets are gates and mines.  A jamming signal runs along a sightline with no range limit:
windows and screens pass it, and walls, fences and closed gates stop it.  A gate is jammed if
the signal reaches any point of its span.  After the anchors, two rules hold:
1. Each fixed beam gets a location on it in every area it crosses, since a body standing
   there blocks it (leap-of-faith: transmitter1 -> receiver1, in front of gate2 and behind
   it).  On the beam, the point chosen jams the most targets with the fewest flagged lines.
2. Locations are added area by area until every gate and mine the area can jam directly is
   jammed from one of its locations.

**Levels with neither connectors nor jammers.**  Their beams are fixed as well, so rule 1 of jammer mode, a
location on each fixed beam in every area it crosses, runs before the connector-mode coverage (D, 2026-12-22).
With floor heights it applies only where a standing body reaches the beam.

**What the report gives.**  For each location: its point, its area, the reason it exists (an
anchor and which, or the target it was added for), and what it sees or jams, with every
sightline's route (direct, through a window or screen, or through a gate) and its flags.  The
points lie on a half-metre grid, whole metres preferred.  A fixture's spec coordinates are its
wall line plus 1/10 on the side it faces.  The ordering and tie-breaking rules are in the
script's docstring.

**What the rules do not model.**  The rules know walls, openings, fixtures, plates, ladders,
movable objects, beams and jamming.  They do not know streams, blast radii, or where an object
can actually be carried.  For each puzzle A lists what the rules leave out (leap-of-faith:
wall-blower1's stream, stationary-mine1's 5 m radius, and that a jammer cannot pass screens), so the
problem advisor knows where a candidate may be missing or useless.

**Record.**  The Briefing's *Candidate locations* section gives the mode, the number of
candidates, a short account by area, and the list of what the rules leave out.  The locations
themselves, with their numbers, are in the report.


## 7. Stage 5: Sightline review

**Purpose.**  The candidate rules work from the diagram, so a sightline that the game has and
the diagram lacks, or the reverse, shows up as a missing or useless location.  A miss found
here costs a re-run; found later, it costs a spec revision or a search that looks impossible.
In this stage A checks the sightlines that matter against the game, and D approves the result.

**A's list.**  A makes a numbered list, naming each location by its name and point
(location19 (16,28)), since numbers can change on a re-run:
- in connector mode, the relays (a transmitter seen from a location that sees a receiver of
  the same colour, directly or through other locations), the lines through windows, and the
  lines to transmitters through a gate;
- in jammer mode, the jam lines to each gate and mine, especially the long ones and those
  through windows and screens, and each fixed beam with the locations on it;
- every flagged line of the kinds above, passing within 0.3 m of a barrier end (in jammer
  mode, flagged jam lines and fixed-beam lines; flagged location-to-location and fixture lines
  do not matter there);
- any rule the review depends on that is only assumed, such as what stops a jamming signal.

**A's checks.**  A settles each item in the game before asking D (D, 2026-12-27; first done on garden-paradox).
A looks from the location with the photo-mode camera, or stands the agent there.  Where a selection or a beam must be
tested, A uses a connector or jammer that is within reach.  Each item is marked *seen*, or *calculated* where a
measured point decides it.  A notes in the Handoff what it moved.

**D's part.**  A gives D the results to approve, and asks only about what is still doubtful: an item the camera cannot
settle, one that needs real play or would risk the puzzle's state, and any rule that cannot be seen.  D's answers
are *told*.  Without the game open, A asks D to open it, or gives D the whole list to check.

**Corrections.**  A correction is settled in one of three ways:
1. A geometry error (a span read wrongly, an opening missed) goes into the names file, and
   both scripts are run again.
2. A kind of location the rules miss becomes a new rule in the locations script, with D's
   approval, and the rule is added to Section 6.  Leap-of-faith's fixed-beam rule came from
   D's note that a location was needed to block transmitter1 -> receiver1 before gate2.
3. A place needed only in this puzzle is recorded in the Briefing for the problem advisor to
   add, since a re-run of the locations script replaces any location drawn by hand.

A rule D states about a kind of object, such as "a closed gate blocks a jamming signal",
also goes into `talos-objects.md`.

**Result.**  The stage ends when every listed line is confirmed or corrected and every flag is
resolved.  The confirmed list then serves the later advisors as the acceptance check for the
spec's derived sightlines: the spec's coordinates must reproduce it.

**Record.**  The Briefing's *Sightline review* section holds A's list, numbered, with the result and mark of each
item and D's approval, with any rule or location added as a result.


## 8. Campaign puzzles

A campaign puzzle has no Workshop level file, so a visual survey replaces Stages 1 to 3.
Whether the game's packaged files can be read instead is untested (`mapping-design.md`,
Section 2).  Stages 4 and 5 run as for a Workshop puzzle once the diagram exists.

**Frame and positions.**  The frame is the same as in Section 4: up is the direction of entry,
1 drawn square = 1 m.  At the entrance A reads the agent's yaw from the position readout and
takes it as `frame_yaw`, then chooses the origin just outside the south-west corner of the
enclosure.  Positions come from the readout, converted as in Section 5: A stands the agent at
each fixture, wall corner and opening end, and reads its location.  This replaces counting
floor tiles and puts the result in the same frame as a level-file diagram.

**The survey.**
- Follow the walls.  In the photo-mode camera, rise just above an outer wall's top and follow
  it to the next wall, then choose which wall to follow next.  Descend beside a wall to judge
  its height, and to wall-top level to measure an opening.  A high, straight-down view at the
  minimum field of view gives a usable plan of the whole level; Section 5 lists what the
  camera can and cannot settle.
- Walk the whole of every area, corners and side strips included.  In intersect the solution
  ran through a strip of the first room that had no named location, and every impossibility
  argument had silently left it out.
- Name each item as it is met (Section 4, *Names*).  A takes a screenshot of it, D confirms or
  renames it, and D explains how it works when A does not know.
- Record a run of whatever the agent cannot pass and beams cannot cross (masonry, columns,
  arches, grates) as one wall, and a run of iron bars as a fence, which selection sees through;
  a span that passes beams is a window.
- Mark an area behind a closed gate as unknown, not empty, and survey it when it opens.

**The diagram.**  A draws the diagram by hand in the conventions of Section 9, using the cell
styles that the diagram script writes, copied from an existing level diagram, so that the
locations script can read it.  This has not yet been tried.  What the survey leaves unsettled
is listed in the Briefing's *Survey* section, which takes the place of the check list.  A
hand diagram of D's, made from the aerial view, may be distorted (intersect's was stretched
about 1.25 times along one axis), so readout positions take precedence over it.


## 9. D's diagram conventions

These conventions make a diagram D can relate directly to the level and refer to precisely.
The scripts follow them; a diagram drawn by hand (Section 8) follows them too.

**Frame and scale.**
- A true top view, as seen looking down on the level: turned so that up (north) is the
  direction of entry, never mirrored (Section 4).
- 1 drawn square = 1 m, with metre scales along the bottom (x) and left (y) edges, a tick every
  metre and a longer one every 5 m.  The squares are a locked background picture.
- The draw.io grid is 0.1 m by default (`gridSize` 2 px, 20 px to the metre), so whatever D drags snaps to
  0.1 m; walls, gates, stairs, edges and floors are all given to 0.1 m (D, 2026-12-21).
- Positions are given to 0.1 m: on the diagram, in tooltips, in the Briefing and in the
  locations report.  The check list keeps game centimetres for use with the readout, and the
  names file keeps frame centimetres.  Candidate locations lie on a half-metre grid.

**How each object is drawn.**

| object | drawn as |
|---|---|
| wall run | solid dark grey line; its name (wall1, ...) and height in the tooltip |
| fence run | thin dotted brown line, over the wall's line when it stands on a wall; its name (fence1, ...), base and top in the tooltip |
| height change along a line | a small black diamond between the two named runs |
| window | dashed cyan line, labelled with its name |
| gate | thin (2 px) blue line on the span it closes, so two gates 0.2 m apart show as parallel lines, extended over any end gap under 1 m; the tooltip says what opens it |
| screen | dashed purple line, extended like a gate |
| lowering fence | dashed orange line; the tooltip says what lowers it |
| edge | solid magenta line, labelled with its name; the two levels in the tooltip (D, 2026-12-21) |
| raised floor, stairs | pale box beneath the walls, labelled with its name; height in the tooltip |
| unsettled span | dashed red line |
| transmitter | half disc filled in its colour, flat side against its wall, curving toward the side it faces |
| receiver | white half disc rimmed in its colour, placed like a transmitter |
| connector | orange hexagon |
| plate | gold square |
| ladder | small black square on the wall face it is climbed from (its one-way crossing goes to the far side); its top in the tooltip |
| wall blower | orange triangle, base against its wall, pointing along its stream; the stream's length and what turns it on in the tooltip |
| floor blower | plain orange circle; its stream (up), what turns it on and its cover type in the tooltip (D, 2026-12-14) |
| floor gears | the gears alone, a grey toothed ring with a hub; blows up only with a fan mounted (D, 2026-12-14) |
| tree | green triangle; while it stands it blocks only a buzzer |
| axe | orange diamond |
| fixed beam (transmitter wired to a receiver in the file) | thin line in its colour between the two, beneath everything, solid up to the first gate it crosses and dashed beyond; its height in the tooltip |
| mine | black sun |
| jammer | yellow lightning bolt |
| time recorder | small white ghost |
| sigil | small grey circle |
| pedestal (platform) | translucent orange diamond 1 m across; what rests on it is drawn inside it |
| object with no actor (`extra`) | brown rounded box on its host's point (inside a pedestal's diamond); an extra pedestal is drawn as a pedestal |
| class not met before | orange diamond |
| candidate location | dashed purple square about 1.2 m across, centred on its point (D, 2026-12-24) |
| gun | orange diamond, drawn just inside the wall it is mounted on, never outside the enclosure; its mount, facing and reach in the tooltip (D, 2026-12-24) |
| hover location | an ordinary location square set 2.5 m beside its point (north first, else south, east, west, wherever clear), with a dashed grey callout line to the point, labelled with its height ("location39 (10 m)"), so its ground location keeps the objects there; an object the names file's `hover` puts in the air is drawn inside it (D, 2026-12-14) |

An icon mounted on a wall (transmitter, receiver, blower, ladder) lies with a flat side against
the wall.  Heights are not labelled on the diagram, and no arrows are drawn: heights, facings and
streams are in the tooltips, and wall heights are recorded in the Briefing.

**Locations.**  A location is drawn as a region around its point, grown to hold every object
within 1 m of it, so the objects at a location are seen inside it: what rests on a pedestal, and
the ladder or switch the agent uses from there (a ladder's foot, not its landing) (D, 2026-12-13).  Its tooltip lists what it
holds.  Its name is a label of its own, as every object's is (below), and a label D has moved stays where he put
it across re-runs.

**Names and labels.**
- Full object names, never abbreviations (Section 4, *Names*).
- Labels are placed so they overlap no other label or marker, and lie near their marker and on its side of a wall
  where there is room; in a crowded place they are moved out around it (D, 2026-12-24).
- Hovering over any item shows its name, its coordinates and, where it has one, its height.
- **Dragging in draw.io (required; D, 2026-12-24).**  D can select and drag any icon, location, gate, window, screen or
  edge, or its label, with one click, and the two stay connected: each label is a cell of its own, joined to its thing by a thin
  grey line attached at both ends.  Moving one leaves the other in place, and the line follows.  Icons and labels
  cannot be resized or connected by hand, and icons lie above walls and beams, so a drag does nothing else.  Any
  diagram drawn or changed by hand or by a build script must keep to this; `talos_labels.py` does it.
- D saves the diagram uncompressed: both scripts keep a moved label where it was put, while its object keeps its
  name and point (D, 2026-12-13).
- D may also simplify the walls, floors and stairs by editing the diagram.  A keeps his edits: it cleans the
  coordinates to 0.1 m, copies the walls and edges into the names file, and does not re-run the diagram script
  over what only the diagram holds (raised floors and stairs).  A wall is one straight line with free
  ends; a bent or attached line is not read by the scripts (D, 2026-12-21).

**Files.**  One diagram per problem, `<problem-name>-level.drawio`, with the candidate
locations on it rather than in a separate diagram.  D is shown the `.drawio` file itself: png
renderings have conversion errors and are not made.


## 10. Records

Everything about one problem lives in `doc/problems/<problem-name>/`, the same directory the
later advisors use.  This advisor writes the following there.

**The level files.**
- `<problem-name>-level.drawio`, the diagram (Sections 4, 6 and 9);
- `<problem-name>-level-names.json`, the names and settled items (Section 4);
- `<problem-name>-level-checks.txt`, the check list (Section 5);
- `<problem-name>-level-locations.txt`, the candidate report (Section 6).

**The Briefing.**  `Briefing.md` is the running record.  It opens with the puzzle's name and
episode, the date opened, a pointer to this advisor, and the fact marks (*file*, *seen*,
*told*, *assumed*).  This advisor's sections are:
- *Level file*: the source, then the puzzle in diagram metres (Sections 3 and 4);
- *In-game checks*: each settled item, numbered (Section 5);
- *Survey*, for a campaign puzzle, in place of the two above (Section 8);
- *Candidate locations*: the mode, the count, an account by area, and what the rules leave out
  (Section 6);
- *Sightline review*: A's list, the results and D's approval (Section 7);
- *Hints for downstream advisors*: rule questions and solving ideas noticed during the mapping, not developed
  (Section 11);
- *New objects*: each object with no tech type, with its name, class, what it does (*told* or
  *seen*), the tech type it might join (leap-of-faith: stationary-mine1 might join `threat`), and its
  status, for later discussion and addition to tech/.

**One current account.**  The Briefing names a location by its name and point, and refers to
the locations report for the current list instead of repeating it, because a re-run can
renumber the locations.  When a later step changes something an earlier section says, A
updates that section or marks the old statement as superseded, so a reader meets one current
account.  Leap-of-faith shows the problem: its *Candidate locations* section still uses the
numbers from before a re-run (location16 = (6,17)), while its *Sightline review* and report
use the new ones.

**The Handoff.**  `Handoff.md` lets a fresh session continue: the status, the next step, the
state (level file and episode id, `frame_yaw` and rectangle, the VM working folder, and what
was left changed in the game), and open items.

**What goes elsewhere.**
- The level JSON files stay in the VM working folder (Section 2), and a plan PNG is not kept.
- How a kind of object looks, how the file gives it, and how it treats walking, reach and
  beams: `talos-objects.md`.
- How an object operates in a puzzle: tech/, after discussion of the *New objects* list
  (Section 12).
- A lesson about the mapping method: this advisor.  Why the method has its shape:
  `mapping-design.md`.
- A difference between the game and the Wouldwork engine: a need in `doc/open-issues.txt`.


## 11. Handoff to the problem advisor

**Readiness.**  The mapping is ready to hand off when:
1. The check list reads "No unsettled items", or each remaining item is named in the Handoff
   with the reason it can wait.
2. The frame is confirmed in game from the agent's yaw at the entrance.
3. Every object of the puzzle has a name (Section 4), confirmed by D or marked as A's
   proposal.
4. Every object's operation is known: through its tech type, or *told* and entered on the
   *New objects* list.
5. The wiring is recorded: what opens each gate, what lowers each lowering fence, and what the
   sigil works.
6. The candidate locations are proposed, the sightline review is done with every flag
   resolved, and the list of what the rules leave out is written.
7. The Briefing gives one current account, and the Handoff is current.

**Closing.**  The final message states one of **Diagram complete and ready for the problem
advisor**, **Conditionally ready** (with the conditions), or **Blocked** (with the precise
question or check needed).  It names the diagram, the Briefing and the report, and gives the
next step: the problem advisor's problem definition, which needs its own authorization.  When the puzzle is
to be solved by playing, the next step is the exploration advisor instead (its Section 3), and this section
applies to it in the same way, except for choosing the locations a model keeps.

**What the problem advisor receives.**  The Briefing and the diagram are the supplied problem.
The Briefing's facts, marked *file*, *seen* or *told*, describe what is given: the areas and
what joins them, every object and where it stands, the wiring, the rules D told, and the goal.
The problem advisor reuses them in its agreed problem description rather than asking for them
again, and asks only about what they leave open.

**Where the mapping stops.**  The mapping records measured facts: heights, reach, how high a stream carries
the agent, and which beams a body cuts standing at a candidate location.  Two kinds of question that come up
on the way are passed on, not worked out here (D, 2026-12-22):
- what the rules allow and what the model must represent (what can ride a stream, whether the agent can jump
  from it): the problem advisor;
- how a solution works (which stack of objects reaches a beam, in what order): the solving advisor.
Each goes into the Briefing's *Hints for downstream advisors* in a line or two, with who raised it, what it
rests on and whether it is confirmed, and is not developed further.

**Choosing the locations.**  The candidate list is a proposal; the problem advisor decides
which locations the model keeps, by its own criteria (problem-advisor, *Begin with the
supplied problem*).  The mapping supports that choice with each candidate's reason in the
report, the list of what the rules leave out, and any one-off places recorded in the
*Sightline review*.  The two locations of an edge pair (Section 6) are kept or dropped together: dropping one
removes reaching across that edge, so the record says why.  When the choice raises a question of geometry, such as whether a new
place sees a gate, the problem advisor answers it with this advisor's scripts and methods
without reopening the rest of the mapping.


## 12. Maintaining the method

**A new object.**  An object on the Briefing's *New objects* list is discussed with D once its
puzzle's mapping is done.  The discussion settles three things, each recorded where it
belongs:
1. Its look, how the level file gives its place and size, and how it treats walking, reach and
   beams go into `talos-objects.md`, each rule marked *confirmed*, *told* or *file*.
2. How it operates in a puzzle becomes a tech type in tech/ and the technology summary, or a
   member of an existing type.  That is separate work, with D's approval.  Done for
   leap-of-faith's stationary-mine1: tech type `stationary-mine` (`tech/stationary-mine.lisp`,
   2026-12-07), a member of `threat`, characterized by `test/talos/problem-stationary-mine-test.lisp`;
   and for pedestal1: tech type `pedestal` (`tech/pedestal.lisp`, 2026-12-07), a fixed box-like
   support, characterized by `test/talos/problem-pedestal-test.lisp`.
3. How the scripts treat it: its own shape in the diagram (Section 9), and whether the
   locations script makes it an anchor or a target (Section 6).

**A script change.**  The scripts in `doc/simulation/` are developed in the Linux VM.  A change
to what they draw or to the candidate rules needs D's approval.  After a change, A runs them on
corner-topo, intersect and leap-of-faith and checks that each still gives the results its
Briefing records as confirmed: its areas, its confirmed sightlines, and the locations its
solution used.  The docstring is then updated for the details and this advisor for the policy,
so each fact lives in one place.

**A lesson.**  Whenever a puzzle teaches something that could apply to others, A records it at once, without
being asked, and tells D (D, 2026-12-28).  A lesson about how to map goes into the section of this advisor it concerns.  The
reason behind a choice, or a question still open, goes into `mapping-design.md`.  A fact about
a kind of object goes into `talos-objects.md`.  When the advisor has been followed on a new
puzzle, its Status block says so.
