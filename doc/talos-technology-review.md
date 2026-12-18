# Talos technology review

The standing record of where `tech/` departs from the stated game rules: the findings (Differs,
Missing, Ask, Unconfirmed, Covered), the grid of role interactions that finds them, and the
questions to ask when a puzzle first meets them.  It is kept current by three steps in other
procedures (Stage 5 of the plan, 2026-12-11): a technology change refills its grid rows
(`tech/README.html`, *Integration checklist*); mapping a new puzzle asks about objects that
behave differently, and about the *Waiting* questions (`doc/diagram-advisor.md`, Section 5);
and a surprise in a new problem is entered here with the cell or rule that should have raised
it (`doc/solving-advisor.md`, Subgoal dialogue step 5; `doc/simulation/operations.md`).
Deferred technology needs are filed in `doc/open-issues.txt`.

Stage 1 of `doc/talos-technology-review-plan.md`, 2026-12-09: the stated game rules checked
against `tech/`.  Marks are defined in the plan.  The findings were read from source at commit
58188ba, with nothing run.  D then asked that errors be corrected as they are met; a finding
marked **Fixed** has since been corrected and tested.

Stage 3, 2026-12-09, filled in the grid for the current `tech/` (commit a0a657d with D's
uncommitted changes).  It added Differs 9 to 28, Missing 5 to 8, Ask 10 to 24, and *The grid*.
No code was changed.  D answered Ask 10 to 24 on 2026-12-10.  Findings marked *run* were confirmed in scratch problems, since
discarded, in a copy of the project; the rest were read from source.

How a rule is known: *told* (D said it), *tested* (D tried it in the game), *seen* (in a
screenshot), *confirmed* (marked so in `talos-objects.md`), *file* (read from the level file),
*text* (stated in the ghost-operations text).

Short names for the sources: *objects* = `doc/simulation/talos-objects.md`; *ghost text* =
`tech/Recorder-ghost operations in the Talos Principle.txt`; *operations* =
`doc/simulation/operations.md`; *trigger* = holding-the-trigger; *leap* = leap-of-faith.


## Differs

### 1. A jammer can jam any visible part of a gate

- **Rule:** any visible part of a gate can be jammed (*told*, objects, Jammer; leap, Sightline
  review item 2).
- **Source:** a gate is sighted at one point only, the middle of its span
  (`BEAM-COORDINATES-GATE-MIDPOINT`, `-beam-los-coordinates`) at half its height
  (`JAMMER-TARGET-ELEVATION`, `jammer`).  Since 2026-12-07 the same point also decides
  whether an existing jam keeps acting.
- **Example:** D confirmed three long jam lines in leap: location2 -> gate1, location13 ->
  gate2 and location19 -> gate2.  Each reaches one end of its gate.  The line to the middle
  hits a wall or fence in all three cases (computed from the diagram coordinates), so `tech/`
  would refuse all three jams.
- **Reach of the problem:** the jams leap still needs (gate3 from location9 and 14, gate4 from
  location12 and 18) have a clear line to the middle, so leap's spec is not affected.
- **Fixed** 2026-12-09: in a spec with coordinates, lines are tried to points every half unit
  along the gate (`*gate-aim-spacing*`, `-beam-los-coordinates`, new relation
  `gate-sightlines>`), and at each point any half unit of its height that shows is enough
  (`GATE-PART-VISIBLE-FOR-OBJECT`, `visibility`).  Smaller glimpses are not counted, since they
  can come from how a diagram is drawn.  Hand-authored sightlines are unchanged.  Test:
  gate-jam-sight-test.  Effect: claustro-topo gains jams, mostly from location7 through
  window1; phobia-topo gains some only from location11, its goal.

### 2. Windows and reach

- **Rule:** a grated window blocks walking, reach and objects (*told*, objects, Window);
  intersect's windows pass beams "but not the agent, reach or objects" (operations).
- **Source:** reach passes every window (`REACHABILITY-COORDINATES-SOLID-RECORDS`,
  `-reachability-coordinates`, leaves windows out).  There is one window type.
- **Example:** the agent stands beside a barred window with a box on the floor just behind it.
  In the game the box is out of reach; in `tech/` the agent picks it up.
- **Evidence of two kinds:** claustro-topo's solution depends on reaching through window1
  (location7 to location1).  rumin-topo withholds the same kind of reach by hand
  (`reach-disallowed> location10 location17`).  intersect and corner-topo do not include the
  reachability technology, so they are unaffected.
- **Fixed** 2026-12-09: `window` is now the union of `open-window` and `grated-window`
  (`-segment-geometry`); reach passes only the first
  (`REACHABILITY-COORDINATES-SOLID-RECORDS`).  Specs: claustro-topo's window is open (told);
  the windows of intersect (told), rumin-topo and corner-topo (A's reading) are grated.  rumin-topo's
  `reach-disallowed>` fact is no longer needed and was removed.

### 3. Picking up reaches higher than putting down

- **Rule:** from the ground of the target gate area the agent can pick a connector up from the
  platform, but cannot put one on it without standing on the box (*tested*, trigger).
- **Source:** both use the same upward limit, `*vertical-reach-limit*` = 1
  (`-support-elevation`: `WITHIN-AGENT-VERTICAL-REACH`, `WITHIN-AGENT-PLACEMENT-REACH`).  So at
  any height both are allowed or neither is.
- **Example:** a connector on a platform more than 1 unit up.  In the game the agent takes it
  from the ground; in `tech/` the agent cannot.
- **Fixed** 2026-12-09: new `*pickup-reach-limit*`, 3/2, in `-support-elevation`, read by
  `PICKUP-CLEAR` (`-pickup`).  The game puts the limit above 1 (the platform) and below 2 (Ask
  2); 3/2 is A's choice, the usual height of a platform in the specs.  Tests: pickup-test
  extended; all 133 Talos test problems, 36 mutations and test-topo pass.

### 4. Putting a jammer on the tray the agent is standing on

- **Rule:** the agent stands on a tray the ghost holds and puts the jammer on that tray; the
  ghost keeps the tray, the agent lands on the ground, and the mine is jammed if it is visible
  (*told*; the plan, Stage 4).
- **Source:** `PLACEMENT-OPTIONS` (`-placement`) asks `CLEARTOP` (`-support-occupancy`), which
  refuses a top the agent itself occupies.
- **Example:** leap's ride, described under Ask 1.
- **Fixed** 2026-12-09: an agent standing on a box (D, 2026-12-09: yes) or on a tray another
  agent holds may set the object it carries down on that top, and drops to the ground.  A's
  extension: any object, not only a jammer, and a pedestal too, as a fixed box.  D
  (2026-12-09): a pressure plate too; and usually several placements are possible, each its
  own successor.  Test: placement-drop-test.

### 5. A connector alone on a blower

- **Rule:** a connector by itself on the blower is only pushed aside; on a box it is launched
  with the box (*told*, trigger rule 2).
- **Source:** `ARC-OCCUPANTS-AWAY!` (`angled-blower`) and `BLOW-OCCUPANTS-AWAY!`
  (`-floor-blowing`) launch every occupant except a fan.
- **Example:** a connector set on a running angled blower flies to the far landing place in
  `tech/`; in the game it ends up on the floor beside the blower.
- **Fixed** 2026-12-09 (Ask 6): floor and angled blowers launch only an agent or a box, with
  whatever is on the box.  Anything else is pushed aside onto the ground at the blower's
  location.  Tests: floor-blower-test and fixed-angled-blower-test extended.

### 6. Two stable beam arrangements

- **Rule:** where either of two arrangements holds itself in place, the game keeps the one
  that came first (*seen*, intersect; operations).
- **Source:** `UPDATE-CROSSING-STATUS!` (`beam-crossing`) decides from the state alone.
- **Example:** intersect step 7: `tech/` opens gate2, the game leaves it closed until the agent
  steps into the blue beam and out again.
- **Fixed** 2026-12-09: `UPDATE-CROSSING-STATUS!` settles the crossings from the beams already
  there, with a connector just put down still dark.  Crossings are now settled before
  connectors light.  intersect's steps 7 and 17 match the game, and its plan is 41 steps.
  Not covered: an agent that only walks across a beam does not switch the arrangement.
  Test: beam-history-test.

### 7. Beams that go dark in turn

- **Rule:** three beams crossing in a triangle go dark in rotation, about once a second; no
  receiver flickers and play goes on (*seen*, intersect, 2026-11-09).
- **Source:** `UPDATE-CROSSING-STATUS!` finds no settled set, so the state is marked
  inconsistent and the search drops it.
- **Example:** intersect with connectors at location1, 2 and 3: a legal position in the game
  that no plan in `tech/` can pass through, even on the way to something else.
- **Fixed** 2026-12-09 (D: receiver3, receiver4 and the connector at location2 stay dark the
  whole time): `ENDLESS-BEAM-CROSSINGS` keeps a position whose beams never settle when each
  of them is always cut at one crossing or another, and treats them all as cut.  A loop that
  switches a connector on and off, not yet met in the game, is still dropped.  Test:
  beam-rotation-test.

### 8. A killed ghost

- **Sources disagree:** the ghost text says a hazard can kill the ghost and that this stops
  playback at once (rule 16).  leap's agreed description says a killed ghost prunes the state
  (item 6, *told*).
- **Source:** follows leap (`ENFORCE-THREAT-SAFETY!`, `-threat`; the ride check in
  `stationary-mine`).
- **Example:** the ghost stands on a plate holding gate1 open, then walks into a mine while the
  live agent is far from the recorder.  In the ghost text gate1 closes and play goes on; in
  `tech/` that line of play does not exist.


### 9. A stream takes the agent past a closed gate, and cargo past a screen

- **Rule:** a closed gate across a stream stops whatever it carries (Ask 9); a screen stops
  everything but an agent or a mine (*told*, objects, Wall blower).
- **Source:** the derived walking lets the agent step into a wall stream from the side and reach
  its far end, whatever lies across it (`WALKABILITY-COORDINATES-RIDE-AUGMENTED-FAMILY`,
  `-walkability-coordinates`).  It does so even while the blower is off.
- **Example:** a blower points down a corridor that gate1 crosses.  With gate1 closed and the
  blower off, the agent walks the length of the corridor.  With a screen instead of gate1, the
  agent carries a box through it.  (*Run.*)
- **Reach of the problem:** no puzzle modelled so far.  leap's screen4 crosses a stream, but
  nothing is ever carried there.
- **Fixed** 2026-12-10: each stream band now lists the gates and screens across its center line
  (`WALKABILITY-COORDINATES-STREAM-CROSSINGS`), and a ride into the stream's end from beside it
  names those between the place stepped in and the end (`WALKABILITY-COORDINATES-RIDE-CLAUSE`,
  `-walkability-coordinates`).  The same clause holds with the blower on or off, as the walk and
  the ride cross the same gate or screen.  So a closed gate stops both, and the agent rides
  through a screen only empty-handed, as it walks through one.  In the game the cargo would be
  knocked off at the screen and the agent go on; `tech/` instead refuses the trip, so the agent
  must first set the cargo down.  The place where the gate stops things is still not a location
  (Missing 7).  Test: stream-ride-door-test.  The accepted plans of windtunnel-topo and
  phobia-topo still validate.

### 10. A mine blown out of its jammer's sight

- **Rule:** it becomes deadly again at once (*told*, objects, Mine).
- **Source:** `UPDATE-STATIONARY-MINE-POSITION!` (`stationary-mine`) asks once, at the start of a
  ride, whether the mine is jammed.
- **Example:** leap.  The mine is jammed at location11 and again where it stops.  If part way it is
  in no jammer's sight, within 5 m of the agent on the plate, the agent dies; in `tech/` it lives.
  (Whether leap's sightlines leave such a stretch has not been worked out.)  The other way round,
  `tech/` kills an agent who should live.
- **Fixed** 2026-12-10: `STATIONARY-MINE-LEG-KILLS` (`stationary-mine`) follows the mine along its
  ride, out or back.  An agent dies if anywhere on the way the mine is within range, with a clear
  line, and no jammer jamming it sees it.  The agent's line used to be tested only to the nearest
  point of the path, so a wall hiding just that point sheltered it; now any point counts.  Where
  sightlines are written by hand, a jammer sees a whole stretch of the ride if it sees both its
  ends, and otherwise none of it.  Tests: mine-ride-jam-test; stationary-mine-test extended.
- **leap** (worked out from the diagram, not run): location9 sees the mine from y 32.5 down to the
  plate, which covers all of the way within 5 m of the plate.  So a jam from location9 alone
  protects the agent there.  problem-analysis.txt, *Hints for downstream advisors*, says that a
  second jam must also see the mine where it starts; that rested on the old source.

### 11. Selecting the connector beside you

- **Rule:** selection is made from where the agent stands, of whatever it can see (*told*).
- **Source:** `CONNECTABLE-TERMINUS` (`beam-relay`) needs a sightline between two different
  locations, so a connector at the agent's own location cannot be selected.  (*Run.*)
- **Example:** connector1 stands at location5.  The agent, holding connector2 there, cannot
  select connector1 and carry connector2 on to location6.  It must find another place from
  which to see connector1, and over a wall there may be none.
- **Fixed** 2026-12-10: `CONNECTABLE-TERMINUS` counts a connector standing at the agent's own
  location as seen.  Put down at that same location, the pair still makes both connectors active
  there, which the state invariant discards, as before.  Test: beside-selection-test.  The
  accepted plans of corner-topo, crelay-topo, intersect, phobia-topo and windtunnel-topo still
  validate.  corner-topo, intersect, phobia-topo and rumin-topo have more than one connector, so
  a search there may now find plans that use such a selection.

### 12. The ghost, and a gate that holds itself open

- **Rule:** the recorder copies the whole scene as it is when recording starts (*text*, rules 3
  and 5).
- **Source:** `NORMALIZE-RECORDER-CYCLE-SHADOW!` (`-recorder-cycle-boundary`) works out the
  ghost's gates afresh, starting with every gate closed.
- **Example:** a beam through gate1 lights the receiver that opens gate1; a plate opened it the
  first time.  When recording starts, gate1 is open to the agent and closed to the ghost.
  (*Run.*)
- **Reach of the problem:** windtunnel-topo's gate2 can be held this way, though its accepted plan
  does not do so.  A legal plan is lost; no illegal one is accepted.
- **Fixed** 2026-12-10: the recorder now starts the ghost's gates and receivers as they are when
  recording starts (`-recorder-gate-shadow`, `-recorder-receiver-shadow`), and then settles them.
  So a gate held open by its own beam is open to the ghost too, until the ghost itself cuts that
  beam.  Test: recorder-held-gate-test.  The accepted plans of crelay-topo and windtunnel-topo
  still validate.

### 13. Jumping onto a box near a mine

- **Rule:** an agent at elevation 1 is immune (*told*, objects, Mine).
- **Source:** `JUMP-CROSSING-MODE` (`jump`) asks whether the floor at the landing place is safe.
- **Example:** the agent on one box jumps over a low wall to another box, beside a live mine.
  `tech/` refuses the jump.
- **Fixed** 2026-12-10: a jump now asks `SAFE-AT-LEVEL` (`-threat`) at the level it lands at,
  in `JUMP-CROSSING-MODE` and `JUMP-OPEN-FLOOR-TRANSITION` (`jump`), so a landing on a top is
  above a floor mine's reach, as the backstop already held.  `MINE-ENDANGERS`
  (`stationary-mine`) now takes a level instead of an agent; `SAFE-FOR-AGENT` passes the agent's
  base.  A gun's `THREATENS` still holds at every level (whether a box shelters the agent is
  waiting, under *Ask*).  Test: mine-jump-top-test, with a mutation that tests every landing
  against the floor.  No modelled puzzle has a mine; claustro-topo's and phobia-topo's accepted
  plans still validate.

### 14. An agent blown past a mine

- **Rule:** an active mine kills an agent within range, at rest or passing (*told*, same).
- **Source:** only the place where the agent lands is tested (`ENFORCE-THREAT-SAFETY!`,
  `-threat`).
- **Example:** a stream carries the agent past a live mine to a safe place beyond it.
- **Fixed** 2026-12-10: `CARRY-ON-STREAM!` (`wall-blower`) asks
  `STATIONARY-MINE-KILLS-BLOWN-AGENT` (`stationary-mine`, rule 6) before a wall stream moves an
  agent, live or ghost, and drops the state if an active mine at the agent's level sees it within
  range anywhere on the way.  It is the mine's own ride check with the roles exchanged, so sight
  is read in playback state, and with no segment geometry every line counts as clear.  The agent
  rides at the level the stream struck it at (A's reading).  Walking past a mine is still not
  tested (Missing 5), nor is an angled blower's arc.  Test: mine-blown-agent-test, with a mutation
  that tests only the landing place.  No modelled puzzle has a mine in a stream's way;
  windtunnel-topo's and phobia-topo's accepted plans still validate.

### 15. A mine beside a plate at its own anchor

- **Rule:** a mine moves only when a blower blows it (*told*, same).
- **Source:** `UPDATE-STATIONARY-MINE-POSITION!` moves a mine onto any free plate at its location.
- **Example:** a mine and a plate start at one location.  The mine presses the plate at once.
- **Fixed** 2026-12-10: `UPDATE-STATIONARY-MINE-POSITION!` moves a mine onto a vacated plate only
  away from its anchor, where a stream holds it (rule 1).  At its anchor no stream holds it, so
  it stays on the floor beside a plate there.  Where a stream has carried it, a plate vacated
  under the stream still takes it, as in leap.  Test: mine-anchor-plate-test; with the old
  condition its claim fails.  stationary-mine-test's vacated-plate lane still passes.  No
  modelled puzzle has a mine.

### 16. Jumping off a plate through the gate it holds open

- **Rule:** the gate closes as soon as the agent leaves the plate (*told*).
- **Source:** stepping off is its own action, but a jump or a ladder goes straight from the plate
  to another location, and `DEPART!` (`-mobility-action`) leaves the plate pressed meanwhile.
- **Example:** the agent on a plate jumps up a ledge through the gate that the plate opens.
  (*Run.*)
- **Reach of the problem:** needs a gate on a jump or ladder; none so far.
- **Fixed** 2026-12-10: `DEPART!` (`-mobility-action`) now also takes the agent off a pressure or
  toggle plate it stands on before devices respond, as it takes the body out of the beams, then
  puts it back for `MOVE` to find the route again from where it starts.  So a jump or climb from
  the plate through a gate the plate held open is refused, or a longer way taken.  A toggle plate
  does not flip, since it flips only when pressed.  Test: departure-plate-test, with a mutation
  that leaves the agent on its plate; a second agent holds the plate.  (An agent may also set a
  box down on the plate it stands on, and is left on the ground, as `tech/` does: D, 2026-12-10.)
  The accepted plans of claustro-topo, phobia-topo,
  windtunnel-topo, crelay-topo, intersect and corner-topo still validate.

### 17. A hand-written walk across a wall blower's stream

- **Source:** `walkability` lets a walk name fans and gears but not fixed blowers, so a spec
  without coordinates that bars a walk with a wall blower is refused at loading.  `tech/`
  disagrees with itself here; no ruling is needed.
- **Fixed** 2026-12-10: `walkability` now registers all six drive types, gears and fixed
  blowers, as companions of a walk, as `stairs` already did.  `OBSTACLE-CLEAR` already handled
  them.  Test: walk-blower-test; with the old list its spec is refused by
  `TRAVERSAL-INIT-CHECK`, as described above.

### 18. Walking under a stream

- **Rule:** anything below a stream passes freely (*told*, D, 2026-12-10).
- **Source:** the header of `wall-blower` says traffic below a stream passes freely;
  `STREAM-OBSTACLE-CLEAR` (`-stream-passability`) ignores height and bars it.
- **Example:** a stream 2 units up crosses a corridor, above the agent's head.
- **Fixed** 2026-12-10: a walk now leaves out of its clearance test any wall drive whose stream
  misses the walker, which it strikes at level L iff L < stream <= L + the agent's height, 3/2,
  as the sweep strikes a body (`STREAM-MISSES-WALKER`, a null hook in `-passability` overridden
  in `-stream-passability`; `WALKING-SEGMENT-FOR-CLAUSE`, `walkability`).  The level is the
  walk's own, so a route that first climbs stairs is judged at the upper level.  The walk's
  witness still names the drive.  Stairs are unchanged, and the agent's own height counts, not
  a box it carries (*Waiting*, streams).  Test: walk-under-stream-test, with a mutation that
  lets every running stream bar a walk.  No modelled puzzle raises a stream above the default 1;
  windtunnel-topo's and phobia-topo's accepted plans still validate.

### 19. Stepping into a stream that ends at a plate

- **Rule:** both end on the plate, unless another object is already on it (*told*, D,
  2026-12-10).
- **Source:** an agent swept from in front of the blower lands on the plate; one who steps in from
  the side ends on the ground beside it.
- **Fixed** 2026-12-10: the derived walking now records each ride as a static `RIDE-VIA>` fact,
  with the clauses that reach the stream's end by riding and those that reach it by walking
  alone (`-walkability-coordinates`).  While the stream runs for the agent and strikes it, a new
  configuration transition, RIDE, takes it from the ground onto the clear plate or floor fan at
  the end (`STREAM-RIDE-TRANSITIONS`, `wall-blower`; `STREAM-RIDE-LANDING`, `-stream-passability`).
  The walk to the ground there is then refused when it relies on the ride
  (`WALK-INTO-STREAM-END-ALLOWED`, `walkability`).  When something already rests on the plate, the
  ride still ends on the ground; and where the agent can also walk round the stream's front, that
  walk still ends on the ground, beside the ride onto the plate.  Danger on the way is not tested,
  as on any walk (Missing 5).  Test: stream-ride-plate-test, with a mutation that never lands a
  ride.  No modelled puzzle has a plate or floor gears at a stream's end; the accepted plans of
  windtunnel-topo, phobia-topo, claustro-topo, crelay-topo, intersect and corner-topo still
  validate.

### 20. What the ghost reaches through a gate

- **Rule:** the ghost follows the recorded script, even through a gate closed since (Ask 13).
- **Source:** the ghost walks through gates as they were when recorded, but reaches through them
  as they are in playback (`REACHABLE-CLEAR`, `reachability`).
- **Example:** the ghost reached through gate1 to pick up its box.  In playback the agent has closed
  gate1, and `tech/` refuses the pickup.
- **Fixed** 2026-12-10: `REACHABLE` and `REACHABLE-CLEAR` (`reachability`) are now told who is
  reaching, and ask `GATE-OPEN-FOR-OBJECT`, as walking does.  So a ghost takes, sets down, jams and
  toggles through a gate that was open in the recording.  Nor does it now reach through one that
  only the live agent has opened; `tech/` used to offer that, and refuse it only when checking the
  recording.  Test: ghost-gate-reach-test.  The accepted plans of crelay-topo and windtunnel-topo
  still validate; rumin-topo's still fails at step 7.  D ruled on walking; that reach follows it
  is A's reading (Ask 13).

### 21. Picking up a box with an object on it

- **Rule:** the agent can pick the box up, and what was on it drops to the next lower supporting
  level (Ask 10).
- **Source:** `PICKUP-BOX` (`box`) needs a clear top, so the agent must first take the object off.
- **Example:** connector1 stands on box1.  The agent picks up box1 in one action; in `tech/` it
  must first pick up connector1 and set it down elsewhere.
- **Reach of the problem:** crelay-topo and rumin-topo, where plans may become shorter.
- **Fixed** 2026-12-10: `PICKUP-BOX` lifts a loaded box, and `DROP-BOX-LOAD!` (`box`) puts what was
  on it onto what the box was resting on, or on the ground, with anything on that still in place.
  A box with an agent on it still cannot be lifted (*Waiting*, boxes).  Backward search and the
  diagnostic lower bounds allow for the drop; the bound that prunes searches needed no change.
  Test: box-lift-test.  The accepted plans of crelay-topo, claustro-topo and phobia-topo still
  validate.

### 22. Riding the ghost's tray through a closed gate

- **Rule:** a gate closed in playback stops the agent on the ghost's tray.  Only the ghost objects
  pass through (Ask 13).
- **Source:** whatever rides a tray goes wherever its holder goes, with no test of the way
  (`RELOCATE-TRAY-AND-RIDERS!`, `-configuration-transition`).
- **Example:** the ghost carries the agent up to gate1, closed since the recording.  In the game
  the ghost goes on without it; in `tech/` the agent is carried through.  The same goes for a real
  box on the ghost's tray.
- **Fixed** 2026-12-10: `CARRY-ALONG-ROUTE!` (`-mobility-action`) leaves whatever a gate stops at
  the last location of the ghost's route before the gate, with anything resting on it.  It drops
  to the highest free support there, or the ground (A's reading of Ask 10).  Backward search
  also allows for it.  Test: tray-gate-stop-test.  The accepted plans of crelay-topo and
  windtunnel-topo still validate.  rumin-topo's fails at step 7, as it already did at commit
  e79c580.

### 23. Jumping straight to another top

- **Rule:** the agent can jump straight to a landing that is within reach, horizontally and
  vertically (Ask 16).
- **Source:** `JUMP-CROSSING-TRANSITION` (`jump`) needs a written jump between the two locations,
  over an edge, a wall or a change of level.  The only limits in `tech/` are `*vertical-reach-limit*`
  (1 unit, already used for jumps) and `*horizontal-reach-limit*` (5/2 units, used only for an arm's
  reach).  A reads D's rule as using both for jumps.
- **Example:** box1 and box2 stand 2 units apart on open floor.  The agent jumps from one to the
  other; in `tech/` it must get down, walk across and climb up.
- **Reach of the problem:** claustro-topo, crelay-topo, rumin-topo, where plans may become shorter.
- **Fixed** 2026-12-10: in a spec with coordinates, an agent on the ground, a box, a pedestal or a
  held tray can jump straight to another top (`JUMP-OPEN-FLOOR-TRANSITION`, `jump`).  The two
  locations must be at one level and at most 5/2 units apart, with no wall, edge, window or wall
  blower's stream between them (`-jump-coordinates`, new relation `jump-via`), and the agent must
  be able to pass any gate or screen between.  A jump over a wall or an edge, or to another level,
  is still written.  A's choices: an agent on a plate or a blower steps off first, so that a gate it
  holds open closes in time (Differs 16); and a jump to the ground is not offered, since getting
  down and walking does the same.  Test: open-floor-jump-test.  The accepted plans of claustro-topo
  and crelay-topo still validate; rumin-topo's still fails at step 7, and no two of its locations
  allow such a jump.

### 24. Selecting from on top of something

- **Rule:** an agent on a box can select whatever it sees from up there (Ask 17).
- **Source:** `CONNECTABLE-TERMINUS` (`beam-relay`) looks from the height of a connector on the
  floor at the agent's location, whatever the agent is standing on.
- **Example:** a low wall hides receiver1 from the ground.  The agent climbs onto a box, sees
  receiver1 over the wall and selects it; `tech/` refuses.
- **Reach of the problem:** crelay-topo, rumin-topo.
- **Fixed** 2026-12-10: `CONNECTABLE-TERMINUS` looks from the agent's own top, 3/2 above what it
  stands on, as `JAM-TARGET` does (Differs 26; A's choice).  So an agent on the ground now sees
  from 3/2, where it used to see from 1, a connector's height.  On the ground that adds a few
  selections and removes none: in crelay-topo, repeater1 from location15 and location21 and
  receiver1 from location9; in crelay-topo, phobia-topo and rumin-topo, a connector standing at
  some locations.  corner-topo, intersect and windtunnel-topo are unchanged.  Test:
  raised-selection-test.  The accepted plans of corner-topo, crelay-topo, intersect, phobia-topo
  and windtunnel-topo still validate; rumin-topo's still fails at step 7.

### 25. Reaching over a low wall from on top of something

- **Rule:** an agent on a box reaches over a wall no higher than the box (Ask 17).
- **Source:** reach is worked out once, from the floor levels of the two locations
  (`REACHABILITY-COORDINATES-PAIR-SPEC`, `-reachability-coordinates`), so the wall always blocks.
- **Example:** a connector stands just beyond a wall 1 unit high.  The agent climbs onto a box and
  picks it up over the wall; `tech/` refuses.
- **Reach of the problem:** crelay-topo, rumin-topo.
- **Fixed** 2026-12-10: in a spec with coordinates, two locations within arm's reach that a wall or
  an edge parts get a `reach-over` fact, with the height of the wall
  (`REACHABILITY-COORDINATES-PAIR-SPEC`).  `REACHABLE` (`reachability`) grants it to an agent
  standing at least that high.  A gate standing on the wall must be open, and nobody reaches over
  a grated window or the boundary (A's reading).  The lower bounds allow for it.  Test: raised-reach-test.  No puzzle modelled so far has a wall or edge
  between two locations that near, so none is affected.  The accepted plans of claustro-topo and
  crelay-topo still validate; rumin-topo's still fails at step 7.

### 26. Jamming a target the agent cannot see

- **Rule:** the agent must see the target, and the place where the jammer goes must see it too
  (Ask 18).  Both must hold when the jammer is set down.
- **Source:** `JAM-TARGET` (`jammer`) tests only the place where the jammer goes.
- **Example:** a wall hides gate1 from the agent.  It reaches round the wall, sets the jammer down
  in sight of gate1, and jams it.
- **Fixed** 2026-12-10: `JAM-TARGET` also tests the agent's own sight, and so does
  `PUT-JAMMER-PLACEMENT-OPTIONS`, which decides when a `JAM-DOMINATES-PUT` jammer may be set
  down unjammed.  The agent sees from its own top, 3/2 above what it stands on (A's choice), so
  an agent on a box sees over a low wall.  Test: jammer-agent-sight-test.  The accepted plans of
  claustro-topo and phobia-topo still validate.  leap is not affected, since none of its ten
  kept locations is within reach of another.

### 27. Crossing a stream that the agent's own body holds off

- **Rule:** a blower starts immediately when its receiver lights (Ask 23), as a gate closes (Ask 4).
- **Source:** `MOVE` (`-mobility-action`) takes the agent's body out of the beams only for a route
  through a gate, not for one across a stream.
- **Example:** the agent stands in the beam that runs a blower, so the blower is off.  It walks
  across the stream's path; in the game the stream catches it.
- **Reach of the problem:** phobia-topo is the one puzzle where it might arise.
- **Fixed** 2026-12-10: `MOVE` (`-mobility-action`) now takes the agent's body out of the beams
  for a route across a stream as well as through a gate (`ROUTE-CROSSES-GATE-OR-STREAM`), and then
  finds the route again.  A stream that only the body held off is running by then, so the walk is
  refused, or a longer way round is taken.  Test: departure-stream-test.  The accepted plans of
  crelay-topo, intersect, phobia-topo and windtunnel-topo still validate.

### 28. Coming down when a floor blower stops

- **Rule:** the agent lands back on the blower (Ask 24).
- **Source:** `DROP-OCCUPANTS!` (`-floor-blowing`) puts whatever was held up on the ground beside it.
- **Example:** crelay-topo.  switch1 stops blower1, and agent1 comes down on it.  It must step off
  before walking away, and need not step on to go up again.
- **Reach of the problem:** crelay-topo's accepted plan needs a few steps changed.
- **Fixed** 2026-12-10: `DROP-OCCUPANTS!` lands what falls on the floor blower, or on the fan if it
  is still mounted on the gears, and whatever is on a box stays on it.  It goes to the ground only
  when that top is taken.  Two loads that fall together and cannot both land there also go to the
  ground (A's choice; *Waiting*, streams).  Test: floor-blower-stop-test; floor-blower-test and
  floor-gears-test extended.  crelay-topo's accepted plan now has 81 actions: agent1 leaves
  blower1 running and jumps down beside it after each ride (D).  phobia-topo's still validates.

### 29. Selecting through a fence

- **Rule:** a fence is not a wall: sightlines pass it, beams do not (*told*, D, 2026-12-11).  For
  sight it acts as a closed gate, so only selection passes it; for walking, reach and jumps it acts
  as a wall, and its default height is a wall's (D, same day).
- **Source:** fences were modelled as walls (objects, Iron fence), so `POTENTIALLY-VISIBLE`
  (`visibility`) tested them by height.
- **Example:** rumin-topo.  Since commit eea88ff counted walls in selection sight, no location can
  select transmitter1: from location2 the line grazes the top of wall10, a fence 3/2 high, and
  from location4 it crosses the boundary.  The accepted plan has failed at action 7 since; actions
  39 and 64 select from location4 as well, and action 90 grazes wall12, another fence.
- **Missed by:** fences were members of no role but as walls, and *Similar things* compared what
  stops walking, reach, beams, jamming and blown objects, not selection.  Selection is now in it.
- **Fixed** 2026-12-11: a static `(fence wall)` (`-segment-geometry`) marks a wall as a fence, and
  `POTENTIALLY-VISIBLE` ignores a fence's crossing, as it ignores a gate's.  Nothing else reads the
  mark, so walking, reach, jumps, beams, jamming and a mine's sight treat a fence as a wall.  Test:
  fence-selection-test, with mutations that stop selection at fences and that let every sight
  through them.  raised-selection-test and beside-selection-test pass with their mutations, and
  `(test-topo)` passes.  rumin-topo now marks wall10 to wall13 as fences.  Its accepted plan
  selects transmitter1 at location2, and connector2 separately at location4, and validates again
  with 114 actions (Handoff, *Open items*).


## Missing

### 1. Objects with no type in tech/

| Object | Rule | What tech/ offers now |
|---|---|---|
| Target opened by a hit | when hit, its gate opens for about 0.5 s (*told*, trigger) | nothing |
| Lowering fence | sinks when its controller is active; raised, acts as an iron fence (*confirmed*, objects) | a gate: raised, a fence passes selection and nothing else, as a closed gate does (Differs 29); whether it can be jammed waits |
| Sigil or star as a controller | collecting it lowers a fence (*file*, leap, corner-topo, intersect) | nothing; so far it has come only after the goal |
| Buzzer | class `PassiveMine`; passes screens (*told*, objects); patrols its path back and forth, rebounding from a closed gate or a standing tree; a box placed on it rides it and supports other objects (*told*, D, 2026-12-13, escort-mission) | `buzzer` (2026-12-14): stretch between stops, side choice, presses from time to time, hover pickup, rider taken off; limits in Missing 9 |
| Tree | class `PineDestruction`; while it stands it blocks a buzzer, as a gate does, and a beam in its path, not the agent or objects; cut down with an axe (*told*, escort-mission) | `tree` (2026-12-14): stops buzzers, blocks beams and sightlines at any height while standing; `CUT-TREE` fells it for good |
| Axe | carried; cuts down a tree; too light to press a plate (*told*, escort-mission, 2026-12-17) | `axe` (2026-12-14): flat cargo, blocks no beam, stops no buzzer; since 2026-12-17 presses no plate (`-support-occupancy`'s `PLATE-PRESSING-OCCUPANT`, read by `SUPPORT-WEIGHTED` in `plate` and by the recorder's plate shadow) |
| Patrolling mine | follows its path markers (*file*, objects); escort-mission's patrolling `PassiveMine` is a buzzer, not a mine (*told*, 2026-12-13) | only a mine that stays put |
| Recorder-impassable screen | specially marked; the recording stops at once if the ghost or the agent passes through it.  A deviation from the rules, not a normal screen (*told*, leap screen4, 2026-12-09) | only the normal screen, which leaves the recording running |
| Stationary connector | cannot be moved (*file*, objects) | a repeater comes close, but a repeater's fixed couplings are not chosen in play |

Not counted here: iron fences (walls marked `fence`, Differs 29) and columns (modelled as walls), platforms (as pedestals or
edges), time recorders, transmitters and receivers all have a model.

**Recorder-impassable screen fixed** 2026-12-11.  D: passing it ends the recording.  A screen
marked `(recording-barrier screen)` (`-recorder-core`) is otherwise an ordinary screen.  A MOVE
whose route crosses it while a cycle is open ends the cycle after the move
(`END-RECORDING-AT-BARRIER!`, `-recorder-session`; the MOVE asks `ROUTE-ENDS-RECORDING`,
`-mobility-action`): by the ghost as its stop, its recording complete; by the live agent as a
cancellation, the agent going on to the far side.  Neither need be at the recorder.
`-recorder-solution`'s parser, cycle validation and report read such a move as the cycle's
ending; `RECORDER-CYCLE-NORMAL-STOP-P` and `RECORDER-CYCLE-CANCELLATION-P` now take a state.
Left out, by D's agreement: a stream carrying the ghost or the agent through a barrier while a
cycle is open drops the state (`STREAM-CARRY-ENDS-RECORDING`, `wall-blower`); check a found plan
for it by hand.  Test: recorder-barrier-test, with a mutation that ignores the barrier.  The
mine, walking, stream, traversal, terrain, threat, jump, blower, gate, recorder, tray, fan and
departure tests pass with their mutations (recorder-cancel-test and recorder-two-cycle-test
updated for the new arity), `(test-topo)` passes, and the accepted plans of claustro-topo,
corner-topo, crelay-topo, intersect, phobia-topo and windtunnel-topo still validate.

### 2. Anything that depends on time

- The target's gate stays open about 0.5 s (*told*, trigger).  trigger also says the blower starts
  2 s after its receiver lights; D (2026-12-10): immediately (*Sources that disagree*).
  `tech/` has no clock, so a race to a gate cannot be expressed.  Example: the agent that can
  reach the target gate in 3 s, but not in 5.
- A recording lasts at most 5 minutes (*text*, rule 4).  Plans so far are far shorter.

### 3. What happens during a flight

- The agent on a launched box can jump off in mid-air, forward or onto a nearby top (*told*,
  trigger rule 5).  A connector on the box keeps its beam in flight (rule 3).
- **Source:** a launch is instantaneous, to the one `AIMED-AT` location.
- **Example:** trigger's agent gets onto the eastern top by jumping off the box in flight.

### 4. Pausing a ghost object in mid-motion

- A pause set while a ghost object is falling holds it where it is (*text*, rule 7).
- **Source:** ghost and live actions may alternate freely, which covers ordinary pauses (rule
  6), but every motion finishes within one action.
- **Example:** a ghost box paused halfway along a stream, blocking a beam there.

### 5. Mines, where `tech/` announces a limit

- **Walking past one.**  It kills a passing agent (*told*); only the locations where the agent
  stops are tested.  Example: leap.  Every way to location13 passes pressure-plate1, with the
  mine resting on it.  leap's plan review already checks this by hand.
  **Fixed** 2026-12-11: the player steers, so a walk is refused only when every route it could
  take through its clause's doors passes within range and in clear sight of a lethal mine at
  its level (D).  `-walkability-coordinates` keeps its walking arrangement; `stationary-mine`
  (rule 7, `STATIONARY-MINE-CUTS-WALK`) splits the cells near the mine into half-metre squares,
  walls off each square wholly in reach, and looks for a route through what is left.  Walking
  asks it through `-threat`'s `WALK-ROUTE-SAFE`.  A strip under half a metre wide at the edge of
  the reach counts as passable; no walk the game allows is refused.  A new derived relation,
  `MINE-POSITION`, lets the traversal cache see the mine move (without it SAFE could also be
  served a stale answer, for a mine left past a gate that has closed again; read from source).  Still not tested on the way: a walk written by
  hand, a walk that rides a stream, stairs, ladders and jumps.  Test: mine-walk-route-test,
  with a mutation that tests only where a walk stops.  The mine, walking, stream, traversal,
  terrain, threat, jump and blower tests pass with their mutations, `(test-topo)` passes, and
  the accepted plans of claustro-topo, corner-topo, crelay-topo, intersect, phobia-topo and
  windtunnel-topo still validate.  No modelled puzzle has a mine.
- **Dropping a box on one** as it passes (*told*).
- **A floor or angled blower under one:** it stays put.  D: a blower's stream carries it.
- **A screen on the way back:** a box riding the mine is not stopped.
- **The ghost, and a plate the mine presses:** the recording counts only ghosts on a plate
  (`RECORDING-PLATE-OCCUPIED`, `-recorder-plate-shadow`), so the plate's gates are closed to the
  ghost.  Example: leap, if the ghost passes gate1 while the mine rests on pressure-plate1.
  (*Run*, 2026-12-10: the mine on plate1 holds gate1 open to the agent, not to the ghost.)
  **Fixed** 2026-12-10: `RECORDING-PLATE-OCCUPIED` also counts an occupant the recorder does not
  copy, which in a recorder problem can only be a mine (`-recorder-init-checks`), so its weight
  presses a plate in both views (`stationary-mine` rule 5).  Test: recorder-mine-plate-test,
  with a mutation that counts only the recording side's own occupants.  The recorder and mine
  tests, with their mutations, still pass.  The accepted plans of crelay-topo and
  windtunnel-topo still validate; rumin-topo's fails at action 7, a connector selection,
  with or without this change.

### 6. What a recorder puzzle may not contain

- **Rules:** ghost objects work as real ones do; the ghost can be killed; fans it turns on move
  it (*text*, rules 15, 16, 21).
- **Source:** `-recorder-init-checks` refuses crossing beams, blowers run by a receiver, floor
  gears, angled gears and blowers, guns, and removable wall fans.
- **Example:** rumin-topo has a recorder and beams of two colours.  Its spec leaves crossing out,
  so two beams that cross there would not cut each other.  Whether any do in its accepted plan
  has not been checked.

### 7. Places inside a stream

- **Rule:** a wall blower blows any object along its stream (*told*, objects).
- **Source:** the derived walking allows no location inside a stream except the one the blower
  faces.  So nothing can be put, or be standing, part way along.
- **It also refuses the place where a gate or a screen stops things**, since that lies in the
  stream too (*run*).  So the fixes for Ask 9 and for screens work only in a spec whose walking
  is written by hand, or by luck where the place lines up with the end of some wall.
- Also not modelled: a gate and a screen on one stream, or a second closed gate.
- **Fixed** 2026-12-11 (D agreed the proposal): a location may lie anywhere inside a stream's
  band, except on a gate or screen across it; it joins the band's zone there, so walking in or
  out from beside the stream names the stream and is open only while it is off, as for the
  faced location (`-walkability-coordinates`).  Each such place is recorded with
  `IN-STREAM>`, and a running stream strikes what stands there (`SWEEP-OCCUPANTS-AWAY!`,
  `wall-blower`): it is carried downstream from where it stands to the first stop ahead -- a
  closed gate's GATE-STOP, a screen's SCREEN-STOP for anything but an agent, else the end.  What
  is already at its stop stays; what is beyond the gate or screen goes on to the end.
  `WALL-STREAM-FIRST-SCREEN` and `WALL-STREAM-FIRST-CLOSED-GATE` (`-stream-passability`) now
  measure from a given place.  Left out, by D's agreement: riding in from the side to a gate
  stop while the gate is closed (a ride still ends only at the stream's end; the agent walks
  in while the stream is off instead).  Test: stream-places-test, with a mutation that sweeps
  only the faced location and the gate stop.  The mine, walking, stream, traversal, terrain,
  threat, jump, blower, gate, recorder, tray, fan and departure tests pass with their
  mutations, `(test-topo)` passes, and the accepted plans of claustro-topo, corner-topo,
  crelay-topo, intersect, phobia-topo and windtunnel-topo still validate.

### 8. A gate held open by what the agent carries on its tray

- **Rule:** the agent gets through only if the beam stays clear all the way (Ask 12).
- **Source:** `MOVE` takes the agent's own body out of the beams first, but leaves the tray's load
  where it was, so the gate always stays open.  A box on the tray that blocks a beam, and a jammer
  on it that jams the gate, are treated the same way.
- **Example:** a connector on the tray holds gate1 open, but a wall cuts its beam before the agent
  gets to gate1.  In the game gate1 closes; in `tech/` the agent walks through.
- **Until modelled:** check any plan that does this by hand.  crelay-topo's passes (Ask 12).


### 9. Buzzers, where `tech/` announces a limit

`buzzer` (2026-12-14, escort-mission; design agreed by D) stores a buzzer as its stretch, since
nothing requires racing it (D).  It leaves out, each with its premise in the file header:
- trapping the buzzer on a plate between two objects (one of them on the plate presses it as
  steadily);
- the agent setting a box on the buzzer, a buzzer blocking a beam or lifted by a floor stream in
  passing, and buzzers stopping each other;
- a rider meeting a screen: the state is dropped, since the box would fall at no known place;
- more than one hovering box to take, or a loaded one (errors); an initial rider, and the
  recorder (rejected at init).
A gate opened only by the buzzer's press is `MOMENTARILY-OPEN` (`-gate`): the agent passes it,
nothing else does; objects riding a held tray are stopped there as at a closed gate.  The side choice at a new stop is the action `TIME-BUZZER`, which must come next; any other
action after the split drops the state.  Tests: buzzer-rider-test, buzzer-split-test, buzzer-passage-test (with a mutation).

Added in escort-mission's solving (2026-12-15 to 17, each told by D; rules 6-13 in the file
header): a box hovering over a floor drive becomes the buzzer's rider, and the agent can ride
the box; named jumps between the rider and a pedestal (`BUZZER-JUMP>`), crossing a gate only
while it is open or momentarily open (`BUZZER-JUMP-GATE>`); jumps from the rider over a gate
at the stretch's end (`BUZZER-GATE-JUMPS>`); a gate the buzzer shuts on itself by cutting a
connector's beam (`BUZZER-BEAM-CUT>`), one way only: from the gate's far side the buzzer
passes it and is then held on the crossing's side (`LET-BUZZER-PASS`, 2026-12-17); a jammer freezing the buzzer (`JAM-BUZZER`), which then
holds the plate under it pressed; and the agent setting a box on a frozen buzzer
(`PUT-BOX-ON-BUZZER`, under the normal 1 m set-down limit).  The buzzer is a 1 m body on the
floor (`*BUZZER-TOP*` 1; was 1.5 m, from a note of A's before the spec).  Still left out: a
box set on a moving buzzer, and freezing a mine or setting a box on one (D: mines behave
like buzzers here); only a box rests on a buzzer or a mine (D, 2026-12-16).

## Ask

Most consequential first.  Asked one at a time; answers go here.

1. **Held tray from the ground.**  Can an agent standing on the ground put an object on a tray
   the ghost is holding?
   - leap item 9 (*told*) and ghost text rule 19 allow placing on a held tray and do not mention
     height.  crelay-topo records D saying that a raised placer is needed.
   - Source: a held tray's top is 3/2 above the ground and placing reaches 1, so the agent must
     be raised.
   - Why it matters now: leap's problem analysis leaves jumping out because the agent "jams
     from the ground", putting jammer1 on the ghost-held tray.  `tech/` never offers that.  If
     D's answer is *raised only*, leap needs the jump back, and probably the rule in Differs 4:
     the agent rides the tray and leaves jammer1 on it.  Any change to leap's agreed analysis is
     D's decision.
   - Answer (D, 2026-12-09): no.  The agent must be raised, so `tech/` is right and the rule is
     Covered.  leap's reason for leaving out jumping is therefore wrong; its analysis is not yet
     changed.
2. **Pickup height** (Differs 3).  Standing on the ground, what is the highest thing the agent
   can pick up: an object on one box, on two boxes, on a held tray?
   - Answer (D, 2026-12-09): not from the top of two stacked boxes.  Differs 3 fixed.
   - Nor from a tray the ghost is holding, though its height, 3/2, is exactly the new limit.
     `PICKUP-CLEAR` now limits an object on any held tray to 1.  Tests: pickup-test extended;
     tray, box, jammer, placement, support-settling and recorder-core tests pass.
3. **Windows** (Differs 2).  Are claustro-topo's window1 and other reach-through windows
   ungrated, so that `tech/` needs two kinds of window?
   - Answer (D, 2026-12-09): yes, claustro-topo's window1 is not grated.  Differs 2 fixed.
4. **A gate held open by the agent's own body** in a beam: can the agent walk through it?
   - Answer (D, 2026-12-09): at intersect's gate2 the agent can run, not walk, through just
     before it closes; but in general the gate closes as soon as the beam it was blocking gets
     past.  `tech/` now follows the general rule: `MOVE` (`-mobility-action`) takes the agent's
     body out of the beams before a route through a gate is accepted.  Test:
     departure-gate-test.  intersect's recorded plan relied on the old behaviour at step 17; the
     fix of Differs 6 makes that step work as it does in the game.
5. **Two colours fed directly.**  A connector paired to a red and a blue transmitter, both
   visible: which colour, if any?  Source: it stays dark.  Also the open test in trigger's
   Handoff.
   - Answer (D, 2026-12-09): dark, because of the colour conflict.  `tech/` agrees.
     This answers the first half of trigger's test; what happens when one transmitter's beam
     is blocked for a moment and released is still open.
6. **Objects alone on a blower** (Differs 5).  Does a jammer behave like the connector?  Is a
   floor blower the same as an angled one?
   - Answer (D, 2026-12-09): anything on a blower other than a box or the agent is pushed aside
     onto the ground at the same location when the blower is on.  Differs 5 fixed.
7. **A killed ghost** (Differs 8).  Which account is right, and should the model follow it?
   - Answer (D, 2026-12-09): if the ghost is killed during the recording phase, drop the state
     and let the search go on from the state before it.  `tech/` does this.  A ghost killed only
     in playback, by something the agent changed, is not settled.  leap's screen4 (Missing 1)
     rules out the example asked about, a mine blown to the ghost, so it waits for a puzzle
     where it can happen; until then `tech/` drops the state.
8. **Angled blower.**  Can it be jammed?  `jammer`'s targets leave out the angled blower and
   angled gears; `UPDATE-BLOWER-STATUS!` allows for them.
   - Answer (D, 2026-12-09): a jammer can jam any blower it has a sightline to, unless the
     blower is shielded.  **Fixed** 2026-12-09: `jammer`'s targets now include the angled blower
     and angled gears.  Test: jammer-test extended.  D: unshielded gears, with or without a fan,
     can be jammed in the same way; `tech/` agrees.
9. **A closed gate across a wall blower's stream.**  Does it stop what the stream carries?
   Source: only screens are considered.
   - Answer (D, 2026-12-09): yes.  If the gate opens while the blower is still on, the stream
     then carries it on to its end.  **Fixed** 2026-12-09: a wall blower names the gate on its
     stream and the location in front of it with `gate-stop`; a mine stops there too.  It is
     an error to carry anything to a closed gate that the blower does not name.  Not modelled:
     a screen and a gate on one stream, or a second closed gate.  Test: wall-blower-gate-test.

**From the grid** (Stage 3).  These can change a plan in a puzzle already modelled.  Most
consequential first; to be asked one at a time.

10. **Picking up something with an object on it.**  A jammer lies on a tray on the ground.  Can
    the agent lift the tray with the jammer still on it?  Can it lift a box with a connector on
    it?
    - Source: nothing can rest on a tray that is not held, and a box with something on it cannot
      be lifted.
    - Matters in: leap, crelay-topo, rumin-topo.  If a tray can be lifted loaded, leap's agent
      needs no ghost to load it.
    - Answer (D, 2026-12-10), for the tray: a jammer never lies on a tray on the ground, only on
      one that is held.  `tech/` is right, and leap still needs the ghost.
    - Answer (D, 2026-12-10), for the box: the agent can pick it up, and the connector drops to
      the next lower supporting level.  Differs 21.
11. **Handing a load from one tray to another.**  The ghost holds a tray with a box on it.  The
    agent stands at the same place holding its own tray.  The ghost sets its tray down.  Does
    the box come to rest on the agent's tray?
    - Source: yes (`SETTLE-RELEASED-RIDERS!`, `-support-settling`).
    - Matters in: crelay-topo, whose accepted plan depends on it.
    - Answer (D, 2026-12-10): it lands on the agent's tray.  `tech/` is right.
12. **Carrying through a gate the thing that holds it open.**  A connector on the tray the agent
    carries lights the receiver that opens gate8.  Can the agent carry it through gate8?
    - Source: yes.  Only the agent's own body is taken out of the beams before a move (Ask 4),
      not what rides on its tray.  The same goes for a jammer or a blocking box on the tray.
    - Matters in: crelay-topo, whose accepted plan depends on it.
    - Answer (D, 2026-12-10): yes, because the beam is still relayed, not obstructed, as the agent
      walks.  crelay-topo's plan stands.  `tech/` does not check the beam on the way: Missing 8.
13. **The ghost, and a gate closed since the recording.**  The ghost walked through gate1 when it
    was recorded.  In playback the agent has closed gate1.  Does the ghost pass?  And an agent
    standing on the tray the ghost carries?
    - Source: both pass.  In the same way, the ghost is still carried by a blower that the agent
      has since jammed.  Its reach, though, is stopped (Differs 20, since fixed).
    - Matters in: every recorder puzzle.
    - Answer (D, 2026-12-10), for the ghost: it passes, because it is following the recorded
      script.  `tech/` is right.  A takes the same to hold for a blower jammed since, which
      `tech/` already follows, and for the ghost's reach (Differs 20).
    - Answer (D, 2026-12-10), for the agent on its tray: the gate stops the agent.  Only the ghost
      objects pass through.  Differs 22.
14. **Keeping some pairings.**  A connector is paired with a transmitter and receiver1.  The agent
    picks it up, keeping its pairings.  Can it drop receiver1 alone and select receiver2?
    - Source: a pickup keeps every pairing or drops every one; new selections only add.
    - Matters in: corner-topo, intersect, phobia-topo and the other connector puzzles.
    - Answer (D, 2026-12-10): no.  `tech/` is right.
15. **A tray or fan by itself on a plate.**  Does it press the plate?
    - Source: yes.
    - Matters in: rumin-topo (its last steps) and crelay-topo.
    - Answer (D, 2026-12-10): both press it.  `tech/` is right.
16. **Jumping from box to box** across open floor.  Can the agent do it without touching the
    ground?
    - Source: no.  A jump to another location needs an edge, a wall or a change of level between
      the two.
    - Matters in: claustro-topo.
    - Answer (D, 2026-12-10): yes, wherever the landing is within reach, horizontally and
      vertically, by the limits in `tech/`.  Differs 23.
17. **Standing on a box beside a wall.**  Can the agent select a transmitter it sees over the wall
    from up there?  Reach over a low wall to put something down?
    - Source: neither; both are worked out from the floor.
    - Matters in: crelay-topo, rumin-topo.
    - Answer (D, 2026-12-10), for selecting: yes.  Differs 24.
    - Answer (D, 2026-12-10), for reaching: yes, over a wall no higher than the box, both to take
      and to set down.  Differs 25.
18. **Aiming a jammer.**  Must the agent itself see the target?  Can it aim in one place and set
    the jammer down in another?
    - Source: aiming and setting down are one action, and only the place where the jammer goes
      has to see the target.
    - Matters in: claustro-topo, whose accepted plan puts jammer1 down through window1 and jams
      gate1.
    - Answer (D, 2026-12-10): the agent must see the gate, and so must the jammer's new location.
      Differs 26.  claustro-topo's plan stands: location7 sees gate1 (*run*).  Nor can the
      agent aim in one place and set down in another from which it cannot see the gate.
19. **Jamming a gate that is open,** to keep it open when its receiver goes dark.  Can it be aimed
    at?
    - Source: yes.
    - Matters in: claustro-topo, phobia-topo.
    - Answer (D, 2026-12-10): yes.  `tech/` is right.
20. **Jamming a wall blower.**  Must the jammer see the housing on the wall, or the place in front
    that the stream sweeps?
    - Source: the place in front.
    - Not asked: it makes no difference so far.  Every spec puts the place swept 1/10 unit from the
      wall, at the housing itself.  Waiting.
21. **A body in the way of a jam.**  Does an agent or a box between a jammer and its target stop
    it?
    - Source: no.
    - Matters in: claustro-topo, phobia-topo.
    - Answer (D, 2026-12-10): no.  `tech/` is right.
22. **Standing on other things.**  Can the agent stand on a jammer, or on a mine that is switched
    off?
    - Source: no.
    - Matters in: claustro-topo.
    - Answer (D, 2026-12-10): neither.  `tech/` is right.
23. **Holding a blower off with your own body.**  The agent stands in the beam that runs a blower,
    so the blower is off.  Can it walk from there across the stream before the blower starts?
    (It starts 2 s after the beam returns.)
    - Source: yes (*run*).  Only gates are tested for this (Ask 4).
    - Matters in: phobia-topo.
    - Answer (D, 2026-12-10): a blower starts immediately when its receiver lights, so it cannot.
      Differs 27.
24. **When a floor blower stops,** does the agent or box it held up land back on the blower, or
    beside it?
    - Source: beside it, so the agent must step on again to go up.
    - Matters in: crelay-topo (plan length).
    - Answer (D, 2026-12-10): back on the blower.  Differs 28.

**Waiting until first met in a puzzle:**

- Beams
  - Do two beams that cross at different heights cut each other?  Source: yes; only the plan view
    is looked at.
  - What happens when a beam closes the gate it passes through, or lifts the box its connector
    stands on?  It would go on and off without end.  Source: the state is dropped.
  - Does a recorder's stand, or a floor repeater, block a beam?  Source: no.
- Streams
  - How tall is a stream (leap's is 1.48 m)?  Does it carry off an agent standing on a box it
    strikes, or one carrying a box overhead into it?  Which of two streams at one place wins?
  - Is a box pushed onto a plate that becomes free, as a mine is?
  - When a floor blower stops under an agent and a box it held up side by side, which lands on it?
    Source: neither; both go to the ground.
  - Can an agent held against a closed gate by a stream walk out of it?  Source: no.
  - A connector, with termini just selected, is knocked out of the agent's hands at a screen.  Is
    it paired?  Source: not until it is next put down.
  - Differs 18 and 19 (answered by D, 2026-12-10).
- Mines and guns: does a box or pedestal shelter the agent?  Does the mine flip a toggle plate that
  the agent has just left?
- Boxes: can an agent pick up a box that an agent, itself or another, is standing on?  Source: no.
- Plates: what if a live box is on a toggle plate and the ghost steps on it?  Can it jump straight
  onto a plate or blower?  (Answered, D, 2026-12-10: an agent can set a box down on the plate it
  stands on, and is left on the ground; `tech/` agrees.)
- Switches: what if the agent flips a switch in playback and the ghost then flips it as recorded?
- Jamming: can anything be jammed besides gates, gears, blowers, guns and mines?  What must be seen
  of a wall blower (Ask 20)?

Also to ask when first met in a puzzle: whether a stationary connector can be re-paired in place;
whether a lowering fence can be jammed; what a buzzer does (answered, D, 2026-12-13: see
*Missing*, Buzzer).


## Unconfirmed

`tech/` does these things and none of the Stage 1 sources says they are right.

- **Beams and connectors**
  - At most 3 pairings per connector, unless a spec changes it.
  - A connector takes the colour that reaches it through the fewest connectors; two colours
    arriving equally directly leave it dark.  (Told for two transmitters, Ask 5; not for
    colours passed on by other connectors.)
  - A receiver lights if any beam of its own colour reaches it, even with another colour there.
  - A body within 1/2 unit of a beam's line blocks it.
  - Two lit connectors may not share a location (announced as an idealization).
  - Beams pass screens.  (That jamming passes them is told.)
- **Reach and placement**
  - Horizontal reach of 5/2 units; reach blocked by screens.
  - An object can be lowered any distance, but picked up only from within 1 unit below.
  - Switches and wall-mounted fans are reached up to 1 unit above or below.
- **Blowers**
  - A stream strikes an object only between its base and top, so a tray or fan on the floor is
    never blown.
  - A floor blower holds its load in the air.
  - The agent held in the air there can set an object down, and it too stays in the air.  Likely
    wrong, since only an agent or a box catches the stream (Ask 6).
- **Guns:** the places a gun endangers are authored and do not depend on sight.
- **Switches**
  - They can be worked with full hands.
  - A ghost's toggle changes both the real switch and its own memory of it; a live toggle changes
    only the real switch.
- **Mine:** windows, screens and open gates leave its line clear; any wall or edge blocks it,
  however low.  Other objects may ride on a box that rides the mine.
- **Trays**
  - A box with a connector on it rides a tray as one load; a loaded tray stays loaded up stairs and
    over jumps.  (Both used in accepted plans.)
  - Set down at arm's length, a tray drops its load on the ground there, even where there is a
    plate or a box.
  - A tray or fan, held or lying, blocks no beam.
- **Controls:** a blower or gun with no controller is always on.  A toggle plate flips each time it
  goes from clear to pressed.
- **Starting state:** a spec cannot start with connectors paired in a ring, though play can reach
  that.
- **Cancelled playback:** a live object riding the ghost's tray lands on the ground, not on a
  plate or box below it.


## Covered

| Rule | Known | Settled by |
|---|---|---|
| Walls and fences block walking, reach, beams and jamming; a fence passes selection | told | `-walkability-coordinates`, `-reachability-coordinates`, `visibility` `POTENTIALLY-VISIBLE` (Differs 29) |
| Windows pass beams and jamming, not the agent | told | same; a window's height is ignored, as told |
| Closed gate blocks walking, reach, beams and jamming, not selection | confirmed | `-passability`, `reachability`, `visibility` `POTENTIALLY-VISIBLE` |
| A gate with no controller opens only by jamming | told | `gate` `UPDATE-GATE-STATUS!` |
| Several controllers can be combined for one gate | file | `-controls` `CONTROL-ON` |
| Nothing stays in a closing gateway | told | no location is allowed in a doorway (`-walkability-coordinates`) |
| A plate's gate closes as soon as the agent steps off | told | `plate`; stepping off is its own action (`step`); see Differs 16 |
| A gate or stream that the agent's body holds in a beam changes as it leaves (Ask 4, 23) | told | `MOVE`, `DEPART!` (`-mobility-action`); Differs 27, fixed |
| Screens pass an empty-handed agent only, live or ghost | told, text 22 | `-passability` `OBSTACLE-CLEAR` |
| A blown object stops in front of a screen and stays | told | `wall-blower`, `screen-stop`; optional, and an error if one is needed |
| A blown agent passes the screen and its cargo stops | told | `wall-blower` `DROP-HELD-CARGO-AT!` |
| Mine passes screens; a box riding it is left there | told | `stationary-mine`; see Missing 5 |
| Ladder: one way, empty hands, no stop on top | confirmed | `ladder`, `traverse-via>` |
| Plate holds one object | told | `CLEARTOP`; one live and one ghost object, as text 15 implies |
| Blower blows while its controller is active; stream does not block beams | told | `-gears-fan`, `wall-blower`; see Missing 7 |
| Blower launches agent, box and held cargo | tested | `angled-blower`, `RELOCATE-STACK!` |
| An agent riding a floor stream up knocks a hovering box down to the drive's location; a box rising under a hovering agent or box carries it on its top; other objects are pushed off the blower | told (D, 2026-12-14) | `-floor-blowing` `BLOW-OCCUPANTS-AWAY!`.  Test: floor-blower-knock-test |
| A gate that closes when the buzzer presses a plate beyond it traps the buzzer there, pressing the plate steadily, until a release plate is pressed | told (D, 2026-12-18, escort-mission gate19) | `buzzer` rule 14, `BUZZER-TRAP>`, `BUZZER-TRAPPED`; the spec lists the release plates |
| An agent hovering over a floor drive can jump off to a ground location the spec names, the nearest one beyond gates lower than the hover, holding something or not | told (D, 2026-12-18, escort-mission) | `-floor-blowing` `FLOOR-STREAM-JUMPS>`, read by `FLOOR-STREAM-EXIT-TRANSITIONS`; no gate or distance test |
| An axe is 0.1 m high and blocks a beam its span covers, so one on a box top blocks a beam just above the box | told (D, 2026-12-18, escort-mission) | `-vertical` table height 1/10 for axe; `-beam-occlusion` beam-blocker; `axe` rule 3 |
| Ghost unaffected by live fans, affected by its own | text 21 | `BLOWER-ACTIVE-FOR-OBJECT`; see Missing 6 |
| Mine: anchored, ridden out and back, presses a plate, blocks beams, not movement | told | `stationary-mine` |
| Mine kills within 5 m, own level, clear line; jammed while seen | told | `stationary-mine`, `-threat`; see Differs 14 (fixed) and Missing 5 |
| A killed agent goes back to the checkpoint | told | the state is dropped (deliberate) |
| Only a box rides a mine | told | `CLEARTOP`; see Missing 5 |
| Mine blown to an occupied plate waits beside it | told | `UPDATE-STATIONARY-MINE-POSITION!` |
| One mine serves agent and ghost | told | `stationary-mine` rule 5, with its announced leniency |
| Jammer: no range limit, jam ends at pickup, lost and regained with sight | told | `jammer` `JAMMER-SEES-TARGET` |
| To start a jam, the agent and the jammer's new place must both see the target | told | `jammer` `JAM-TARGET` |
| A target can be unjammable | told | `jammer` `SHIELDED` |
| Jam continues while the jammer is carried on a tray | told | `jammer`, `RELOCATE-STACK!` |
| Agent, connector, jammer and mine bodies block beams | told | `-beam-occlusion` |
| An agent on a plate may stand in or clear of a beam over it, keeping it pressed; off the plate it never blocks there | told (D, 2026-12-14) | `step` `SHIFT-STANCE`, `(beam-plate plate)`; `-beam-occlusion` `AGENT-CLEAR-OF-BEAMS`.  Test: plate-stance-test |
| Carried connector's body blocks beams | told | the holder's own body covers it; see *Starting findings* |
| Carried connector keeps pairings, sends no beam | told | `PICKUP-CONNECTOR-RETAINING-PAIRINGS` |
| Connector on a carried tray or launched box keeps its pairings and beam | told | `RELOCATE-STACK!`; the flight itself is Missing 3 |
| Crossing beams cut each other | told | `beam-crossing` |
| A dark connector's line cuts nothing | seen | `RELAY-BEAM-LIVE-FOR-CUTTING` |
| Two connectors fed by different transmitters both stay lit | tested | `beam-relay` |
| Direct feed beats relayed feed | tested | `beam-relay`; see *Starting findings* |
| Wrong colour does not light a receiver | tested | `beam-relay` `HAS-CHROMA` test |
| Selection is made from where the agent stands, on a box or the ground, and is kept | told | `SELECT-TERMINI`, `CONNECTABLE-TERMINUS` (Differs 11, fixed) |
| Agent can jump straight to another top within reach | told | `jump` `JUMP-OPEN-FLOOR-TRANSITION`; only with coordinates |
| Agent on a box reaches over a wall no higher than the box | told | `reachability` `REACHABLE`; only with coordinates |
| Agent cannot stand on a connector | told | a connector is not a support |
| Pedestal acts as a fixed box | told | `pedestal`; height 1 by agreement |
| Recording starts and stops at the recorder, empty-handed | text 3, 8 | `-recorder-session`, `-recorder-cycle-boundary` |
| Recording copies the whole scene; only the ghost's moves persist | text 5, 9, 11, 12 | `START-RECORDER` and the isolated replay in `-recorder-solution` |
| Live and ghost actions interleave; pauses | text 6, 14, 17 | ordinary search order; pauses appear in the report |
| Ghost objects have weight, block beams, work, cannot be moved by the agent | text 13, 15 | `-recorder-core` |
| Agent may stand on or load a ghost-held tray, not the reverse; loading it needs a raised agent | text 19, told | `SUPPORT-USE-ALLOWED`, `WITHIN-AGENT-PLACEMENT-REACH` |
| Agent may pair with a ghost connector | text 20 | `CONNECTOR-PAIRING-ALLOWED` |
| Playback ends, ghosts vanish; early cancel; repeated cycles | text 23, 24, 24a, 25 | `STOP-RECORDER`, `STOP-PLAYBACK` |

Ghost-text rules 1, 2, 10 and 18 state the sequence or planning advice and need no model.


## The grid

The grid pairs every role with every role, including itself: 13 roles, 91 cells.  Recheck the
members against the declaring files before use.  Moved here from the plan (Stage 5, 2026-12-11);
members rechecked that day.

| Role | Members | Declared in |
|---|---|---|
| Agent | agent | problem |
| Carried object | box, jammer, connector, fan, tray | `-holding` |
| Resting object | agent, box, jammer, connector, fan, tray, stationary-mine | `-support-occupancy` |
| Support | pressure-plate, toggle-plate, box, fan, tray, floor-blower, angled-blower, stationary-mine, pedestal | `-support-occupancy` |
| Passage barrier | gate, screen (a recording barrier also ends an open recording), wall (a fence included), edge, boundary wall, open and grated window, ladder, blowing stream | `-passability`, `-segment-geometry`, `-recorder-core` |
| Stream | floor, wall and angled gears with a fan; floor, wall and angled blowers | `-gears-fan` |
| Beam part | transmitter, connector, floor-repeater, wall-repeater, receiver | `-beam-substrate`, `beam-relay` |
| Beam blocker | agent, box, jammer, connector, stationary-mine, pedestal; also walls (fences included), edges, the boundary wall and closed gates | `-beam-occlusion`, `visibility` |
| Jam target | gate; floor, wall and angled gears; floor, wall and angled blowers; gun; stationary-mine; none if shielded | `jammer` |
| Controller | receiver, pressure-plate, toggle-plate, switch | `-controls` |
| Controlled device | gate; floor, wall and angled gears; floor, wall and angled blowers; gun | `-controls` |
| Threat | gun, stationary-mine | `-threat` |
| Ghost copy | recorded agent and cargo; not mines | `-recorder-core` |

For each cell, ask what happens when an object in one role meets an object in the other, or
when one object has both roles:

1. Does every member of both roles behave the same way here?  If not, what explains the
   difference?
2. Must each condition hold only at the moment of the action, or also afterward?
3. What if one of the two is moved, carried, blown, picked up or removed?
4. Is it the same for live and ghost objects?
5. Is it the same in the initial state as after an action?
6. What if the agent acting is itself on, in or holding one of the two, for example standing
   on the support, held up by the stream, or blocking the beam?

A cell is Covered only when every member of both roles is accounted for.  Leave no cell blank:
a blank is an oversight, and Ask is an answer.

### Similar things

Objects or actions that resemble each other should follow the same rule unless there is a
reason.  Compare the members of each group and explain every difference:

- everything a jammer can target, and everything it cannot
- the actions that set something down: box, jammer, connector, fan, tray
- aiming a jammer and selecting connector termini
- floor, wall and angled blowers, with a mounted fan and without
- everything that stops walking, reach, beams, jamming, selection or a blown object
- everything that can be stood on
- plates, switches and receivers as controllers
- guns and mines
- each ghost-side rule and its live counterpart

### The cells

The 91 cells, with the mark and findings of each.  A cell takes its most serious mark.  The
roles are those of the table above.  *Waiting* is the second list under *Ask*.

Totals: Differs 12, Missing 15, Ask 14, Unconfirmed 11, Covered 37, Not possible 2.

| Agent with | Mark | Findings, or what settles it |
|---|---|---|
| agent | Covered | A live agent may stand on a tray the ghost holds, not the reverse: `SUPPORT-USE-ALLOWED` |
| carried object | Covered | One object in hand: `-holding` |
| resting object | Ask | Waiting (boxes).  What may be stood on is settled (Ask 22) |
| support | Ask | Waiting (plates): jumping straight onto one.  A jump to another top: `jump` `JUMP-OPEN-FLOOR-TRANSITION` |
| passage barrier | Differs | Differs 9 (at a stream).  Otherwise `-passability` `OBSTACLE-CLEAR`, `DEPART!` |
| stream | Differs | Differs 9, 18, 19; Missing 3, 7 |
| beam part | Covered | It selects from its own top, and a connector beside it: `beam-relay` `CONNECTABLE-TERMINUS` |
| beam blocker | Covered | The agent's body stops beams, and lets them through as it leaves: `-beam-occlusion`, `MOVE` |
| jam target | Covered | The agent must see it (Ask 18): `jammer` `JAM-TARGET` |
| controller | Differs | Differs 16 |
| controlled device | Missing | Missing 8 |
| threat | Differs | Differs 14; Missing 5 |
| ghost copy | Missing | Missing 2 (recording limit).  A gate stops the agent on a ghost's tray: `-mobility-action` `CARRY-ALONG-ROUTE!` |

| Carried object with | Mark | Findings, or what settles it |
|---|---|---|
| carried object | Unconfirmed | What a tray's load may be.  A load passes from tray to tray (Ask 11): `SETTLE-RELEASED-RIDERS!` |
| resting object | Covered | A box is lifted from under its load: `box` `DROP-BOX-LOAD!` |
| support | Covered | An agent on a top reaches over a low wall: `reachability`.  Reach up differs for taking and putting: `-support-elevation` |
| passage barrier | Differs | Differs 9 (at a stream); reach stopped by screens unconfirmed |
| stream | Differs | Differs 9; Missing 7 |
| beam part | Missing | Missing 1 (stationary connector).  Pairings are kept or dropped together (Ask 14) |
| beam blocker | Missing | Missing 8.  A held object adds nothing to its holder's body |
| jam target | Covered | The jammer's new place must see it (Ask 18): `jammer` `JAM-TARGET` |
| controller | Unconfirmed | Switches worked with full hands.  Any object presses a plate (Ask 15) |
| controlled device | Missing | Missing 8 |
| threat | Missing | Missing 5 (dropping a box on a mine) |
| ghost copy | Covered | A load passes from the ghost's tray to the agent's (Ask 11).  Each side handles its own objects: `OBJECT-MANIPULATION-ALLOWED` |

| Resting object with | Mark | Findings, or what settles it |
|---|---|---|
| resting object | Covered | One object on a top: `CLEARTOP`; what drops lands on the highest free top below it: `SETTLING-SUPPORT` |
| support | Covered | What rested on a lifted box drops onto its support: `box` `DROP-BOX-LOAD!` |
| passage barrier | Covered | No location may be in a doorway: `-walkability-coordinates` |
| stream | Ask | Waiting (streams).  What a floor blower held up lands on it: `-floor-blowing` `DROP-OCCUPANTS!` |
| beam part | Unconfirmed | Two lit connectors at one place.  The beam leaves from the connector's height: `TOP` |
| beam blocker | Unconfirmed | Trays and fans block nothing.  Other bodies block at their own height |
| jam target | Covered | A jam lasts while the jammer sees its target: `JAMMER-SEES-TARGET` |
| controller | Ask | Waiting (streams, plates).  Any object presses a plate (Ask 15) |
| controlled device | Covered | A floor blower that stops takes back its load: `-floor-blowing` `DROP-OCCUPANTS!` |
| threat | Unconfirmed | What may stand on a box that rides a mine |
| ghost copy | Ask | Waiting (plates).  Live and ghost share fixed tops: `SUPPORT-OCCUPANCY-CONFLICT-P` |

| Support with | Mark | Findings, or what settles it |
|---|---|---|
| support | Covered | Stacked heights add: `-vertical` `TOP` |
| passage barrier | Covered | An agent on a top reaches over a low wall: `reachability` `REACHABLE` |
| stream | Differs | Differs 19 |
| beam part | Covered | An agent on a top selects from up there: `beam-relay` `CONNECTABLE-TERMINUS` |
| beam blocker | Covered | A body on a support blocks at its raised height: `-beam-occlusion` |
| jam target | Covered | Any blower in sight can be jammed (Ask 8), from its own top too |
| controller | Differs | Differs 16 |
| controlled device | Covered | What is on a blower as it starts is launched: `BLOW-OCCUPANTS-AWAY!` |
| threat | Differs | Differs 13, 15 |
| ghost copy | Covered | A gate stops real objects on a ghost's tray: `-mobility-action` `CARRY-ALONG-ROUTE!` |

| Passage barrier with | Mark | Findings, or what settles it |
|---|---|---|
| passage barrier | Covered | Two doors in one place must both open; a door above a wall: `-walkability-coordinates` |
| stream | Differs | Differs 9, 17; Missing 7 |
| beam part | Unconfirmed | Beams pass screens.  A fence passes selection, not beams (Differs 29) |
| beam blocker | Covered | The same walls and gates stop both: `-segment-geometry` |
| jam target | Covered | An open gate can be jammed (Ask 19).  Any visible part will do: `GATE-PART-VISIBLE-FOR-OBJECT` |
| controller | Covered | A switch is reached as anything else is: `reachability` |
| controlled device | Missing | Missing 1 (lowering fence, target) |
| threat | Unconfirmed | What hides the agent from a mine or a gun |
| ghost copy | Missing | Missing 1 (recorder-impassable screen).  The ghost walks and reaches through gates as recorded: `GATE-OPEN-FOR-OBJECT` |

| Stream with | Mark | Findings, or what settles it |
|---|---|---|
| stream | Ask | Waiting (streams): two at one place |
| beam part | Ask | Waiting (beams): on and off without end |
| beam blocker | Unconfirmed | A body blown across a beam.  A stream that only the agent's body holds off runs as it leaves: `MOVE` |
| jam target | Ask | Waiting (jamming) |
| controller | Missing | Missing 1 (target).  A blower starts at once (Ask 23) |
| controlled device | Unconfirmed | A blower with no controller is always on |
| threat | Differs | Differs 14; Missing 5 |
| ghost copy | Missing | Missing 4, 6 |

| Beam part with | Mark | Findings, or what settles it |
|---|---|---|
| beam part | Missing | Missing 6 (crossing beams with a recorder); Waiting (beams).  Otherwise `beam-relay`, `beam-crossing` |
| beam blocker | Ask | Waiting (beams): recorder, floor repeater |
| jam target | Not possible | No beam part can be jammed |
| controller | Unconfirmed | A receiver that beams of two colours reach |
| controlled device | Ask | Waiting (beams) |
| threat | Covered | A mine's body stops beams: `-beam-occlusion` |
| ghost copy | Missing | Missing 6.  A live connector may pair with a ghost's: `CONNECTOR-PAIRING-ALLOWED` |

| Beam blocker with | Mark | Findings, or what settles it |
|---|---|---|
| beam blocker | Not possible | Two bodies in a beam stop it as one does |
| jam target | Covered | A body in the way does not stop a jam (Ask 21): `visibility` |
| controller | Covered | A body darkens the receiver behind it: `-beam-occlusion` |
| controlled device | Covered | A gate or stream that a body holds changes as it leaves: `MOVE`.  A closed gate stops beams: `visibility` |
| threat | Ask | Waiting (mines) |
| ghost copy | Covered | Ghosts stop beams; the recording ignores live bodies: `BEAM-BLOCKER-OCCLUDES-LOCATION-FOR-OBJECT` |

| Jam target with | Mark | Findings, or what settles it |
|---|---|---|
| jam target | Covered | One jammer, one target; a gate closing between cuts the jam: `jammer` |
| controller | Ask | Waiting (jamming) |
| controlled device | Covered | An open gate can be jammed (Ask 19).  A jam overrides controllers: `gate`, `-gears-fan`, `gun` |
| threat | Covered | A ride out of the jammer's sight is deadly: `stationary-mine` `STATIONARY-MINE-LEG-KILLS` |
| ghost copy | Covered | The ghost follows its script whatever is jammed since (Ask 13).  Ghost jammers jam: `-recorder-jamming-shadow` |

| Controller with | Mark | Findings, or what settles it |
|---|---|---|
| controller | Covered | Any and / or combination: `-controls` `CONTROL-ON` |
| controlled device | Missing | Missing 1, 2 |
| threat | Ask | Waiting (mines) |
| ghost copy | Ask | Waiting (plates, switches) |

| Controlled device with | Mark | Findings, or what settles it |
|---|---|---|
| controlled device | Differs | Differs 9 (a gate across a blower's stream) |
| threat | Unconfirmed | A gun with no controller is always on |
| ghost copy | Missing | Missing 6.  The ghost starts with gates as they stand: `-recorder-gate-shadow` |

| Threat with | Mark | Findings, or what settles it |
|---|---|---|
| threat | Covered | A second mine at an occupied plate waits beside it |
| ghost copy | Missing | Missing 6 (guns).  A ghost killed only in playback is unsettled (Ask 7) |

| Ghost copy with | Mark | Findings, or what settles it |
|---|---|---|
| ghost copy | Covered | Ghosts act on ghosts as live on live: `SAME-RECORDING-SIDE` |


## Starting findings, rechecked

| Finding in the plan | Result |
|---|---|
| Connector alone on the blower | Held; fixed 2026-12-09: Differs 5 |
| Carried connector's body blocks beams | Does not hold in practice.  A held connector is not counted, but its holder stands at the same place and spans 0 to 3/2, which covers the connector's 0 to 1.  The outcome is the same: Covered |
| Direct transmitter beats relayed colour | Covered.  `COMPUTE-RELAY-LIGHTING` works outward from the transmitters, so a direct feed always comes first, whichever arrived first in play.  trigger's Handoff is out of date on this |
| Target opened by a hit | Holds: Missing 1 |
| Angled blower and jamming | Fixed 2026-12-09: Ask 8 |
| Closed gate in a wall stream | Fixed 2026-12-09: Ask 9 |


## Sources that disagree

- A killed ghost: ghost text rule 16 and leap item 6 (Differs 8).
- Loading a held tray: leap item 9 and ghost text rule 19 against crelay-topo (Ask 1).  Settled
  2026-12-09: crelay-topo is right, the agent must be raised.
- When a blower starts: trigger's Briefing (2026-11-11) says 2 s after its receiver lights; D
  (2026-12-10, Ask 23) says immediately.  The later ruling is followed.  trigger's timing analysis
  rests on the earlier one.
- Selection: crelay-topo (2026-10-18) says from anywhere the agent can walk to; intersect
  (2026-11-07) says from where the agent stands.  `tech/` follows the later ruling.
- A screen stop for leap's wall-blower1: required in Briefing check 10, then made optional on
  2026-12-08.  `tech/` follows the later ruling.


## Sources read

| Source | Outcome |
|---|---|
| objects, ghost text, operations | all rules listed above |
| trigger Briefing and Handoff | rules 1 to 7, timing and reach tests listed; layout left out |
| leap Briefing and problem analysis | rules listed; layout, plan and reductions left out |
| intersect, corner-topo Briefings | game facts and ladder checks listed |
| crelay-topo Briefing, searched | three rulings by D: raised placer, stepping off a plate, selection |
| claustro-topo, phobia-topo, rumin-topo, windtunnel-topo Briefings, searched | no game rule stated; their contracts are read from `tech/` |
| `doc/open-issues.txt` | two NEEDs are game rules (Differs 6, Ask 4); the rest concern the engine or the advisors |
