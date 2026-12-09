# Talos technology review

Stage 1 of `doc/talos-technology-review-plan.md`, 2026-12-09: the stated game rules checked
against `tech/`.  Marks are defined in the plan.  The findings were read from source at commit
58188ba, with nothing run.  D then asked that errors be corrected as they are met; a finding
marked **Fixed** has since been corrected and tested.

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

### 8. A killed ghost

- **Sources disagree:** the ghost text says a hazard can kill the ghost and that this stops
  playback at once (rule 16).  leap's agreed description says a killed ghost prunes the state
  (item 6, *told*).
- **Source:** follows leap (`ENFORCE-THREAT-SAFETY!`, `-threat`; the ride check in
  `stationary-mine`).
- **Example:** the ghost stands on a plate holding gate1 open, then walks into a mine while the
  live agent is far from the recorder.  In the ghost text gate1 closes and play goes on; in
  `tech/` that line of play does not exist.


## Missing

### 1. Objects with no type in tech/

| Object | Rule | What tech/ offers now |
|---|---|---|
| Target opened by a hit | when hit, its gate opens for about 0.5 s (*told*, trigger) | nothing |
| Lowering fence | sinks when its controller is active; raised, acts as an iron fence (*confirmed*, objects) | a gate comes close, but a raised fence blocks selection and a closed gate does not |
| Sigil or star as a controller | collecting it lowers a fence (*file*, leap, corner-topo, intersect) | nothing; so far it has come only after the goal |
| Buzzer | passes screens (*told*, objects) | nothing |
| Patrolling mine | follows its path markers (*file*, objects) | only a mine that stays put |
| Recorder-impassable screen | specially marked; the recording stops at once if the ghost or the agent passes through it.  A deviation from the rules, not a normal screen (*told*, leap screen4, 2026-12-09) | only the normal screen, which leaves the recording running |
| Stationary connector | cannot be moved (*file*, objects) | a repeater comes close, but a repeater's fixed couplings are not chosen in play |

Not counted here: iron fences and columns (modelled as walls), platforms (as pedestals or
edges), time recorders, transmitters and receivers all have a model.

### 2. Anything that depends on time

- The blower starts 2 s after its receiver lights, and the target's gate stays open about 0.5 s
  (*told*, trigger).  `tech/` has no clock, so a race to a gate cannot be expressed.
  Example: the agent that can reach the target gate in 3 s, but not in 5.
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

To ask when first met in a puzzle: whether a stationary connector can be re-paired in place;
whether a lowering fence can be jammed; what a buzzer does.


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
  - A floor blower holds its load in the air and drops it back when it stops.
- **Guns:** the places a gun endangers are authored and do not depend on sight.
- **Switches**
  - They can be worked with full hands.
  - A ghost's toggle changes both the real switch and its own memory of it; a live toggle changes
    only the real switch.
- **Mine:** windows, screens and open gates leave its line clear; any wall or edge blocks it,
  however low.  Other objects may ride on a box that rides the mine.
- **Jammer:** it can be aimed only where the target is visible from the place it is set down.
- **Cancelled playback:** a live object riding the ghost's tray lands on the ground, not on a
  plate or box below it.


## Covered

| Rule | Known | Settled by |
|---|---|---|
| Walls and fences block walking, reach, beams and jamming | told | `-walkability-coordinates`, `-reachability-coordinates`, `visibility` |
| Windows pass beams and jamming, not the agent | told | same; a window's height is ignored, as told |
| Closed gate blocks walking, reach, beams and jamming, not selection | confirmed | `-passability`, `reachability`, `visibility` `POTENTIALLY-VISIBLE` |
| A gate with no controller opens only by jamming | told | `gate` `UPDATE-GATE-STATUS!` |
| Several controllers can be combined for one gate | file | `-controls` `CONTROL-ON` |
| Nothing stays in a closing gateway | told | no location is allowed in a doorway (`-walkability-coordinates`) |
| A plate's gate closes as soon as the agent steps off | told | `plate`; stepping off is its own action (`step`) |
| Screens pass an empty-handed agent only, live or ghost | told, text 22 | `-passability` `OBSTACLE-CLEAR` |
| A blown object stops in front of a screen and stays | told | `wall-blower`, `screen-stop`; optional, and an error if one is needed |
| A blown agent passes the screen and its cargo stops | told | `wall-blower` `DROP-HELD-CARGO-AT!` |
| Mine passes screens; a box riding it is left there | told | `stationary-mine`; not on the return ride (announced) |
| Ladder: one way, empty hands, no stop on top | confirmed | `ladder`, `traverse-via>` |
| Plate holds one object | told | `CLEARTOP`; one live and one ghost object, as text 15 implies |
| Blower blows while its controller is active; stream does not block beams | told | `-gears-fan`, `wall-blower`; only the location it faces is swept, and no other may lie in the stream (announced) |
| Blower launches agent, box and held cargo | tested | `angled-blower`, `RELOCATE-STACK!` |
| Ghost unaffected by live fans, affected by its own | text 21 | `BLOWER-ACTIVE-FOR-OBJECT`; some blowers rejected with a recorder (announced) |
| Mine: anchored, ridden out and back, presses a plate, blocks beams, not movement | told | `stationary-mine` |
| Mine kills within 5 m, own level, clear line; jammed while seen | told | `stationary-mine`, `-threat`; danger along a walk not modelled (announced) |
| A killed agent goes back to the checkpoint | told | the state is dropped (deliberate) |
| Only a box rides a mine | told | `CLEARTOP`; dropping one on mid-ride not modelled (announced) |
| Mine blown to an occupied plate waits beside it | told | `UPDATE-STATIONARY-MINE-POSITION!` |
| One mine serves agent and ghost | told | `stationary-mine` rule 5, with its announced leniency |
| Jammer: no range limit, jam ends at pickup, lost and regained with sight | told | `jammer` `JAMMER-SEES-TARGET` |
| A target can be unjammable | told | `jammer` `SHIELDED` |
| Jam continues while the jammer is carried on a tray | told | `jammer`, `RELOCATE-STACK!` |
| Agent, connector, jammer and mine bodies block beams | told | `-beam-occlusion` |
| Carried connector's body blocks beams | told | the holder's own body covers it; see *Starting findings* |
| Carried connector keeps pairings, sends no beam | told | `PICKUP-CONNECTOR-RETAINING-PAIRINGS` |
| Connector on a carried tray or launched box keeps its pairings and beam | told | `RELOCATE-STACK!`; the flight itself is Missing 3 |
| Crossing beams cut each other | told | `beam-crossing` |
| A dark connector's line cuts nothing | seen | `RELAY-BEAM-LIVE-FOR-CUTTING` |
| Two connectors fed by different transmitters both stay lit | tested | `beam-relay` |
| Direct feed beats relayed feed | tested | `beam-relay`; see *Starting findings* |
| Wrong colour does not light a receiver | tested | `beam-relay` `HAS-CHROMA` test |
| Selection is made from where the agent stands and is kept | told | `SELECT-TERMINI` |
| Agent cannot stand on a connector | told | a connector is not a support |
| Pedestal acts as a fixed box | told | `pedestal`; height 1 by agreement |
| Recording starts and stops at the recorder, empty-handed | text 3, 8 | `-recorder-session`, `-recorder-cycle-boundary` |
| Recording copies the whole scene; only the ghost's moves persist | text 5, 9, 11, 12 | `START-RECORDER` and the isolated replay in `-recorder-solution` |
| Live and ghost actions interleave; pauses | text 6, 14, 17 | ordinary search order; pauses appear in the report |
| Ghost objects have weight, block beams, work, cannot be moved by the agent | text 13, 15 | `-recorder-core` |
| Agent may stand on or load a ghost-held tray, not the reverse; loading it needs a raised agent | text 19, told | `SUPPORT-USE-ALLOWED`, `WITHIN-AGENT-PLACEMENT-REACH` |
| Agent may pair with a ghost connector | text 20 | `CONNECTOR-PAIRING-ALLOWED` |
| Playback ends, ghosts vanish; early cancel; repeated cycles | text 23, 24, 24a, 25 | `STOP-RECORDER`, `CANCEL-PLAYBACK` |

Ghost-text rules 1, 2, 10 and 18 state the sequence or planning advice and need no model.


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
