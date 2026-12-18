# escort-mission — Solving Handoff (problem 2)
Updated 2026-12-18.  Status: solving advisor, subgoal 5 not yet chosen. Goal: agent1 at location39 (sigil2).
Problem spec: probs/problem-escort-mission.lisp.
Corresponding diagram: doc/problems/escort-mission/escort-mission-level.drawio.
Search depth: SG4 by staged breadth searches, depth 9 each, set 2026-12-18.
Start state: problem 1's end (Actions.lisp, 130 actions); this file's records are
solving-briefing-2.md and Actions-2.lisp.

## Next step
D and A choose SG5 toward location33 and floor-blower1's ride to location39.

## State
Actions-2.lisp: SG1-SG4 accepted, 43 actions after problem 1's 130. Replay: SUCCESS-P T, problem 2
goal not yet satisfied (2026-12-18). Validation-2.txt is written once the goal is satisfied.
Endpoint: buzzer1 trapped at location14 (pressure-plate12 pressed, gate19 closed, floor-blower1
blowing); fan1 mounted on floor-gears1 at location35 and blowing; box1 on the ground at
location36 with axe1 on it, blocking transmitter1's beam, so receiver1 is inactive and gate1 and
gate2 are open; jammer1 at location24 jamming gate3 (open); gate9 closed (no longer jammed);
tray1 on pressure-plate4 (gate12 open); gate14, gate16, gate17 and gate18 closed; agent1 at
location36 on the ground; connector1 on pressure-plate3. The agent can step onto fan1 at
location35.

## Checkpoints
None (state starts from replaying Actions-2.lisp; no recorder).

## Restore
(stage escort-mission)
(load "doc/problems/escort-mission/Actions-2.lisp")   ; separate top-level form; replays Actions.lisp first
Endpoint: (action-sequence-validation-final-state *accepted-validation-2*)

## Open items
1. Anything left on pressure-plate13 (location12) releases buzzer1's trap; after SG2 it is out of reach.
2. To raise with D: derived reach and the jump to a top are bounded by *horizontal-reach-limit*
   (2.5 m, tech/-reachability-coordinates.lisp); D said tech/ should have no operational distance limit.
