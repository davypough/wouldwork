# escort-mission — Solving Briefing (problem 1: agent1 at location14)
Static profile: /root/out/Constraint-Static-Profile.txt (cloud, not kept),
SHA-256 c2c947d50b32c39aa803455bdc9d4355d2a510e88640fc5c8fd10e37a41ec1f7; regenerate from the spec.
Spec-diagram check: not done in the cloud (diagram not viewable there).

## Summary
Intake found spec-analysis BLOCKER C14 (no plan reaches location14).  Cause: tray1 on pedestal1
(2.7 m) was out of pickup reach from box1 (1 m + 1.5 m).  D: reachable in game; pedestal1 set to
2.5 m.  Full breadth search after the fix: 2,091,213 states to depth 53, not exhausted, no goal;
agent reached 18 locations, never west of gate9, never past gate17.

## Difficulties
- gate9 (inverted on receiver2): transmitter2's beam cannot be blocked in game (D).  No plan within
  16 moves takes the agent west of gate9 from SG3's end (complete search, 9.0 million states).
- gate10 via a connector1 relay: buzzer1 crossing the relay closes gate10 in game (D).
- East resources (A, unchecked): see solving-handoff.md open item 2.

## Subgoal log
subgoal | whose idea | check | route | result
SG1 tray1 on pressure-plate3 | A, agreed D | replay probe | hand + replay | accepted, 14 actions
SG2 agent holding connector1 | A, agreed D | look-ahead R4 relay check | search, cutoff 16 | 12 moves, complete; accepted
SG3 receiver3 and receiver4 lit | A, agreed D | look-ahead probe | search, cutoff 12 | first plan (9 moves, connector1 at location1) rejected: relay crosses gate12, agent pinned on pressure-plate4; replaced, D agreed, by connector1 at location2 (10 moves, complete); accepted, 36 actions in all
SG4 (proposed) past gate9 | A | probes | -- | (open gate9) in 6 moves but agent pinned on box1 at location41, and D says the beam can't be blocked in game; agent west of gate9 within 16: none; replaced by the SG4 below
SG4 agent holding jammer1 | D | replay | hand + search, cutoff 10 | box1 rides the held tray through gate9 (JUMP-IN-PLACE); 25 moves; accepted, 61 actions
SG5 agent holding axe1 | D | replay | hand + staged searches | box1 at location42 lets buzzer1 west; freeze, box on buzzer1, jump from pedestal2 over gate6; 33 moves; accepted, 94 actions
SG6 switch1 flipped | D | replay | search, cutoff 2 | 2 moves; accepted, 96 actions
SG7 gate9 open, tree1 felled | D | replay | split searches | redone after axe1 was found too light for plates: box1 on pressure-plate5 opens gate14; 13 moves; accepted, 109 actions
SG8 agent holding fan1 | D | look-ahead + replay | split searches 6 + 5 + 7 | jammer1 jams gate9, LET-BUZZER-PASS at gate10, buzzer1 holds pressure-plate8; tray1 and box1 on pressure-plates 9 and 10; 18 moves; accepted, 127 actions
SG9 agent1 at location14 (goal) | D chose route | closure replay | search, cutoff 5 | fan1 on pressure-plate11 opens gate18; 3 moves; accepted, 130 actions, goal satisfied

## Ideas ruled out
- Agent on box1 at location41 blocking transmitter2 (D: beam too high).
- Buzzer1 ride jump over gate9 (D): buzzer1 cannot get west of gate10 (relay blocked).
- Connector1 on pedestal1 to lift the relay over buzzer1 (D): fence3 blocks the beam.
- Connector1 on box1 at pressure-plate3 (A): then box1 is not free to ride buzzer1.

## Result
Solved 2026-12-17: 130 actions from the start reach agent1 at location14. Replay: SUCCESS-P, GOAL-CHECKED-P
and GOAL-SATISFIED-P all T; Validation.txt written; no recorder, so no solution validator applies.
Premises (rules told by D and modelled; checks in spec-analysis.txt C28-C51): box1 rides a held tray
through gate9 by JUMP-IN-PLACE; buzzer1 rides the floor (top 1 m) and presses plates; a jammer freezes
buzzer1 and a box can be set on it then; box1 at location42 holds buzzer1 off connector1's beam; the
jump between pedestal2 and buzzer1's rider; axe1 presses no plate; eastbound buzzer1 passes gate10
before cutting the beam (LET-BUZZER-PASS).
Gaps: SG5 steps 12-16 are a timed run in the game (jammer1 off gate9 before buzzer1 reaches it heading
east, D 2026-12-17); the model takes it as one step. gate19 is treated as always open (design notes).
Patrolling mines, which should freeze like buzzers (D, 2026-12-17), have no tech yet; none is in this level. The length is not claimed shortest: subgoal searches were each
minimum-length, which says nothing about the whole.
