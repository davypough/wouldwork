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
SG4 (proposed) past gate9 | A | probes | -- | (open gate9) in 6 moves but agent pinned on box1 at location41, and D says the beam can't be blocked in game; agent west of gate9 within 16: none

## Ideas ruled out
- Agent on box1 at location41 blocking transmitter2 (D: beam too high).
- Buzzer1 ride jump over gate9 (D): buzzer1 cannot get west of gate10 (relay blocked).
- Connector1 on pedestal1 to lift the relay over buzzer1 (D): fence3 blocks the beam.
- Connector1 on box1 at pressure-plate3 (A): then box1 is not free to ride buzzer1.

## Result
Not solved; paused 2026-12-15 at D's agreement.
