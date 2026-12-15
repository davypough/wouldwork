# escort-mission — Solving Handoff
Updated 2026-12-15.  Status: solving advisor, PAUSED after SG3 (no way past gate9 known).
Problem spec: probs/problem-escort-mission.lisp (pedestal1 top changed 27/10 -> 5/2, told, D, 2026-12-15).
Corresponding diagram: doc/problems/escort-mission/escort-mission-level.drawio.
Search depth: subgoal searches used cutoffs 12-16, min-length, serial, min-steps pruning off (2026-12-15).
Briefing.md and Handoff.md in this folder are the diagram advisor's; the solving records are
solving-briefing.md and this file.

## Next step
D: find in the game how the agent gets west past gate9; then agree the rule changes below with the spec advisor and resume at SG4.

## State
Actions.lisp: SG1-SG3 accepted, 36 actions, replay from the start SUCCESS-P T, goal not yet reached.
Endpoint: agent at location2, free.  tray1 on pressure-plate3 (gate11 open); connector1 on the
ground at location2 relaying transmitter3 to receiver3 and receiver4 (gate10, gate13 open); box1 on
pressure-plate5 (gate14 open); buzzer1 between gate12 and gate14; gate9 closed (receiver2 lit).

## Checkpoints
None (state starts from replaying Actions.lisp; no recorder).

## Restore
(stage escort-mission)
(load "doc/problems/escort-mission/Actions.lisp")   ; separate top-level form
Endpoint: (action-sequence-validation-final-state *accepted-validation*)
Delete vals.lisp before staging a renamed spec copy (stale vals.lisp re-stages the original).

## Open items
1. Rule changes waiting for the spec advisor (told, D, 2026-12-15), none applied:
   a. transmitter2's beam (2.4 m) cannot be blocked, even by the agent on box1 at location41.
      The spec comment says it can; the model opens gate9 that way.
   b. The agent riding box1 riding buzzer1 can jump over a closed gate (tested at gate10).
      Not modelled.
   c. buzzer1 crossing a connector1 relay (transmitter3 -> receiver3) darkens receiver3 and
      closes gate10, stopping buzzer1's westward run (J4a was omitted; its reconsider
      condition is now met).
   d. buzzer1 would pass under a relay beam set high (connector1 on pedestal1), but fence3
      blocks transmitter3 -> pedestal1.
2. The east looks one object short without axe1 or jammer1 (deduction, A, unchecked):
   pressure-plates 8, 9, 10 held at once, plus one object kept at pressure-plate3 for gate13;
   only box1, tray1, connector1 are east.

## 2026-12-15 13:30 PT: buzzer-riding rules added (revised J8, agreed by D)
- tech/buzzer.lisp rules 8-10; spec fact (buzzer-jump> buzzer1 gate10 gate12 pedestal1). Patch: riding-rules.patch.
- Checks C15, C16 in spec-analysis.txt. Boarding takes 7 moves from the SG3 end.
- Note: stage keys a problem copy by its ";;; Filename:" header; a test copy needs its own.
- Open: the ride cannot pass gate9 (it stays closed); jumping over a closed gate from box1 is still omitted.
- Next: D names the next subgoal.
