# escort-mission — Solving Handoff
Updated 2026-12-17.  Status: solving advisor, CLOSED. Goal (agent1 at location14) reached in 130 actions.
Problem spec: probs/problem-escort-mission.lisp (pedestal1 top changed 27/10 -> 5/2, told, D, 2026-12-15).
Corresponding diagram: doc/problems/escort-mission/escort-mission-level.drawio.
Search depth: subgoal searches used cutoffs 2-16, min-length, serial, min-steps pruning off.
Briefing.md and Handoff.md in this folder are the diagram advisor's; the solving records are
solving-briefing.md and this file.

## Next step
None. The solution is closed; solving-briefing.md's Result lists its premises and gaps.

## State
Actions.lisp: SG1-SG9 accepted, 130 actions. Replay from the start: SUCCESS-P T, GOAL-CHECKED-P T,
GOAL-SATISFIED-P T (2026-12-17); Validation.txt written. No recorder, so no solution validator applies.
Endpoint: agent1 at location14; fan1 on pressure-plate11 (gate18 open); tray1 on pressure-plate9 and
box1 on pressure-plate10 (gate17 open).

## Checkpoints
None (state starts from replaying Actions.lisp; no recorder).

## Restore
(stage escort-mission)
(load "doc/problems/escort-mission/Actions.lisp")   ; separate top-level form
Endpoint: (action-sequence-validation-final-state *accepted-validation*)
Delete vals.lisp before staging a renamed spec copy (stale vals.lisp re-stages the original).

## Open items
(Items 1 and 2 are historical, from the SG3 pause; the later sections record how each was settled.)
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

## 2026-12-15 14:10 PT: gate heights and gate jump (told, D)
- Spec: every gate but gate9 is 3 m; buzzer-gate-jumps> lists 22 (gate side landing) entries.
- tech/buzzer.lisp rule 11: JUMP-OVER-GATE-FROM-BUZZER-RIDER. Checks C17, C18 in spec-analysis.txt.
- Open item 1b is now modelled. gate9 still cannot be jumped, so the ride does not get west of gate9.
- Next: D names the next subgoal.

## 2026-12-15 14:20 PT: transmitter2's beam raised to 2.6 m (told, D)
- The agent on box1 at location41 no longer blocks it; gate9 no longer opens that way. Checks C19, C20.
- Open item 1a is now modelled. No modelled way to open gate9 is known (none within 10 moves of the SG3 end).
- Next: D names the next subgoal.

## 2026-12-15 16:40 PT: tray catch and JUMP-IN-PLACE added (told, D)
- tech/-floor-blowing.lisp catch; new tech/jump-in-place.lisp; tech/-mobility-action.lisp stops a held tray's load at a momentarily open gate. Checks C21-C24 in spec-analysis.txt.
- Both rules work in test copies: catch at floor-blower2; JUMP-IN-PLACE at location41 takes the agent past gate9 to location6, location3 or location25, leaving box1 at location41.
- connector1 on pressure-plate3 keeps gates 10, 11, 13 open in tray1's place.
- Open (deduction, A, not searched): the loaded tray must pass gate12 to reach location41, and only buzzer1 opens gate12, momentarily, which stops box1. Holding pressure-plate4 would need a fourth object (see open item 2).
- Next: D says whether box1 can ride the tray through gate12 while buzzer1 holds it open.

## 2026-12-16 01:40 PT: gate12 answer and JUMP-IN-PLACE split (told, D)
- D: gate12 bounces buzzer1 and its load unless something else is on pressure-plate4.
- tech/jump-in-place.lisp counts the agent's own body in every problem; spec fact (jump-in-place-tray-load-only> receiver2) keeps box1 on tray1 required here. Checks C25-C27 in spec-analysis.txt.
- Open: the loaded tray still has to get past gate12 to location41, which needs pressure-plate4 held by a fourth object (see open item 2).
- Next: D names the next subgoal.

## 2026-12-16 05:40 PT: subgoal (holding agent1 jammer1) (named by D)
- From the SG3 end: no plan within 14 moves (4,604,905 states, min-length, graph search; needs --dynamic-space-size 12000).
- From jiptest's JUMP-IN-PLACE to location6 (agent west of gate9 holding the empty tray, box1 left at location41): no plan at all (search space exhausted at depth 8, 173 states). West of gate9 the agent reaches only location3, location6, location25 and ladder2.
- Why (deduction, A): jammer1 is behind gate8, which needs pressure-plate1 AND pressure-plate2 held while the agent walks through; only tray1 comes west, and buzzer1 cannot pass gate9. switch1 (gate6, gate7, axe1) is west of gate6.
- Next: D says whether, in the game, the agent can step off one of those plates and get through gate8 before it closes, with tray1 on the other.

## 2026-12-16 08:55 PT: box1 rides the tray through gate9 (told, D)
- tech/jump-in-place.lisp opens the gate (OPEN) for the passage, so box1 stays on tray1; buzzer1's momentary gates still stop a tray's load. Checks C28-C30 in spec-analysis.txt.
- From the jump to location6: (holding agent1 jammer1) in 6 moves (tray1 down at location6 drops box1 on pressure-plate2, tray1 to pressure-plate1, gate8 opens, PICKUP-JAMMER).
- From the SG3 end: still no plan within 14 moves (4,609,153 states).
- Open (deduction, A): the loaded tray is made only at floor-blower2 (location31, x 69), and reaching location41 means passing gate13 and gate12 westward; gate12 needs pressure-plate4 held by a fourth object, since buzzer1's momentary opening stops box1 (D).
- Next: D says how the loaded tray gets past gate12, or names another subgoal.

## 2026-12-16 09:25 PT: loaded tray toward location41 (D: yes)
- (and (on box1 tray1) (holding agent1 tray1)) from the SG3 end: no plan within 13 moves (3,104,383 states).
- By hand it takes 15 moves (validated by hand): seq7's 5 moves; carry tray1 to location31 and set it down; take box1 from pressure-plate5 at location19; TIME-BUZZER GATE14 LOCATION28 (buzzer1 kept east, so it does not lift box1 off floor-blower2); PUT-BOX on floor-blower2 (hovers at location38); pick up tray1; step onto floor-blower2: (on box1 tray1) at location38. Gates 10, 11, 13 open; gate12 closed.
- From that catch, (on box1 tray1) (holding agent1 tray1) at location41: no plan within 14 moves (928,654 states). gate12 is the block: buzzer1 is east of gate14, and pressure-plate4 has nothing on it.
- Next: D says how the loaded tray passes gate12 in the game.

## 2026-12-16 10:40 PT: agent holding jammer1 in 25 moves (told, D)
- D: the catch comes after buzzer1 leaves floor-blower2 toward gate12; the loaded tray then passes gate12 when buzzer1 opens it briefly. tech/-mobility-action.lisp back to origin/main; tech/buzzer.lisp timing exception. Checks C31-C33 in spec-analysis.txt.
- Plan from the SG3 end (validated, 25 actions; file /mnt/project-files/escort-mission-solving/seq25.lisp): connector1 onto pressure-plate3 (gates 10, 11, 13 open); tray1 to location31; box1 from pressure-plate5; TIME-BUZZER GATE12 GATE14; PUT-BOX on floor-blower2; catch on tray1; TIME-BUZZER GATE12 LOCATION31; walk to location41; JUMP-IN-PLACE through gate9 to location3; tray1 down (box1 on pressure-plate1); tray1 on pressure-plate2; gate8 opens; PICKUP-JAMMER at location27.
- Quirk (A): one extra TIME-BUZZER step after the catch, because box1 on the held tray counts as a stop on buzzer1's path.
- D accepted it as SG4 ("yes update actions.lisp too"). Actions.lisp now holds 61 actions; they validate from the start state (success T).
- Next: D names the next subgoal.

## 2026-12-16 11:35 PT: subgoals fan1 and axe1 (named by D)
- (holding agent1 fan1) from the SG4 end: no plan within 12 moves (2,027,840 states). jammer1 can't cross gate9 eastward with the agent (none within 13 moves, 3,857,775 states); D: the agent can't set jammer1 on the tray it holds. Set aside.
- (holding agent1 axe1): no plan within 12 moves. D: gate6 and gate7 are low; the agent riding buzzer1's box jumps over them (the model already has buzzer-gate-jumps for gate6).
- Staged searches, then a 15-move plan by hand (validated from the SG4 end; /mnt/project-files/escort-mission-solving/seq-axe15.lisp): jam gate9 with jammer1 from location25; tray1 from pressure-plate2 onto pressure-plate4 (gate12 open, so buzzer1 can roll west); box1 from pressure-plate1 onto floor-blower2; step onto the blower; BOARD-BUZZER-RIDER; buzzer1 rolls west to gate6/7; JUMP-OVER-GATE-FROM-BUZZER-RIDER to location35; walk to location29; PICKUP-AXE.
- D (11:28 PT): buzzer1 cuts connector1's beam to receiver3, so gate10 closes and stops it. Modelled (C34-C35); the 15-move plan now ends with the agent at location41, east of gate9.
- Open (deduction, A): for buzzer1 to reach gate6/7, gate10 must be open without connector1's beam to receiver3 (jammer1 on gate10, connector1 off pressure-plate3 so transmitter3 lights receiver4 directly), and gate9 must open with jammer1 elsewhere. The model has no way for buzzer1 to pass gate9 then.
- Next: D says whether the agent riding the box on buzzer1 past location41 breaks transmitter2's beam so gate9 opens for it.

## 2026-12-16 13:10 PT: buzzer1 cannot get west of gate9 (told, D; searched, A)
- D: the agent riding box1 on buzzer1 past location41 does not break transmitter2's beam, so gate9 stays shut for it.
- Search: (open gate9) and (open gate10) with no connector paired to receiver3: none within 10 (455,230 states).
- Search: buzzer1's stretch reaching gate6, no rider required: none within 12 (2,025,542 states).
- Deduction (A): jammer1 opens only one of gate9 and gate10. gate10 otherwise needs a connector relay from transmitter3 (y 5) to receiver3 (y 16.5), and any such relay crosses buzzer1's line (y 11), so the buzzer closes gate10 on itself. gate9 otherwise needs receiver2 dark, which only JUMP-IN-PLACE at location41 gives.
- Next: D says how buzzer1 gets west past both gate10 and gate9 to reach gate6.

## 2026-12-16 15:40 PT: box1 holds buzzer1 off the beam (told, D; searched, A)
- D: from the jammer point, tray1 on pressure-plate4, box1 set on the line between gate10 and the beam just after buzzer1 rebounds; buzzer1 then rebounds from box1 and runs west through gate10 and gate9.
- Model: location42 (42, 11) on buzzer1's path; the beam cut at gate10 now needs nothing standing at location42. Checks C36-C38 in spec-analysis.txt.
- Search: buzzer1 between gate6 and box1 in 9 moves from the jammer point; then no plan to holding axe1 within 10 more moves (333,640 states).
- Open (deduction, A): box1 is now the blocker, so there is no box for the agent to ride over gate6, and boarding needs a floor drive inside the stretch gate6..location42, where there is none.
- Next: D says how the agent gets onto buzzer1 west of gate10.


## 2026-12-17 freezing buzzer1 (told, D; searched, A)
- D: a jammer freezes a buzzer (or mine) at a spot both see; a frozen buzzer presses the plate under it; the agent can set a box on a frozen buzzer from the ground. Modelled for buzzers (JAM-BUZZER, PUT-BOX-ON-BUZZER); mines not. Checks C39-C42 in spec-analysis.txt.
- Works: buzzer1 frozen on pressure-plate1 with jammer1 on pressure-plate2, so gate8 opens; box1 set on frozen buzzer1 at location3.
- Search: (holding agent1 axe1) from the C37 end: none within 12 (1,752,183 states).
- Open (deduction, A): the box top on a frozen buzzer is 1.5 m plus the box, above the agent's 1 m climb limit, and the west stretch has no floor drive, so the agent cannot get onto the box there.
- Next: D says how the agent gets onto box1 on buzzer1 west of gate10.
- 18:05 PT (told, D): buzzer1 sits on the floor, top 1 m (was 1.5 m). Changed *BUZZER-TOP*; the box goes onto a frozen buzzer under the normal 1 m set-down limit. The agent cannot climb onto box1 on frozen buzzer1 (D). Check C43.

## 2026-12-16 18:25 PT agent holding axe1 in 33 moves (told, D; searched, A)
- D: pedestal2 is 1 m high; only a box rides a buzzer or a mine; buzzers and mines share traits (riding height, pressing plates).
- Model: pedestal2 1 m; named jump between pedestal2 and buzzer1's rider across gate8 (open or momentarily open). Checks C44-C45.
- Plan from the SG4 end (validated, 33 actions; /mnt/project-files/escort-mission-solving/seq-axe33.lisp): jam gate9 from location25; tray1 to pressure-plate4; box1 at location42 so buzzer1 runs west past gate10; box1 back to location25; jammer1 picked up (gate9 closes; stretch gate6..gate9); JAM-BUZZER freezes buzzer1 on pressure-plate1 at location3; PUT-BOX-ON-BUZZER; pick up jammer1 (unfreezes); jammer1 onto pressure-plate2; gate8 opens as buzzer1 passes pressure-plate1; agent onto pedestal2; JUMP-ONTO-BUZZER-RIDER; JUMP-OVER-GATE-FROM-BUZZER-RIDER over gate6 to location35; PICKUP-AXE at location29.
- Next: D accepts it as SG5 (then append to Actions.lisp) or not.
- 18:35 PT: D accepted it as SG5 ("yes"). Actions.lisp now holds 94 actions; they validate from the start state (success T). Next: D names the next subgoal.
- 2026-12-17 11:15 PT (D): the 33 SG5 steps work in the game. Steps 12-16 are a timed run: after box1 leaves location42, jammer1 must be off gate9 before buzzer1, heading east, reaches gate9 (T10). Model left as is (step 13 stands in for the timing).
- Next: D names the next subgoal.

## 2026-12-17 11:25 PT: SG6 switch1 flipped (named by D)
- D: "turn off the switch". Model: switch1 starts without SWITCHED-ON; TOGGLE-SWITCH sets it and opens gate6 and gate7 (naming differs from D's "off"; the effect is the same flip).
- Plan from the SG5 end (search, 2 moves): walk location29 to location20, TOGGLE-SWITCH. D accepted ("yes"). Actions.lisp now holds 96 actions; they validate from the start.
- Next (D): reopen gate9 and cut down tree1.

## 2026-12-17 12:05 PT: SG7 gate9 open and tree1 felled (named by D)
- Whole subgoal, cutoff 12: search ran out of time (1.38M states). Split: (open gate9) in 4 (axe1 down at location6, jammer1 from pressure-plate2 jams gate9); then tree1 in 8 (axe1 on pressure-plate5 opens gate14, through, axe1 back, CUT-TREE at location28). gate14 closes behind the agent.
- D accepted ("yes"). Actions.lisp now holds 108 actions.
- Look-ahead: (has-location agent1 location14) from the SG7 end: none within 8 (75,586 states).
- Next: D names the next subgoal.

## 2026-12-17: SG7 redone, axe1 presses no plate (told by D)
- D: axe1 is too light to depress a plate. tech/ changed (spec-analysis C46-C48). The old SG7 failed at the walk through gate14.
- Kept the gate9 part (4 moves). New tree part, 9 moves: TIME-BUZZER GATE4 LOCATION6, walk to location35, take box1 off buzzer1, walk to location19, box1 on pressure-plate5 through window5 (gate14 opens), back to location6 for axe1, walk through gate14 to location28, CUT-TREE. Actions.lisp holds 109 actions.
- box1 stays on pressure-plate5 and buzzer1 runs without a rider. D accepted ("yes, this works", 2026-12-17 12:15 PT).
- Next: D names the next subgoal.

## 2026-12-17 13:40 PT: SG8 holding fan1 (named by D)
- First try: box1 to pressure-plate8, agent into pressure-plate9's bay (7). Dead end: gate14 closes behind, nothing for pressure-plate10.
- D: buzzer1 can press pressure-plate8 now the tree is down; jammer1 can jam gate9 from off the line; eastbound buzzer1 passes gate10 before the beam. Model: LET-BUZZER-PASS (spec-analysis C49-C51).
- Found, 18 moves in 3 parts: (a) axe1 down at location28, jammer1 from pressure-plate2 jams gate9 from location25, LET-BUZZER-PASS gate10 (buzzer1 gate10..gate16); (b) tray1 from pressure-plate4 to pressure-plate9 through gate16 while buzzer1 holds it open; (c) box1 from pressure-plate5 (location5) to pressure-plate10, gate17 opens, PICKUP-FAN at location34. 127 actions validate. D accepted ("yes, this works", 13:43 PT); Actions.lisp holds 127 actions.
- Next: D names the next subgoal.

## 2026-12-17 13:55 PT: SG9 goal reached, CLOSED (route chosen by D)
- Look-ahead from the SG8 end: (has-location agent1 location14) in 3 moves by either route: fan1 down, ladder3 past gate18 (42 states); or fan1 on pressure-plate11, gate18 opens (5,236 states). Screen1 and ladders pass only an empty-handed agent.
- The pressure-plate11 search first crashed: BUZZER-BEAM-PASS-OPTIONS tested (gate PATH-END) once buzzer1's stretch reached the path's end. Fixed in tech/buzzer.lisp (helper buzzer-bound-gate-p guards both bounds); 127 actions still validated, start-state children unchanged.
- D chose fan1 on pressure-plate11. Actions.lisp holds 130 actions; the replay satisfies the goal and writes Validation.txt.

## 2026-12-17 14:55 PT: gate19's real rule (told, D)
- D: goals may be reached in either order; continue after each (problem-analysis USER OBJECTIVE; rule added to doc/problem-advisor.md). Problem 2 starts from problem 1's end.
- The spec now copies gate19's hidden override (spec-analysis C52-C54): gate19 is closed only while pressure-plate12 is pressed and pressure-plate13 is empty. The 130 actions still validate.
- Note (A): problem 1's goal is agent1 at location14, which the last move reaches on the ground beside pressure-plate12; stepping onto the plate closes gate19 and starts floor-blower1, and stepping off reopens gate19.
