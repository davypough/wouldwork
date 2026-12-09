# intersect — Handoff
Updated 2026-12-09.  Status: SOLVED in the game by D (sigil collected) with the 40-action
plan; now 41 actions (SG1 9 + SG2 11 + SG3 21), one added 2026-12-09 to follow the game's beams; spec revision 4 (location10 (8, 1), location11 (2, 15) added; location4
and location5 removed for the 999-object limit).
Problem spec: probs/problem-intersect.lisp.
Corresponding diagram (Talos only): doc/problems/intersect/intersect-diagram.png (does not
yet show location10, location11).

## Next step
None required.  Optional: a search for a shorter plan.

## State
Accepted actions in Actions.lisp and Validation.txt: 41 (Linux VM replay, 2026-12-09: success T, goal satisfied).
Final state: agent1 at location7; connector1 at location10 (transmitter1, receiver1);
connector2 at location9 (transmitter2, receiver2); connector3 on plate1 at location6
(connector2, receiver4); gates 1, 2, 4 open.

## Checkpoints
None.  intersect has no recorder, so subgoals use the state start: replay Actions.lisp and
take (action-sequence-validation-final-state *accepted-validation*).

## Restore
(stage intersect)
(load (merge-pathnames "doc/problems/intersect/Actions.lisp" (asdf:system-source-directory :wouldwork)))

## Open items
- No static profile on file (the stale one was removed); regenerate if needed.
- The diagram does not show location10, location11 (D's drawing).
- 999-object limit: doc/open-issues.txt, NEED of 2026-11-10 (open).
- Engine/game differences found in play: both corrected in tech/ 2026-12-09 (doc/talos-technology-review.md, Differs 6, Ask 4).
