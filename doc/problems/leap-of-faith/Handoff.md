# leap-of-faith — Handoff
Updated 2026-12-12.  Status: **Specification complete and accepted** (D, 2026-12-12).
`probs/problem-leap-of-faith.lisp` finds and proves a 26-action minimum (`*threads*` 16,
`*depth-cutoff*` 26, 54.6 s), and D's in-game replay of that plan succeeded.  Records:
`problem-analysis.txt` (revised 2026-12-11, corrected 2026-12-12), `spec-analysis.txt`
(consolidated), `spec-analysis-route-checks.txt` (faults and how each was found),
`spec-analysis-search-handoff.txt`.

## Next step
Optional: the search advisor (`doc/search-advisor.md`), first question the remaining-steps
bound (not authorized).  The spec and its tech changes are not yet committed.

## State
- Diagram: leap-of-faith-level.drawio (frame_yaw 45, rectangle 5517 10517 -710 3090) from
  5.level of episode 3718130504, with the 10 kept location markers;
  leap-of-faith-level-locations.txt (the diagram advisor's 20 candidates and coordinates);
  leap-of-faith-level-checks.txt ("No unsettled items"); names in
  leap-of-faith-level-names.json (gate1-4, screen1-4, transmitter1, receiver1,
  pressure-plate1, wall-blower1, stationary-mine1, jammer1, recorder1, pedestal1, sigil1,
  lowering-fence1; tray1 told by D).  Level JSON in the Linux VM at
  ~/t/leap-of-faith-full.json (rebuild with talos-level-actors.py and talos-level-traits.py
  if gone).
- Analysis, key decisions (2026-12-11): two recordings (one cannot solve the puzzle); jump
  included, for the agent's ride on the ghost's tray from pedestal1 to location7; screen4 a
  recording barrier, so the plate is pressed with no cycle open; one jam from location9
  covers the mine's ride.  A 24-action route was sketched (growth item 3); with the two
  step moves on the plate it is the proven 26-action minimum.
- Game state: untouched (A used only the photo-mode camera); agent at the entrance,
  ShowDebug on.

## Open items
- Deferred (spec-analysis.txt, READINESS AND OPEN ISSUES): check 17, the R4
  prefix-pruning test; a `*threads*` 2 test/talos problem with coordinate walking.
- The locations script does not model wall-blower1's stream, stationary-mine1's 5 m
  radius, or where a jammer can be carried.
- lowering-fence1 and sigil1 are no-ops, kept for reference (D); sigil1's location
  (location13) is the goal.
