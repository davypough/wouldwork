# leap-of-faith — Handoff
Updated 2026-12-07 (stationary-mine and pedestal techs done; wall-blower screen stop done).  Status: **Diagram complete and ready for the problem advisor**
(`doc/diagram-advisor.md`, Section 11): check list empty, frame confirmed in game, names
settled (screen1-4, pressure-plate1, lowering-fence1, sigil1 confirmed by D; the rest A's
proposals), operations and wiring recorded, 20 candidate locations with the sightline review
done.

## Next step
The problem advisor's problem definition, with the Briefing and the diagram as the supplied
problem (separately authorized).

## State
leap-of-faith-level.drawio (frame_yaw 45, rectangle 5517 10517 -710 3090) from 5.level of
episode 3718130504, with location markers; leap-of-faith-level-locations.txt;
leap-of-faith-level-checks.txt ("No unsettled items"); names in leap-of-faith-level-names.json
(gate1-4, screen1-4, transmitter1, receiver1, pressure-plate1, wall-blower1, stationary-mine1, jammer1,
recorder1, pedestal1, sigil1, lowering-fence1; tray1 told by D).  Level JSON in the Linux VM
at ~/t/leap-of-faith-full.json (rebuild with talos-level-actors.py and talos-level-traits.py
if gone).
Game state: untouched (A used only the photo-mode camera); agent at the entrance, ShowDebug on.

## Open items
- Told by D (2026-12-09): screen4 is specially marked recorder-impassable, so a recording stops
  at once if the ghost or the agent passes through it.  This differs from problem-analysis.txt
  item 8 (the ghost passes screen1-4 as the live agent does); the agreed analysis is not yet
  changed.
- The locations script does not model wall-blower1's stream, stationary-mine1's 5 m radius, or where a
  jammer can be carried.
- lowering-fence1 and sigil1 are no-ops, kept for reference (D); sigil1's location
  (location13) is the goal.
- *New objects* list (Briefing): stationary-mine1 is done -- tech type `stationary-mine`
  (`tech/stationary-mine.lisp`, test `test/talos/problem-stationary-mine-test.lisp`, 2026-12-07);
  pedestal1 is done -- tech type `pedestal` (`tech/pedestal.lisp`, test
  `test/talos/problem-pedestal-test.lisp`, 2026-12-07), height simplified to the default 1.
  The New objects list has no open items.
- Settled 2026-12-07: a screen stops every object but an agent, a mine or a buzzer (in-game
  check 10).  New relation `(screen-stop <wall drive> <location>)` in `-gears-fan`: objects
  stop there, a blown agent drops its held cargo there, a box riding a mine is left there
  (`wall-blower.lisp`, `stationary-mine.lisp`); a load check in
  `-stream-passability-init-checks` requires it exactly when a stream crosses a screen.  Test
  `test/talos/problem-wall-blower-screen-test.lisp`.  The spec authors
  `(screen-stop wall-blower1 location2)`.
  Superseded 2026-12-08 (problem advisor): SCREEN-STOP is now optional and no longer required
  where a stream crosses a screen; location2 was dropped and the spec authors no screen-stop
  for wall-blower1 (problem-analysis.txt, WOULDWORK MAPPING).
