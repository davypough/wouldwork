# leap-of-faith — Handoff
Updated 2026-12-07 (stationary-mine and pedestal techs done).  Status: **Diagram complete and ready for the problem advisor**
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
- The locations script does not model wall-blower1's stream, stationary-mine1's 5 m radius, or where a
  jammer can be carried.
- lowering-fence1 and sigil1 are no-ops, kept for reference (D); sigil1's location
  (location13) is the goal.
- *New objects* list (Briefing): stationary-mine1 is done -- tech type `stationary-mine`
  (`tech/stationary-mine.lisp`, test `test/talos/problem-stationary-mine-test.lisp`, 2026-12-07);
  pedestal1 is done -- tech type `pedestal` (`tech/pedestal.lisp`, test
  `test/talos/problem-pedestal-test.lisp`, 2026-12-07), height simplified to the default 1.
  The New objects list has no open items.
- wall-blower's model carries any struck object straight to its aimed-at location, but in the
  game a screen stops every object except the mine: jammer1 blown from location11 would stop at
  screen4.  To settle with D before the spec relies on it.
