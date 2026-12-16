# Rule change: tray catch and JUMP-IN-PLACE (solving, 2026-12-15)

Told by D, 2026-12-15: box1 can hover over floor-blower2 and the agent holding tray1 can step
onto the blower; the agent holding the tray with box1 on it at location41 can jump 0.5 m in place, interrupting transmitter2's beam long enough to get through gate9.

T1 (catch, -floor-blowing). An agent holding a tray, carried up a floor stream to where a
   box hovers unsupported, catches the box on the tray instead of knocking it down to the
   drive's location (revises the 2026-12-14 knock rule for this case only).
T2 (JUMP-IN-PLACE, D's name). An agent standing on the ground at a beam-via location, holding a tray with a
   load, can jump 0.5 m in place (new parameter).  If the load's top, raised 0.5 m, reaches the
   beam's elevation, the beam's receiver is dark for a moment; a gate that darkness opens
   is MOMENTARILY-OPEN for that agent there, so it can walk through from that location.
   As at buzzer1's gate12, a load riding the held tray is stopped at that gate.
   Revised 2026-12-16 (D: "Yes, that split"): the agent's own body counts too, jumping from
   the ground or from a box, in every problem.  A receiver named in the spec fact
   (jump-in-place-tray-load-only> R) counts only a held tray's load, with the agent on the
   ground; escort-mission names receiver2, since its solution needs box1 on the tray.
   Not counted: a jump from a pedestal, plate or hover.

Model check before the change: from the SG3 end, (on box1 tray1) has no plan within 12
moves (2,005,522 states), since the arriving agent knocks box1 down.

Status: both added and tested, 2026-12-15 (D: "Add both and test"); split added and tested, 2026-12-16.
