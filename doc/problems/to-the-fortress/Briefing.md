# to-the-fortress Briefing

**Puzzle:** C0: To the Fortress, World C: Mountain Fortress, episode Enter the Void (Workshop).
Opened 2027-01-01.  Mapping follows `doc/diagram-advisor.md`.

Fact marks: *file* (level file), *seen* (in the game), *told* (D), *inferred* (A, from the file), *assumed*.  D has confirmed the
object names (2027-01-01).  Positions are diagram metres (x east, y north); heights are above the courtyard floor.

**Spoiler warning.**  The episode's files hold the designer's notes (signs, and a terminal in `3.level`).  A has not read them.  A's
search for the puzzle's name printed a few words of them, none about a solution.


## Goal

Collect sigil1 (*file*).  That lowers lowering-fence1 and opens the way out to World C.


## Level file

**Source.**  Workshop episode 3542495881, level file `0.level`.  Entrance screen "Fortress Entry", ActorID 3497, Puzzle Name
"C0: To the Fortress".  The places below are *file*, corrected by the in-game checks.

**Frame.**  The puzzle is built at 45 degrees to the game's axes.  `frame_yaw` -45, from the checkpoint just inside the entrance, which
faces that way (confirmed, *seen*).  Rectangle -187 2313 6699 9699 cm in the turned frame.  The courtyard floor is at game Z 8184.3 cm.

**Areas.**
1. **Entrance hall** (13..25, 1..6).  Entered from the south through screen1 (17..21, y 1).  Holds pressure-plate1 (23.0, 3.5).  An arch
   (17..21, y 6) leads north into the courtyard; stairs2 leads west to the way out.
2. **East room** (25..29, 1..6), behind gate1 (x 25).  Holds connector1 (26.7, 4.5) and connector2 (26.7, 2.5).
3. **Courtyard** (13..25, 6..20).  Two iron fences 2.5 m high make the path wind: fence3 (13..21, y 10), open at its east end, and fence2
   (17..25, y 16), open at its west end.
   - South strip (y 6..10): transmitter1, blue (13.5, 8.0), height 1.5 m, faces east.  flat-fence1, iron bars lying flat, is over it at 2.2 m.
   - Middle strip (y 10..16): buzzer1 has its patrol path between (14.5, 13) and (23.5, 13).  wall-gears1 (13.3, 13.0), with fan1 on it, blows east along the same
     line, always turning; its stream is 12 m long, 2 m wide and centred 1.5 m up.  window3 and window4 are the sides of a small house over
     the east end of the patrol path.
   - North strip (y 16..20): receiver1, blue (24.7, 18.0), height 1.5 m, faces west; angled-gears1 (22.6, 19.5).
4. **North yard** (19..25, 20..24), open to the north strip.  A tower closes its east side.
5. **Raised walkway**, terrace3, 2.3 m up (*seen*): (9..13, 6..24) and (13..19, 20..24).  Its sides toward the courtyard and the north
   yard are edges, not walls (*told*): edge1 (x 13, y 6..20), edge2 (13..19, y 20) and edge3 (x 19, y 20..24), with tops at 2.5 m, about 0.2 m
   above its floor.
6. **Anteroom** (1..9, 6..10), on terrace1, 0.7 m up (*file*; 0.8 m *seen*).  stairs1 comes down into it from terrace3.  Holds receiver2, blue
   (1.3, 8.0), height 2.0 m, faces east.
7. **Sigil room** (1..9, 10..18), on terrace1, behind gate2 (1..5, y 10).  Holds sigil1 (5.0, 14.0).
8. **Way out** (0..13, 1..6), terrace2, 1.1 m up (*seen*), cut at x 9 by lowering-fence1 and screen2 together.  A bridge goes on west to
   the portal into World C, which lies outside the diagram.

**Barred openings.**  fence1 (x 9, y 12..16) is between terrace3 and the sigil room, and fence5 (2..4, y 6) between the anteroom and the
bridge.  Each is an opening in a wall filled with iron bars, which stop beams (*told*), so they are fences, not windows.  They were first
called window1 and window2, and those two names are no longer used.

**Wiring** (*file*).
- pressure-plate1 opens gate1.
- receiver1 turns angled-gears1, after charging for 4 s.
- receiver2 opens gate2, after charging for 2 s.
- sigil1 lowers lowering-fence1.
- wall-gears1 has no controller: it always turns.


## In-game checks

Done by A on 2027-01-01, in photo mode and on foot, with the position readout.  All are *seen*, unless marked.
1. **Frame.**  At the entrance, facing in, the yaw was -47.1, so `frame_yaw` -45 holds.  From above, pressure-plate1, gate1 and the
   ends of both courtyard fences came out within 0.1 m of the file.
2. **Floors.**  terrace1 0.8 m, terrace2 1.1 m (also stood on), terrace3 2.3 m.  The file's 0.7 m for terrace1 is kept.
3. **Stairs.**  stairs1 x 6.3..9.0, y 6.2..9.9.  stairs2 from x 13.6 up to about 12.2 (top end to 0.3 m).
4. **Openings.**  All are open: the arch (17..21, 6), (21..25, 10), (13..17, 16), (9, 6..10), (13, 1..6) and (19..25, 20).
5. **Bridge fences.**  Each ends at the corner pillar where the wall begins, so it is beside the wall, not on top.
6. **fence1** is y 12..16, 3.0 to 4.3 m up; **fence5** is x 2..4, 1.5 to 2.7 m up.  Iron bars fill both, with no gap.  The bars are
   the same pieces as the iron fences (*file*), and stop beams (*told*, D, 2027-01-01).
7. **flat-fence1** covers (13..15.6, 6..10), 2.2 m up, and stops beams (*told*, D, 2027-01-01).  The way east from transmitter1, below it, is clear.
8. **The small house** is open to the west only.  Its north and south sides are window3 and window4, both grated.
   They pass beams (*told*, D, 2027-01-01).
9. **buzzer1** does not patrol at the start: it sits in the small house, where the stream of wall-gears1 holds it.
10. **North yard.**  Closed on the east.  The archway in the tower there is a bricked-up niche.
11. **wall-gears1.**  Its fan can be taken off: aimed at it, the game offers "Detach Fan".  It was not taken.  The fan is fan1.
12. **angled-gears1** is bare gears and needs a fan.  It is tilted 45 degrees up and points 15 degrees north of west (*file* agrees).
    It lands an agent on terrace3 just past edge3 (*told*, D, 2027-01-01); by the file's direction, at about y 20.5 to 21.


## Questions for D

None open.


## Candidate locations

None.  D does not need locations analyzed for this puzzle (2027-01-01).


## Hints for downstream advisors

Noticed by A while mapping, not developed or confirmed.
- fan1 is the only fan, so angled-gears1 can only blow with the fan from wall-gears1.  Taking it also stops the stream in the middle
  strip, which now holds buzzer1 in the small house; buzzer1 would then be free to patrol.
- angled-gears1 can throw an agent over edge3 onto terrace3, landing just past the edge (*told*).


## New objects

None without a tech type: buzzer, angled-blower, angled-gears, wall-gears, fan and stairs all have one.
