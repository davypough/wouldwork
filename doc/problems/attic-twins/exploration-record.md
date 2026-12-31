# attic-twins - Exploration record

Opened 2026-12-30.  Goal, places, objects, wiring and rules are in `Briefing.md`.  Marks as there; *calculated*: by A from the level
file, not yet seen in the game.  D and A work backward from the goal to the next subgoal, and go forward when that falters
(`doc/exploration-advisor.md`, Section 4).

## Result
**Solved in play by D, 2026-12-31:** sigil1 and star1 both collected.

## Solution as played
D reported the result of each move, not each action, so the steps are those agreed before the move.  The failed attempt of move 5 is left out.

*The first gate for each agent*
1. ladder1: agent1 climbs over into the east corridor, leaving connector1 where it stands.
2. switch1: agent1 works it.  gate7 to gate10 open, and with them the transmitters' cages.
3. connector2's starting place: agent1 picks up connector2.
4. Beside window1, just north of ladder1's post: agent1 sets down connector2, paired with transmitter1 and receiver4.  gate4 opens.
5. Same place: control to agent2.
6. gate4: agent2 walks through.
7. connector4's starting place: agent2 picks up connector4.
8. Beside window5, near its north end: agent2 sets down connector4, paired with transmitter2 and receiver1.  Red and blue still stop each other.
9. Beside window5, southern half: control to agent1.
10. Beside window1: agent1 picks up connector2.  connector4 turns blue and gate1 opens.
11. gate1: agent1 walks through with connector2.

*agent1 past gate2 and gate3*

12. Beside window2: control to agent2.
13. Beside window5, near its north end: agent2 picks up connector4.  gate1 closes.
14. Same place, hard against window5: agent2 sets down connector4, paired with transmitter1 and receiver2.  gate2 opens.
15. Beside window5, about its middle: control to agent1.
16. gate2: agent1 walks through with connector2, to connector3.
17. Beside connector3: control to agent2.
18. Beside window5: agent2 picks up connector4, to try receiver3 from there.  It fails (move 5), and gate2 closes.
19. The place of step 14: agent2 sets down connector4, paired with transmitter1 and receiver2.  gate2 opens.
20. Beside window5, about its middle: control to agent1.
21. gate2: agent1 walks back south with connector2.
22. Beside window2, near its north end: agent1 sets down connector2, paired with transmitter2 only.  It turns blue.
23. gate2: agent1 walks north again.
24. Beside connector3: control to agent2.
25. The place of step 14: agent2 picks up connector4.  gate2 closes.
26. South end of window5: agent2 sets down connector4, paired with connector2 and receiver3.  gate3 opens.
27. Beside window5, about its middle: control to agent1.
28. connector3's starting place: agent1 picks up connector3.
29. gate3: agent1 walks through with connector3.

*pressure-plate1, then agent2 past gate5 and gate6*

30. Middle of the east bay: agent1 sets down connector3, without pairings.
31. screen2: agent1 walks through.
32. pressure-plate1: agent1 steps onto it.  lowering-fence1 goes down for good.
33. screen2: agent1 walks back into the bay.
34. Middle of the bay: agent1 picks up connector3.
35. Same place: agent1 sets down connector3, paired with transmitter2 and receiver5.
36. South-east corner of the bay: control to agent2.
37. South end of window5: agent2 picks up connector4.  gate3 closes and gate5 opens.
38. gate5: agent2 walks through with connector4.
39. South end of window6: control to agent1.
40. Middle of the bay: agent1 picks up connector3.  gate5 closes.
41. Same place: agent1 sets down connector3, paired with transmitter1 and receiver6.  gate6 opens.
42. South-east corner of the bay: control to agent2.
43. gate6: agent2 walks through.

*Both plates, then both goals*

44. West bay, just north of gate6: agent2 sets down connector4, without pairings.
45. screen3: agent2 walks through.
46. pressure-plate2: agent2 steps onto it and stays.
47. Same place: control to agent1.
48. screen2: agent1 walks through.
49. pressure-plate1: agent1 steps onto it.  lowering-fence2 goes down for good.
50. screen2: agent1 walks back into the bay.
51. ladder2: agent1 climbs down to the north end of the hall.
52. sigil1: agent1 walks north and collects it.
53. star1: agent1 walks on north and collects it.

**Shorter, not played.**  (a) agent1 sets connector2 down beside window2, paired with transmitter2 only, right after step 11, and walks
through gate2 empty-handed.  Steps 17 to 21 and 23 then fall away.  (b) connector3 gets the pairings of step 35 already in step 30.  Steps
34 and 35 then fall away.  That leaves 45 steps.

## Known behavior
1. switch1 opens the cages of both transmitters (*told*, D, 2026-12-30, from play).
2. connector2 beside window1 lights receiver4 from transmitter1, and gate4 opens (*told*, D, 2026-12-30, from play).
3. Control passes from agent1 to agent2 through window1 and window4 (*told*, D, 2026-12-30: move 2 went as proposed).  Not covered:
   fences, screens and closed gates.
4. connector4 beside window5 lights receiver1 from transmitter2 once connector2 is picked up, and gate1 opens (*told*, D, 2026-12-31:
   move 3 went as agreed).
5. connector4 hard against window5 near its north end lights receiver2 from transmitter1, and gate2 opens (*told*, D, 2026-12-31).  So a
   beam with 0.24 m by calculation was there.
6. No place along window5 lets connector4 both take blue from transmitter2 and light receiver3: the beam to receiver3 meets the wall or
   post in front of it (*told*, D, 2026-12-31).  Not covered: whether receiver3 is clear from the south end of window5, where
   transmitter2 is out of sight.  (Settled by 7: it is.)
7. The relay transmitter2 - connector2 (beside window2) - connector4 (south end of window5) - receiver3 opens gate3 (*told*, D, 2026-12-31:
   move 6 succeeded).
8. pressure-plate1 pressed once lowers lowering-fence1, and it stays down after agent1 has left the plate (*told*, D, 2026-12-31, from play).
9. connector3 in the middle of the east bay lights receiver5 from transmitter2, and gate5 opens, once connector4 is picked up (*told*, D,
   2026-12-31: move 8 succeeded).  Not covered: whether gate5 was open before that, which would show that beams of the same color do not
   stop each other.
10. connector3 at the same spot lights receiver6 from transmitter1, and gate6 opens (*told*, D, 2026-12-31: move 9 succeeded).  So its beam
   passes the lowered lowering-fence1, window14 and screen3.
11. Both plates can be pressed together, one agent on each; agent2 goes on pressing its plate while D controls agent1 (*told*, D,
   2026-12-31: move 10 succeeded).
12. Both plates pressed together lower lowering-fence2, and it stays down after agent1 has left its plate; agent2 was still on the other
   (*told*, D, 2026-12-31: move 11 succeeded).

## Calculated
- connector2 beside window1, north of ladder1's post, takes red from transmitter1 and lights receiver4 (0.56 m clear).  From its starting
  place it does so too (0.32 m clear).
- transmitter2's beam cannot reach the corridor south of gate1 directly.
- connector4 between gate4 and gate5: blue from transmitter2 lights receiver1 (0.54 m clear, near window5's north end) and receiver3
  (0.31 m, further south); red from transmitter1 lights receiver2 (0.23 m).  The two tight ones get a look first.
- transmitter1's beam to the corridor south of gate1 crosses every beam of transmitter2 that goes north or west.
- connector2's red beams, to it and from it, cross blue's way from transmitter2 to connector4.  So connector2 must be picked up for gate1.
- agent2 beside the southern half of window5 sees agent1 near window1; from the north end of window5 the view is much narrower.
- Red to receiver2, two ways.  Direct, transmitter1 - connector4 - receiver2: about 0.24 m clear, only with connector4 hard against window5
  near its north end, about (6.5, 14.9).  Relay, transmitter1 - connector2 (between gate1 and gate2, beside window2) - connector4 -
  receiver2: about 0.5 m, with connector4 about half a metre south of there; its starting place is too far north (0.09 m).
- The relay leaves connector2 red behind gate2.  Its feed from transmitter1 crosses every beam from transmitter2 to the west corridor,
  so gate3 would get no blue.  connector2 can be fetched only if something else holds gate2 open.
- connector1 stands in the line from transmitter1 to window3, so connector3 between gate2 and gate3 gets at best a sliver of red.
- Blue to receiver3.  From connector4 near (6.5, 12.0) A gave 0.2 to 0.3 m, but the game shows it blocked (known behavior 6); with the corner
  beside screen2 taken a little thicker the calculation gives under 0.1 m.  From the south end of window5, near (6.5, 10.6), the same
  calculation gives 0.2 m, but transmitter2 is hidden there.  connector2 between gate1 and gate2, beside window2 near its north end,
  about (17.5, 15.2), takes blue from transmitter2 (0.3 m) and can pass it to connector4 there (about 0.2 m).
- That relay crosses no red beam while gate2 is held open by connector4 (transmitter1 - connector4 - receiver2), as long as connector2 is
  paired with transmitter2 alone.
- For star1, found 2026-12-31.  One spot in the middle of the east bay, about (15.3, 26.4), serves both gates that agent2 must pass:
  - paired with transmitter2 and receiver5, a connector there opens gate5 (0.4 m clear);
  - paired with transmitter1 and receiver6, it opens gate6 (0.5 m clear).  This beam passes lowering-fence1, which should be down by then.
  Both feeds come straight up the hall, and both cross the blue beams connector2 - connector4 and connector4 - receiver3.  So agent2 must
  first pick up connector4.  The feeds do not cross transmitter2 - connector2.
- So agent1 can let agent2 through gate5 and gate6 from the bay, before it goes down ladder2.  Then both plates can be pressed together:
  the agents see each other from plate to plate through window13 and window14 (1.5 m clear).
- Changing control during that: see the *Sight* line in `Handoff.md`.  agent1 in the bay's south-east corner is about 1 m clear of
  connector3's beams, and sees agent2 beside the middle or southern part of window5 (0.6 to 0.8 m clear).
  From the same corner it sees agent2 past gate5 only beside the south end of window6, near (6.2, 18.5) (0.3 m clear), not further north.
- connector3's red to receiver6 also passes the sigil room, window14 and screen3; it does not cross connector2's blue.
- For move 10.  agent2 on pressure-plate2 is in sight of agent1 in the bay's south-east corner past the walls (0.6 m clear), but that line
  passes only about 0.2 m from connector3, which may hide it.  From the open part of the west bay, near (8.5, 26.5), the same corner is
  0.6 m clear of walls and of connector3.  From plate to plate the sight is 1.5 m clear.  agent2 on its plate stands close to connector3's
  red beam and may cut it; gate6 is then no longer needed.

## Options set aside
- Straight down ladder2 to sigil1 after pressure-plate1: D's first order, but then star1 needs the whole way round again.  Put off: D agreed
  to stay off ladder2 for now (2026-12-31).
- connector1 in the hall, blue for receiver3 (0.7 m clear), after a restart: its blue always crosses connector4's red beam to receiver2, so
  gate2 would need another way.
- The relay through connector2 for gate2: the fallback if the direct way misses.
- Back to the start, with connector1 used in the hall to open gate4: kept in reserve (D, 2026-12-30: a good second option if we must
  go back).  connector1 is then out of reach once agent1 has climbed ladder1.
- connector1 set red in the hall before the climb (A's first proposal): works by calculation, but connector1 is then out of reach if the
  beam misses.  D proposed leaving it alone.

## Moves
1. agent1 climbs ladder1 and works switch1, leaving connector1 alone.  Done (D, 2026-12-30).
2. agent2 past gate4: connector2 beside window1, paired with transmitter1 and receiver4; control to agent2; through gate4.  Done as
   proposed (D, 2026-12-30).
3. agent1 past gate1: connector4 beside window5, paired with transmitter2 and receiver1; connector2 picked up and carried through.  Done
   (D, 2026-12-31).
4. agent1 past gate2 with connector2: connector4 set against window5, paired with transmitter1 and receiver2 (the direct way).  Done (D,
   2026-12-31).
5. Proposed: agent1 past gate3 with connector2, with connector4 blue for receiver3; connector3 stays where it is.
   Failed at its step 3 (D, 2026-12-31): see known behavior 6.
6. agent1 past gate3 with connector3, by the relay transmitter2 - connector2 (between gate1 and gate2) - connector4 (south end of window5) -
   receiver3.  Done (D, 2026-12-31).
7. pressure-plate1 pressed.  connector3 set down in the middle of the east bay without pairings; agent1 through screen2 onto the plate and
   back.  Done (D, 2026-12-31).
8. agent2 past gate5 with connector4.  connector3 paired with transmitter2 and receiver5; then agent2 picked up connector4.  Done (D,
   2026-12-31).
9. agent2 past gate6.  connector3 at the same spot, paired with transmitter1 and receiver6.  Done (D, 2026-12-31).
10. Both plates pressed.  agent2 set connector4 down in the west bay and went through screen3 onto pressure-plate2; control to agent1;
   agent1 through screen2 onto pressure-plate1.  Done (D, 2026-12-31).
11. agent1 down ladder2, then sigil1 and star1.  Done (D, 2026-12-31).


## Key ideas
- Leaving connector1 where it stands, so that connector2 can do its job beyond ladder1: D.
- Handing the two agents' gates back and forth across the hall, each opening the other's: A, from the level's layout.
- connector2 between gate1 and gate2 as a feed, so that connector4 only has to clear receiver3: A, after D found that no spot along window5
  serves both beams.
- Staying above ladder2 and letting agent2 through gate5 and gate6 from the east bay, with one connector at one spot: A.


## Measuring the advisor

| | |
|---|---|
| Goal reached | yes, both, 2026-12-31 |
| Questions D answered without playing | several rules on the way: how control changes, that the agent left behind keeps its state, that the windows are barred |
| Moves and trials played | 11 moves; one failed (move 5).  No separate trials |
| Key ideas | D: leave connector1 alone.  A: the feed through connector2; gate5 and gate6 from the bay before ladder2 |
| Errors by A | Leaving connector1 alone was not among the first options (now E9).  A subgoal that skipped links of the chain, and one option offered as two (now Section 4 of the advisor).  A margin of 0.2 to 0.3 m for the beam to receiver3 where the game had none; the check *a look from the spot first* was not followed.  connector2 carried past gate2 and back, which setting it down first would have saved.  sigil1 before star1 planned without asking what star1 needs from the bay (now T30) |
| Knowledge used | corner-topo: crossing beams stop each other, and one connector does two jobs in turn (T16).  T27, working backward |
| Stuck | not for long: after move 5 the next backward step gave the feed.  A search was not needed |
