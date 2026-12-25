# cloud-bouncer: record for the exploration advisor prototypes

Prepared 2026-12-23 from `Briefing.md` and `problem-analysis.txt`.  Solution hints, plan sketches and
search design have been left out on purpose.

Marks: *file* (level file), *seen* (in the game), *told* (D), *inferred* (A).  Positions are diagram
metres (x east, y north); heights are above the ground.


## Goal

agent1 reaches sigil1, on terrace2 behind gate1.  Any plan will do.


## Situation the prototypes start from

agent1 is empty-handed at recorder1, with nothing recorded.  tray1, box1 and box2 are on the ground
nearby.  Both beams are lit, gate1 is closed, and floor-blower1 is blowing.

(In the level the boxes start on pedestals.  D already knows how to fetch both, so the test starts
after that.)


## Places

| name | at | height | what is there |
|---|---|---|---|
| location2 | (21, 7) | ground | pedestal3, top 4.7 m; box2's first place |
| location3 | (7, 7) | ground | pedestal2, top 6.85 m; box1's first place |
| location4 | (14, 20) | ground | around floor-blower1, whose top is 2 m up |
| location5 | (14, 18.5) | ground | recorder1 |
| location8 | (14, 22) | ground | under the blue beam |
| location9 | (13, 23.5) | ground | foot of edge1, clear of the blue beam |
| location10 | (14, 24.5) | 2.6 m | terrace1, just above edge1 (moved from (14, 25.5), 2026-12-24) |
| location11 | (14, 28) | 5.5 m | terrace2, at its south edge |
| location12 | (14, 32) | 5.5 m | terrace2, in front of gate1 |
| location7 | (14, 35) | 5.5 m | terrace2, behind gate1: sigil1 |
| location13 | (14, 33.9) | 11.4 m, to about 0.3 m | terrace3, directly above location7; sigil2 |
| location14 | (14, 20) | in the stream | above floor-blower1 |

- The courtyard is open ground from x 2 to 26 and y 6 to 28.
- Stairs lead from the ground to terrace1 on its west and east sides.
- edge1 is the 2.6 m face from the ground to terrace1.  edge2 is the 2.9 m face from terrace1 to
  terrace2.  edge3 is the 5.9 m face from terrace2 to terrace3, above gate1.
- A solid floor lies between terrace3 and location7, so a drop from terrace3 lands on terrace2 south of
  gate1 (*seen*).


## Objects and wiring

- **Red beam:** transmitter1 (14, 6.4) to receiver1 (14, 36.5), 13.8 m up, straight over the courtyard,
  floor-blower1 and the terraces (*file*, *seen*).
- **gate1** (x 12 to 16, y 33), from 5.5 to 10.5 m: open while receiver1 is dark (*seen*, *told*).
- **Blue beam:** transmitter2 (14, 23.7) to receiver2 (14, 20.9), 1.2 m up (*file*, *seen*).
- **floor-blower1:** blows upward while receiver2 is lit.  It cannot be moved (*file*).
- **recorder1**, **tray1**, **box1**, **box2**.  There is no connector and no jammer.
- **lowering-fence1** hangs at 15 m near receiver1 and works when sigil1 is collected (*file*).


## Known behavior

Beams
1. A body at location8 cuts the blue beam, and floor-blower1 stops at once.  It restarts about 4 s after
   the beam returns (*told*).
2. A box on the ground with tray1 on it does not reach the blue beam (*told*).
3. receiver1 has the same 4 s charging time (*file*).  So gate1 should open as soon as the red beam is
   cut, and stay open about 4 s after it returns (*inferred*).

The stream
4. It holds an agent's feet at 4.7 m and a box's base at 5.7 m, loaded or not (*seen*).
5. agent1 riding on one box has its feet at about 6.7 m (*seen*).
6. agent1 holding tray1 with both boxes on it reaches 8.7 m at the top (*seen*, to about 0.2 m).
7. Stacks ride whole, two boxes with the agent on top included (*told*).
8. The agent enters the stream by jumping from terrace1, or onto floor-blower1's top (*told*).
9. The agent can jump off at various heights in the stream (*told*).
10. There is no room on floor-blower1's top beside the stream (*told*).

Climbing
11. The agent jumps up onto something 1.43 m higher, but not 1.88 m (corrected 2026-12-23,
    `exploration-record-sigil2.md`).  A jump in place raises it 1.25 m (*seen*).
12. A box is 1.00 m high (corrected 2026-12-23).  A held tray's top is 2.05 m above its holder's feet (*seen*).
13. From terrace1 the agent gets onto terrace2 from two stacked boxes, or from a tray the ghost holds
    beside it (*told*).
14. The agent drops down any edge freely (*told*).

The recorder
15. All the usual rules hold: `tech/Recorder-ghost operations in the Talos Principle.txt`.
16. The agent boards the ghost's tray at location8 by jumping down from terrace1 (*told*).
17. The ghost, holding a tray with the agent on it, can jump in place, on the ground or standing on a
    ghost box, and lifts the agent with it (*told*).
18. The ghost holding the tray can ride the stream with the agent or boxes on the tray (*told*).

Running
19. The agent has a slow walk and a fast run.  Running from the blue beam, it can go the whole length of
    the courtyard and back to the beam within the 4 s delay, so floor-blower1 never restarts (*told*,
    2026-12-23).  If that length is from the beam to the south wall, about 15 m each way, the run is
    about 7 to 8 m/s (*inferred*).

Leaping from the stream
20. Riding on two boxes in the stream (feet at about 7.8 m), agent1 can jump to terrace2, landing at
    location11.  From one box (feet at about 6.7 m) it cannot (*told*, 2026-12-23).

Boarding a box on the stopped blower
21. With box1 in the stream, agent1 holding tray1 can stand at location8 until box1 drops onto
    floor-blower1, run up the stairs to terrace1, and jump onto box1 before the blower restarts
    (*told*, 2026-12-23).

Loading a tray
22. A tray must be held before objects can be put on it.  Boxes cannot be put on a tray lying on the
    ground, and the tray then picked up (*told*, 2026-12-23).
23. agent1 gets both boxes onto tray1 by putting the boxes in the stream, then jumping onto
    floor-blower1 holding tray1 (*told*, 2026-12-23).

Cutting the red beam from the stream
24. On the full stack of trial 7, agent1 jumps in place and its load cuts the red beam.  gate1 then stays
    open long enough for agent1 to jump to location11 and walk through to location7 (*told*, played by D,
    2026-12-23).


## Not known

- Whether receiver1's delay is exactly receiver2's 4 s.  It is long enough for item 24.
- The height of terrace3's battlements.
- What lowering-fence1 does as it works.


## Trials

1. **Race the blower.**  Can agent1 get from the stream to gate1, about 14 m, within the 4 s delay?
   Not played: answered by D, 2026-12-23 (item 19).  Yes, on flat ground, with time to spare.  Not
   covered: the leap from the stream to terrace2 (trial 2), and whether receiver1 has the same delay in
   play as receiver2.
2. **Jump in the stream, then leap north.**  Does a jump work from a box in the stream, and can agent1
   reach terrace2 from there?  Not played: answered by D, 2026-12-23 (item 20).  Yes from two boxes, no
   from one.  Not covered: how high a jump straight up from the stack rises, taken as the usual 1.25 m
   (*inferred*), and the leap while holding something.
3. to 5. **Set aside** (D, 2026-12-23): pulling the climbing stack up to terrace2, carrying a box up on the
   ghost's tray, and jumping from the ghost's jump.  They serve cutting the beam from terrace2 or terrace3,
   and wait unless the stream route fails.
6. **Board a box before the blower restarts.**  Can the ghost's part in building the stack be done in the
   4 s?  Not played: answered by D, 2026-12-23 (item 21).  Yes, for one agent holding tray1.  Not
   covered: the same run and jump with a loaded agent1 on the tray.
7. **Lift the full stack.**  Played by D, 2026-12-23: **sigil1 reached.**  From the bottom: ghost box1, the
   ghost holding the ghost tray, agent1 holding tray1 with both real boxes.  Two corrections by D: agent1
   loads tray1 in the stream (item 22), and jumps in place to cut the beam before jumping to terrace2,
   where A had proposed one leap for both.


## Solution for sigil1

Steps 1 to 10 are as A proposed them; D reported a difference only at step 11.

Before recording
1. Put box1 in the stream.  Leave box2 and tray1 on terrace1.
2. Start recorder1, empty-handed.

Recording (the ghost's part)
3. Take tray1 to location9.  Pause point 1.
4. Step to location8: floor-blower1 stops and box1 drops onto it.  Pause point 2.
5. Run up the stairs to terrace1, jump onto box1, ride up.  Pause point 3.
6. Get down, put tray1 aside, stop the recording at recorder1.

Playback (agent1's part)
7. At pause 1, put box2 in the stream with box1, then jump onto floor-blower1 holding tray1: both boxes
   are now on tray1.
8. Resume.  At pause 2 agent1 drops with its load onto floor-blower1's 2 m top.
9. Jump across to the ghost's tray at location8.
10. Resume.  The ghost carries agent1 up the stairs, onto ghost box1 and up the stream.
11. At pause 3, jump in place: the load cuts the red beam and gate1 opens.
12. Jump to terrace2 (location11).
13. Walk through gate1 to location7 and collect sigil1.
