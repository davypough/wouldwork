# cloud-bouncer — Handoff
Updated 2026-12-23.  Status: **sigil1 and sigil2 both solved in the game** (D, 2026-12-23), by exploration.

## Next step
None for the puzzle.  `tech/` is frozen (D, 2026-12-23).
sigil2: solution, trials and measurements in `exploration-record-sigil2.md`.
The test of `doc/exploration-advisor.md` on fetching the two boxes is done (2026-12-23): both fetched in five trials,
all answered by D without playing, with one hint.  Record, table and comparison: `box-test-record.md`.
The engine route is optional.  If it is taken, `problem-analysis.txt` is complete and agreed, but its design
J1 (time is not modelled) has to be reconsidered first: see the engine gaps below.

## State
- Agreed (D, 2026-12-22): the description, design J1 to J7, tech/ changes T1 to T8, and the 12 locations.
- Level file: `1.level` of Workshop episode 3542495881; `frame_yaw` 0; rectangle 2200 6000 100 2900.
  Do not read the sign text in the file: it hints at the solution.
- Do not re-run the project's `talos-level-drawio.py` over this diagram yet: it would drop the terraces,
  stairs and moved sigils, and show gate1 stopping the red beam (`Briefing.md`, *Script changes*).
- The diagram shows the final 12 locations, with agent1 and tray1 drawn beside location5 on a callout line.  This was
  done by hand: a re-run of the locations script would add location1 and location6 again.

## Open items
- What lowering-fence1 does when sigil1 is collected: to be seen in game; matters for sigil2 only.
- terrace3 and terrace2 behind gate1 lie at the same place on different levels.
- The goal doorway behind gate1 and the east side of the north-west block are not measured.
- Engine gaps found by reading tech/ against the solution, 2026-12-23 (not run, nothing changed):
  1. A receiver's charging delay is not modelled, so floor-blower1 restarts as soon as the ghost leaves
     location8, before it can board ghost box1.
  2. JUMP-IN-PLACE is not allowed from a tray or at a hover, nor with a landing (location11) before the gate.
  3. How the boxes are put in the stream must be written in the spec: no derived reach covers it.
