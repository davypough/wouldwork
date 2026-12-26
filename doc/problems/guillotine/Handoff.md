# guillotine — Handoff
Updated 2026-12-26.  Status: **solved.  D reached sigil1 in play** (*told*, 2026-12-26).

## Next step
None for the puzzle.  The solution as played and the advisor's measurements are at the end of `exploration-record.md`.  What
is left is under *Open items*: readings in the game, all optional.

## How it went
- Trial 1, yes: agent1 gets from the stream onto terrace5.
- Trial 2, no: tray1 cannot be fetched from the top of stairs1 with gun1 armed.  The route now takes two recordings.
- Trial 3: D first said no, then put A's reading right.  **lowering-fence1 hangs above the way through at the start; pressing
  switch1 brings it down over the lower half of the archway.**  An agent on the ghost's tray can then jump over it.  The
  Briefing, `problem-analysis.txt`, the diagram and the locations report are corrected.
- Trial 4 is withdrawn.  The route is reworked, and switch1 stays unpressed until the second playback.
- Trial 5, yes: a ghost always follows its recorded path, whatever the environment is in playback.
- Trial 6, yes: a tray held overhead fits under lowering-fence1 while the fence hangs.  Whether D has played the first
  recording, which brings tray1 out, is not known.
- Trial 7, yes: from the ghost's tray at edge1 agent1 gets onto terrace3, holding tray1.
- Trial 8, the whole route on paper: agreed by D, then replaced by trial 9.
- **Trial 9, yes: sigil1 reached.**  It is trial 8 with a shorter second recording.  D changed one thing: the ghost's jammer
  took gate4, gun2, gate5 and gun3 in that order.  `play-sheet.pdf` is the printed sheet, without that change.

Two measurements were never made, and the solution did not need them (`problem-analysis.txt`, issues 2 and 5):
1. the height at which floor-blower1's stream holds the agent's feet (the way onto terrace5 no longer needs it, trial 1);
2. whether gun3 kills at the north side of the gatehouse's mouth, about (40.8, 16.1).

## State
- Console readings: done 2026-12-24, read-only.  Results in Briefing, *Limits*.
- **terrace5 is at 6.85 m, not 6.6 m.**  Corrected everywhere, 2026-12-26: the build script, the diagram, the names
  file and the locations file were rebuilt with it, and with lowering-fence1 hanging.  No location moved or was renumbered.
  The courtyard and the outer yard are now one walking area in the report.
- Diagram: D reviewed and saved it (2026-12-24) with nothing moved; rebuilt since, without location18 and location19
  (Briefing, *Sightline review*, item 10).  If D edits it again, carry his changes over before running the build script,
  which overwrites the diagram.
- Sightline review: done, all 14 items confirmed by D (2026-12-24).
- Level file: `1.level` of Workshop episode 3542495881; `frame_yaw` 180; rectangle 2100 6900 2000 8800 (turned frame).
  Do not read the sign text in the file.
- `full.json`, which the build script needs, comes from `talos-level-actors.py` and `talos-level-traits.py` run on the level
  file in a temporary folder outside wouldwork.
- Rebuild with `guillotine-level-build.py` in this folder, not with the two shared scripts alone: they would drop the
  floors, stairs, fences and the tower's upper floor, and turn gate2 the wrong way.  It overwrites the names file, so
  names and settled items are changed in the build script.  Its docstring says why it exists.
- The game: solved, 2026-12-26.

## Reading the console (found 2026-12-24)
- Typed text now reaches the console, so whole commands can be sent at once.
- Everything `getall` and `listprops` print is saved in `%LOCALAPPDATA%\Talos1\Saved\Logs\Talos1.log`.  Read it there, not
  from the screen.

## Open items
Readings only D can take in the game.  The solution needed none of them.
- floor-blower1's hover height, and gun3's kill range: see *How it went*.
- The exact height at which a jammer's jam leaves: below 1.31 m, default 1 m.
- The recess under gun3.
- Two flagged jam lines (Briefing, *Sightline review*): location18 to gun1 through window3; and location12 to gun2 through
  gate4, which can only be looked at, since no jammer can leave terrace5 (*inferred*, `exploration-record.md`).

Done with D's approval, 2026-12-26:
- `doc/talos-object-rules.md` (Recorder, Window and fence), `doc/talos-knowledge.md` (T8, T18, T19), and
  `doc/exploration-advisor.md` (Sections 5, 6 and 12: the shortest recording).
- `doc/simulation/talos-objects.md` (a lowering fence can hang above a passage), `doc/talos-object-rules.md` (*Limits*: the
  jammer's size, a gun's 0.42 s, the console's log file), and `doc/diagram-advisor.md` (typed text reaches the console).
