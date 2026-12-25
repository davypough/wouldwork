# Mapping a Talos Environment — Design Note

Written 2026-12-05, after the intersect level-file work.  The method itself lives in
`doc/diagram-advisor.md`; this note records why it has its current shape and what is still
open.


## 0. Purpose and scope

Goal: map a Talos puzzle's layout, objects and wiring into an accurate draw.io diagram, with
candidate locations, as the supplied problem for the problem advisor
(`doc/problem-advisor.md`), without D driving.  The mapping does not run the solver.  It asks
D only about points it cannot settle.

The original plan was to explore the level by keyboard and screen alone.  Intersect showed
that for Workshop puzzles the level file already holds almost everything, so the in-game
work shrinks to a few targeted checks.


## 1. Workshop puzzles: level file first, then targeted checks

Checked against intersect's spec: the same apparatus and wiring.  The level file is exact
and the hand diagram approximate; the spec's connector starting places were D's solving
choices, so the diagram uses the level's own placements.

**Recommendation:** have the drawio script also write a check list (each unsettled item
with its coordinates and the question to settle), and limit the in-game work to that list.

Lesson (intersect): the first check list had four items, all settled in one in-game pass.


## 2. Campaign puzzles: the visual survey stays the baseline

Campaign levels have no Workshop level file, so the visual survey remains the method
(`doc/diagram-advisor.md`, Section 8).

What would change the baseline:
- campaign level data proving readable from the game's packaged files (Unreal Engine 5
  packages, possibly encrypted; not yet tested);
- the puzzle editor proving able to open campaign levels (not yet tested).

**Recommendation:** run one bounded test of reading the campaign packages.  Until it
succeeds, survey visually with the console readout for positions.


## 3. Tools, harness or procedure

- Tool: one command per puzzle that runs the whole pipeline from the level file and puzzle
  name and writes the diagram, the names file skeleton and the check list.  Develop and
  maintain the scripts in Claude Code or the Linux VM.
- Procedure: the in-game checks and the campaign survey stay as procedure in
  `doc/diagram-advisor.md`, run from the Claude desktop app, because they need computer use
  on D's screen, which Claude Code does not have.
- Agent harness: not yet.  Reconsider after a second Workshop puzzle shows which check
  steps repeat unchanged.

**Recommendation:** a pipeline tool plus procedure, with no harness yet.


## 4. Where the method lives

2026-12-06: the method moved out of `operations.md` into its own advisor,
`doc/diagram-advisor.md`, which comes before the problem advisor for Talos puzzles.  It
proposes candidate locations, and the problem advisor chooses which the model keeps.  The
object catalog is `talos-objects.md` (2026-12-05).


## 5. Lessons and open items

Lessons by problem:
- **Intersect**: fixture coverage alone missed the blue relay through window4; the
  fed-receiver rule came from it.
- **Corner-topo**: the rules missed a beam needed only to cut other beams; the
  through-one-gate rule came from it.  Its ladders showed that a wall top is not a standing
  place.
- **Leap-of-faith**: D's note on transmitter1 -> receiver1 gave the fixed-beam rule.
- **Cloud-bouncer**: one location per raised floor left floors out of reach of each other; D's edge-pair rule
  (2026-12-22) came from it.

Open items:
- **Elevated floor areas**: first met in cloud-bouncer (2026-12-21).  Edges are drawn and separate areas
  (`diagram-advisor.md`, Section 4, *Floor levels*); since the same day the locations script uses floor
  heights (Section 6, *Floor heights*).  Raised floors and stairs are still drawn by hand, and wall heights are
  not used.
