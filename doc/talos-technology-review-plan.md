# Plan for the Talos technology review

Revised 2026-12-11.  **All five stages done.**  The review (`doc/talos-technology-review.md`) is now kept current by the steps of Stage 5; the deferred items are NEEDs in `doc/open-issues.txt`.  The real test is the next new puzzle.  Stage 4 is committed after a full `(test-talos)` (D); its waiting items are filed in `doc/open-issues.txt` as NEEDs.

## Purpose

Most new Talos problems have exposed a rule that `tech/` lacks or gets wrong.  This review
looks for such gaps before a problem exposes them.  It cannot find every one: a rule that
nobody has stated, or that holds in only one puzzle, will still come as a surprise.

`tech/` can only show what is already modeled.  So the review starts from the game's rules
and from a grid of possible interactions, and then checks `tech/` against them.


## Stages

Each stage is done in its own session and ends with a discussion.  Only the next stage is
planned in detail, since its findings may change the stages after it.

| Stage | Work | Result | Status |
|---|---|---|---|
| 1 | Check the stated game rules against `tech/` | List of contradictions, missing rules and questions | Done 2026-12-09; every question answered and every error confirmed by the answers fixed |
| 2 | Test the grid on an earlier version of `tech/` | Decision to keep or revise the grid | Done 2026-12-09: 11 of 12 known gaps raised, so the grid was revised, with the user's agreement (`doc/talos-grid-test.md`; it and its answer key were removed 2026-12-11 and are in git history at commit `1e330c5`) |
| 3 | Fill in the grid for the current `tech/` | Remaining gaps and questions | Done 2026-12-10: steps 1-5 (12 errors, 3 missing, 15 questions); step 6, adding 8 errors; step 7, Differs 9 to 28 all fixed, 18 and 19 after D's rulings.  The full `(test-talos)` passed afterward (D) |
| 4 | Fix what Stage 3 finds | Corrected and tested `tech/` | Done 2026-12-11: group A (the leap items, chosen by D), steps 1-4 fixed and accepted.  D: nothing else must come before leap; its found-plan review checks by hand for a stream carrying the agent or ghost through screen4 while recording, and for Missing 8.  Groups B and C wait |
| 5 | Keep the review current | Short additions to existing procedures | Done 2026-12-11: grid moved into the review; steps added to `tech/README.html`, `doc/diagram-advisor.md`, `doc/solving-advisor.md` and `doc/simulation/operations.md` |

Rules for every stage:

- Read current source for any claim about `tech/` (Stage 2 reads an earlier copy).  Header
  comments and documents can be out of date.
- Keep the source of a game rule separate from the evidence that `tech/` implements it.  Code
  by itself does not establish a game rule.
- Correct errors in `tech/` as they are met, one at a time, each with a focused test (user,
  2026-12-09; this replaces waiting for Stage 4).  Ask first where the game rule is not settled.
  Do not run the full `(test-talos)`, which takes long; the user runs it from time to time.
- Keep results in `doc/talos-technology-review.md`.  Once the user confirms that a finding
  needs a technology change, add it to `doc/open-issues.txt` as a NEED.  Do not start another
  register.
- At the end, update the Status column above, and write the detailed steps for the next stage
  after discussing it with the user.


## Marks

Every rule and every grid cell gets one mark:

| Mark | Meaning |
|---|---|
| Covered | A stated rule exists and the source implements it |
| Differs | A stated rule exists and the source does something else |
| Missing | A stated rule exists and nothing implements it |
| Unconfirmed | The source does something, but no stated rule says it is right |
| Ask | Neither a stated rule nor the source settles it |
| Not possible | The case cannot arise; give the reason |

A deliberate search reduction is Covered with a note.  So is a limit that `tech/` announces,
unless the limit refuses a case that a stated rule allows: that is Missing.


## Stage 1: check stated rules against tech/

**Sources of rules**, in this order:

1. `doc/simulation/talos-objects.md`
2. `tech/Recorder-ghost operations in the Talos Principle.txt`
3. `doc/simulation/operations.md`, *Game behaviour worth knowing*
4. `doc/problems/holding-the-trigger/` Briefing and Handoff
5. `doc/problems/leap-of-faith/` Briefing and problem-analysis
6. `doc/problems/intersect/` and `corner-topo/` Briefings
7. The other Talos Briefings (claustro-topo, crelay-topo, phobia-topo, rumin-topo,
   windtunnel-topo): search for *told*, *seen*, *confirmed* and *in the game*
8. `doc/open-issues.txt`, for gaps already known

**What tech/ models:** use `tech/README.html`, `tech/Talos Technology  Summary.txt` and
`doc/talos-reference.md` to find the right file, and the source to decide.

**Steps**

1. List each game rule as one sentence, with its source and how it is known (told, seen,
   confirmed, or read from the level file).  Leave out facts about one puzzle's layout or
   solution.  Where two sources disagree, list both.
2. List each object or mechanism that the sources mention and `tech/` has no type for.
3. Check each rule against the source and mark it.  Name the file and the query, update or
   action that settles it.
4. Recheck the findings this plan began with (now in the review, *Starting findings,
   rechecked*).
5. Write `doc/talos-technology-review.md`, in this order: Differs, Missing, Ask, Unconfirmed,
   then Covered in brief.  For each of the first three, give a concrete example in game terms.
6. Put the questions to the user one at a time, most consequential first, and record the answers.

**Finished when** every source above is accounted for, every rule has a mark, and the user has
the list of findings and questions.  Run nothing in this stage, and stop for discussion.


## Stage 2: test the grid on an earlier tech/

**Question:** would the grid have raised the gaps we now know about?  Fill in part of it for an
earlier `tech/`, commit `e79c580` (2026-12-07), without knowing those gaps, then compare.

Do this in a **new session**.  Start it with: *Read doc/talos-technology-review-plan.md and
carry out Stage 2.  Stop for discussion when it is finished.*  Load no problem, run no
tests, and change no code in this stage.

**Do not read until step 7:**

- `doc/talos-grid-test-answers.md` and `doc/talos-technology-review.md`
- anything in `doc/problems/leap-of-faith/`, at any date
- the current version of any file in `tech/`, `test/talos/` or `doc/`, other than this plan and
  `AGENTS.md`
- git history or diffs after `e79c580`
- project memory or past chats about the review

If any of it is read by accident, say so in the result: those cells no longer count.

**Steps**

1. **Extract the earlier files** into a scratch folder in the Linux VM, outside the project:

       mkdir -p ~/grid-test
       git -C ~/mnt/wouldwork archive e79c580 tech doc/talos-reference.md \
         doc/simulation/talos-objects.md doc/simulation/operations.md \
         doc/problems/holding-the-trigger doc/problems/intersect doc/problems/corner-topo \
         | tar -x -C ~/grid-test

   Read only these copies.  The documents are the sources of stated rules; `tech/` shows what
   is implemented.
2. **Recheck the members** of every role against the extracted declaring files, and note any
   difference from the table in *The grid*.
3. **Fill in six rows**: jam target, stream, threat, support, passage barrier and ghost copy.
   Each row pairs its role with all 13 roles; a pair already filled in an earlier row is not
   repeated.  That makes 63 cells: 13, 12, 11, 10, 9 and 8.
4. For each cell, go through the five questions under *The grid*, for every member of both
   roles, and record the issues they raise.  **An issue counts only if it names a particular
   situation, what the source does there, and why that may be wrong or unsettled.**  "Check
   the sight rules" does not count.
5. **Go through *Similar things***, for the groups that involve one of the six roles, and add
   any issue found there to its cell.
6. **Write `doc/talos-grid-test.md`**, and tell the user it is written:
   - a table for each row: cell, mark, and a short note; a Covered note names the file and the
     query, update or action that settles it;
   - below each table, its issues, numbered, each with its cell, its situation, its evidence
     and the question number or *Similar things* group that raised it.  A cell with several
     issues takes its most serious mark, in the order Differs, Missing, Ask, Unconfirmed.

   Change nothing in this part afterward.
7. **Now read `doc/talos-grid-test-answers.md`** and score, adding a section to
   `doc/talos-grid-test.md`:
   - each known gap: *Raised* (name the issue) or *Missed*.  It is raised only if answering that
     issue's question would have led to the rule;
   - each issue not among the known gaps: checked against the current `tech/` and
     `doc/talos-technology-review.md`, and marked *new gap*, *already settled* or *wrongly
     raised*.
8. **For each gap missed**, find the question or group that should have raised it, and propose
   a change to its wording.  If none could have, propose a new one, or say that the grid cannot
   find that kind of gap.
9. **Give the verdict**, update the Status column, and stop for discussion.

**Passes** if every known gap was raised.  If any was missed, the grid is revised, with the
user's agreement, before Stage 3.

**Finished when** all 63 cells have a mark, every known gap is scored, and the user has the
verdict, the list of new gaps, and any proposed changes to the grid.

This is not a fully blind test, since the grid was designed by someone who knew some of the
gaps.  The better test is how many gaps the next new problems still expose (Stage 5).


## Stage 3: fill in the grid

**Question:** which gaps remain in the current `tech/`?  Stage 2 filled in 63 of the 91 cells for
commit `e79c580`.  This stage brings those up to date and fills in the other 28, which pair
agent, carried object, resting object, beam part, beam blocker, controller and controlled
device with each other and themselves.

Do this in a **new session**.  Start it with: *Read doc/talos-technology-review-plan.md and
carry out Stage 3.  Stop for discussion after step 5.*

**Steps**

1. **Read** this plan, `doc/talos-technology-review.md`, `doc/talos-grid-test.md` and the current
   source.
2. **Update the roles table** under *The grid* from the declaring files.  Known changes: windows
   are now open or grated; angled gears and the angled blower can be jammed; passage barriers
   include the boundary wall.
3. **Fill in the 28 new cells**, with the six questions and *Similar things*, by the rules of
   Stage 2 step 4.
4. **Bring the 63 old cells up to date.**  Ask only:
   - question 6, for all 63, since Stage 2 did not have it;
   - all six questions, for cells whose settling file has changed since `e79c580`
     (`git diff --stat e79c580 -- tech`);
   - the revised rule under *Marks*.
5. **Record the results** in `doc/talos-technology-review.md`.  Leave `doc/talos-grid-test.md` as
   it is, a record of the test.
   - Add one table, *The grid*: 91 cells, each with a mark and the findings it refers to.
   - Add new findings to the sections already there (Differs, Missing, Ask, Unconfirmed), each
     with an example in game terms.  Start with Stage 2's 8 errors and 22 questions, under *New
     gaps* in `doc/talos-grid-test.md`, rechecked.

   Change no code up to here.  Stop for discussion.
6. **Put the questions to the user** one at a time, most consequential first, and record the
   answers.  A question is consequential if its answer changes what a plan may do in a puzzle
   already modeled.  The rest wait until first met, and are listed under *Ask*.
7. **Correct each error** whose rule is settled, one at a time, each with a focused test, starting
   a new session when the context grows long.  Of Stage 2's eight, issues 15, 36, 40 and 41 go
   against a rule D has stated, and 30 needs no ruling; 17, 27 and 65 need an answer first.
   With the four that Stage 3 found and the eight from step 6's answers, these are Differs 9 to 28
   in the review.  All but 18 and 19 were settled; D ruled on those on 2026-12-10, and both
   are fixed.  Order:
   - First, those that bear on leap-of-faith: 26, 10, 22, 20 and 12 (all fixed).
   - Then those that change other modelled puzzles: 28, 21, 23, 24, 25, 11 and 27 (all fixed).
   - Last, those no puzzle meets yet: 9, 14, 13, 15, 16 and 17 (all fixed).

**Finished when** all 91 cells have a mark, every Differs, Missing and Ask is in the review, and
the user has answered the consequential questions.  Errors still uncorrected go to Stage 4.


## Stage 4: fixes

**Question:** of what Stage 3 leaves -- the Missing items, the Unconfirmed list and the questions
waiting under *Ask* -- which must be modelled before leap-of-faith is solved?  Every Differs is
fixed.  D chose (2026-12-10) to take group A below now, leap first; groups B and C, and the rest
of the Unconfirmed list, wait until a puzzle meets them.

Do this in a **new session**.  Start it with: *Read doc/talos-technology-review-plan.md and
doc/talos-technology-review.md, and carry out Stage 4 step 1.  Fix it with a focused test, then
stop so I can review it before the next one.*

Rules, as in Stage 3 step 7: one item at a time, each with a focused test and, where the change
lies in a query or update, a mutation that restores the old behaviour; read the current source
first; ask where the game rule is not settled; record each fix in the review under its Missing
item; validate the accepted plans of the modelled puzzles the change could touch; do not run
the full `(test-talos)`, which D runs.

**Steps (group A, in this order)**

1. **The ghost, and a plate the mine presses** (Missing 5; fixed and reviewed 2026-12-10, closed).  `RECORDING-PLATE-OCCUPIED`
   (`-recorder-plate-shadow`) counts only ghosts, so a plate held down by the mine stays up in the
   ghost's view, and its gates closed.  First confirm it in a scratch run, since it was read from
   source only.  Settled: one real mine serves both layers (`stationary-mine` rule 5), so its
   weight should count in both.
2. **Walking past a mine** (Missing 5; route test agreed and fixed 2026-12-11, closed).  Settled: a mine kills a passing agent.  First propose
   what path a derived walk is tested along -- its route through the zones is not a straight
   line -- and agree it with D before coding.  leap's plan review now checks this by hand.
3. **Places inside a stream** (Missing 7; proposal agreed and fixed 2026-12-11, closed).  The derived walking refuses a location part way along
   a stream, including where a gate or a screen stops things, so `GATE-STOP` and `SCREEN-STOP`
   work only in a spec written by hand.  leap's screen4 crosses a stream.  Propose how such a
   place joins the arrangement before coding.
4. **The recorder-impassable screen** (Missing 1; D: the recording ends; fixed 2026-12-11, closed).  leap's screen4: the recording stops at once
   if the ghost or the agent passes through it.  Ask D what stopping means for the plan -- the
   state dropped, or the recording cut short -- before coding.

After step 4, update the Status column and discuss with D whether anything else must come before
leap.

**Waiting** (groups B and C; filed 2026-12-11 as NEEDs in `doc/open-issues.txt`): Missing 5's other limits (a floor or angled blower carrying a mine;
a box riding the mine meeting a screen on the way back; dropping a box on a mine as it passes);
Missing 8 (a gate held by what is on the agent's tray); the Unconfirmed floor-blower placement,
likely wrong after Ask 6; Missing 1's other objects; Missing 2, 3, 4 and 6.

**Finished when** steps 1-4 are fixed and tested, or set aside with D's agreement.


## Stage 5: keep the review current

**Question:** how does the review stay true as `tech/` and the puzzles change?  Stages 1 to 4
were a one-time sweep.  Stage 5 adds three short steps to procedures that already run, so
each later change refills the grid where it touches, and each surprise improves the grid.
Change no code in this stage.

**Steps**

1. **Make the review the standing reference.**  Move *The grid* section of this plan (the
   roles table, the six questions and *Similar things*) into `doc/talos-technology-review.md`,
   just above its filled-in grid, and leave a pointer here.  The plan is a working record; the
   review is what later procedures read.  Recheck the roles table against the declaring files
   as it moves: this session added `screen` to the recorder's optional types and the
   `recording-barrier` property, `in-stream>` places, and `mine-position`.
2. **Technology changes refill their rows.**  In `tech/README.html`'s *Integration
   checklist*, add an item before *Test via REPL*: for a new object type, or a technology whose
   rules change, update its members in the review's roles table, fill in the grid cells of
   every role it belongs to with the six questions and *Similar things*, and enter any new
   Differs, Missing, Ask or Unconfirmed item in the review.  A deliberate limit goes in as
   Missing, with a NEED in `doc/open-issues.txt` once D confirms it.
3. **Mapping a new puzzle asks about special objects.**  In `doc/diagram-advisor.md`,
   Section 5 (the check list), add two kinds of item: for each object of a class already
   modelled, whether it behaves differently from others of its kind (leap's screen4 ends a
   recording, which no other screen does); and each question on the review's *Ask* list,
   *Waiting until first met in a puzzle*, that concerns an object in the puzzle.  D's answers
   are marked *told* in the Briefing as now, and each one that changes a rule goes into the
   review.
4. **A surprise names the cell that should have raised it.**  In `doc/solving-advisor.md`,
   Subgoal dialogue step 5, and in `doc/simulation/operations.md`, *What does not go in the
   problem's directory*, add: when a new problem exposes a gap in `tech/`, record in the
   review which grid cell or stated rule should have raised it, or *none*.  For *none*,
   propose to D a change to the questions or *Similar things* that would have, as Stage 2
   step 8 did.
5. **Close.**  Update the Status column and the review's opening paragraph, which says what
   the review is for and how it is kept current.

**Finished** 2026-12-11: the four documents carry their steps, as agreed with D.  The
real test is the next new puzzle (Stage 2's closing note): how many gaps it still exposes, and
whether step 4 then finds the cell that should have raised each one.


## The grid

Moved 2026-12-11 (Stage 5 step 1) to `doc/talos-technology-review.md`, *The grid*: the roles
table, the six questions and *Similar things*, beside the filled-in cells.
