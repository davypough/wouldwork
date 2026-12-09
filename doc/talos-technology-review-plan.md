# Plan for the Talos technology review

Revised 2026-12-09.  **Next: discuss the Stage 1 results.**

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
| 1 | Check the stated game rules against `tech/` | List of contradictions, missing rules and questions | Written 2026-12-09; discussion and questions open |
| 2 | Test the grid on an earlier version of `tech/` | Decision to keep or revise the grid | Outline |
| 3 | Fill in the grid for the current `tech/` | Remaining gaps and questions | Outline |
| 4 | Jammer pilot, and fixes the user approves | Corrected and tested `tech/` | Outline |
| 5 | Keep the review current | Short additions to existing procedures | Outline |

Rules for every stage:

- Read current source for any claim about `tech/`.  Header comments and documents can be out
  of date.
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

A deliberate search reduction, or a limit that `tech/` already announces, is Covered with a note.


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
4. Include the *Starting findings* at the end of this plan, rechecking each one.
5. Write `doc/talos-technology-review.md`, in this order: Differs, Missing, Ask, Unconfirmed,
   then Covered in brief.  For each of the first three, give a concrete example in game terms.
6. Put the questions to the user one at a time, most consequential first, and record the answers.

**Finished when** every source above is accounted for, every rule has a mark, and the user has
the list of findings and questions.  Run nothing in this stage, and stop for discussion.


## Stage 2: test the grid on an earlier tech/  (outline)

The test asks whether the grid would have found gaps we already know about.  Commit `e79c580`
is the last one before the leap-of-faith rule fixes.

- Use a new session that reads only *Purpose*, *Stages*, *Marks*, *The grid* and this section.
- Read the earlier files with `git show e79c580:<path>`, leaving the working files alone.  Do
  not read current `tech/`, `doc/talos-technology-review.md` or the leap-of-faith record
  until the result is written down.
- Fill in the grid rows for jam target, stream, threat, support, passage barrier and ghost copy.
- Then compare with *Tech changes made for this problem* in leap-of-faith's
  `problem-analysis.txt`.  Set aside the search reduction (R1) and the property that belongs
  to that one puzzle.
- **Passes** if the grid raised every remaining gap.  Report cells wrongly raised as well.  For
  each gap missed, revise the grid question that should have raised it before Stage 3.

This is not a fully blind test, since the grid was designed by someone who knew those gaps.
The better test is how many gaps the next new problems still expose (Stage 5).


## Stage 3: fill in the grid  (outline)

Fill in the whole grid for the current `tech/`, starting from Stage 1's results.  Compare the
groups under *Similar things*.  Report Differs, Missing and Ask cells first.


## Stage 4: jammer pilot and fixes  (outline)

Present the findings, let the user choose which to fix, and deal with one at a time, each
with a focused test.  Begin with this case, since its rule is already known:

A live agent holds a live jammer and stands on a tray the ghost holds.  The user's rule: the
agent can put the jammer on that tray; the ghost keeps the tray, the agent lands on the
ground, and the mine is jammed if it is visible.  In the source, `cleartop` rejects the tray
because the agent occupies it, so `placement-options` never offers it (read 2026-12-09, not
run).

| Choice | What to check |
|---|---|
| Put the jammer on the occupied tray | The rule above |
| Put it on the ground without jamming | The agent stays on the tray; note any omission due to `jam-dominates-put` |
| Put it on the ground, jamming the mine | Sight from the jammer's final height, kept apart from later loss and return of sight; whether aiming happens before the drop |
| The same from one box, and from a two-box stack | Whether the agent gives up an occupied box top to the jammer (ask the user); a mine visible from the two-box top but not from one box or the ground |

`placement-options` also serves box, connector, fan and tray placement, so decide the rule for
all of them together.


## Stage 5: keep the review current  (outline)

- When a technology is added or changed, refill its rows in the grid.  Add this step to the
  *Integration checklist* in `tech/README.html`.
- When mapping a new puzzle, ask the user whether any object there behaves differently from
  others of its kind.  Add this question to `doc/problem-advisor.md`.
- When a new problem exposes a gap, record which rule or grid cell should have raised it, and
  revise the grid if none would have.


## The grid

The grid pairs every role with every role, including itself: 13 roles, 91 cells.  Recheck the
members against the declaring files before use.

| Role | Members | Declared in |
|---|---|---|
| Agent | agent | problem |
| Carried object | box, jammer, connector, fan, tray | `-holding` |
| Resting object | agent, box, jammer, connector, fan, tray, stationary-mine | `-support-occupancy` |
| Support | pressure-plate, toggle-plate, box, fan, tray, floor-blower, angled-blower, stationary-mine, pedestal | `-support-occupancy` |
| Passage barrier | gate, screen, wall, edge, window, ladder, blowing stream | `-passability`, `-segment-geometry` |
| Stream | floor, wall and angled gears with a fan; floor, wall and angled blowers | `-gears-fan` |
| Beam part | transmitter, connector, floor-repeater, wall-repeater, receiver | `-beam-substrate`, `beam-relay` |
| Beam blocker | agent, box, jammer, connector, stationary-mine, pedestal; also walls, edges and closed gates | `-beam-occlusion`, `visibility` |
| Jam target | gate, floor-gears, wall-gears, floor-blower, wall-blower, gun, stationary-mine | `jammer` |
| Controller | receiver, pressure-plate, toggle-plate, switch | `-controls` |
| Controlled device | gate, gears, blowers, gun | `gate`, `-gears-fan`, `gun` |
| Threat | gun, stationary-mine | `-threat` |
| Ghost copy | recorded agent and cargo | `-recorder-core` |

For each cell, ask what happens when an object in one role meets an object in the other, or
when one object has both roles:

1. Does every member of both roles behave the same way here?  If not, what explains the
   difference?
2. Must each condition hold only at the moment of the action, or also afterward?
3. What if one of the two is moved, carried, blown, picked up or removed?
4. Is it the same for live and ghost objects?
5. Is it the same in the initial state as after an action?

A cell is Covered only when every member of both roles is accounted for.  Leave no cell blank:
a blank is an oversight, and Ask is an answer.

### Similar things

Objects or actions that resemble each other should follow the same rule unless there is a
reason.  Compare the members of each group and explain every difference:

- everything a jammer can target, and everything it cannot
- the actions that set something down: box, jammer, connector, fan, tray
- aiming a jammer and selecting connector termini
- floor, wall and angled blowers, with a mounted fan and without
- everything that stops walking, reach, beams, jamming or a blown object
- everything that can be stood on
- plates, switches and receivers as controllers
- guns and mines
- each ghost-side rule and its live counterpart


## Starting findings

A Stage 2 session does not read this section.  Read from source 2026-12-09, nothing run.

- **Differs:** a connector alone on the blower is only pushed aside (holding-the-trigger
  Briefing, rule 2); `tech/angled-blower.lisp` launches it.
- **Differs:** a carried connector's body blocks beams (`talos-objects.md`); `-beam-occlusion`
  counts only objects with a location, and a held connector has none.
- **Check:** a connector fed directly by a transmitter takes that hue over a relayed one
  (holding-the-trigger, rule 6); that Handoff says `tech/beam-relay.lisp` differs.
- **Missing:** a target that opens a gate briefly when hit (holding-the-trigger Handoff).
- **Ask:** can an angled blower be jammed?  `jammer.lisp`'s targets omit it, while
  `update-blower-status!` allows for it.
- **Ask:** does a closed gate stop an object in a wall blower's stream?  The stream code
  considers screens but not gates.
