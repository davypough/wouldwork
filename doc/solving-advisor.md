# Wouldwork Solving Advisor — Constraint-Led Method

> **Usage:** The last resort among the four advisors.  Invoke it when the
> [search advisor](search-advisor.md) has found no strategy that makes one search solve the
> whole problem, or to resume a problem already in progress here.  Revised 2026-10-15 to work
> with the search advisor; corner-topo's subgoal lessons added 2026-11-16; *Stuck points*
> added 2026-12-17 from escort-mission; the history is in git.

**Place among the advisors.**  The problem advisor defines and characterizes the problem; the
[spec advisor](spec-advisor.md) builds a faithful spec for forward search; the search advisor
tries to make one search solve the whole problem.  A problem solved there is recorded in its
folder and never comes here.  This advisor takes the rest: D and A analyse the problem's
parts, split the path into subgoals agreed one at a time, realize each subgoal (by hand, by
one search, or by handing a hard subgoal back to the search advisor, possibly with a
different strategy for each), and validate the stitched path from the start.  The result
carries no guarantee about the whole plan: shortest subgoals need not make a shortest plan.

The method is general.  Talos problems add a spec-diagram check, a static profile, quick
checks and diagnostic tools, gathered in *Talos tools* below; other problems skip them.

**Two ways in.**  Both begin with Intake.
- *The search advisor's hand-off.*  The problem's `search-analysis.txt` ends with a section
  *Hand-off to the solving advisor*, whose fields are listed in that advisor's section 8.
  Intake reads it rather than asking again.
- *A resumed problem.*  Read its Handoff and continue from its Next step, completing only
  missing intake fields.

Development needs found on the way are recorded as described in Subgoal dialogue;
implementation requires D's approval.

## Roles and standing decisions

D (the user) supplies domain knowledge and strategic choices; A (the assistant) reads semantics, checks ideas, records evidence and chooses technical details.
A checks these documents rather than asking D what they contain.

- **Who runs searches.** A runs checks and searches of up to 15 minutes itself, in the
  Linux VM on D's PC (each call is capped at 180 s; setup in AGENTS.md, repeated each
  session). Longer searches D runs in the Wouldwork REPL on lumpy, package WW, from the
  exact forms A supplies, with what to paste back.
- Treat each new problem as new; do not use a solution found in its files. The search
  advisor's recorded findings are evidence, and are used.
- Use plain language and the problem's location names, without invented area
  labels. Ask one question at a time, skipping information already supplied.
- D prefers simple, user-friendly discussion in the problem's own domain terms (in Talos
  problems: recording and playback, real and ghost objects, plates pressed, beams lit),
  not engine terms (views, shadow relations, predicates, query names). Keep the engine
  detail in the records' source citations, and give it in discussion only when D asks.
- Nothing in the wouldwork directory is sealed. Files may be read in full without
  permission or disclosure. A new seal applies only at D's explicit request; record
  its date, scope and reason in the affected problem's Handoff (or here for a
  method-wide seal), until D lifts it. There are currently no seals. Generated
  output is never hand-edited (M2).
- A sets each subgoal search's depth cutoff (revised 2026-11-07): the leg's expected
  length (D's hand count or A's) plus a margin, checked against the measured growth so
  the run fits A's 15-minute limit. Record the cutoff and its reason in the Briefing's
  subgoal log. Ask D only when the depth needed would take longer than that limit (a run
  D makes on lumpy), or when a subgoal fails at A's cutoff and a deeper search would be
  expensive. Every search this advisor runs uses `*threads*` 16 and `*solution-type*`
  MIN-LENGTH at its cutoff. Depth is the only bound on these searches; a subgoal handed
  to the search advisor follows its rules. Run diagnostic batteries only on D's request.
  Never deepen silently: a changed cutoff is recorded with its reason.
- Agree each subgoal with D before its realization. An approved stage plan, if
  supplied, authorizes its searches within the maximum without per-search approval.
  Otherwise agree subgoals in dialogue; no advance whole-plan approval is needed.
- Technical choices (files, names, formats, realization) are A's; record the
  reason briefly. Strategic choices (claims, stage goals, build order, seals,
  future commitments) are D's. If uncertain, make a reversible technical choice
  and identify it. Suggest a fresh session when useful after updating records.

## Intake — Record the inputs

Reuse the records already in the problem's folder (`problem-analysis.txt`,
`spec-analysis.txt`, `search-analysis.txt` and their handoffs); no repeated problem
interview is needed. Preserve the agreed objective, reductions, evidence limits and
current authorization. A handoff does not itself authorize searches. Consequential
rule or objective changes are agreed with D and made within this advisor (*Stuck points*,
*Revising the model*), recorded in the relevant analysis, preserving prior evidence.

From the search advisor's *Hand-off to the solving advisor* section, carry into the
Briefing the spec (and any spec copy) its decisive runs used, the depth it used, each
decisive run (start, settings, cutoff, how it ended, growth per level, depth reached),
the strategies tried and why each failed, the states shown dead, the necessary steps or
hard preconditions observed, and the estimate that one search cannot finish. They are the starting
evidence for the subgoal dialogue: do not ask D for them again, and do not repeat those
runs unless the spec has changed since. A record without that section (written before
2026-10-15) gets a short summary of what its `search-analysis.txt` shows, confirmed
with D.

Gather only what is still missing: the problem-spec path, and for a Talos problem the
corresponding diagram path or an explicit "none". Search depths are A's choice (Roles). Check supplied files are accessible; ask about missing inputs rather than
guessing. Record them in `doc/problems/<problem>/Handoff.md`, preserving a resumed
problem's current state. Do not silently change the spec.

Engine capabilities this method relies on are in the [capability reference](advisor-reference.md):
passing results between searches and checkpoints (entry F18), replay and validation (F21),
and search hooks (F17).

## Reading the problem

Before proposing a subgoal, read the spec in full (types, actions, any happenings, the
goal, search hooks) together with the evidence carried from the search hand-off, and
write the Briefing's **Summary** and **Difficulties** in the problem's own terms:
- the goal, and what any solution must do to reach it: the facts it must change, the
  objects that must move, the resources it uses up, and the steps that cannot be undone;
- what made one search impractical: where growth was steepest, how deep the searches
  reached, the states shown dead, and the strategies that failed and why;
- the necessary steps and hard preconditions already observed, which are the first
  candidates for subgoals.

Check each claim against the spec or a focused query, and mark whether it was read from
the spec, measured, or is D's guess. For a Talos problem, first do the spec-diagram check
and generate the static profile (*Talos tools*); its tables then answer most of these
questions.

## Subgoal dialogue — Check, agree, review

1. Write the Briefing and present a short summary and anticipated difficulties.
   Open with either a penultimate state working backward from the goal, or a
   first subgoal working forward. D's tricks emerge through this discussion.
   Before proposing, weigh less obvious openings as well as the obvious one (in
   Talos problems: an early trip that pre-positions a device beyond a controlled
   barrier, crossing a barrier more than once, or sacrificing a beam). Present one
   recommended option, with which object fills each role. In a backward analysis, list
   every option the checks found and recommend exactly one (*Backward analysis*, below);
   never offer unchecked alternatives.
2. Restate each idea with the objects, positions and resources it relies on (in
   Talos problems: bodies, supports, devices, locations and view). Check it
   immediately against the spec, static tables or a focused query. Record
   **CONSISTENT** (allowed by named rows), **CONTRADICTED** (forbidden by a named
   fact), or **NEEDS** (a named prerequisite). CONSISTENT is not a realizable plan.
   Keep whose idea it was; user guesses remain conditional, retractable premises.
   A CONTRADICTED verdict, or any option ruled out, names the check that supports
   it (*Checking reasoning*, below); an elimination resting only on reading is
   marked so and is the first candidate for a check.
   Check each state the subgoal must pass through (in Talos problems, what must hold
   while a barrier is crossed) apart from the final state. A change needed only on
   the way must later be undone (in Talos problems pairings persist, so a link
   needed only in transit must later be undone or cut from wherever the agent then
   stands).
   Before committing to a subgoal, look ahead to the intended next subgoal's
   prerequisites and any already-known later dependency this choice could destroy.
   Check which objects, access and capabilities must remain available (in Talos
   problems: actors, bodies, supports, pairings and recording views). A capability
   may be preserved, replaced, restored when needed, or deliberately abandoned;
   restoring a previous state is not a general goal. Only when the intended
   continuation relies on restoration, identify a concrete recovery sequence or a
   named NEEDS and, when practical, replay that recovery. If the continuation is not
   yet chosen, record the consequential uncertainty rather than assuming
   reversibility or demanding a whole-plan proof. Successful subgoal replay
   establishes its endpoint, not the availability of a continuation.
3. Agree the next subgoal (*Choosing a subgoal*, below), realize it (*Realizing a
   subgoal*), and review its endpoint before choosing another.
4. Record the result and its evidence in the Briefing's subgoal log, keep the
   accepted actions in `Actions.lisp` and any exported checkpoint in
   `Checkpoint.txt` (see Records), and update the Handoff. An exhaustion is a bound relative
   to its start, settings and cutoff, never a refutation; a subgoal that finds no plan is a
   stuck point (*Stuck points*). Record termination and
   truncation separately; an out-of-memory crash is neither a bound nor a result.
   Discuss a lower cutoff with D after such a crash; do not silently retry.
5. On a surprise, read the semantics and file the missing general question in
   `doc/open-issues.txt`. Record complex development needs
   there with origin, need, proposed scope, dependencies and acceptance criteria;
   recording a need is not implementation approval. Record any blocker and next
   step in the affected problem's Handoff, and agree new work with D separately.
   When the surprise is a gap in Talos `tech/`, also record in
   `doc/talos-technology-review.md` which grid cell or stated rule should have raised it,
   or *none*; for *none*, propose to D a change to the grid's questions or *Similar
   things* that would have.

### Choosing a subgoal

The first candidates are the milestones every solution must pass (a gate opened, an
object placed) and the necessary steps and hard preconditions from the search hand-off.
Lessons from crelay-topo (2026-10-06: two recorder cycles in 28 moves against a hand
plan's 31), moved here from the search advisor:
- **Name the precondition the next step needs, not its end product.** "agent1 at
  location6" (inside the alcove) took 10 moves and the search found the means itself;
  "box1 at location7" (the box out of the alcove) straight after the first leg found
  nothing in 10 minutes.
- **Size each subgoal for one search.** There, about 10 moves for `first` and 6 to 9
  for `min-length`, with cost growing about 2.6 times per move. Size from the growth
  per level recorded in the search hand-off for the problem at hand.
- **Use the final resting state, not a waypoint.** A leg that set the box down was
  followed by one that picked it up again: 2 wasted moves.
- **When a subgoal is stuck by a search limit, split it at its hard precondition**
  rather than raising the cutoff (*Stuck points*). If it does not split naturally, use
  route 3 (*Realizing a subgoal*).
- In Talos recorder problems, add `(recorder-cycle-ended)` only where a cycle should
  close; legs may run inside one cycle.

Lessons from corner-topo (2026-11-16: 19 actions from three subgoal searches of about 90 s in
all, against an 18-action meet-in-the-middle plan that took about 27 h of enumeration):
- **A subgoal must be a fact of the state, not a promise about later.** "Everything wired,
  blue dark, gate1 open" meant "blue would light after one more action at location4", which
  no pairing condition captures. Three wordings were each realized in under a minute by a
  useless arrangement (a blue connector fed both hues; the blocking connector where the agent
  could never reach it; blue routed through the gate it needs closed). When a subgoal can
  only be described by what a later action would do, define it with a backward sweep
  (*Backward analysis*) instead of tightening the wording.
- **Review every endpoint against the next step before accepting it.** A min-length search
  returns the cheapest state that fits the words. Ask of each endpoint: what holds each needed
  condition, can the agent still reach it from where the next step leaves it, and does anything
  it shares a location or a beam with spoil it.
- **A loose first subgoal can cost the whole leg.** "agent1 at location4 holding a connector,
  gate1 open" fixed nothing about how gate1 was held open; the opener the search chose was cut
  by the very beam the next step needed, and the target was then 16 actions away instead of 9.
  Such an endpoint is not a trap, only expensive: abandon it and restart from the last sound
  endpoint (here the start) rather than deepening.
- **Take the forward subgoal from the target's own hard precondition.** Once the sweep had
  fixed the state before the last walk, the subgoal before it was the one part of that state
  that needs an earlier trip (the connector at location4, with gate1 open), searched from the
  start.
- **Check for traps first.** Where every action can be undone, a poor endpoint costs actions
  only; name the states that cannot be left (here agent1 west of a closed gate1) and keep
  subgoal endpoints out of them unless they are the goal.
- **Watch memory as well as time.** A subgoal search that outruns the heap gives neither a
  bound nor a result; size the cutoff from stored states per level as well as seconds.

### Backward analysis

Use when the subgoals are best found from the goal (as for crelay-topo's third cycle,
2026-10-17 to 18).  A condition lists only the facts the remaining steps need; each step
finds the last action that made the condition true, and the condition just before it.

- **The tree.** Each condition is a node; its branches are the different last actions
  that can make it true (from R1 and R2).  Follow one branch at a time, agreed with D;
  keep the others in the branch tree, and return to one when a branch is
  contradicted or runs short of resources.
- **Records** (the Briefing's *Backward analysis*): a chain map, one row per step (what
  must be true, and the last action that makes it true; read down for the analysis, up
  for the forward story); in Talos recorder problems a jobs timeline (each copy's and the
  ghost's jobs, early and late in the recording); the branch tree; and each step's card.
- **Stopping.** Keep a gap list: what the current condition needs that the accepted
  endpoint lacks.  When the gaps are few, write the remainder forward from the chain map
  by hand and validate it whole from the start (*Realizing a subgoal*, route 1).

Backward sweep (corner-topo, 2026-11-16).  Use it when the last steps are few and forced in
kind but the state before them is not known: for example "walk through the gate, then one
action at the goal location".
- List the kinds of last action from the rules (there: pick up a connector at location4, or
  put down a carried one), and give each its own sweep.
- Build every candidate state before those steps from facts
  (`make-start-state-from-facts`, then `maybe-propagate-changes!`, dropping states
  `state-is-inconsistent` rejects), keep those meeting the steps' precondition (gate1 open),
  and replay the steps with `validate-action-sequence` and the spec's goal test.
- Narrow the candidates only by necessary conditions, and say which: there, pairings only to
  apparatus in structural sight, the pairing cap, two connectors east and one at location4 or
  held.  Use each interchangeable object in one role only.
- Replay one hand-built case per sweep to confirm the fact and action forms work, so that
  "none reaches the goal" is a result and not a malformed script.
- The surviving states, reduced to what they share, are the subgoal.  There 96,152 and 122,991
  states took about two minutes; 60 survived, all one arrangement, and the put-down ending had
  none.
- Record what was not swept (longer endings, other placements) as limits.  A sweep shows which
  states finish, not that any of them can be reached; the forward searches settle that.

Step rules:
- A step is one action, or a short sequence with no choice inside it, replayed whole
  (R4).  The action must appear in R1's list for the condition; anything larger is a
  subgoal.  (crelay-topo step 5 first jumped to the ghost's whole trip.)
- The step's action makes the fact that became true last.  List each needed-now fact
  with the action that makes it true, work out the forced order, and take the latest.
  (crelay-topo step 6 first proposed the ghost's arrival, missing the switch2 flip.)
- A rule that decides a branch is replayed (R4) or cited from source before it is
  presented, never stated from a reading of one code path.
- A shortage flagged under Resources leads at once to a recommended backtrack to the
  nearest open branch that could relieve it, not to further steps down the same branch.

Branch tree.  The bird's-eye view of the analysis, kept in the Briefing and shown at the
top of every step card.  Each step is headed by the question it answers, with its options
lettered on separate lines (the same letters as the card's section 4), for example:
```
4  How the beam is lit at the crossing
       a  agent1's arrival at location15 completes it  ○
     ▶ b  the ghost completes it last  ✔ ★
```
Marks: ▶ the option being followed; ✔ checked; ✗ ruled out, with its reason; ○ open,
available for backtracking; ★ a backtrack point taken; ← the current step.  When the tree
is long, the card shows the last few steps in full and the earlier ones collapsed to their
▶ line; the full tree is shown on request.

Step card.  Present each step as one card with these numbered sections, so D can refer to
"step 6, fact 3" or "option 6b"; add discussion only when D asks.
0. **Branch tree**: as above, with ← at this step.
1. **Objective**: one sentence, the state just before the step's action.
2. **Condition**: numbered facts in two groups, *needed now* (this step explains them)
   and *carried for later* (obligations of earlier steps, listed but not worked).
3. **Who makes each fact true**: one line per needed-now fact naming the action that
   makes it true, then the forced order; the step's action is the latest.
4. **Options**: lettered (a), (b), ... from R1 and R2, each with a one-line verdict;
   exactly one marked **recommended**.
5. **Check**: what was run, the verdict, and any tool limit that applies (R1 does not
   list switch toggles).
6. **New condition**: the changes only, facts removed and added.  It becomes the next
   card's section 2.
7. **Resources**: changes to the jobs timeline; a shortage is flagged here with a
   recommended backtrack point.
8. **Tree update**: the options this step adds to the branch tree, with their marks.
9. **D's call**: one question, accept the recommended option or name another.

## Checking reasoning

Backward analysis, case splits and counting arguments are fast but fallible: a case can
be missed because the list of options was drawn from what A or D believed the actions
allow rather than from the rules.  These checks test such reasoning against the engine.
They are general; the examples come from the problems where each was learned.  Record
each check with its verdict in the Briefing, next to the claim it tests.

| ID | Check | Use when | How | Limits |
|---|---|---|---|---|
| R1 | **One-step backward check** | An argument names a decisive step (the last action that makes a needed fact true) and lists the ways it can happen | Build a concrete state just after the step (replay it with `validate-action-sequence`); run `(find-state-predecessors state :actions '(<names>))`; confirm each listed predecessor fits a listed option.  An unlisted predecessor is a missed case | Covers one step only.  Lists predecessors that differ in declared base facts; actions that change only other facts, and recording starts or stops, are not listed (advisor-reference F23); a switch toggle is one, so a toggle step is checked with R4 |
| R2 | **Support tree** | Listing the ways a step can happen, and any claim that some fact can never become true | For every fact the condition needs, derived ones included (a gate open, a device active), trace in the tech or spec every effect that asserts it, including indirect ones (propagation, settling, cascades, effects of other actors), and follow each derived fact down to the base facts it rests on (a device active rests on its source's place, height and links; a place can come from being carried).  Write the tree down before listing options | Shows which mechanisms exist, not whether their preconditions can be reached in play.  Applied to the wrong fact it misses cases: check the fact the step needs, not a neighbouring one |
| R3 | **Every actor present** | A search is used to show that something cannot be done | The start state must include every actor, object and phase that could supply the capability; otherwise the result holds only for that narrower setting.  Say which were left out | A completed search is still a bound relative to its start and cutoff |
| R4 | **Short mechanism replay** | An argument relies on, or excludes, one mechanic | Replay one to three actions from a hand-built state (`make-start-state-from-facts`, `validate-action-sequence`) and read the resulting facts | Proves the mechanic from that state, not that the state is reachable |
| R5 | **Premise ledger** | A counting, budget or impossibility argument | List every premise, each marked read (with its source) or measured.  When a solution is known or expected, an impossible result means a premise is wrong: test the least certain one first with R2 to R4.  A premise of the form "only from" or "only via" that was read off the listed locations counts as unmeasured until an R7 sweep has covered every walkable area, not just the room under study | The ledger finds no premise by itself; it orders the checks |
| R6 | **Probe the eliminated option** | An option was ruled out by reasoning | Start from the state most favourable to that option and search for the fact it would need | Bounded by the cutoff; a success refutes the elimination, a failure only supports it |
| R7 | **Test-point sweep** | A claim that no place, position or value works | On a spec copy, add test points (locations, coordinates, parameter values) and query the relevant relation for each | The original spec is never changed; a copy needs its own problem name and file header |
| R8 | **Role overlap** | A counting, budget or allocation argument that assigns objects to roles | For every pair of roles, ask whether one object can fill both at once (cargo and carrier, load and relay, keeper and relay), and check each yes against the rules (R2, R4).  Also ask whether one object fills roles one after another: in a recorder problem a copy can change jobs during the recording, so count jobs over time, not one job per copy | Counting arguments silently assume disjoint roles; an overlap can remove the shortage |

Standing rule: when a step turns up a mechanism the analysis had not listed, redo the
option lists of the earlier steps with it before going on.

These checks test an argument.  The diagnostic relaxations in *Stuck points* use spec
copies as R6 and R7 do, but to locate a model fault behind a stuck subgoal.

Examples (crelay-topo, 2026-10-16 to 17).  The options for the last crossing of gate8
assumed agent1 carries one object; probe CARRY confirmed it by an exhaustive search, but
without a recording running (an R3 failure).  R2 on the tray rules found a second way to
load a held tray, settling when another agent sets its own tray down, and R4 confirmed it
in two actions.  A body count (R5) had come out one short, which pointed at the gap.  R1
shows it: `find-state-predecessors` lists agent1 approaching gate8 with the loaded tray
(2026-10-17).  R7 checked
72 test points for a ground connector that sees the receiver.  Later the step-3 beam condition assumed the
beam's bodies were outside agent1's load; R2 had been applied to what can be carried, not to
what can light the receiver, and a connector riding the carried tray turned out to be the last
relay (R4 confirmed it; an R8 overlap of load and relay).

Examples (crelay-topo backward analysis, 2026-10-18).  Step 6 first proposed the ghost's walk
into location11-13 as the last action, missing that switch2 had to be turned on first;
ordering the actions that make each needed fact true would have shown it.  A pairing rule was
stated from one code path (pairing only from location9) and corrected from source.  (Since
2026-11-07 a held connector selects termini only from the agent's current location, walls
block that sight unless the beam clears them, and selections accumulate across locations.)  A
copy shortage (four jobs, three copies) flagged at step 5 stayed open through step 11; D's
backtrack to step 4 option (b) relieved it, because the ghost moves copies between jobs during
the recording (connector1* keeps gate3 open early and feeds the beam late: R8, roles in
sequence).  Cycle 3 was then written forward from the chain map and validated on its first
replay.  When the 2026-11-07 selection change broke it, a replay from the start found the
failing step (2026-11-10): after a tech change alters a rule an accepted solution relies on,
replay that solution from the start.

## Realizing a subgoal

Take the first route that works, and keep the expected interpretation and the commands
in the subgoal's evidence.

1. **By hand.** When A can derive the sequence, write it and validate it: append it to
   `Actions.lisp` as the subgoal's candidate and replay from the start. Hand-derived
   sequences must be validated. When a hand outline reaches the goal and each step is
   checked, D may validate it whole. Write each action as its printed phrase (*Action
   phrases*).
2. **One plain search.** Otherwise one min-length search, at the cutoff A sets for the
   subgoal, from the accepted endpoint (*Search form*, below).
3. **The search advisor.** When the plain search is stuck by a search limit (*Stuck
   points*), or the measured growth says it will be, and the subgoal does not split at a
   natural precondition, A runs the [search advisor](search-advisor.md) on it as a problem
   of its own, internally, so that D stays in this dialogue:
   - It receives the same spec, the accepted endpoint as its start, the agreed subgoal
     as its goal, the plain search's cutoff, and its result.
   - It records its work in the problem's `search-analysis.txt`, in a section headed
     `Subgoal SG<n>: <endpoint in a few words>`, numbered as in the Briefing's
     subgoal log.
   - It may change settings, use search hooks that remain sound for the subgoal, and
     use numbered spec copies that re-encode the same rules (section 1.1 there).
   - It does not split the subgoal into milestones (it reports any hard precondition
     it saw instead), change the rules or the goal, raise the depth, or edit the
     original spec. It does not write `Actions.lisp`, `Checkpoint.txt`, the Briefing
     or the Handoff.
   - It returns a path, or a bounded failure with the fields of its hand-off section.
   This advisor appends a returned path to `Actions.lisp` as the subgoal's candidate,
   each action converted to its printed phrase (*Action phrases*), replays it from the
   start, and reviews the endpoint. A bounded failure is a stuck
   point (*Stuck points*): split the subgoal, choose another, search deeper (asking D
   when the run would exceed A's limit), or look for a model fault.

### Starting a search from an endpoint

Source-checked 2026-10-15 (`src/ww-goal-chaining.lisp`, `ww-search-checkpoint.lisp`,
`ww-interface.lisp`, `ww-enumerator-run.lisp`); not yet exercised on a problem.
- **Checkpoint start** (*Search form*): keeps the path history and returns a new
  checkpoint. Required for Talos recorder problems: only this form runs the recorder's
  own search routine, and the recorder's validators judge the whole path.
- **State start:** `(solve-subgoal <state> (<subgoal>))`, with the state taken from
  replaying `Actions.lisp`
  (`(action-sequence-validation-final-state *accepted-validation*)`). Any thread mode;
  the result is a path in `*solution-paths*`, not a checkpoint. For problems without a
  recorder.
- **Fact-list start:** a spec copy has its own problem name and cannot import the
  original's checkpoint. Take the endpoint's facts in the original,
  `(list-database (problem-state.idb <state>))`, and pass them as the start in the copy.
- `*time-limit*` applies to every subgoal search. After any subgoal search its start
  and goal stay installed, so `solve-restarts` and the enumerator steps then work on the
  subgoal. They return paths, not checkpoints, and bypass the recorder's search routine.
- A lower bound the spec wrote for the final goal (`min-steps-remaining?`) can
  overestimate the distance to a subgoal and silently discard its plans. Unless it is
  argued for the subgoal, turn lower-bound pruning off for that search with
  `(setf *min-steps-pruning-enabled* nil)` and back on afterwards. Heuristic ordering
  and sound dead-state pruning remain safe.
- A path found other than by the checkpoint form cannot yet extend a checkpoint. For a
  recorder problem, realize each subgoal with the checkpoint form (the search advisor
  may still change settings and hooks in the same spec); a helper that replays a
  validated path into a checkpoint is a recorded development need.

### Search form

Replace placeholders; retain the prior checkpoint until review:
```lisp
(ww-set *depth-cutoff* <the subgoal's cutoff>)
(ww-set *solution-type* min-length)
(defparameter *checkpoint* (capture-search-checkpoint)) ; at the stated start
(defparameter *candidate* (solve-subgoal *checkpoint* (<subgoal>)))
(export-search-checkpoint *candidate* <archive-path>)   ; after endpoint review
```
Use the two-argument checkpoint form, not serial goal chaining. Exhaustion returns its input unchanged; keep results in separate variables. Restore by staging,
setting threads 16, then `(import-search-checkpoint <archive-path>)`, which replays
without searching. The archive path is the problem's `Checkpoint.txt`; each export
overwrites it. Record its SHA-256 in the Handoff. After endpoint review, append the
search-found actions to `Actions.lisp` as that subgoal's segment, each as its printed
phrase (*Action phrases*). Segments found by
this form remain REALIZED, validated NIL, until separate replay; do not routinely
replay them unless D requests it. Segments found by other routes are replayed from the
start, since their endpoint is the next start. Checkpoint details: *Wouldwork User Manual (26.8)*, Goal Chaining, “Manual continuation from saved checkpoints”.

## Stuck points

A *stuck point* is a subgoal whose realization finds no plan: a hand sequence fails, the
plain search exhausts at its cutoff, or a search on route 3 returns a bounded failure. An
exhaustion is a bound relative to its start, settings and cutoff, never a refutation. The
task at a stuck point is to find, cheaply, which of four causes holds, and to turn it into
one specific question for D or one specific change.

### Causes

| Cause | What holds | What to do |
|---|---|---|
| **Model fault** | The spec or `tech/` differs from the real problem: a wrong value (a height, reach, coordinate or count), a missing action or effect, or a rule written more broadly or narrowly than the real one. A model that forbids too much hides plans; one that allows too much yields false plans and false openings | Ask D one specific question, then revise the model with D's agreement (*Revising the model*, below) |
| **Search limit** | A plan exists in the model but lies beyond the cutoff, the time or the memory | Split the subgoal at its hard precondition rather than raising the cutoff; if it does not split naturally, use route 3 (*Realizing a subgoal*) |
| **Poor subgoal** | A plan exists, but not from the accepted endpoint, or the subgoal's wording admits only useless endpoints | Restart from the last sound endpoint, reword the subgoal as a fact of the state, or choose another subgoal (*Choosing a subgoal*) |
| **Dead end** | No plan exists in the real problem from the accepted endpoint | Conclude it only after the other three causes are ruled out; then return to the last endpoint from which the goal is still reachable |

The failure alone rarely shows the cause. In escort-mission (2026-12-15 to 17) every stuck
point but one was a model fault, and each was settled only when D supplied a missing fact
about the game (*Example*, below).

### Telling the causes apart

Take the checks cheapest first:
1. **Read the reachable set.** Compare the locations reached, objects moved and facts
   ever made true in the failed search with what the problem offers. A small reachable
   space, or a region, object or fact never touched, points to a model fault rather than
   a search limit; a space still growing at the cutoff points to a search limit. At
   escort-mission's intake the search stored 1,017 states and the agent reached five
   locations; the cause was pedestal1's height.
2. **Write the premise ledger (R5)** for any counting or impossibility argument behind
   the stuck point, and test its least certain premise first.
3. **Run a diagnostic relaxation** (below) on the obstacle, limit or rule that the first
   two checks point to.
4. **Ask D a specific question**, one that names an object, an action and a place:
   "can box1 ride the held tray through gate9?", not "how does the agent get past gate9?".
   A specific question can be answered from the real problem at once; a broad one leaves
   D to do the diagnosis.

### Diagnostic relaxations

A *relaxation* is a spec copy that allows more than the original in one respect (a copy
needs its own problem name and file header, as in R7; the original spec is never
changed). Search the copy from the stuck endpoint toward the stuck subgoal. If a plan
appears, the cause lies in what was relaxed, and the step where the plan uses the
relaxation is the question for D; the relaxed plan itself is never accepted. If none
appears within the cutoff, that relaxation is cleared at that bound, and the cause lies
elsewhere or is a search limit.

Three rules keep the results readable. First, relax one thing at a time, so that a plan
shows which relaxation it used. Second, set the relaxed search's cutoff as for any
subgoal search, since a relaxation can enlarge the state space sharply. Third, record
each relaxation in the Briefing's subgoal log: the copy, start, cutoff, result and the
question it produced. These relaxations locate a fault; the search advisor's relaxation
(C1 there) speeds a search, and the two should not be confused.

| ID | Relaxation | What is relaxed | What it locates | Example |
|---|---|---|---|---|
| X1 | **Obstacle** | One thing that blocks movement or access is removed or held open: a gate, wall, door, closed passage, occupied place, or a guard condition on a move | Which obstacle the plan really needs to pass, and what lies beyond it | escort-mission: gate9 held open in a copy would have shown at once that gate8 came next, and what had to cross gate9 to open it (not run) |
| X2 | **Resource** | One spare object, agent or unit of a consumed resource is added | Whether a shortage claim (R5, R8) is real, and which role is short | escort-mission: "the east is one object short" was argued but never tested |
| X3 | **Limit** | One numeric limit is loosened a little: reach, climb, jump, capacity, distance, height or time | A wrong value; the objects or places that newly become usable name it | escort-mission: pedestal1 (2.7 m) and pedestal2 (1.4 m) would both have shown as newly reachable tops |
| X4 | **Rule** | One precondition of one action, or one constraint, is dropped | A rule written too broadly | escort-mission, 2026-12-16: dropping the stop on a tray's load at a momentarily open gate showed that rule was not the only cause at gate12 |
| X5 | **Goal** | One part of a subgoal with several parts is dropped | Which part cannot be reached | escort-mission: the agent at location41 holding jammer1 had no plan within 13 moves; with the jammer part dropped, the agent reached location10, east of gate9, in 12, which showed jammer1 was the part that could not cross gate9 |

New relaxations from later problems are added to the table with their problem and date.

### Revising the model

When a stuck point proves to be a model fault, the revision is made within this advisor,
so that the subgoal dialogue continues from the same endpoint afterwards (D, 2026-12-17).
D does not switch advisors. A applies the other advisors' methods internally where the
work properly belongs to them: the spec advisor's fidelity checks and *Investigating a
discrepancy* (spec-advisor 2.6) for a change to values, rules or `tech/`, with its records
in `spec-analysis.txt`; and the search advisor's strategies for a search limit (route 3),
with its records in `search-analysis.txt`.

1. Set the intended rule (D's fact about the real problem, quoted with its date) beside
   the modelled rule, with the evidence: the relaxed plan, or the failing step replayed.
2. Propose the change in domain terms and make it only after D agrees. A change to
   `tech/` applies to every problem that includes it, so say which problems it affects;
   a fact true of this problem only goes in the spec (escort-mission's
   `jump-in-place-tray-load-only>` kept a general rule general).
3. Record the change as a numbered check in `spec-analysis.txt` and in
   `problem-analysis.txt`; record a `tech/` gap in `doc/talos-technology-review.md`
   (*Subgoal dialogue*, step 5).
4. Replay `Actions.lisp` from the start, and rerun the earlier probes the change could
   affect (escort-mission compared the next moves offered along the accepted actions
   before and after each change). An accepted segment that now fails is reopened.
5. Resume the stuck subgoal from the same endpoint.

Mark any value or rule that comes from A's reading rather than D's words when it is
written, so that it is the first suspect at a stuck point: escort-mission's buzzer height
came from a note written before the spec and was wrong. For a problem whose rules turn on
heights and reaches, go over with D, at intake, every value that decides a climb, reach,
jump or beam crossing; escort-mission found five wrong values (pedestal1, pedestal2,
transmitter2's beam, the gates, buzzer1) only after searches failed.

### Example: escort-mission (2026-12-15 to 17)

| # | Stuck subgoal | First reading | Cause | What settled it | Relaxation that points there |
|---|---|---|---|---|---|
| 1 | The goal, at intake | No plan; agent reaches five locations | Model fault: pedestal1's height | D's fact | X3 |
| 2 | Past gate9, after SG3 | Four ideas ruled out; paused | Model fault: transmitter2's beam height; no tray catch, no jump in place | D's tray idea; two new `tech/` rules | X1 on gate9, then X4 |
| 3 | Loaded tray past gate12 | A fourth object needed on pressure-plate4 | Model fault: A's own rule too broad; timing not modelled | D's timing facts | X4 (run), X2 |
| 4 | jammer1, behind gate8 | Only tray1 comes west | Model fault: A's JUMP-IN-PLACE dropped box1 at gate9 | D: box1 rides through | X4 |
| 5 | Holding fan1 | jammer1 cannot cross gate9 eastward | Poor subgoal, set aside (D: the agent cannot carry jammer1 on its own tray) | Subgoal changed to axe1 | X5 |
| 6 | buzzer1 past gate10 and gate9 | jammer1 holds only one of them | Model fault: no place on the line between gate10 and the beam | D's idea of box1 at location42 | X1 on gate10 |
| 7 | Onto buzzer1 west of gate10 | No floor drive there | Model fault: no freezing, no box on a frozen buzzer, no jump from pedestal2; two wrong heights | D's facts | X3, X4 |

Every stuck point ended with a broad question to D about how the game does it. The
relaxations in the last column were mostly not run; they show where each would have
pointed, and would likely have turned the broad questions into specific ones sooner.

## Closure — Validate the complete path from the start

After fresh staging (threads not needed), load `Actions.lisp`, which replays all
accumulated actions from the start against the actual goal. Require SUCCESS-P,
GOAL-CHECKED-P and GOAL-SATISFIED-P all T, and every registered solution validator
(e.g. the recorder's) to accept; mere executability is insufficient. When
they are, the file writes `Validation.txt`. Record premises and gaps in the Briefing's
Result, and mark the Handoff CLOSED. A final search is needed only if the accepted path has not yet reached the goal. Do not infer global shortest length
from minimum-length searches for individual subgoals.

## Rules and grades

C1: derive extractors from instance/tech semantics, not hand-analysis answers.
C3: no problem object names in diagnostic code; use caller data and declared,
justified substrate interfaces. M2: never hand-edit generated output. M3: when
dialogue outweighs records, update files and the Handoff last before a fresh
session. M4: completion needs concrete links that compose under validation.
M5: investigate surprises and record general schema gaps. Prediction/scoring
rules C2, C4, M1, M6–M9 survive only in git history (the frozen experiment was
removed 2026-10-02).

Grades: **definitional** (definitions/static facts), **inductive** (initial case
and preservation by every applicable action), **cost bound** (cutoff and start),
**trace/ordering** (separate proof obligation). No inductive proof rests on a
cutoff. Label graph candidates, missing analysis and conditional bounds explicitly.

The Filesystem extension worked on 2026-09-27; write dollar-bearing files whole
or with literal quoting, avoiding replacement-string substitution. Hash with
`certutil -hashfile <file> SHA256`. Escape leading dollars in prose.

## Records and templates

`doc/problems/<problem>/` is flat (no subdirectories) and holds everything about the
problem, shared by all four advisors. The solving artifacts below use these names and
coexist with the upstream `problem-analysis.txt`, `spec-analysis.txt` and
`search-analysis.txt` records and their supporting `problem-analysis-`,
`spec-analysis-` and `search-analysis-` files. Preserve historical evidence; do
not delete it merely because a later phase begins. (Pre-specification and
spec-analysis snapshots are removed at the spec advisor's wrap-up.) Large data files
(saved predecessor layers, saved state codes) stay in the wouldwork root; the records
keep their counts, file names and the forms that regenerate them.
`Briefing.md` owns the solving analysis and log; `Handoff.md` links upstream records
and owns current solving progress, not the original requirements. State lives in the
Handoff; the Briefing's log retains provenance and results.

Who writes what: this advisor alone writes `Briefing.md`, `Handoff.md`,
`Actions.lisp` and `Checkpoint.txt`. The search advisor writes `search-analysis.txt`:
its *Hand-off to the solving advisor* section, and one `Subgoal SG<n>: ...` section for
each subgoal handed to it (*Realizing a subgoal*). The subgoal numbers are the same
in both records. (The search advisor also writes `Actions.lisp` for a problem it
solves whole, which then never comes here.)

- `Handoff.md` — current state (template below).
- `Briefing.md` — analysis and subgoal log (template below).
- `Actions.lisp` — every accepted action from the original start, once a subgoal
  is accepted (template below). Each action is written as its printed phrase, which
  reads like a sentence, whether written by hand or found by a search:
  `(put-box > agent1 puts box1 on pressure-plate5 at location5)`, not
  `(put-box agent1 box1 pressure-plate5 location5)` (*Action phrases*, below;
  told, D, 2026-12-18). `Validation.txt` then prints the same phrases. A candidate is appended after a
  `;; SG<n> candidate` comment. A segment found by the checkpoint form is not
  routinely replayed (*Search form*); any other candidate is replayed from the start
  before acceptance. On acceptance the comment becomes `;; SG<n>`; on rejection the
  candidate is corrected or removed.
- `Checkpoint.txt` — the latest exported search checkpoint, written only at an
  accepted subgoal's endpoint and only while a continuation needs one.
- `Validation.txt` — written by `Actions.lisp` when the goal is validated: the
  numbered `(validate-solution :verbose ...)` form for the complete solution,
  which D can evaluate after staging, followed by the validated final state.
- Talos problems only: `Constraint-Static-Profile.txt` (generated; never
  hand-edited, M2) and the diagram, if supplied.

Briefing.md: the profile path and hash (Talos), then
**Spec-diagram check** (Talos only), **Summary**, **Difficulties** (including the
evidence carried from the search hand-off), **Contracts** (including UNCOVERED
mechanics), **Hints** (qualified, with sources),
**Backward analysis** (when used: chain map, jobs timeline for Talos recorder problems, gap
list against the accepted endpoint, branch tree, and the step cards),
**Subgoal log** (`subgoal | whose idea | check | route | result`, followed per subgoal
by its commands, expected interpretation, the reported result and the endpoint review;
for a subgoal handed to the search advisor, a pointer to its section of
`search-analysis.txt`), and **Result** (full-path validation and any limits).

Actions.lisp template. Load it after `(stage <problem>)` in a separate top-level
form; a form that stages and loads together can see the previous problem's GOAL-FN.
```lisp
;;; <problem> -- accepted actions from the original start.
(in-package :ww)

(defparameter *accepted-actions*
  '(;; SG1 <endpoint in a few words>
    (<action> > <agent> <phrase words and values> ...)
    ;; SG2 candidate <endpoint in a few words>
    (<action> > <agent> <phrase words and values> ...)))

(loop for form in *accepted-actions*
      for index from 1
      for action = (find (first form) *actions* :key #'action.name)
      do (unless action
           (error "Action ~D is unknown: ~S" index form))
         (unless (= (length (strip-display-connectives action (rest form)))
                    (length (action.effect-variables action)))
           (error "Action ~D is malformed: ~S" index form)))

(defparameter *accepted-validation*
  (validate-action-sequence *start-state* *accepted-actions*
                            :goal-test (symbol-function 'goal-fn) :verbose t))

(format t "~%~D actions: success=~S goal-checked=~S goal-satisfied=~S failure-index=~S reason=~S~%"
        (length *accepted-actions*)
        (action-sequence-validation-success-p *accepted-validation*)
        (action-sequence-validation-goal-checked-p *accepted-validation*)
        (action-sequence-validation-goal-satisfied-p *accepted-validation*)
        (action-sequence-validation-failure-index *accepted-validation*)
        (action-sequence-validation-failure-reason *accepted-validation*))
(display-validation-state (action-sequence-validation-final-state *accepted-validation*))

(defparameter *accepted-validators-p*
  (and (action-sequence-validation-goal-satisfied-p *accepted-validation*)
       (report-solution-validator-verdicts
         *accepted-actions* (action-sequence-validation-final-state *accepted-validation*))))

(when (and (action-sequence-validation-success-p *accepted-validation*)
           (action-sequence-validation-goal-checked-p *accepted-validation*)
           (action-sequence-validation-goal-satisfied-p *accepted-validation*)
           *accepted-validators-p*)
  (with-open-file (*standard-output*
                   (merge-pathnames "doc/problems/<problem>/Validation.txt"
                                    (asdf:system-source-directory :wouldwork))
                   :direction :output :if-exists :supersede)
    (format t ";;; <problem> -- complete validated solution, ~D actions.~%" (length *accepted-actions*))
    (format t ";;; SUCCESS-P T; GOAL-CHECKED-P T; GOAL-SATISFIED-P T; solution validators accepted~%")
    (format t ";;; To re-validate: (stage <problem>), then evaluate this form separately.~%")
    (format t "(validate-solution :verbose")
    (let ((*print-case* :downcase)
          (*print-pretty* nil))
      (loop for form in *accepted-actions*
            for index from 1
            do (format t "~%  ~S" (list index form))))
    (format t ")~2%Final state:~%")
    (display-validation-state (action-sequence-validation-final-state *accepted-validation*))))
```

Handoff.md template:
```text
# <problem> — Handoff
Updated <date>.  Status: <phase, stage>.
Problem spec: <file path>.
Corresponding diagram (Talos only): <file path or "none">.
Search depth: <current subgoal cutoff and its reason>, set <date>.
## Next step       one line: who does what
## State           accepted actions in Actions.lisp; current endpoint in domain terms
## Checkpoints     file | phases/actions | SHA-256 | what it is
## Restore         the exact REPL forms
## Open items      at most a few lines
```
When there are no accepted actions or no checkpoint, state that explicitly.

## Talos tools

*For Talos problems only (`include-tech` in the spec); other problems skip this section.*
A Talos problem adds two steps before Reading the problem (the spec-diagram check, then
the static profile) and may use the checks, replay conventions, diagnostics and engine
facts below throughout the subgoal dialogue.

### Spec-diagram check — Confirm the problem is well-defined

Do this before generating the static profile: the profile is derived from the spec, so a
spec error found later wastes the profile and any reasoning built on it. When a diagram is
supplied, A views the whole diagram, not a summary of it. Through the device link, stage
the original file and view it as an overview plus overlapping full-resolution tiles (about
1,500 px on the long edge each), since a single view is downscaled and loses fine labels.
A 300 dpi grayscale letter-size scan (about 3 MB) has proved sufficient. If the diagram
cannot be loaded, say so and ask D rather than proceeding. First confirm the title names
this problem and the drawing covers the whole spec boundary; an older or different drawing
is reported, not compared.

Check, item by item: boundary and internal segments (walls, edges, windows, gates) with
their endpoints, names and heights; location coordinates and levels; fixture positions
(plates, ladders, recorders, transmitters, receivers) and apparatus coordinates; hue
markings; starting places of movable objects and starting pairings; CONTROLS wiring and
modes; authored traversal facts, whose brackets must hold whatever the diagram draws
between the two locations (staircases, edges, ladders, gates; an arrowhead means
`traverse-via>`),
and reach facts and disallowals; and objects shown in one but not the other. Also flag spec
content that is commented out, and anything the diagram cannot settle. Record each finding
in the Briefing's **Spec-diagram check** as MATCH, MISMATCH (with both readings) or
UNSETTLED. D resolves every MISMATCH; A changes the spec only on D's instruction. Generate
the static profile only after D accepts the check; if the spec changes later, regenerate
the profile. With no diagram, record "none" and proceed.

### Static profile — Read the problem and its constraints

Read the spec and diagram. Supply the staging and profile commands below; D runs them. Read the generated profile before discussing subgoals.
Also have D run `(display-validation-state *start-state*)` once after staging and paste it. It
lists the dynamic start state after the init action's propagation (static facts are not shown).
Check it against the spec's init facts and the derived facts expected from them (open gates, active
receivers, relay colors, depressed plates); record the result in the Briefing's
**Spec-diagram check**. A discrepancy goes to D as a MISMATCH before the profile is used.
After reading it, cross-check its derived structure against the diagram: S3 regions and
crossings, S6 NEVER rows and kill list, and SD transit door sets. A derived fact the drawing
contradicts (a door missing from a crossing, a region joined or split) goes back to the
Spec-diagram check as a MISMATCH for D. Explain the goal,
controllers and crossings, couplings, beam needs and body budget in domain terms. Every UNCOVERED mechanic needs a source-grounded hand contract in the Briefing
before proceeding (what it controls, lifts or moves, and its prerequisites), or a separately approved method component. Static hints remain qualified.
S6 rows read start-state bodies: a body at a location within `*beam-occlusion-tolerance*` of a sightline
blocks it, so check the kill list before calling a NEVER structural. With beam-crossing, MC prints the
engine's crossing pool: each directed beam's crossings in order from its source, gate splits as `|gate|`,
and each crossing's two beams and point. These are possible crossings; which act needs a settled state.
With beam-relay, MC prints pairing capacity, start-state links and, per RC station, the transmitters
visible from it by hue (COMPETING HUES when two or more). Which color wins needs a settled state.
With removable fans, MC's floor-gears block lists each fan's start mount, every compatible mount
(one fan, one stream at a time), where each mount is reached from, the arcs a wall mount's stream
gates, and a floor mount's boarding, lift and landing. These are compatibility, not transport.
SD, last in the profile, lists each service (a gate open, a drive clear, a receiver active) with
its providers (CONTROL, jam sites, no-fan gears, RC chains, fixed corridors) and their premises.
NEEDS <service> FIRST marks a provider whose installation needs the very service it provides:
a handover from a temporary provider. It also gives the goal actor's transit and return door sets,
FINAL and TEMPORARY services, access per region and retrieval sites. A cycle is a setup question.

```lisp
(stage <problem>)
(ww-set *threads* 16)
(load (merge-pathnames "tech/constraint-profile.lisp"
                       (asdf:system-source-directory :wouldwork)))
(report-static-constraint-profile)
(write-static-constraint-profile
  (merge-pathnames "doc/problems/<problem>/Constraint-Static-Profile.txt"
                   (asdf:system-source-directory :wouldwork)))
```

Wouldwork is already loaded; omit QUICKLOAD and IN-PACKAGE. Restart with STAGE;
a live checkpoint continuation does not restage. Staging resets problem settings;
crossing the serial/parallel boundary restages, so set threads before replay/import.

### Quick static checks

After staging and loading the profile, test on a private hypothetical gate state:
```lisp
(defparameter *check-state*
  (sightline-state-with-open-gates (census-type-instances 'gate) '(gate2 gate3)))
(jammer-target-visible-from-placement *check-state* 'jammer1 'location5 'plate2 'jammer1 'gate1)
(reachable *check-state* 'location1 'location7)
```
These are claustro-topo syntax examples; substitute the current problem's objects. Only the listed gates are forced open; other start-state facts remain. This
bypasses propagation: gate bits are premises, not controller-consistent states. REACHABLE takes target then reacher and checks arm reach, not a walking route.
Jammer visibility alone proves neither legal placement nor availability; also
check `jam-disallowed>` and the action's placement/reach conditions.

MOVE takes a list of route transitions. Formats illustrated by claustro-topo:
```lisp
(move agent1 ((walk location1 (gate1 gate3) location4)))
(move agent1 ((ladder location7 (ladder1) location1)))
(move agent1 ((jump (location10 ground) nil (location10 box2))))
(move agent1 ((jump (location10 box2) (edge1) (location12 ground))))
(move agent1 ((stairs location13 (staircase1) location11)))
```
The witness is the clause of the pair's traversal fact that the move uses, staircases
and edges included; NIL means an empty clause. Plain MOVE is accepted. Actions
with multiple outcomes need their printed phrase to select the outcome, e.g.
`(jam-target > agent1 jams gate5 with jammer1 at location8 on ground)`.
Validation accepts mixed plain and timestamped action lists.

Example (intersect, 2026-11-10).  Every route to the goal had been ruled out by reading,
replay, bounded search and a geometry sweep.  The impossibility rested on "blue reaches
receiver3 only up the x = 15 line", read from "transmitter1 is seen only from location1",
which was true only of the listed locations.  The sweep (R7) had covered the red side in the
central room alone.  The lower room's west cell, recorded in the problem analysis but given
no location, lets a connector see transmitter1, receiver1 and, through window4, a west-room
spot that sees receiver3; with blue routed there the plan was written by hand and validated
on its first complete replay.  A fresh ledger (R5) found it by asking, for each "only"
premise, which areas had never been swept.

#### Constructing hand-written action sequences

Before handing D a replay, A reads each action's current effect template in
`tech/` and fills every non-string slot, including bound locations and selected
placement outcomes. Replay arguments follow `action.effect-variables`, **not**
the `define-action` parameter list. Write the exact printed phrase with its
`>` and connective words. A pickup, for example, needs the agent's location:
`(pickup-jammer > agent1 picks up jammer1 at location1)`, not
`(pickup-jammer agent1 jammer1)`. Replay still accepts a plain form, MOVE's
included, but a record does not use one.

##### Action phrases

Every action recorded in `Actions.lisp` (and so in `Validation.txt`) is written as its
printed phrase: the action name, `>`, then the action's effect template with each slot
filled, so that it reads like a sentence with its prepositions (told, D, 2026-12-18).
A MOVE reads `(move > agent1 moves via ((walk location2 (gate12) location4)))`. For a
path a search returned, or any plain form, take the phrase from
`(format-action-for-display <form>)`, read it back with `*package*` bound to `:ww`,
and write it in lower case. That function gives the phrase but is not a syntax check:
the preflight below still applies to every form. Example (escort-mission, 2026-12-18):
problem 1's 130 actions and problem 2's 45, converted this way, replayed with the same
results as their plain forms.

Every prepared replay script must first preflight **all** its forms against
the staged `*actions*`: find the action by `action.name`, parse its arguments
with `strip-display-connectives`, and require the resulting count to equal
`(length (action.effect-variables action))`. Unknown actions, malformed phrases
and missing values must stop before any replay. Do not use
`format-action-for-display` as a syntax check: it preserves malformed forms
instead of rejecting them. Preflight checks format only; replay still checks
applicability, outcomes and the requested endpoint.

On failure, record the first failure, correct the source sequence and preflight
every form again before retrying from the stated start. A malformed action is
not a planning refutation. Added after phobia-topo SG1 failed at action 2
because a pickup omitted its location.

For MOVE, do not reverse an outward route by copying its barrier lists.
Directed return segments may carry different lists, including NIL. When a
segment is uncertain or rejected, query `mobility-provider-segments` with the
replay's preserved pre-failure state, agent and segment source; use the exact
returned segment. Region-quotient rows alone do not specify every location arc.

### Optional tools, on D's request

Load diagnostics with `(load (merge-pathnames <file> (asdf:system-source-directory :wouldwork)))`.
Their contracts are in `doc/talos-diagnostics.md`.

- **Probe battery:** load `tech/constraint-probe-battery.lisp` after the profile.
  `(report-probe-battery-list)` lists without searching. At threads 16,
  `(run-probe-battery <max-depth> <results-path> [probes])`
  runs with depth as its only bound. Optional probes are
  `(d-probes '((<subject> <goal> "<provenance>") ...))`, alone or appended to
  `(probe-battery-probes)`. `(report-probe-battery <results-path>)` reports results.
- **From here (FH):** `(report-from-here <checkpoint>)` reports the state and
  one-step opportunities. For all applicable actions load
  `tech/constraint-state-probe.lisp` and use `(report-applicable-actions <action-prefix>)` after fresh staging.
- **Role obligations (RO) / cycle-plan check:** `(report-role-obligations <scenario>)`
  and `(report-cycle-plan-check <plan>)` use explicit data (`talos-diagnostics.md`, RO and CP).
  PASS is not a plan witness; CONDITIONAL names a premise to settle with D.
  A stage's `:reservations` state each body's jobs over a phase range, e.g.
  `(:body <b> :role (:jam <target>) :from "<id>" :through "<id>" :purpose "<text>")`;
  roles are `:weight`, `:jam`, `:place`, `:hold`, `:mount`, `:support` (CP, reservations).
  B5 then reports shared and conflicting jobs, capacity, the eligible pool and
  releases; a shortage refutes only that allocation. Nothing is reserved unless stated.
- **Ledger:** removed 2026-10-02 (`tech/constraint-ledger.lisp` and its schema,
  `Status-Algebra-and-Record-Schema.md`; both in git history). The Briefing's subgoal
  log covers its role. If a problem's premises and retractions outgrow the log,
  record the need in `doc/open-issues.txt` and the problem's Handoff; agree with D
  whether to restore and adapt the ledger.
- **Supplied relay views:** `(report-relay-view-scenario <scenario>)` tests explicit
  complete-state scenarios (RC, supplied relay views). Optional scenarios also go to
  REPORT-RELAY-CHAIN-TABLE, REPORT-NECESSITY-HINTS and profile report/write calls.
  Never combine hops from different scenarios; CLEAR proves no stable/reachable setup.
- **Supplied crossings:** `(report-beam-crossing-scenario (list :state <state> :provenance "<text>"))`
  evaluates one settled state, such as a replayed prefix's
  `(action-sequence-validation-final-state (validate-action-sequence *start-state* <actions>))`,
  with the engine's queries: gates read, active crossings, and each live beam's crossings labelled ACTIVE,
  REACHED/INACTIVE, BEYOND CUT, BEYOND CLOSED, BEYOND WALL or BEYOND BODY (BX). An unsettled or
  incomplete input is UNRESOLVED. It proves no reachability or composition.
- **Supplied relay lighting:** `(report-relay-lighting-scenario (list :state <state> :provenance "<text>"))`,
  optionally `:view :recording` (open cycle only) and `:chains <chains> :phase <phase>` for supplied-view
  verdicts, replays one settled state's lighting by propagation layer: each relay LIT, CONFLICT,
  SAME-SIDE CONNECTOR ALREADY LIT HERE (a clash), UNREACHED or ABSENT; each stored link's sightline, cut and outcome
  (DELIVERED, IGNORED later, SOURCE DARK, NOT CLEAR); outgoing/incoming capacity; receivers,
  with engine agreement checked (RL). For that state only.
- **Supplied equipment:** `(report-equipment-scenario (list :state <state> :provenance "<text>"))`,
  optionally `:before <state> :before-provenance "<text>"`, reads one settled state's fans (MOUNTED,
  HELD, RESTING; STEPPABLE), mounts (EFFECTIVE STREAM, TURNING NO FAN, FAN MOUNTED STOPPED, VACANT
  STOPPED), boarding, mounting and removal verdicts with their failing conditions, and lifted
  occupants with what would drop them; with `:before`, what changed between the two states.
  Engine agreement is checked (EQ). For that state or pair only.
- **Supplied service transition:** `(report-service-transition (list :before <state> :before-provenance "<text>"
  :state <state> :provenance "<text>"))`, optionally `:agent`, `:transit`/`:return` (locations) and
  `:final` (propositions), compares two settled states: each passage service KEPT, KEPT BY
  ALTERNATIVE (OVERRIDE when only jams remain), LOST or GAINED; supplies withdrawn or added and
  the devices they drive; arcs, mobility and retrieval lost or gained; requirements MET or NOT MET
  (SW). It says nothing about which action caused a change or about ordering.
- **Supplied stability:** load `tech/constraint-arrangement.lisp`; call
  `(report-relay-arrangement <scenario>)` or `(check-relay-arrangement <scenario>)`.
  RA requires a complete configuration, phase, provenance, view,
  receiver and chain, with primitive controls and no forced gate premises.
  Private-copy propagation and a second-pass fixed point distinguish working,
  failed, invalid/inconsistent and unresolved arrangements. Preserve plate-edge
  and recorder memory. Stability proves neither reachability nor survival through
  later moves, tray release or recorder boundaries; those require separate checks.
- **Supplied boundary or support change (BT):** load `tech/constraint-arrangement.lisp` and
  `tech/constraint-boundary.lisp`; call `(report-boundary-transition (list :state <state>
  :provenance "<text>" :event <event>))`, where the event is `(:stop <ghost agent>)`,
  `(:cancel <live agent>)` or `(:action <action form>)` for one action that changes a support
  (ON, a held tray, a fan mount) or the recorder session. Optional `:agents` and `:obligations`,
  each `(:fact <prop>)`, `(:body <b> :role <CP reservation role>)` or `(:reach (<agent> <location>))` with
  `:phase :until-event`, `:across` or `:after` and a `:purpose`. Prerequisites are itemized
  apart from effects; a STOP or CANCEL whose prerequisites fail is still closed by the engine's
  own closure as HYPOTHETICAL. Reports supports and chains (RETAINED, CHANGED, REMOVED), plates
  by occupant layer, pairings and receivers in both views, devices, each agent's route
  conditions in its own view, and obligations EXPENDED, SURVIVES, LOST, MET or NOT MET
  (BT). For that state and event only; not reachability or a plan.

### Engine facts: beams, relays and connectors

A grounded agent cannot place onto a held tray (top 3/2, placement reach 1);
use a raised location. SELECT-TERMINI chooses termini while the connector is held,
by structural sight from the agent's own top where it stands (gates and bodies ignored,
walls block, but an agent on a box sees over a low one); selections accumulate across
viewpoints, and a selection survives later moves, including one-way drops. PUT-CONNECTOR
sets the connector down and pairs every selection; without selections it pairs nothing. Generated termini are reversed
(e.g. repeater then receiver): hand-written termini must follow reverse declaration
order (connectors, receivers, transmitters, each descending), since the validator
compares them strictly. HOLDING is bijective, printed HOLDING1/HOLDING2.
No state may hold two active connectors at one location: such a state is discarded,
whatever action caused it (an inactive connector may sit beside an active one).
PICKUP-CONNECTOR clears that connector's pairings, beams and
any selection naming it: the only undo at the agent's own location.
Beam crossings: two live beams that cross cut each other; a beam cut nearer its
source never reaches later crossings, so an earlier sacrificial crossing shields
them. A crossing on the source side of a closed gate still acts; a beam stops at a
wall (edge, boundary) it cannot clear, or at an agent or connector standing in its
path, and cuts nothing beyond it. A transmitter
pairing is live for cutting even while its connector is unlit. Relay lighting
is breadth-first: a relay keeps the hue that reaches it first and ignores later
ones (two hues in the same step leave it unlit), so one relay can pass a relayed
hue while its direct feed is cut and its own hue once the feed is restored.
Pairings persist while their beam is blocked or cut; only pickup clears them (the
retaining pickup keeps them, but a held connector carries no beam). Capacity
(`*max-connector-pairings*`) counts a connector's pairings and pending selections in both
directions, retained links included, and binds a connector terminus too. A connector
reached at a location where a connector of its own recorder layer is already lit is a
clash, and the state is discarded; live and ghost connectors at one location light
independently. A receiver needs a relay of its hue whose own pairing names it.

## Supporting files

`doc/talos-diagnostics.md` describes the Talos diagnostics, and `doc/open-issues.txt`
records schema gaps and development needs. Problem records are in
`doc/problems/<problem-name>/`. Older `Analysis.txt` files retain their recorded status; they
are not required coordination records.

The diagnostics' development history (task records T6-T46, the crelay-topo experiment
register, plans and evidence) is in git history only. Old paths in verbatim quotations and
dated entries are kept as written; map them as follows:
`doc/constraint-led-solving/Extractor-Specifications.md` to `doc/talos-diagnostics.md`;
`doc/constraint-led-solving/Schema-Gaps.txt` to `doc/open-issues.txt`;
`doc/constraint-method/` and `doc/constraint-led-solving/` (both retired);
`doc/constraint-led-solving/problems/` to `doc/problems/`; `Problem-Solving-Guide.md` to
`doc/solving-advisor.md`.
These mappings restore no deleted file.
