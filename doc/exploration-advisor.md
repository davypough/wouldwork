# Exploration Advisor

Status: revised 2026-12-31 during attic-twins, from separate trials to subgoals and moves; 2026-12-28 after garden-paradox, and
2026-12-24 after both halves of corner-topo (its first test on connectors and beams); before that 2026-12-23, after
cloud-bouncer's two boxes (its first test) and sigil2.  First drafted 2026-12-23 from cloud-bouncer, sigil1.  To be revised after
each test.

The exploration advisor helps D solve a Talos puzzle by playing it.  **Its product is the next subgoal and the move that reaches
it, not a complete plan.**  D and A go on together from one position to the next, revising their understanding from what
happened.  When they are stuck they can go back to the start, so a move need not be undoable (D, 2026-12-30).  It uses neither the
Wouldwork engine nor `tech/`.  The game decides.


## 1. Roles

- **D** supplies knowledge of the game, timing and intuition, and plays.
- **A** (Claude) supplies the record, arithmetic, geometry and systematic questioning, and proposes.
- A observes the game by the method in `doc/simulation/operations.md`, when D wants it.  A does not play.


## 2. Terms

- **Goal:** what finishes the puzzle.
- **Subgoal:** a condition on the way to the goal.  Some are *achieved once* and stay done; others must be *held* by an object that
  keeps doing its job (`doc/talos-knowledge.md`, T27).
- **Next subgoal:** the first link, going back from the goal, that we can reach from where things stand (Section 4).
- **Obstacle:** what keeps us from a subgoal: a closed gate, a dark receiver, an object out of reach.
- **Opportunity:** something the level, or a recent gain, makes possible.
- **Belief:** something we take as true, marked *seen*, *told* (D), *file* (level file) or *inferred* (A).
- **Option:** a way to reach the next subgoal.  Two options differ only if they leave us in different situations.
- **Move:** the option chosen, as numbered actions.
- **Trial:** a move made to settle a question, not to gain ground: the shortest piece of play that settles one question, usually three to
  eight actions, whose result we can see.
- **Route:** a chain of steps from where we are to the goal, some of them not yet known to work.
- **Gain:** something we can now do, or hold, that we could not before.
- **Jumps:** a *jump in place* goes straight up and down; a *horizontal jump* covers distance; a *vertical jump* lands
  on a higher or lower level.  Always say which.


## 3. Before starting

This advisor follows the diagram advisor directly, once the level is mapped.  The problem advisor is needed only when the
engine is to search (D, 2026-12-30).  If it has already agreed the description or settled the limits, use its results.

A reads:
1. this file;
2. the problem's record in `doc/problems/<problem-name>/`: `Handoff.md`, `Briefing.md`, and `exploration-record.md` if there is one;
3. `doc/talos-knowledge.md`, as its Section 1 says: the indexes, T27 on working backward and forward, then only what this level's
   objects need.

A then agrees the description with D and opens `exploration-record.md` if there is none (Section 8).

### Agree the description

A states briefly, in the puzzle's own terms:
- the goal, and the order when there is more than one;
- the start: where the agents and the objects are, and what is open, closed, lit or running;
- the rules that matter here, each with its mark, and any that is still uncertain;
- where things stand, and the first obstacle.

D corrects it.  Reuse the facts in the Briefing, and ask only about what it leaves open.  Before asking D about anything that can be
seen or read, look first (`doc/problem-advisor.md`, *Look before asking*).  Do not call the description agreed while an unclear point
could change what is tried.

### Settle the limits that matter

The limits are how high and how far the agent jumps and reaches, how fast it moves, and the heights and delays particular to the
level.  They need not all be settled before play begins: some never matter in a level, and others are easily settled while playing (D,
2026-12-30).  Settle a limit when a move under discussion depends on it, and before that move is made (in cloud-bouncer, guessed limits
caused several wrong turns).  So the table grows with the exploration, and only the parts below that the move needs are done.

1. **Start from the known limits.**  Print `Limits` from `doc/talos-object-rules.md`.  They belong to the player character, so they
   should be the same in every puzzle.
2. **Check them against the game.**  When D has the puzzle open, read the settings again from the console with read-only commands, as
   that section describes, and compare.  A difference is a finding: record it, and ask D before changing the general table.  Without
   the game open, mark the table *not checked in this level*.
3. **Add the level's own limits.**  The height of every floor, top, parapet and edge; the height at which each stream holds an agent
   and a box; each receiver's charging delay; anything that carries or launches: whichever of these the move needs.  Mark each *file*,
   *seen* (with its readout), *told* or *calculated*.  A height that decides a climb, a reach or a beam needs a readout, not an estimate.
4. **Cover every kind of object the move uses.**  Check each kind against the *Objects* part of `Limits`.  When a kind has no entry,
   or only an engine default or *not known* where this level needs a number, ask D for an update of the table.  Name the object, the
   quantities needed and why, and how to get each: a console reading (A, with D's permission to use the screen), or a short test in the
   game (D).  Record what is found in `Limits`, with D's approval, since it holds for later
   puzzles too.
5. **Compare the move with the limits.**  List each rise, gap and reach in it that lies near a limit: within 0.3 m for a
   height, 1 m for a distance.  These are the places where an error would matter.
6. **Measure only what is close.**  For each item on that list whose limit or height is uncertain, propose one short test in the game,
   chosen so that either result decides the matter.  Leave other uncertain limits marked as uncertain.

Record the table under *Limits* in the problem's `Briefing.md`.  A limit that holds for every puzzle goes into
`doc/talos-object-rules.md`, with D's approval.


## 4. The cycle

Agreed with D, 2026-12-30.  Repeat until the goal is reached.

**1. Work backward from the goal to the next subgoal.**
- Ask what blocks the goal.  Usually an agent has to get into some area.
- Ask what removes that block, then what blocks that, one link at a time, leaving none out.
- Stop at the first link that can be done from where things stand.  That is the next subgoal, usually "get this agent into the next area".
- Name an object only where a link needs it: "connector4 in agent2's hands" means nothing to D until lighting receiver1 is on the table.
- On the way, ask of each subgoal whether it is achieved once or must be held.  For those held at the same time, count the objects, and
  note what must not be used up early.  Ask what the agent can still change from the last place it must stand, and what may stop holding
  once it has passed: what held it is then free for another job.

**2. List the options for that subgoal only.**  Two spots for the same connector with the same result are one option; the spot is a
detail of the move.  Include leaving an object as it is (E9), and going back to the start when that opens a different way.  When there is
only one option, say so.

**3. Recommend one,** with the reason (Section 5), and check it before showing it (Section 6).

**4. D approves,** or discusses the subgoal or the options.  When the move rests on something uncertain that D may know, ask that first.
An answer from D counts as a result, marked *told*, and saves playing.

**5. D plays it** and says what happened.

**6. Record** the result at once: the new position, the fact learned, what it does not cover, and which belief it changed.  Write the
result no wider than the answer.  Before dropping a route, name exactly what the answer rules out.  When a move fails, ask how it failed
before proposing the next.  Then ask at once whether the fact could matter in another puzzle (Section 10).

**7. Start again from step 1,** from the new position.  Do not go on to the next link of an old chain without going through it again.

### Going forward instead

When the backward chain falters, try something promising in the forward direction (D, 2026-12-30).  It falters when it leads to a circle,
when no link can be reached from where things stand, or when nobody can say what would remove a block (`doc/talos-knowledge.md`, T27).
Say that you are switching, and why.  Then look from two sides:
- *What is possible:* go through each object, place and ability, alone and in pairs, and each recent gain.  What
  does it make possible?  What has not been used, and why might the designer have put it there?  Take each thing an
  agent can do (walk, jump in place, jump horizontally or vertically, hover, cut a beam) and ask what it does for the
  *other* agent: one that stands on its tray, or waits nearby.  Ask the same of each danger: what could it do to another
  danger?  For each patrol path, ask why the designer ended it where it does.
- *What we believe:* list what the promising routes depend on, the unstated beliefs included.  Which one is least certain?  A trial of
  it may be the most useful move.

The options are then the promising things to try, each with what it might open up.  After any gain, go back to working backward.


## 5. Choosing

The next subgoal comes from Section 4.  Between options for it, and between trials, in this order:
1. **While a route works on paper, test its least certain step next.**  Fallbacks wait until that route fails.  In a chain of moves this
   means: prefer the option that shows early whether the uncertain step works.
2. **Test an untested belief before building on it.**  When a trial rests on a number nobody has measured, ask about
   that number first.
3. **After each gain, go back over the old obstacles.**  One of them may now give way.
4. **When the final arrangement can be set up without solving the way in, test it alone first.**
5. **Prefer what keeps more possible afterwards:** objects within reach, ways open.
6. Otherwise prefer what is cheap, can be undone, and teaches something whichever way it turns out.

Drop an idea when the belief it rests on fails, and say so.  First check that the trial tested the very move the idea
needs; if not, the idea stays open.  When every remaining step of a route has been told or seen, or follows from a rule
for its object, propose the whole route as one trial.  First name the source of each step; a step without one gets its
own trial.

**One trial, one question** (D, 2026-12-28).  Never join two open questions in one trial, not even to save a recording.  Start from the
question and ask what is the least that shows the answer; do not cut a trial out of the route.  What only a later step needs, such as a
connector's targets, a moment to be hit, or the side on which a mine ends up, stays out until that step is the question.


## 6. Checking a move

A goes through this list before showing a move or a trial.  "Trial" below means either.
- **Each action against the rules for its object.**  An action no rule covers is a belief.  Say so, and ask.  Do not propose
  a trial that a *told* rule already answers.
- **Heights, distances and times,** by calculation from the record and the table of limits (gravity in the game is
  30 m/s2), with the margin compared to the measuring error.  A
  measured speed, reach or height holds only for the way it was measured: standing or running, with a direction pressed
  or not.  Name the difference when the trial uses it another way.
- **The path:** what stands in the way of a run or a jump, with 0.4 m for the agent's radius.
- **The path of a beam or a sightline:** check it through the wall's full thickness, at both faces.  A steep line can
  enter beside a window and leave beside a gate.  A line that rests on the level file and clears a wall end by less
  than about 0.3 m gets a look from the spot first, as its own trial.
- **Live beams on the agent's way:** list those it must cross on foot, and what goes dark while it does.  A jam is not
  blocked by an agent or an object.  Check the ghost's body too, at each pause: it stands there as long as the playback holds.
- **A signal to act on** ("resume when the mine turns") must be visible from the place where the agent waits for it.
- **What is left behind:** a connector the agent can no longer reach keeps sending its beam.  Check that this beam does not cross one
  that a later subgoal needs (attic-twins, by calculation: connector2 left red behind gate2 would stop all blue to the west corridor).
- **The way back:** when a step closes it, look for an order that keeps it open before accepting a detour.
- **Time,** when something lasts only a few seconds.
- **The actions against *What must hold*** (Section 7).  Each row is true already or is made true by a numbered action, and is still true when
  the decisive action needs it.  No object stands in two rows that need it at two places.  An action that serves no row, and does not make
  another action possible, comes out.
- **The recording:** who does each action, agent1 or the ghost; where the pause points are; what is live and what is
  a ghost; the agent empty-handed at the recorder at the start and the end.  Where a real object and its ghost copy hold two things
  at once, say why each has the job it has (`doc/talos-knowledge.md`, T28).
- **Each step complete in itself.**  Every time a connector is set down, name its pairings, also when it returns to an earlier
  place; every time a jammer is set down, name its target.  Every object always has a location (D, 2026-12-28): what
  is set down or picked up, the agent, and also what moves by itself, such as a mine where it is stopped or destroyed.  When no
  location fits, add one to the diagram; but first check the ones there.  A location is a region about 1.2 m across, not a
  point, so do not reject one for a few tenths of a metre.  Say which gates open or close.
- **The whole route once more, object by object.**  Before showing it, follow each object from its start through every step,
  with its location, pairings or target, and what the agent's walk cuts on the way.  A mistake D finds here is one that A
  should have found.
- **The pause is written out.**  An empty recording is start, pause, stop, never "start and stop": playback runs to the pause
  and holds there, and the ghost's copies last only until it is resumed or ended.
- **The shortest recording:** begin with start, pause, stop, and add only what the ghost itself must do.  For each
  recorded step, ask whether the agent could do it during a pause instead.  If so, take it out of the recording
  (`doc/talos-knowledge.md`, T19).  The recording is the phase that D finds hard to reproduce, so more cycles with shorter
  recordings are better than fewer cycles with longer ones (D, 2026-12-28).
- **Say why the recording cannot be shorter.**  Under each recording write, for every recorded action, why the ghost must do it.  What has
  no reason goes before the recording or into playback (D, 2026-12-28).  But add a phase before the recording only when it takes an action
  out of the recording; a few metres less to walk are not worth it (D, 2026-12-28).
- **No extraneous actions.**  In every proposed trial, go through the actions one by one, in all phases, and ask what would go wrong for
  this trial's question without this one.  Ask the same of every target, pause, waiting time and place to stand.  If nothing would go
  wrong, take it out (D, 2026-12-28).  A pause is needed only when the agent has something to do while it holds, not to watch.
- **No race with the ghost.**  When the agent must be in place before the ghost acts, put a pause before that act, right after the start if
  need be.  A pause costs no recorded action (D, 2026-12-28).
- **One action doing two jobs.**  Say whether it could be split in two if it fails.
- **The problem as it stands now,** not as it was at the start.


## 7. Form of a move

Every turn follows this outline (D, 2026-12-31):

    Where we are         the position, in a few lines
    Next subgoal         and the chain from the goal down to it, as a short table: what we want, what blocks it, what removes the block
    Relevant discussion  what bears on the choice: findings, risks, what D raised
    Options              only for that subgoal, with the recommended one and the reason
    Steps                numbered actions for the recommended option, each with its place and expected result
    Followup             what comes after, also if a step fails; then one question: whether D agrees

### Form of a trial

When a question has to be settled before a move can be chosen, propose a trial instead.  The rules on places, numbers and single actions
hold for moves too.

Keep it short, in the puzzle's own terms, with places named as in the record.  In discussion, name a place by its location
alone: "set connector1 at location8", not its coordinates (D, 2026-12-28).  Give coordinates only where no location exists or
the exact point matters.  The record's files give name and point, since a rebuild can renumber the locations.

    Trial n: <a short name>
    Purpose          the question it answers, and why it matters now
    Relevant issues  a summary of what the actions below set out to discover; the final question in other words
    What must hold   the decisive action, and a table of what must be true for it and what makes each item true
    What you do      numbered actions; agent1's and the ghost's kept apart
    Each result      what we learn, and what it leads to
    Least certain    the step most likely to fail
    One question     answerable by yes or no

**What must hold** (D, 2026-12-28) shows the reason for the actions before the actions themselves.  A works it out first, and the order of
the actions follows from it.
- *The decisive action* is the one whose result answers the trial's question.  With several recorder cycles, each cycle has its own
  decisive action and its own table, placed above that cycle's steps.
- *The table* has one row for each thing that must be true at that moment, also what must stay closed, dark or stopped.  Beside it
  stands what makes it true, with its location: a real object, a ghost object, agent1 or the ghost itself, or a lasting change.  Real
  and ghost are always said.  An example is in `doc/talos-knowledge.md`, T26, with the method for planning a cycle.
- Keep it short.  When only one thing must be true, a sentence takes the place of the table.

When the level has a recorder, group the steps by recorder cycle, and number them through from the first cycle to the last.
**One number, one action** (D, 2026-12-28).  Each number holds:
- the location where the action is done, always, also for waiting, watching, starting and stopping the recorder, and resuming;
- the single action, with its pairings or target.  Picking up at one place and setting down at another are two actions.  A pause has no
  number of its own: it is written with the action it comes before or after;
- the expected result, also when it is "nothing changes yet".
Within a cycle, set the three phases apart, *before recording*, *recording* and *playback*, so that D sees at once how much must be recorded.

After D's answer, begin the reply with what was learned and how it changes the other trials.


## 8. The record

`exploration-record.md` in the problem's directory holds:
- the goal, the places, and the objects with their wiring;
- known behavior, as numbered facts, each with its mark and date;
- what is not known;
- where things stand, and the chain from the goal to the next subgoal;
- the moves: the subgoal, the option chosen, the result, and the options set aside;
- the trials: the question, whether played or told, the result, and what it did not cover;
- the solution as played, step by step.

A keeps it current during the session.  At the end A updates `Handoff.md`, and puts the result in `Briefing.md` with
a pointer to this record.


## 9. When stuck

Stuck means that neither the backward chain nor going forward (Section 4) gives a move worth making, or that three moves or trials in a
row have brought no gain.  Trials answered without playing count.  Then, in order:
1. Go back over the routes and options dropped or set aside, also those that mean starting again, and check what each answer really ruled out.
2. Read the reasoning errors in `doc/talos-knowledge.md`, Section 6.
3. List every belief the dead end rests on, weakest first, and test the weakest.  A solution exists, so one of them
   is wrong.
4. Name every object, place and ability not used yet.
5. Ask D for an idea, or ask the diagram advisor for a measurement.
6. Ask whether the difficulty is one of **combinations**: the rules are known, but there are too many arrangements or
   orders to try by hand.  Only then propose the engine route, for that part alone.  D decides.


## 10. Learning

Whenever something new is learned, A asks at once, without being told, whether it could apply to other puzzles or be
stated more generally.  If so, A adds it to the right file in the same turn and tells D, who corrects it (D, 2026-12-28;
`doc/talos-knowledge.md`, Section 7).  At the end of a session A looks once more for anything missed.
- A fact about this level stays in its record.
- How a kind of object behaves goes in `doc/talos-object-rules.md`.
- A technique, general rule or reasoning error goes in `doc/talos-knowledge.md`, by its Section 7, and only if it could
  change what we try in another puzzle.
- A better way of choosing or checking trials goes in this file, with the case that showed it.

New game facts do not go into `tech/`, which is frozen (`doc/talos-object-rules.md`, *Freezing tech/*).


## 11. Measuring the advisor

While `tech/` is frozen, each puzzle also answers whether this advisor can take the place of the engine route.  At the
end A adds to the problem's record:

| | |
|---|---|
| Goal reached | yes or no |
| Questions D answered without playing | number |
| Moves and trials played | number of each, and how many failed |
| Key ideas | each one, and whether D or A had it |
| Errors by A | each one, and the check that should have caught it |
| Knowledge used | entries from other puzzles that led to a good trial |
| Stuck | where, and whether a search would have helped |


## 12. Where these rules came from

From cloud-bouncer, sigil1, 2026-12-23.  Seven trials: three answered by D without playing, three set aside, one played,
which reached sigil1.
- *Start again from step 1:* after trial 2, A went on to a fallback from the old list, and D objected.
- *Least certain step next:* that led straight from trial 2 to the winning stack.
- *Each action against the rules:* A had agent1 load a tray lying on the ground, which the game does not allow.
- *One action doing two jobs:* A had one leap both cut the beam and reach terrace2.  D needed two jumps.
- *The path:* the first line for trial 1 clipped a pedestal's corner.

From the first test, cloud-bouncer's two boxes, 2026-12-23 (`doc/problems/cloud-bouncer/box-test-record.md`).  Five
trials, all answered by D without playing; both boxes fetched, with one hint from D.
- *What an ability does for the other agent:* A knew the jump in place and the ghost's tray, but never put them
  together.  D's hint did: the ghost jumps in place and raises the agent on its tray.
- *No wider than the answer:* told that the agent cannot pick up during its own jump, A wrote that it must be standing
  high enough, and wrongly dropped the idea that later fetched box1.
- *The unmeasured number first:* trial 3 rested on a guessed jump speed, and A asked about something else.
- *Naming the jump:* D asked for the three kinds to be kept apart.
- *Trials answered without playing count:* trials 1 to 3 brought no gain, but A did not go to Section 9.

From cloud-bouncer, sigil2, 2026-12-23 (`doc/problems/cloud-bouncer/exploration-record-sigil2.md`).  Fourteen trials;
sigil2 collected in the game, with no solution known beforehand.
- *Relevant issues*, in the form of a trial: D asked for it, to say what is to be discovered before the actions.
- *The way it was measured:* A took running jumps to be as short as jumps made without a run.
- *The very move the idea needs:* trial 11 tested a jump straight up from a moving tray, where the route needed a
  running jump, and A dropped the route.
- *How it failed:* A took trial 10's "no" without learning whether the jump missed in height or in aim.
- *Dropped routes first, when stuck:* the way out was the route A had just dropped.

From corner-topo, 2026-12-24 (`doc/problems/corner-topo/exploration-test-record.md`).  Four trials, all answered by D; the
goal reached without a hint.  The final arrangement was that of the known plan.
- *What the agent can still change:* this gave the main idea, a red path to receiver1 that agent1 can switch off from
  inside the SW room.
- *Both faces of the wall:* trial 2 failed because A checked a steep beam only at the middle of the wall.
- *The source of each step:* trial 2 was offered as a whole route, though one of its beams was neither told nor seen.
- *Live beams on the way:* trial 1 did not say that agent1 must cross a red beam to reach gate1.
- *The final arrangement first:* trial 3 lit both receivers from the SE room, and left only the way in to solve.
- *The way back:* A's route closed gate1 behind agent1 and needed ladder1.  The known plan keeps the gate open.

From corner-topo's second half, 2026-12-24 (`doc/problems/corner-topo/exploration-record.md`).  Four trials, no hints;
sigil collected in the game.
- *What may stop holding:* gate2 could close behind agent1, so the connector that held it open could change color and
  help to open gate3.  This was the main idea.
- *A look from the spot first:* trial 1 built four steps on a sightline with 0.15 m of margin by calculation.  It was not
  there, nor was one with 0.27 m in trial 2.  The places used at the end had 0.6 m or more, and all worked.

From guillotine, 2026-12-26 (`doc/problems/guillotine/exploration-record.md`).  Nine trials; sigil1 collected in the game.
- *The shortest recording:* A had the ghost walk to the tower and jam gun1 in cycle 1.  D pointed out that an empty
  recording was enough: the ghost's jammer holds gate3 while the agent turns the real one on gun1.

From garden-paradox, 2026-12-28 (`doc/problems/garden-paradox/exploration-record.md`).  Nine trials, two of them answered without
playing; sigil1 collected in the game.  The last four trials, each cut down to one question, all worked.
- *What a danger does to another danger:* A saw a circle of needs behind gun1 and looked for a way past it.  D's hint was that
  mine1 destroys the gun; its patrol path ends right in front of it.
- *A told rule already answers:* trial 1 tried to outrun a gun, against D's rule that a gun leaves no gap.
- *The pause is written out:* A wrote "start and stop the recorder" in trial 2, and D asked about it.
- *Each step complete in itself:* trial 2 put connector1 back at location8 without its pairings, and jammer1 "just in front of gate5"
  and the frozen mine2 without a location.  D had to ask each time.
- *First check the ones there:* A then added a location in front of gate5, though location1 did the job.
- *Places by location, and general lessons at once:* D asked for both.
- *One number, one action:* trial 5's six steps held some fifteen actions, several without a location or a result.
- *The ghost's body at a pause, a signal in sight:* trial 5 left the ghost beside its connector, in the beam to it, and gave a signal that a
  wall hid.  A found both on a review before play.
- *Say why the recording cannot be shorter:* D asked whether it was as short as agreed.  A then fetched connector1 before it,
  which took no action out of the recording, and D called it an extraneous complication.
- *No race with the ghost:* the agent had to reach transmitter1's beam ahead of the ghost.  D asked for a pause at the start.
- *One trial, one question:* trial 5 was the first sixteen steps of the route and asked two things.  For the first alone, whether a ghost's
  connector turns a mine back, ten steps do, with no target for that connector and no moment to hit.  D asked for it.
- *Ask the same of every pause:* those ten steps still held a needless pause.  A had justified it by "while the agent watches", but the
  mine showed the answer on its first pass, and no action followed.
- *What must hold*, in the form of a trial: D found it unintuitive how the ghost and agent1 worked together.  The trials gave only the
  sequence of actions, not what each object was holding, and in cycles 2 and 3 the ghost did not act at all.
- *Backward for what to aim for, forward for what is possible:* A's first route used gun1 up on mine1, and going back from the goal then
  showed that gun1 was needed for mine2.  But backward alone had stopped at the circle behind gun1.  D and A worked out from this when to
  use each direction (2026-12-29).
- *Why each has the job it has:* D asked for a reliable way to tell whether gate5 or gate6 is the ghost's.

From attic-twins, 2026-12-31 (`doc/problems/attic-twins/exploration-record.md`).  Eleven moves, one of which failed; sigil1 and star1 both
collected in the game.  The first puzzle solved by subgoals and moves, and without candidate locations.
- *Subgoals and moves in place of separate trials:* D asked for them, so that the puzzle is solved together and the strategy is clear.
- *One link at a time, none left out:* A named "connector4 in agent2's hands" as the next subgoal.  D found it unmotivated: the next
  subgoal was agent2 past gate4, on the way to agent1 past gate1.
- *Options that differ:* A offered two spots for the same connector as two options.
- *Going forward when backward falters:* D's addition when agreeing to the process.
- *A small margin is uncertain, not impossible:* a beam with 0.24 m by calculation worked, while one with 0.2 to 0.3 m was blocked, as two
  had been in corner-topo.  Both were worth trying because a miss cost nothing.
- *Two tight beams at one spot:* when one connector cannot clear both its source and its target, let another connector feed it, so that it
  only has to clear the target.  This opened gate3.
- *What can still be done here, before a one-way passage:* from the bay above ladder2 agent1 opened both gates that agent2 needed for
  star1.  The first plan was to go down for sigil1 first, which would have cost the whole way round again.
- *What is left behind,* the other way round: A had agent1 carry connector2 past gate2, and it had to be brought back.  Before carrying an
  object on, ask whether the next subgoals need it here.
