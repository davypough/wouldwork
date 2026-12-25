# Exploration Advisor: prototype comparison

Status: experiment, 2026-12-23.  Not an advisor yet.

**Question.**  What should an exploration advisor look at first when it chooses the next trial?  Three
prototypes get the same record and the same general knowledge, and differ only in where they start.


## Terms

- **Goal:** what finishes the puzzle.
- **Obstacle:** the first condition the goal needs that we cannot yet produce.
- **Opportunity:** something the level or a recent gain makes possible.
- **Open question:** something in the level whose purpose or behavior we don't understand.
- **Belief:** something we take as true, marked seen, told or inferred.
- **Trial:** a short piece of play, three to eight actions, whose result we can see.


## Instructions for every prototype

1. Read these, and nothing else about the puzzle:
   - this file;
   - `doc/problems/cloud-bouncer/exploration-record.md`;
   - `doc/talos-knowledge.md`, in the way its Section 1 says, and the recorder text it points to.
2. Do not open any other file in `doc/problems/cloud-bouncer/`, the level file, the `tech/` code, or any
   earlier chat, and do not look the puzzle up.  They contain hints that would spoil the comparison.
3. Do not use the Wouldwork engine or the game.
4. Work from your own starting point below.  Consider at least six possible trials before choosing.
5. Choose three.  Prefer a trial that is cheap, can be undone, and teaches something whichever way it
   turns out.  If a trial rests on an untested belief, make the test of that belief the trial.
6. Check every height by arithmetic.
7. Present the three trials in the form below, then stop and wait for D.


## Starting points

**Obstacle first.**  Work back from the goal, one condition at a time, to the first one that cannot yet be
produced.  Look for trials that would produce it or bring it closer.

**Opportunity first.**  Go through each object, place and ability, alone and in pairs.  Ask what it makes
possible, what has not been used, and why the designer put it there.  Look for trials that try out what you
find.

**Belief first.**  List the beliefs that any solution seems to depend on, including those nobody has
stated.  Mark each seen, told or inferred.  Look for trials that test the least certain ones that matter
most.


## Form of a trial

    Trial n: <a short name>
    Idea        one or two sentences
    Came from   the obstacle, opportunity or belief, and any knowledge entry used (e.g. T4)
    Do          numbered actions, saying who acts, agent1 or the ghost
    Expect      what should be seen
    If yes      what we learn, and what it leads to
    If no       what we learn, and which belief falls


## How D judges

For each trial: worth trying (yes or no), and answer already known (yes or no).  A good starting point gives
trials worth trying whose answers D does not know.  Also note whether a knowledge entry from another puzzle
led to a good trial, since that is the first evidence on whether the learning transfers.
