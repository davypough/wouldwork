# Grid test: the six rows filled in for an earlier tech/

Stage 2 of `doc/talos-technology-review-plan.md`, 2026-12-09.  Earlier version: commit
`e79c580` (2026-12-07), extracted to a scratch folder in the Linux VM.  Every claim about the
source was read from that copy; nothing was run.

**Accidental reading.**  The project memory file about this review was read in the same step as
the plan, before the plan's rule against it had been seen.  It held the review's purpose, the
plan's path and one working preference, and described no gap.  A listing of the file names in
the current `tech/` and `doc/` was also seen; no contents.  No cell is affected.


## Members rechecked

Every role's members match the plan's table, with these differences:

- **Passage barrier**: the table leaves out the boundary wall (`boundary-wall`, blocks walking,
  reach and sight) and the staircase (`stairs.lisp`, a separator that never blocks).
- **Beam blocker**: the boundary wall also stops beams.
- **Jam target**: the table is right that angled gears and the angled blower are absent.  See
  issue 11.
- **Controlled device**: "gears" and "blowers" mean all three kinds of each.
- The recorder itself, and the lowering fence, belong to no role.


## Row 1: jam target

| Pair | Mark | Note |
|---|---|---|
| Agent | Ask | 1 |
| Carried object | Ask | 2, 3 |
| Resting object | Differs | 4.  Jammer on a plate presses it: `plate.lisp` `update-plate-status!` |
| Support | Unconfirmed | 5 |
| Passage barrier | Differs | 6, 7.  Walls, fences and closed gates stop jamming; windows and screens pass it: `visibility.lisp` `elevation-visible-for-object` |
| Stream | Ask | 8, 9.  A jam stops floor and wall drives: `-gears-fan` `update-blower-status!` |
| Beam part | Not possible | No beam part can be a target, and jamming and beams do not act on each other |
| Beam blocker | Ask | 10 |
| Jam target | Differs | 11.  One jammer holds one target: `jamming` is a fluent |
| Controller | Ask | 12 |
| Controlled device | Unconfirmed | 13.  A jam overrides controllers: `gate.lisp`, `-gears-fan`, `gun.lisp` |
| Threat | Differs | 14, 15.  A jammed mine in sight is off: `update-stationary-mine-status!` |
| Ghost copy | Ask | 16.  Ghost jammers jam: `-recorder-jamming-shadow` |

1. **Agent.**  The agent stands on the ground where a wall hides a gate, and puts the jammer on
   a box top, or at a neighbouring location, that does see the gate.  `jam-target` tests sight
   only from where the jammer is set down, so this jams the gate.  A connector's termini must be
   visible from where the agent stands.  Must the agent itself see the target?  (*Aiming a jammer
   and selecting connector termini.*)
2. **Carried object.**  The agent aims a held jammer at a gate from one place, carries it
   elsewhere, and sets it down.  The source has no such thing: `jam-target` aims and sets down in
   one action.  A connector's selections survive being carried to another place, even out of
   sight.  Can a jammer's target be chosen first and the jammer set down later?  (*Aiming a jammer
   and selecting connector termini.*)
3. **Carried object.**  The agent picks up a jammer that is jamming a gate and sets it down
   again.  `pickup-jammer` always clears the target; a connector can be picked up keeping its
   pairings.  Can a jammer keep its target through a pickup?  (*Same group; question 3.*)
4. **Resting object.**  A jammer on a box jams a gate; a blower then carries the box to where
   the gate cannot be seen.  `update-gate-status!` tests only the `jamming` fact, so the gate
   stays open.  D's rule, stated for the mine, is that jamming lasts only while the jammer sees
   its target, and the blower headers say the effect is worked out again at the destination; for
   gates, blowers and guns it is not.  The same holds for a jammer on a carried tray.  (Questions
   2 and 3.)
5. **Support.**  A jammer set on a floor blower can jam that same blower, since sharing a
   location always counts as sight (`jammer-target-visible-from-placement`).  No rule says so.
   (Question 1.)
6. **Passage barrier.**  A jammer sees one end of a gate, but a wall hides its middle.  D: any
   visible part of a gate can be jammed.  The source aims at one point, the middle of the gate at
   half its height (`beam-coordinates-gate-midpoint`, `jammer-target-elevation`), so it refuses.
   (Question 1.)
7. **Passage barrier.**  A gate is open because its receiver is lit, and the agent wants it to
   stay open afterward, so it jams the open gate.  The source allows it.  In the game, can a gate
   be aimed at while its field is off?  The same question holds for a stopped blower and a safe
   gun.  (Question 2.)
8. **Stream.**  A jammer is aimed at an angled blower.  It is not in `target`, so it cannot be
   jammed, though floor and wall blowers can.  No reason is given.  (Question 1; *floor, wall and
   angled blowers*.)
9. **Stream.**  A wall blower's housing is in plain view, but the location in front of it, which
   its stream sweeps, is hidden by a corner, or the reverse.  The source tests sight to the swept
   location, since that is the blower's `has-position`.  (Question 1.)
10. **Beam blocker.**  The agent, a box or a pedestal stands between the jammer and its target.
    The source never blocks jamming with a body ("by design").  D's list of what stops jamming
    names walls, fences and closed gates, and does not mention bodies.  (Question 1; *everything
    that stops jamming*.)
11. **Jam target.**  jammer1 holds gate1 open; jammer2 jams gate2 through gate1.  jammer1 is
    picked up and gate1 closes between jammer2 and gate2.  The source keeps gate2 open.  D says a
    closed gate stops jamming, and says nothing of whether the line must stay clear.  (Question 2.)
12. **Controller.**  A jammer is aimed at a receiver, plate or switch, or at a screen, connector
    or recorder.  The source allows none.  No rule gives the full list of what can be jammed.
    (*Everything a jammer can target, and everything it cannot.*)
13. **Controlled device.**  A problem starts with a jammer jamming a gate it cannot see.
    `jammer-init-check` asks only that *some* location may see the gate, and nothing tests sight
    again, so the gate starts and stays open.  For a mine it checks nothing.  (Question 5.)
14. **Threat.**  A gate closes between a jammer and the gun it is jamming.  The gun stays safe;
    a mine in the same place becomes deadly again.  (*Guns and mines*; question 2.)
15. **Threat.**  A jammed mine is blown, and half way along leaves the jammer's sight near the
    agent.  The source decides once, at the start of the ride, whether the mine is active, so it
    kills nobody on the way.  D: it reactivates on leaving sight.  The reverse case kills an agent
    who was safe.  (Question 3.)
16. **Ghost copy.**  In the recording a blower carried the ghost.  In playback the live agent jams
    that blower, or turns it off.  The ghost is still carried.  Recorder rule 21 speaks only of
    the live agent *activating* fans.  (Question 4.)


## Row 2: stream

| Pair | Mark | Note |
|---|---|---|
| Agent | Differs | 17, 18 |
| Carried object | Differs | 19, 20, 21, 22.  Cargo in hand travels with the agent |
| Resting object | Ask | 23, 24, 25 |
| Support | Ask | 26, 27 |
| Passage barrier | Differs | 28, 29, 30 |
| Stream | Ask | 31.  Chains work; loops are dropped (announced): `wall-blower.lisp` |
| Beam part | Ask | 32.  A stream does not block beams; pairings survive the ride: `sweep-occupants-away!` |
| Beam blocker | Unconfirmed | 33 |
| Controller | Missing | 34, 35 |
| Controlled device | Unconfirmed | 34.  An uncontrolled blower always runs: `control-on`.  No rule states it |
| Threat | Ask | 36.  The mine's ride and return: `update-stationary-mine-position!`.  Floor and angled streams do not carry mines (announced) |
| Ghost copy | Missing | 37, 16.  Ghosts follow recorded streams: `-recorder-blower-shadow` |

17. **Agent.**  A wall stream is at elevation 2, above the heads of agents on the floor.  The
    header of `wall-blower.lisp` says traffic below it passes freely.  But `stream-obstacle-clear`
    ignores height, so walking across under it is barred.  The source disagrees with itself.
    (Question 1.)
18. **Agent.**  An agent launched on a box jumps off in mid-air, onto a roof or a different spot
    (D, holding-the-trigger rule 5).  In the source a launched agent always ends at the blower's
    one destination; nothing can be done during a ride.  Missing.  (Question 3.)
19. **Carried object.**  A connector alone is put on an angled blower.  D: it is not launched,
    only pushed aside.  The source launches it.  Is a jammer the same?  And on a floor blower?
    (Question 1.)
20. **Carried object.**  A tray or fan lies on the floor in a wall stream.  The source never moves
    it, having no thickness; floor and angled blowers do launch a tray, but not a fan.  D: a wall
    blower blows any object in front of it.  (Question 1; *floor, wall and angled blowers*.)
21. **Carried object.**  The agent beside the middle of a wall stream puts a box into it.  An
    agent stepping in there is carried to the end (a derived ride), but a box cannot be put there:
    only the one swept location counts, and any other location inside the stream is refused at
    loading.  D: it blows any object along the stream.  (Question 1.)
22. **Carried object.**  A stream at elevation 2 passes over the agent's head (3/2) but meets the
    box it carries (3/2 to 5/2).  The source lets it pass.  (Question 3.)
23. **Resting object.**  A box is blown to a plate the agent is standing on, and the agent then
    steps off while the stream still blows.  The source leaves the box beside the plate.  D says a
    mine is pushed onto the plate.  Is a box?  (Question 1; *guns and mines* does not cover it.)
24. **Resting object.**  A wall blower's stream is, say, 2 m tall; the level file gives its
    height and width.  The source gives it a width but only one elevation, so it misses an object
    on a box that a tall stream would strike.  (Question 1.)
25. **Resting object.**  The agent stands on a box in a wall stream at elevation 1.  The stream
    strikes only the box, and the agent is carried off with it.  In the game it might be left
    behind and fall.  (Question 3.)
26. **Support.**  A floor blower holding a box up is stopped and started again.  When it stops the
    box lands on the ground beside the blower (`drop-occupants!` finds no support), so it is not
    lifted again.  Objects landed by wall and angled blowers do come to rest on a support.  Should
    it land back on the blower?  (Question 2; *floor, wall and angled blowers*.)
27. **Support.**  An agent swept from in front of a wall blower lands on the plate at the end.
    An agent who steps in from the side rides to the same place but ends on the ground beside the
    plate.  (Question 1.)
28. **Passage barrier.**  A closed gate, a wall or a window lies across a stream between the
    blower and the end.  Nothing tests it: the object passes through.  D has spoken only of a mine
    through screens.  (*Everything that stops a blown object.*)
29. **Passage barrier.**  A box, or an agent carrying one, is blown across a screen.  Objects may
    not pass screens, but the source lets a blown one through.  (Same group.)
30. **Passage barrier.**  A problem written without coordinates gives a walking way barred by a
    fixed wall blower.  Loading refuses it, since walking permits `gears` but not blowers; stairs
    permit both.  (Question 1.)
31. **Stream.**  Two wall blowers sweep the same location and blow different ways.  The source
    silently uses whichever it tries first; for a mine it stops with an error.  (Question 1.)
32. **Beam part.**  A floor blower is run by a receiver lit by the connector standing on it, on
    the ground but not when raised.  In the game it would bob; in the source nothing settles and
    the move is refused.  (Question 2.)
33. **Beam blocker.**  An object blown across a beam cuts it for a moment, which the intersect
    session showed can switch which connectors stay lit.  In the source a ride takes no time.
    (Question 3.)
34. **Controller.**  A receiver is lit and its blower starts two seconds later (D,
    holding-the-trigger).  In the source it starts at once, and the agent cannot use the delay.
    Missing; whether stopping is also delayed is not known.  (Question 2.)
35. **Controller.**  A blown box hits a target and a gate opens for half a second (D,
    holding-the-trigger).  There is no such target.  Missing; already noted in that Handoff.
36. **Threat.**  The agent is blown past an active mine and ends out of its range.  The source
    tests only the end.  D: the mine kills an agent passing.  For walking, checking only the stops
    is an announced limit; for rides nothing is said.  (Question 3.)
37. **Ghost copy.**  The agent pauses the recording while a ghost box is in flight or falling.
    Recorder rule 7: it hangs there during playback.  The source pauses only between finished
    moves.  Missing.  (Question 4.)


## Row 3: threat

| Pair | Mark | Note |
|---|---|---|
| Agent | Ask | 38.  Mine kills at its own level, in range, with a clear line: `mine-endangers` |
| Carried object | Covered | Only a box can be put on a mine: `cleartop`.  Dropping one on it mid-ride is an announced limit |
| Resting object | Ask | 39.  A mine's weight presses a plate, and it waits beside an occupied one: `update-stationary-mine-position!` |
| Support | Differs | 40, 41 |
| Passage barrier | Ask | 42, 43, 44 |
| Beam part | Covered | A mine's body blocks beams: `-beam-occlusion` `beam-blocker` |
| Beam blocker | Ask | 45 |
| Controller | Unconfirmed | 46.  A gun may be controlled, a mine may not: `-controls` |
| Controlled device | Unconfirmed | A gun with no controller is armed: `update-gun-status!`.  No gun has been met in a level |
| Threat | Unconfirmed | 47 |
| Ghost copy | Covered | Announced limit, 48 |

38. **Agent.**  An agent on a box is safe from a mine but not from a gun, which kills at any height
    in the locations listed for it.  No rule about guns is stated.  (*Guns and mines.*)
39. **Resting object.**  A box rides a mine.  May the agent stand on that box and ride with it?
    May a jammer or connector rest on it?  The source allows all of these.  D: only a box can ride
    a mine.  (Question 1.)
40. **Support.**  The agent, on a box or pedestal, jumps onto another box top within an active
    mine's range.  D: at elevation 1 it is immune.  The source refuses the jump, because
    `jump-crossing-mode` asks whether the *floor* of the destination is safe.  (Question 1;
    *everything that can be stood on*.)
41. **Support.**  A mine's anchor location also holds a pressure plate, the mine beside it.  With
    no blower running, the source moves the mine onto the plate and presses it
    (`update-stationary-mine-position!` looks for a free plate before looking for a stream).  D:
    a mine moves only when a blower blows it.  (Questions 3 and 5.)
42. **Passage barrier.**  A gate closes between a gun and the agent.  The source still kills: a
    gun's locations are a fixed list.  A closed gate does hide the agent from a mine.  (*Guns and
    mines*; question 3.)
43. **Passage barrier.**  The agent stands behind a low wall, a window or a screen, in a mine's
    range.  In the source a wall of any height hides it, and windows and screens do not.  D said
    only "a clear line".  (Question 1.)
44. **Passage barrier.**  A mine carrying a box is blown through a screen, or a mine through a
    closed gate.  The source lets both pass.  D: mines pass screens, and objects do not.  (*Everything
    that stops a blown object.*)
45. **Beam blocker.**  A box or pedestal stands between the agent and a mine or gun.  The source
    gives no shelter.  (Question 1.)
46. **Controller.**  The agent steps off a toggle plate and a mine is pushed onto it.  Whether the
    toggle flips once more depends on the order of the updates.  (Question 3.)
47. **Threat.**  Two mines are blown to one plate: the second waits beside it.  No rule.
    (Question 1.)
48. **Ghost copy.**  A level has a recorder and a mine.  Loading refuses it
    (`init-check-recording-threats`), so rule 16, that a ghost can be killed, and whether a mine
    is recorded, are open.  (Question 4.)


## Row 4: support

| Pair | Mark | Note |
|---|---|---|
| Agent | Ask | 49, 50 |
| Carried object | Differs | 51 |
| Resting object | Ask | 52, 53.  A plate holds one object: `cleartop` |
| Support | Covered | Stacks add heights: `-vertical` `top` |
| Passage barrier | Ask | 54 |
| Beam part | Ask | 55.  A connector's beam leaves from its height on the support: `top` |
| Beam blocker | Differs | 56 |
| Controller | Covered | Plates are pressed by any weight: `update-plate-status!`; see 53 |
| Controlled device | Covered | Standing on a blower as it starts launches: `blow-occupants-away!` |
| Ghost copy | Ask | 57, 58.  Ghost supports are closed to live objects: `support-use-allowed` |

49. **Agent.**  The agent on one box jumps to a box or pedestal at the next location, with open
    floor between.  The source has no such jump: it needs an edge, wall or height difference
    between the two.  So the agent must touch the floor, which matters near a mine.  The header of
    `pedestal.lisp` says it can be jumped onto from a neighbouring location.  (*Everything that
    can be stood on.*)
50. **Agent.**  May the agent stand on a jammer, a recorder, a switched-off mine, or a tray on the
    ground?  The source allows none.  D has ruled out only the connector.  (Same group.)
51. **Carried object.**  A connector is on the holding-the-trigger platform, higher than the agent
    can jump.  D: from the ground the agent can pick it up, but cannot put it there.  The source
    uses the same upward limit of 1 for both, so it refuses the pickup.  (*The actions that set
    something down.*)
52. **Resting object.**  A tray lies on a pedestal, as in leap-of-faith.  The source lets nothing
    else on the pedestal, so the agent cannot jump onto it until the tray is taken.  D's
    one-object rule was about plates only.  Boxes and blowers raise the same question.
    (Question 1.)
53. **Resting object.**  A fan or tray alone is put on a pressure plate.  The source presses it.
    Only agents, connectors and mines are confirmed.  (Question 1.)
54. **Passage barrier.**  The agent on a box beside a low wall reaches over it to set an object
    down.  Reach is worked out from floor levels, so the wall blocks.  (Question 3.)
55. **Beam part.**  The agent on a box selects a terminus visible over a wall from there.
    `connectable-terminus` measures from the floor, so it is refused.  (*Everything that can be
    stood on.*)
56. **Beam blocker.**  The agent on a box carries a connector through a beam above its own head.
    The catalog says a carried connector's body blocks beams.  The source gives a carried object
    no place, so only the agent's body blocks.  (Question 3.)
57. **Ghost copy.**  Rule 19: the agent can climb onto a platform a ghost holds.  The tray's top
    is at 3/2 and a jump rises 1, so from the ground it cannot.  (Question 4.)
58. **Ghost copy.**  A ghost box is on a plate and the agent puts a live box there.  The source
    allows both.  D: a plate holds one object.  (Question 4.)


## Row 5: passage barrier

| Pair | Mark | Note |
|---|---|---|
| Agent | Ask | 59, 60.  Gates, screens, ladders: `-passability` `obstacle-clear` |
| Carried object | Differs | 61.  Objects stay this side of a screen: `obstacle-clear`, `-reachability-coordinates` |
| Resting object | Covered | No location may lie in a doorway, so nothing rests there: `walkability-coordinates-resolve-on-line` |
| Passage barrier | Covered | Two doors in one place must both open; a door above a wall: `walkability-coordinates-classify-coverage` |
| Beam part | Unconfirmed | 62.  Closed gates stop beams and not selection: `beam-visible`, `potentially-visible` |
| Beam blocker | Ask | 59.  Otherwise the same segments block both: `-segment-geometry` |
| Controller | Differs | 61 (a switch behind a window) |
| Controlled device | Missing | 63, 35 |
| Ghost copy | Differs | 64, 65, 66 |

59. **Agent, Beam blocker.**  The agent's body in a beam keeps a gate open, and the agent walks to
    that gate.  The source lets it through, testing the gate only before the move.  In the game
    the gate may close first.  Recorded as not observed.  (Question 2.)
60. **Agent.**  A window has no grate.  The catalog says a *grated* window blocks walking, reach
    and objects.  The source bars walking through every window.  (Question 1.)
61. **Carried object, Controller.**  An object or a switch is on the other side of a window.
    Stated twice: windows do not pass reach.  `-reachability-coordinates` deliberately lets an arm
    through, so the agent can take it.  (*Everything that stops reach.*)
62. **Beam part.**  A beam crosses a screen.  The source lets it through.  Only jamming through
    screens is stated.  (*Everything that stops beams.*)
63. **Controlled device.**  A fence that sinks into the floor when its controller is active
    (confirmed, intersect).  There is no such type.  Missing; a gate is close, but it can be
    jammed and whether this can is not known.  (Question 1.)
64. **Ghost copy.**  The ghost walks through a screen.  Rule 22: playback ends at once.  The
    source lets an empty-handed ghost pass.  (Question 4.)
65. **Ghost copy.**  The ghost reaches through a gate that was open in the recording but is closed
    in playback, or the reverse.  Its walking uses the recording's gate; its reach
    (`reachable-clear`) uses playback's.  (*Each ghost-side rule and its live counterpart.*)
66. **Ghost copy.**  In playback the live agent closes a gate in the ghost's path, for example by
    pressing the plate of an inverted gate.  The ghost still passes.  No rule.  (Question 4.)


## Row 6: ghost copy

| Pair | Mark | Note |
|---|---|---|
| Agent | Missing | 67.  Starting, stopping, cancelling: `-recorder-session` |
| Carried object | Covered | Live and ghost objects keep to their own side: `object-manipulation-allowed` |
| Resting object | Unconfirmed | 68.  Shared plates and pedestals: `support-occupancy-conflict-p` |
| Beam part | Missing | 69.  Live connectors may pair with ghost ones: `connector-pairing-allowed`.  Crossing beams refused (announced) |
| Beam blocker | Covered | Ghosts block beams; the recording ignores live bodies: `beam-blocker-occludes-location-for-object` |
| Controller | Unconfirmed | 68, 70 |
| Controlled device | Ask | 16, 66.  Receiver-run blowers, floor gears and angled blowers refused (announced) |
| Ghost copy | Covered | Ghosts act on ghosts as live on live: `same-recording-side` |

67. **Agent.**  A recording may last five minutes (rule 4).  Nothing limits it.  Missing, and
    likely harmless.  (Question 2.)
68. **Resting object, Controller.**  A live box is on a toggle plate and the ghost steps on it.
    In the recording it flipped; in playback it does not, being already down.  No rule.
    (Question 4.)
69. **Beam part.**  A level has a fixed connector that cannot be picked up (`Stationary` class,
    in the catalog).  The source has no such connector: every connector can be carried, and is
    copied by the recorder.  Missing.  (Question 1.)
70. **Controller.**  The live agent flips a switch during playback, and then the ghost flips it
    as recorded.  In the source the two views then differ.  No rule.  (Question 4.)


# Scoring

Added after reading `doc/talos-grid-test-answers.md`.  Nothing above this heading was changed.
Sources now include the current `tech/` and `doc/talos-technology-review.md` (the *review*).
Nothing was run and no code was changed.


## Known gaps: 11 of 12 raised

| # | Known gap | Result | Issues |
|---|---|---|---|
| 1 | A jam acts after its jammer loses sight | Raised | 4, 11, 14 |
| 2 | Screens do not stop what a stream carries | Raised | 29, 44 |
| 3 | A mine cannot be used with a recorder | Raised | 48 |
| 4 | Ghost and purple screen | Raised | 64 |
| 5 | Only the middle of a gate can be jammed | Raised | 6 |
| 6 | Angled blowers cannot be jammed | Raised | 8 |
| 7 | Blowers launch everything but a fan | Raised | 19, 20 |
| 8 | A closed gate does not stop a stream's load | Raised | 28 |
| 9 | Reach through a grated window | Raised | 61 |
| 10 | Setting an object down on the top the agent stands on | **Missed** | none |
| 11 | Picking up reaches higher than putting down | Raised | 51 |
| 12 | What happens to a killed ghost | Raised | 48 |

Gap 10's nearest issue is 52, which asks whether two things can share a top.  Its answer would
not have led to the rule that the agent drops to the ground.

The unconfirmed point in the answers file (an object set down in mid-air over a floor blower)
was not raised.

**How much this shows.**  For gaps 4, 5, 7, 9, 11 and 12 a rule was already stated in the
documents read, wholly or in part, so Stage 1's method finds them without the grid.  For 1, 2,
3, 6, 8 and 10 no rule was stated for the case in question; there the grid raised five of six.
The plan's own list of *Similar things* points toward several of these, so even that is not a
blind result.


## The other 56 issues

### New gaps: 30

*Errors.*  `tech/` goes against a rule D has stated, or against itself.  All are still in the
current source.

| Issue | Gap |
|---|---|
| 15 | A mine blown out of its jammer's sight does not become deadly until its ride ends |
| 36 | An agent blown past an active mine is not killed |
| 40 | The agent may not jump onto a box within a mine's range, though it is safe there |
| 41 | A mine beside a plate at its own anchor moves onto the plate with no blower |
| 17 | A stream passing overhead still bars walking under it |
| 27 | Stepping into a stream from the side ends beside the plate, not on it |
| 30 | A walking way barred by a fixed wall blower is refused at loading |
| 65 | A ghost reaches through gates as they are in playback, but walks through them as recorded |

*Questions for D.*  No rule is stated.

| Issue | Question |
|---|---|
| 2 | Can a jammer's target be chosen first, and the jammer set down elsewhere? |
| 10 | Does a body between a jammer and its target stop the jam? |
| 24 | How tall is a stream?  leap-of-faith's is 1.48 m; if centred at 1 m, it should strike things on a 1 m box; `tech/` says it does not |
| 49 | Can the agent jump from one box to another across open floor? |
| 45 | Does a box or pedestal shelter the agent from a mine? |
| 55 | Does standing on a box let the agent select a terminus over a wall? |
| 26 | Does an object dropped by a floor blower land back on it? |
| 23 | Is a box pushed onto a plate that becomes free, as a mine is? |
| 7 | Can a gate be jammed while it is open? |
| 16, 66 | Is the ghost stopped by a blower jammed, or a gate closed, in playback? |
| 9 | Is a blower jammed by seeing its housing, or the place it blows on? |
| 54 | Can the agent on a box reach over a low wall? |
| 50 | Can the agent stand on a jammer, a recorder, a mine, or a tray on the ground? |
| 25 | Does an agent on a box blown from under it go with the box? |
| 31 | Two streams on one place: which wins? |
| 53 | Does a fan or tray alone press a plate? |
| 5, 12, 22, 46, 68 | Minor: ask when first met |

### Already settled: 25

- Settled by the review or by a fix: 3, 13, 21, 52, 56, 57, 58, 59, 60.
- Already recorded there as missing: 18, 34, 35, 37, 63, 67, 69.
- Already recorded there as unconfirmed or a known limit: 1, 32, 33, 38, 39, 42, 43, 62, 70.

### Wrongly raised: 1

- 47: D's rule about an occupied plate covers a second mine.


## The gap missed, and the change proposed

Gap 10 involves three things at once: the agent, the object it holds, and the support under its
own feet.  Each pair was examined without asking whether the agent was itself on the support.
None of the five questions asks that.  Add a sixth:

> 6. What if the agent acting is itself on, in or holding one of the two, for example standing
>    on the support, held up by the stream, or blocking the beam?

This would also have raised the mid-air point, and the gate held open by the agent's own body.

**A second change**, not needed to pass.  Gaps 3 and 12 were raised in a cell marked Covered,
because the plan counts an announced limit as Covered.  Stage 3 reports Differs, Missing and Ask
first, so both would have been passed over.  Change the last line of *Marks* to:

> A deliberate search reduction is Covered with a note.  So is a limit that `tech/` announces,
> unless the limit refuses a case that a stated rule allows: that is Missing.


## Verdict

**Not passed**: one known gap of twelve was missed, so the grid needs revising before Stage 3.
It should be kept: the sixth question is aimed at the gap missed, and beyond the known gaps the
grid found 8 errors and 22 questions that Stage 1 did not, with one false alarm.
