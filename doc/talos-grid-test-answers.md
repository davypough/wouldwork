# Known gaps for the Stage 2 grid test

**Stage 2 session: do not read this file until step 7 of the plan**
(`doc/talos-technology-review-plan.md`).

Each gap below was in `tech/` at commit `e79c580` and lies in one of the six rows being filled
in.  All have since been confirmed by the user, and most are fixed.  The cells named are where
a gap would most naturally come up; one raised in another cell counts as well.


## Found while mapping leap-of-faith (2026-12-07 and 08)

| # | Gap at e79c580 | Rule | Cells |
|---|---|---|---|
| 1 | A jam went on acting after its jammer lost sight of the target: gates (`UPDATE-GATE-STATUS!`), blowers and gears (`UPDATE-BLOWER-STATUS!`), guns, and the ghost's own jams.  Only a mine's jam needed sight | A jam acts only while the jammer sees its target | jam target x passage barrier, carried object, stream, ghost copy; jam target x threat (guns and mines differ) |
| 2 | Screens had no effect on a stream: a blown object, an agent's cargo and a box riding a mine all passed through | A screen stops every object but an agent, a mine or a buzzer, in front of it | stream x passage barrier; stream x carried object |
| 3 | A mine could not be used with a recorder at all: `init-check-recording-threats` refused every threat, and nothing said how a mine treats a ghost | A mine treats a ghost as it does the live agent, reading gates as they are in playback | threat x ghost copy |
| 4 | The ghost-operations text (rule 22) said a ghost passing a purple screen ends playback, while `tech/` let it pass | It passes as the live agent does.  (leap's screen4 is a deviation) | passage barrier x ghost copy |


## Found in Stage 1 of the review (2026-12-09)

| # | Gap at e79c580 | Rule | Cells |
|---|---|---|---|
| 5 | A gate could be jammed only along a line to its middle | Any visible part of a gate can be jammed | jam target x passage barrier |
| 6 | An angled blower or angled gears could not be jammed | Any unshielded blower or gears in sight can be jammed | jam target x stream |
| 7 | Floor and angled blowers launched everything but a fan | Only an agent or a box is launched; anything else is pushed aside onto the ground | stream x resting object, carried object, support |
| 8 | A closed gate across a wall stream did not stop what it carried | It stops everything; when it opens, the stream carries it on | stream x passage barrier |
| 9 | The agent could reach through a grated window | It blocks walking, reach and objects | passage barrier x carried object, agent |
| 10 | An agent standing on a box, plate or held tray could not set an object down on it | It can, and drops to the ground | support x agent, carried object, resting object |
| 11 | The agent picked things up no higher than it could put them down | From the ground it can pick a connector up from a platform it cannot put one on, but not from two stacked boxes or a held tray | support x carried object |
| 12 | `tech/` dropped any state with a killed ghost, against ghost text rule 16, and did not ask | Drop it if killed while recording; in playback, not settled | threat x ghost copy |


## Left out

- **In other rows:** two stable beam arrangements, beams that go dark in turn, two colours on
  one connector.
- **Already written down by then:** a gate held open by the agent's own body (the intersect
  Briefing at `e79c580` describes it).
- **Not a gap in the rules:** the search reduction R1; the spec having to name a screen stop it
  never needs.
- **One puzzle only:** leap-of-faith's shielded blower and recorder-impassable screen4.
- **Not confirmed:** an object set down in mid-air over a floor blower stays there (stream x
  carried object).  Note it if raised.
