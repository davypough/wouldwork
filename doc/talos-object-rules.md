# Talos Object Rules

How each kind of object behaves in play.  For the exploration advisor, read through the index in
`doc/talos-knowledge.md`, never whole.

Transferred 2026-12-23 from the comments of `tech/`, which is frozen (*Freezing tech/*, at the end).
Every rule below was told by D unless marked otherwise.  D has not yet reviewed the wording.
- *engine*: used by `tech/`, but D is not recorded as having told it.  Test it before relying on it.

A rule states what is known, not all that is possible.  What is not listed here is a question for D or a
trial, not an impossibility.

To print chosen sections, run from the project root:

    awk -v want='Box|Tray' '/^## /{p=($0 ~ "^## (" want ")$")} p' doc/talos-object-rules.md


## Limits

*setting*: read from the running game's console, 2026-12-24 (cloud-bouncer).  These belong to the player character, not
to the level, so they should hold in every puzzle.  Those read in a second level file agree (garden-paradox, 2026-12-27).  *calculated*: from the settings.

| limit | value | basis |
|---|---|---|
| Jump, feet rise | 1.25 m | setting (jump speed 8.66 m/s, gravity 30 m/s2); measured |
| Jump, time in the air on the level | 0.58 s | calculated |
| Vertical jump, highest landing | about 1.45 m | calculated: the round foot of the body adds about 0.2 m.  1.43 m works, 1.88 m does not |
| Step up without jumping | 0.60 m | setting |
| Walking speed | 3.2 m/s at D's setting (slow), 6.4 m/s at the fastest | setting |
| Running speed | 12.75 m/s | setting; not yet measured |
| Horizontal jump on the level | 1.8 m walking slow, 7.4 m at a full run | calculated |
| The same from a standstill, as from a hover | about 5 m | calculated; 4 m works, 5 m does not |
| Speed of a moving support | added to a jump off it | setting; but see *Tray*, the jump straight up |
| Pick up, farthest | box, tray, fan 4.25 m; connector 4.25 m; jammer 3.00 m | setting; probably from the eye, 1.65 m above the feet |
| Reach up | 1.75 m | setting; probably from the body's middle, 0.98 m above the feet.  1.54 m above the feet works |
| Reach down | 3.00 m | setting; probably from the body's middle, so about 2.0 m below the feet.  A box's base 1.88 m below the feet works, 2.63 m does not |
| Set down, farthest | 2.00 m | setting |
| Body | radius 0.40 m, height 1.95 m | setting |
| Box; held tray's top above the holder's feet | 1.00 m; 2.05 m | measured |

Objects.  *default*: the engine's value in `tech/`, not measured in the game.  Check it before a calculation rests on it.

| quantity | value | basis |
|---|---|---|
| Agent's eye above its feet | 1.65 m | setting; `tech/` sees from 1.5 m |
| Connector: where its beam leaves and arrives | 1.00 m above its base | setting |
| Connector: height of the object | 1 m | default |
| Jammer: height; radius | 1.31 m; 0.40 m | setting (guillotine) |
| Jammer: where its jam leaves | on its tilting head, below 1.31 m; exact height not known, use 1 m | setting (guillotine); default |
| Transmitter, receiver: where the beam leaves or arrives | 0.70 m, 0.20 m along its own axis from its point in the level file | setting |
| Axe; tray: thickness | 0.1 m | told |
| Transmitter, receiver: height | read each from the level file | file |
| Pedestal, platform: height | read each from the level file, then by readout; about 0.8 m in leap-of-faith | file, seen |
| Gate, screen, wall: height | read each from the level file; 4 m if not given | file; default |
| Stream: where it holds an agent's feet, and a box's base | read by readout; in cloud-bouncer 2.74 m and 3.74 m above the blower's top, stream 3.6 m | seen, one level |
| Blower: stream length and speed | read each; in cloud-bouncer 3.6 m at 4 m/s, elsewhere up to 24 m and 50 m/s | setting, per blower |
| Stream: width | 1.5 m | setting |
| Leaving a stream: sideways push | 5 m/s | setting; when it applies is not known |
| Fan: highest mounting | 3.00 m | setting; measured from what is not known |
| Receiver's charging delay | read each from the level file or the console; from 0.5 to 4 s in this one | setting, per receiver |
| Mine: notices an agent at, kills it at | 10 m, 5 m (`DetectDistance`, `KillDistance`) | setting |
| Mine: a gun shoots it within | 5 m by default, set mine by mine (`TurretDetonationRange`; 5.5 m for garden-paradox's mine2), measured straight from gun to mine, height included | setting; the meaning is inferred: see *Turret* |
| Turret (gun): fires at, kills at, turns | read each from the level file; in guillotine 6 to 10 m, 4 to 6 m, up to 75 degrees to a side.  Whether the distance is measured flat or straight from the gun is not known.  A kill range of 0, the default, means no separate limit: it kills as far as it fires | file, per gun; the 0 told (garden-paradox) |
| Turret (gun): from first hit to death | 0.42 s: five hits of 20, 0.1 s apart, against a health of 100 | seen in the game's log, two deaths in guillotine; which gun is not recorded |
| Mine, buzzer: patrol speed | 3.0 m/s | setting; a mine's movement allows 6.0 m/s, perhaps when chasing |
| Mine, buzzer: radius of the body | 0.45 m, 0.48 m | setting |
| Mine: height of the body | 1.44 m | setting (garden-paradox) |
| Key: zone in which it is picked up | radius 0.76 m | setting (garden-paradox) |
| Sigil: radius to touch | 0.22 m | setting |
| Recording, longest | 5 minutes | recorder rules |

Not known, and to be read or measured when a puzzle first needs them:
- the height a connector or jammer has when carried, and where its beam leaves then;
- how far an angled blower, a wall blower or a fan throws an agent or object: the stream speeds can be read, the flight not;
- whether carrying something slows the agent;
- the height at which a body or an object cuts a beam;
- how high above the feet an object can be set down;
- how wide a connector is where it blocks a beam.

To read a setting: open the console (`doc/diagram-advisor.md`, *Position readout*; the grave key twice shows the log),
then `getall <class> <setting>`, or `listprops <class> *` for the names.  Classes: `BP_EditorTestGameCharacter_C`
(reach), `TalosCharacterMovementComponent` (movement), `CarriableComponent` (`MaxPickupRange`), `EnergyNodeComponent`
(`RelativeConnectionPoint`), `ChargeableEnergyNodeComponent` (`ChargeDuration`), `FanStreamComponent` (`PushSpeed`),
`BP_EditorFan_C` (`StreamSize`), `BP_Mine_C` and `BP_PassiveMine_C`, the buzzer (`MineSpeed`, `KillDistance`).  Add
`showdefaults` to read a kind of object that the level does not contain.  Never use `set`.
Everything `getall` and `listprops` print is also saved in `%LOCALAPPDATA%\Talos1\Saved\Logs\Talos1.log`.  Read it
there, not from the screen.  (found 2026-12-24)


## Agent

- It can jump straight from one top to another across open floor, when the landing is near enough.
- Standing on something, it reaches over a wall or edge no higher than what it stands on, and sees over a low
  wall from there.
- It can lower or drop an object any distance below itself.
- How high it jumps, how far it reaches and how fast it moves are in *Limits*.
- To pick up an object, it always walks to the object's place first, by itself.  So it cannot stay where it is and take
  something from a distance: an object behind an open gate brings the agent back through that gate.  (told,
  garden-paradox)
- It cannot pick up anything during its own jump (told).  It sets an object down at most about 1 m above its feet
  (*engine*).
- Its body blocks a beam where it stands.  On a plate that a beam passes over, it can stand either in the beam
  or clear of it, with the plate still pressed.


## Box

- When a box is picked up, whatever rests on it drops onto what the box was resting on.  An agent standing on
  a box holds it down.
- Standing on a box, the agent can set an object down on that same box.  It then drops to the ground.


## Tray

- Nothing can rest on a tray that nobody is holding.
- An agent can set an object on a tray that another agent holds, when it stands high enough.  From the ground
  it can neither put one on nor take one off.
- A holder cannot stand on its own tray.  Another agent can.
- What a held tray carries goes wherever the holder goes, through a gate that is open only for a moment too.
- A held tray's top is about 2.05 m above the holder's feet (measured, cloud-bouncer).
- When the holder jumps in place, an agent standing on its tray, directly or on boxes, is raised by the height of the
  jump (1.25 m).  It can pick up any loose object from there, with its usual reach.  (told, cloud-bouncer)
- A load on a held tray does not change how its holder jumps.  (told)
- A held tray has room for one stack, with nothing beside it.  (told, cloud-bouncer)
- An agent on the tray can jump off while the holder is jumping.  In a jump in place, the two heights add.  In a
  horizontal jump, a running jump forward carries much farther than either jump alone.  An agent that jumps straight up
  from a moving tray is left behind.  (told, cloud-bouncer)


## Pedestal

- It is like a box that cannot move.  The agent jumps onto it and down from it within the usual heights.
- Its top holds several things at once, the agent included.  An agent on it can set an object down beside
  itself and stay there.
- Its body blocks a beam that passes below its top.


## Floor blower

- It lifts an agent or a box, with everything stacked on it.  Any other object lying on it by itself is pushed
  aside onto the ground.
- When the stream stops, what it held falls back onto the blower.  If something is already there, it goes to
  the ground.
- An agent rising in the stream with no tray knocks down a box hovering there.  Holding a tray, it catches the
  box, and anything on the box, on the tray.
- A box rising in the stream takes an agent or box already hovering onto its top.
- The hovering agent can jump off, holding something or not, to the ground beside the blower or farther.
- An object put down by an agent hovering in the stream drops to the ground, unless it is put on something
  hovering there.
- A connector or jammer riding on a box keeps its pairings or its jam.
- A blower built into a raised block has its top at the block's height.  Check whether there is room to stand
  beside the stream.
- With a recording, live and ghost bodies pass through each other in the stream (*engine*).  A ghost's held
  tray does carry live things.


## Wall blower

- It carries whatever its stream strikes to the stream's end.  What is wholly below or above the stream passes
  freely.
- A screen across the stream stops every object except an agent, a mine and a buzzer.  An agent goes on through
  it, but what it holds is left at the screen.
- A closed gate across the stream stops everything in front of it.  When the gate opens with the blower still
  on, the stream carries them on.
- An agent can step into a running stream from the side, and lands where the stream ends.


## Angled blower

- It throws an agent, or a box with its stack, in an arc to a fixed landing place, over walls in between
  (*engine*).
- Any other object lying on it by itself is pushed aside onto the ground.


## Fan

- A blower with no cover set in the level file is bare gears.  It blows only with a fan mounted on it.
- A fan can be taken from one mount and put on another (*engine*).


## Gate

- It closes as soon as what holds it open is lost: a plate released, a jammer picked up or out of sight, or a
  receiver gone dark.  A gate run by a receiver also waits for that receiver's charging delay (rule G1).
- Closed, it blocks walking, reach, objects and beams.  It does not block selection by a connector.
- Any part of it that can be seen can be jammed.
- A gate with no controller opens only with a jammer.
- During playback a gate can be open to the ghost, as it was when recorded, and closed to live things.  A ghost
  carrying a live agent or object on its tray then goes through without it.


## Locked gate and key

- A key opens its own locked gate, and is used up.  (told, garden-paradox)
- The key leaves the hands free: the agent can also carry an object, and can start the recorder, while it has the
  key.  (told, garden-paradox)
- It seems to be picked up by walking into it: it has a contact zone and no carrying setting.  (inferred from the
  settings, garden-paradox)
- A recording that starts while the agent has the key gives the ghost a copy.  The ghost's copy opens the gate for the
  live agent too, and the gate stays open after playback.  (told, garden-paradox; that the ghost has the copy from the
  start, and that the real key is then still unused, are deduced from the recorder rules)
- The ghost can also fetch the key during the recording.  In playback it takes its own copy and opens the gate, which stays open when the
  playback ends.  The real key is not used.  (played by D, garden-paradox trial 6, 2026-12-28; that the real key is still there is deduced)
- Closed, the gate's iron bars stop beams, and neither a jammer nor a connector can be aimed through them.  (told,
  garden-paradox)
- Not known: whether a jammer opens a locked gate; whether the agent can pass a screen or climb a ladder with the key.


## Screen

- An agent passes empty-handed.  Objects do not pass, except mines and buzzers.
- A specially marked screen ends the recording as soon as the agent or the ghost passes through it.


## Window and fence

- Every window passes sight and beams, and blocks walking.  An open window also lets the agent reach through and
  place objects.  A grated one does not.
- A beam passes a window only if it stays inside the opening through the wall's whole thickness.  A steep beam may not.
  (corner-topo)
- An iron fence acts as a wall, except that a connector can select through it.
- An opening in a wall filled with iron fence bars, and fence bars lying flat overhead, also stop beams: each is a fence, not
  a grated window.  (told, to-the-fortress, 2027-01-01)
- A lowering fence need not rise from the floor.  It can hang above a passage, which is then open on foot, and come down
  into it.  Compare the height of its base in the level file with the floor.  (told, guillotine)


## Transmitter and receiver

- A receiver goes dark as soon as its beam is cut.  How long it takes to light again is set in the level file
  (rule G1).
- A blower or gate responds as soon as its receiver lights or goes dark.
- A beam that meets the receiver's wall at a very flat angle still lights it: about 4 degrees was enough.  (played by D, garden-paradox trial 8,
  2026-12-28; the angle is calculated)
- An agent jumping in place can cut a beam for a moment.  If the receiver has a charging delay, a gate that opens when
  it goes dark stays open long enough for another agent waiting near it.  (agreed, cloud-bouncer)


## Connector

- The agent selects what it can see from where it stands, through gates and fences but not walls.  From a box
  it sees over a low wall.
- When it is picked up and set down again, its pairings can be chosen anew, and old ones dropped.  (corner-topo)
- When its transmitter's beam to it is cut, it takes the color passed on by another connector.  (corner-topo)
- Two lit beams that cross both stop at the crossing, and cut nothing beyond it.  (corner-topo)
- When two arrangements of crossing beams each hold themselves in place, the one already there stays.
- Three beams crossing in a triangle go dark in turn, and nothing at their ends lights.
- See also *Game behaviour worth knowing* in `doc/simulation/operations.md`.


## Repeater

- A fixed relay: it passes on the one color that reaches it, and stays dark when different colors reach it
  (*engine*).


## Jammer

- It opens a gate and stops a blower, buzzer, mine or turret.  It jams one target at a time.
- To start, both the agent and the place where the jammer goes must see the target.  Afterwards only the
  jammer's own sight matters.
- The jam holds only while the jammer sees its target.  It stops when a carried jammer loses sight, and starts
  again when sight returns.
- Neither an agent nor any cargo object blocks a jam.  (told, garden-paradox)
- Picking the jammer up ends the jam.  (told)
- Some targets are shielded and cannot be jammed.


## Pressure plate

- Every object presses it except an axe.  A ghost object presses it too.
- It holds one object at a time.
- An agent standing on it can set an object down there.  The plate stays pressed throughout.


## Switch

- It is on a wall and is worked from within reach.  The agent can work it while holding something (*engine*).


## Ladder

- It crosses its wall one way, from the ladder's side, with empty hands, with no stop on top.


## Recorder

- The rules are in `tech/Recorder-ghost operations in the Talos Principle.txt`.  Read it whole.
- The live agent can stand on a tray the ghost is holding, and can put live objects on it.  It cannot use any
  other ghost object as a support.
- The ghost can jump in place for the live agent's benefit, from the ground or from a ghost box.  Record several jumps,
  to give several tries.  (told, cloud-bouncer; the advice on several jumps is A's)
- A pause cannot be set during a jump.  (told, cloud-bouncer)
- A pause can never be set between selecting a connector's targets and setting the connector down.  Set it before the first target is
  selected.  After a resume the ghost then needs as long to select and set down as the recording took.  (told, garden-paradox)
- A ghost always follows its recorded path, whatever has changed since.  It walks through a gate or fence that was open
  when it was recorded and is closed in playback, with what it carries.  (told, guillotine)
- A ghost object keeps doing what the real one was doing when the recording started, even if the ghost never touches it.
  The real one is then free: a jammer's ghost copy goes on holding its gate while the agent takes the real jammer
  elsewhere.  (told, guillotine)
- The game can break off a playback by itself, when it runs out of memory.  Its log then says `LogRewind: Error: OUT OF MEMORY`.
  So a playback that ends for no visible reason may be this.  (seen in the log, garden-paradox, twice on 2026-12-28; after how
  long is not known)
- Rule 16, that hazards kill the ghost, does not hold for a mine or a gun: in playback both ignore it, since its actions are a script.
  (played by D, garden-paradox trials 3 and 6, 2026-12-28)


## Mine

- Two kinds, told apart by the path in the level file.  A *stationary* mine is anchored to one place: it moves only when a
  blower carries it, and returns when the stream stops.  A *patrolling* mine rolls back and forth along its path.
- A closed gate turns a patrolling mine back, and a jammer stops it where it is.  (told, garden-paradox)
- A patrolling mine cuts a beam as it rolls through it.  The receiver goes dark, and a gate it holds closes until the
  receiver has charged again.  (told, garden-paradox)
- Active, it kills an agent at its own level, within range and in clear sight.  An agent standing higher, as on a box, is
  safe.
- During playback it does not notice the ghost, since the ghost only follows its script.  (told and played, garden-paradox,
  2026-12-28)  This replaces the older rule that a mine kills a ghost just as it kills an agent (leap-of-faith), which
  `tech/stationary-mine.lisp` still uses.  During the recording the agent is live, and is killed as always.
- An object standing on its path turns a patrolling mine back.  (told, garden-paradox)  Only a real object does: a mine ignores a
  ghost's object completely, and rolls on through it.  (played by D, garden-paradox trial 5, 2026-12-28)
- A box can ride it.  No other object can.  A screen stops the box and lets the mine go on.
- A jammed mine that a stream carries out of the jammer's sight is deadly there.
- Its weight presses a plate.  Its body blocks a beam.
- A closed gate, a wall or a fence always shields the agent from it.  (told, garden-paradox)
- One that comes within about 2 m of a gun, measured flat, is shot by it, and both are destroyed: see *Turret*.  (told,
  garden-paradox)


## Buzzer

- It rolls back and forth and turns back at a closed gate, a standing tree, or a box, jammer, connector or mine
  on its path.  An agent, a tray and a fan do not stop it.  It passes screens.
  A ghost's object does not stop it.  (told, D, by extension from the mine, garden-paradox, 2026-12-28)
- It presses each plate it rolls over, for a moment.  A gate opened that way can be passed by waiting for it.
- It takes a box hovering in a floor blower's stream as it passes beneath.  A box can also be set on it.
- An agent can ride the box, get off anywhere on the path, and jump from it to a pedestal or over a gate that is
  not too tall.
- A jammer freezes it in place.  Frozen on a plate, it holds the plate down.
- Rolling through a beam, it darkens the receiver for a moment, which can close a gate in front of it.
- A gate that closes when the buzzer presses a plate beyond it traps the buzzer on that plate.


## Axe

- It cuts down a tree.
- It is too light to press a plate, and it stops no buzzer.
- It is 0.1 m high, so on a box top it can block a beam just above the box.


## Tree

- Standing, it blocks beams, sight and buzzers, but not agents or objects.  Once cut it is gone for good.


## Turret

- Also called a gun.  Armed, it kills the agent at once when the agent is in its sight, within its kill range and its
  turning range.  (told, guillotine)
- All of that area is deadly at every moment.  There is no gap to slip through.  (told, guillotine)
- Beyond the kill range the agent is safe, even within the range at which the gun fires.  (told, guillotine)  When the
  kill range is set to 0 there is no such safe part: the gun kills as far as it fires.  (told, garden-paradox)
- A tray held by the agent does not shield it.  (told, guillotine)
- A gun with no controller is always armed.  A jammer that sees it disarms it.  (told, guillotine)
- During playback it ignores the ghost.  During the recording the agent is live, and is killed as always.  (played by D, garden-paradox
  trial 6, 2026-12-28)
- Its ranges and how far it turns are set gun by gun in the level file.  (file, guillotine)
- It shoots a mine that comes close to it, within about 2 m measured flat, and the explosion destroys both the mine and
  the gun.  (told; played in garden-paradox, 2026-12-28)  There mine1 came to rest 1.40 m from gun1.  (seen in the game's log)
- The distance is probably the mine's `TurretDetonationRange`, straight from gun to mine.  With gun1 4.3 m above the mine, 5 m
  straight is 2.6 m flat; mine1 then rolled on 1.2 m, which takes 0.41 s, just the time the gun needs to kill (0.42 s).  So a
  mine with a larger range set can be shot from farther off.  (*calculated*, garden-paradox)  Borne out there in play: gun1 destroyed
  mine2, whose range is set to 5.5 m, at the end of its path, 3.4 m away measured flat, or 5.5 m straight; with the usual 5 m it would
  have been out of range.  (played by D, trial 7, 2026-12-28)


## Sigil

- The agent collects it only by walking or running over it, not from a distance.  (told)


## Second agent

- Some levels hold a second body, a clone.  The player can change control from one agent to the other at any time while the two are in
  line of sight of each other.  (told, attic-twins, 2026-12-30)
- That sight passes barred windows, fences, screens and closed gates.  (told, attic-twins; the windows confirmed in play, for the
  rest D thinks so)
- The agent left behind keeps its current state.  (told, attic-twins)  It goes on pressing its plate.  (played by D,
  attic-twins)  So it should also go on holding its object and blocking a beam.  (inferred)


## Freezing tech/

D decided on 2026-12-23 to freeze `tech/` while the exploration advisor is tested on two or three new puzzles.
`tech/` stays usable, but it is no longer extended for each new puzzle.  It changes only when a puzzle truly needs a
search and D agrees.  New game facts come here instead.

These parts of `tech/` serve the engine only.  **Never use them to reject an idea:**
- Time is not modelled.  A receiver relights at once, so nothing can be done during a charging delay.
- An object is at a named place or not.  Distances, run-ups and aim within a place are not modelled.
- Sideways reach and unwritten jumps are limited to 2.5 m.  Longer jumps are possible in play.
- Which supports an agent can jump from, and what a jump in place achieves, are narrower than in the game.
- Several cases are marked "not modelled" in the file headers.  They are not impossible.
