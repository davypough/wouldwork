# Talos Object Catalog

What each kind of object looks like in the game, how a Workshop level file gives its place
and size, and how it treats walking, reach and beams.  For the mapping steps that use this,
see `doc/diagram-advisor.md`; for the design reasoning, `mapping-design.md`.  How an item operates in
a puzzle (selection, pairing, gates opening) is in the `tech/` files.

Status of each rule: *confirmed* (measured or seen in game), *told* (D), *file* (read from
the level file, not yet checked in game).  Units: game centimetres; X/Y ground plane, Z
height.  Classes are given without the `BP_` prefix and `_C` suffix.  Display names are
partly French and unreliable for colour: use the class.


## Walls and their parts

- **Wall** (`ScheduledStaticMeshActor`, display name `Wall LxH ...`, e.g. `Wall 4x3`,
  `Wall 8x6 Door Arch b`).  Size in metres from the name, times `Scale3D` (Y for length, Z
  for height); top height also adds the translation's Z.  Pivot at the centre, length along
  local Y; pieces join end to end on the 100 cm grid.  Holds for `DB_WallSegments` and
  `DB_Meshes` pieces (*confirmed*, gate1 and receiver1 walls of intersect, about 15 cm).
  Blocks walking, reach and beams.  An agent on a box reaches over one no higher than the box
  (*told*, D, 2026-12-10).
- **Pillar** (`Wall 0 5xH`): a 0.5 m piece.  Not drawn; runs join through it.
- **Column** (`Column 0 ...`, often `Scale3D` 2): a round stone column standing at a
  wall-piece joint, or at the end of an opening (*confirmed*).  No size in the file.  Treat
  as solid where it stands; an opening between two columns is open.
- **Iron fence** (`Fence_LxH`): vertical iron bars on a stone sill.  Same geometry as a
  wall.  It is not a wall: sightlines pass it, beams do not (*told*, D, 2026-12-11).  For
  sight it acts as a closed gate, so terminus selection sees through it, while jamming and a
  mine's sight stop at it.  For walking, reach and jumps it acts as a wall, and its height
  defaults as a wall's (*told*, same day).  An arch over a fence is just a fence (*told*).
  The scripts draw a fence as its own run (fence1, ...), and a wall with a fence on top as a
  wall run and a fence run whose base is the wall's top; the check list asks which it is where
  a fence meets a wall.  A spec declares a fence as a wall and marks it `(fence <wall>)`.
  Sizeless `Fence` meshes (no `LxH`) are trim and are not drawn.
- **Window from fences** (a low `Fence_2x1`, top 1.1 m, with a second `Fence_2x1` hung upside
  down above it, 2.1-3.1 m): passes beams and jamming signals, not the agent or reach (*told*,
  leap-of-faith plate corridor).  A flipped piece has a large X/Y part in its rotation and hangs
  from its translation.  `talos-level-drawio.py` draws the pair as a window.
- **Decor in a wall line** (e.g. `Altair roman`, a brick shrine with a blind niche):
  no size in the file.  Counts as wall where it fills a gap (*confirmed*, intersect's
  south boundary, by photo-mode camera).  The check list reports such gaps.
- **Decoration** (ivy, `Painted Wall`, `Ruined Wall`, canopy roofs and trims, curbs, floors,
  trees, statues): not drawn.  A painted or ruined wall can still stand somewhere that
  matters; if one does, settle it by a look.


## Openings and screens

- **Window** (`WindowMeshActor`): a grate set in a wall above a brick sill.  Length
  `Grate Size` m, centred (*file*).  Every window passes beams, grated or not; a grated
  window blocks walking, reach and objects (*told*).  An ungrated one lets the agent reach
  through (*told*, claustro-topo window1, 2026-12-09).  Tech types `grated-window` and
  `open-window`.
- **Gate** (`EditorPlasmaDoor`): a coloured field between two posts.  Runs from its
  translation along local -Y for `Scale3D` Y cm (*confirmed*, gate1: file -4460 to -4140,
  seen -4444 to -4166 between the posts).  Wiring: `Activators`, `Boolean Operator`.  When
  closed it blocks walking and beams but not selection (*confirmed*, intersect).
- **Entrance screen** (`EditorPlasmaBarrier`; tech type `screen`): a purple translucent field
  between posts.
  The puzzle is found by its `Puzzle Name`.  Runs from its translation along local -Y for
  `Scale3D` Y m (*confirmed*, intersect entrance: file -4773 to -4633, seen -4772 to
  -4637).  The agent passes; objects do not, so no object is carried into or out of the
  puzzle through it (*told*).
- **Lowering fence** (`EditorLoweringFence`): a fence that sinks into a slot in the floor
  when its controller is active (`Activators`).  4 m, centred, column to column
  (*confirmed*, intersect: seen lowered between the columns at -2002 and -1602).  Raised,
  it acts as an iron fence.
- **Gate with no controller** (`EditorPlasmaDoor` with no `Activators`): opens only with a
  jammer (*told*, leap-of-faith gate3 and gate4).
- **Screen inside a puzzle** (`EditorPlasmaBarrier` without a Puzzle Name; tech type `screen`):
  the same rule as the entrance screen, agent passes, objects do not (*told*, leap-of-faith
  screen1-4).  Exceptions: mines and buzzers pass too (*told*, D, 2026-12-07).  An object a
  blower's stream carries into a screen stops at the location in front of it, and stays there
  whether the blower is on or off (see Wall blower).
  A **recorder-impassable** screen is specially marked: a recording stops at once if the ghost
  or the agent passes through it.  It is a deviation from the normal rules (*told*, D,
  2026-12-09, leap-of-faith screen4); a normal screen leaves the recording running.


## Apparatus

- **Transmitter** (`EnergyEmitter_Red` / `_Blue`): wall-mounted, sends a beam of its colour.
  Colour from the class.  Facing is not in the file's rotation: it is taken as away from
  the nearest wall (*file*; intersect's fixtures all sit about 25 cm from their wall).  The
  check list flags a fixture more than 50 cm from a wall, or with a second wall within 1 m.
- **Receiver** (`EnergyReceiver_Red` / `_Blue`): a toothed disc on a wall, glowing its
  colour when lit, with a cable to the device it controls (*confirmed*, receiver1).  Colour and
  facing as for transmitters.
- **Connector** (`EditorEnergyConnector`): an orange tripod (*confirmed*, connector 798).  Starting
  place from the file.  A `Stationary` class cannot be moved.  Placed or carried, its body
  blocks beams; carried, it keeps its pairings but sends no beam (see `operations.md`,
  *Game behaviour*).  An agent on a box can select whatever it sees from up there, over a low
  wall (*told*, D, 2026-12-10).
- **Pressure plate** (`PressurePlate`): place from the file (*file*).  It holds one object at a
  time, unlike a location: an object on it must be removed before another can take its place
  (*told*, D, 2026-12-07).
- **Ladder** (`EditorLadder`): place from the file; `Num Of Segments`, top at the
  translation's Z (*file*).  On a wall face, a one-way crossing of that wall (*confirmed*,
  corner-topo ladder1, 2026-12-05; ladder2 *told*): facing the ladder, "Climb ladder" (E)
  carries the agent up, over the top and down the far side in one uncontrolled move of about
  2 s, ending about 1.2 m out from the far face.  No stop on top, so a wall top is not a
  standing place.  Empty hands only: holding a connector, the game says "Drop the tool first".
  Nothing marks the far face, so the crossing goes only from the ladder's side.
- **Wall blower** (`EditorFan` on a wall; `tech/wall-blower.lisp`): a square orange-grilled housing on a wall (*confirmed*, wall-blower1).  The
  stream runs along the rotated local +Z axis (local X gave a wrong direction), `Stream Size` X
  cm long, Y by Z cm across (*confirmed* direction, leap-of-faith wall-blower1).  While its controller
  is active it blows any object in front of it along the stream; the stream does not block
  beams (*told*).  A screen across the stream stops every object but an agent or a mine (and a
  buzzer); a spec names the location in front of the first such screen with
  `(screen-stop <blower> <location>)`.  An agent passes on to the stream's end, but its held
  cargo stops at the screen; a box riding a mine is left there too (*told*, D, 2026-12-07).
  A closed gate across the stream stops everything, an agent or a mine included; when it opens
  with the blower still on, the stream carries it on to the end (*told*, D, 2026-12-09).  A
  spec names the gate and the location in front of it with `(gate-stop <blower> <gate> <location>)`.
- **Mine** (`Mine`), named stationary-mine<n>: a dark sphere with a red light on the floor
  (*confirmed*, leap-of-faith stationary-mine1).  Its `EditorPathMarker`s give its patrol path;
  markers standing on the mine mean it does not patrol (*file*).  Told by D (2026-12-07):
  - It is a movable object anchored to one location, and returns there whenever it has been moved
    from it.  It moves only when a blower blows it, never on its own.
  - While active it explodes when the agent comes within `Turret Detonation Range` cm (500) of its
    current position along a clear line, sending the agent back to the last checkpoint, so the
    agent cannot approach it.  A jammer deactivates it while jamming it.
  - A blower's stream carries it straight to the stream's endpoint, through screens; nothing at a
    location in between stops it (an agent there is killed).  It returns to its anchor when the
    blower stops.  Its weight presses a pressure plate at the endpoint.
  - Its body blocks beams.  It never blocks the movement of the agent or another object through
    its location; deactivated, it is like any other object at a location.
  Told by D, later the same day:
  - It kills only an agent at its own elevation level, at rest or passing: an agent standing on a
    box at elevation 1 is immune.  While active it kills an agent within range at any time, on
    the way out or back; deactivated, it kills nobody.
  - Only a box can ride it: the agent can put or drop a box on it, even as it passes, and the box
    moves with it.  A jammer or any other object cannot ride it.
  - Jamming lasts only while the jammer sees it: blown out of the jammer's sight (eg behind a
    wall) it reactivates, and deactivates again on coming back into sight.
  - Blown to a pressure plate that something occupies (the agent standing on it), it stops at the
    plate's location beside it, and is blown onto the plate as soon as that object moves off.
  Tech type `stationary-mine`, `tech/stationary-mine.lisp` (2026-12-07), a `threat`; dropping a box
  onto it mid-ride is not modelled (the ride happens within one step).
- **Jammer** (`EditorJammer`): can be picked up and relocated; opens gates and disables mines;
  its body blocks a beam, as the agent's does (*told*).  Jamming runs along a sightline with no
  range limit: windows and screens pass it, walls, fences and closed gates stop it, and any
  visible part of a gate can be jammed (*told*, leap-of-faith).  It can also jam any blower it has a
  sightline to, unless the blower is shielded (*told*, D, 2026-12-09).  To start a jam, the agent
  must see the target itself, and so must the place where the jammer goes (*told*, D, 2026-12-10).
- **Time recorder** (`TimeRecorder`): a box with dials on a wooden stand (*confirmed*,
  recorder1); fixed in place (*told*).
- **Platform** (`EditorPlatform`), named pedestal<n>: a rectangular pedestal about 0.8 m high; in
  leap-of-faith a tray rests on it, with no separate actor in the file (*told*).  Told by D
  (2026-12-07): it is like a box with a fixed location and height; the agent jumps onto it and
  down from it within the same height limits as a box.  Tech type `pedestal`
  (`tech/pedestal.lisp`, 2026-12-07): height 1 unless `has-height` overrides it; objects rest on
  and are picked up from its top; it blocks beams below its top but not walking.
- **Not yet met in a level file**: switches, cubes, turrets, buzzers (a buzzer passes screens,
  *told*).  The script draws them as orange diamonds at their translation; check size and
  behaviour when first met.


## Not part of the puzzle

- **Trigger volume** (`DetectorArea`): invisible; one stands in intersect's entrance
  (*confirmed*, nothing seen there).  Ignored.
- **Wire marker** (`PuzzleEditorWireMarker`): the visible cables between devices.  The
  wiring itself is read from `Activators`.  Ignored.
- **Collectibles** (`PuzzleEditorTetromino`, stars) and their signs: drawn grey, not part
  of the puzzle, though one may control a lowering fence (intersect: tetromino 810).
- **Destructible ivy** (`DestructableIvy`): ignored.
- **Invisible wall** (`InvisibleWall`): in leap-of-faith, horizontal bars 0.6 m thick lying on
  the outer wall tops (rotation turns local Z level; `Scale3D` Z = length in m) (*file*).  They
  add nothing to the wall line.  Ignored.
