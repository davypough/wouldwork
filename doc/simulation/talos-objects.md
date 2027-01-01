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
- **Pillar** (`Wall 0 5xH`): a 0.5 m piece.  Not drawn; runs join through it.  A span entered
  by hand in a names file (a window, an opening) ends at a pillar's face, not its centre
  (*file*, escort-mission window4, whose pillar blocked a line at its end, 2026-12-13).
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
- **Barred opening** (a `Fence_2x1` or longer set in an opening of a wall, with no gap): an iron fence, not a grated
  window.  Its bars stop beams (*told*, D, 2027-01-01, to-the-fortress fence1 and fence5).  The same holds for fence
  pieces lying flat overhead (flat-fence1).  List it as a fence with its base height, not under `windows`, since the
  scripts let beams through every window.
- **Open window built from fences** (a low `Fence_2x1`, top 1.1 m, with a second `Fence_2x1` hung
  upside down above it, 2.1-3.1 m): the gap between them is an open window.  Beams and jamming
  signals pass (*told*, leap-of-faith plate corridor); the agent cannot pass but can reach through
  (*told*, D, 2026-12-13).  There are only two kinds of window, open and grated.  A flipped piece has a large X/Y part in its rotation and hangs
  from its translation.  `talos-level-drawio.py` draws the pair as a window.
- **Big wall tile** (`Big Wall Tile`, `Big Wall Tile Entrance`; `DB_Meshes`): decorated outer-wall
  slabs, set back to back to make a thick outer wall; the entrance one holds the entrance screen.  No
  size in the file, so the script does not draw them.  In escort-mission their inner faces lie on
  the line where the cross walls end and the invisible bars stand (*file*); the names file records
  that line as `walls`.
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
  It can also hang above a passage and come down into it.  While it is up, the agent passes under it;
  lowered, it closes the lower half of the passage and leaves the upper half free (*told*, D, 2026-12-25,
  guillotine lowering-fence1).  The height of its base in the level file tells the two kinds apart: there
  2.2 m above the ground, but at floor level for lowering-fence2, which stands on it and sinks (*file*).
- **Gate with no controller** (`EditorPlasmaDoor` with no `Activators`): opens only with a
  jammer (*told*, leap-of-faith gate3 and gate4).
- **Locked gate** (`EditorLockedGate`), named locked-gate<n>: a gate of iron bars, 3.2 m high in garden-paradox (*seen*).
  `Gate Key` gives the ActorID of its key (*file*).  Closed, its bars stop beams, jamming and selection (*told*, D,
  2026-12-27).  The drawing script does not draw it.  No tech type.
- **Key** (`EditorGateKey`), named key<n>: place from the file (*file*).  How it behaves: `doc/talos-object-rules.md`,
  *Locked gate and key*.  No tech type.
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
  Colour from the class.  It faces along its rotated local +Z axis (*confirmed*:
  the six facings of intersect, and every wired beam between separate fixtures in eight level files,
  2026-12-21).  Mounted ones sit about 25 cm from their wall (*file*, intersect).  The check list flags
  one that the file has facing a wall within 50 cm, or pointing up or down.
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
- **Floor blower** (`EditorFan` with its stream pointing up, i.e. no tilt in its rotation;
  `tech/floor-blower.lisp`): stream `Stream Size` X cm up from the floor (*file*, escort-mission
  floor-blower1..2).  `Cover Type` `Fixed` marks a fixed blower.  An upward `EditorFan` with no
  `Cover Type` set is instead bare **floor gears** (tech `floor-gears`): it blows only with a fan
  mounted on it (*told*, D, 2026-12-13, escort-mission floor-gears1).  Escort-mission's box1 starts
  on floor-blower3.
  The agent can jump off at various heights in the stream, by stacking boxes in it, and by using the ghost
  agent holding the tray with the agent or boxes stacked on top (*told*, D, 2026-12-21, cloud-bouncer).
- **Mine** (`Mine`), named stationary-mine<n>, or mine<n> when it patrols: a dark sphere with a red light on the floor
  (*confirmed*, leap-of-faith stationary-mine1).  Its `EditorPathMarker`s give its patrol path;
  markers standing on the mine mean it does not patrol (*file*).  One that patrols (garden-paradox mine1 and mine2) rolls
  along its path at 3 m/s, turns back at a closed gate, and stops while jammed (*told*, D, 2026-12-27; speed read from the
  console); tech/ has no type for it.  The rest was told of the stationary kind, by D (2026-12-07):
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
  A jammer jams one target at a time (*told*, D, 2026-12-14; tech/ has it as `(jamming jammer $target)`).
- **Time recorder** (`TimeRecorder`): a box with dials on a wooden stand (*confirmed*,
  recorder1); fixed in place (*told*).
- **Pedestal built from walls**: a raised block whose edges are `Wall 3x6 e` pieces sunk into the
  floor, with no actor of its own; recorded as an `extra` object (kind platform) standing by
  itself, its edges ignored (*told*, escort-mission pedestal2, top 1.4 m, holding jammer1).
- **Open window in a wall piece** (`Wall Window LxH` static mesh, e.g. `Wall Window 3x3`; not a
  `WindowMeshActor`): an opening with no grate.  The agent cannot pass, but can reach through it
  and place objects beyond (*told*, escort-mission window5, by pressure-plate5); beams pass.  The
  script does not read this mesh: the piece above it is read as a wall down to the floor, so a names
  file ignores that piece and lists the opening under `windows`.  Its length is the piece's length
  times its Scale3D Y (*file*).
- **Open window under a hung fence**: a gap at the foot of a wall with an iron fence hung above it
  (about 1.7 m clear): blocks passage, but objects can be placed through it (*told*,
  escort-mission window3 and window4).  Recorded as a window in the names file.
- **Platform** (`EditorPlatform`), named pedestal<n>: a rectangular pedestal about 0.8 m high; in
  leap-of-faith a tray rests on it, with no separate actor in the file (*told*).  Told by D
  (2026-12-07): it is like a box with a fixed location and height; the agent jumps onto it and
  down from it within the same height limits as a box.  Tech type `pedestal`
  (`tech/pedestal.lisp`, 2026-12-07): height 1 unless `has-height` overrides it; objects rest on
  and are picked up from its top; it blocks beams below its top but not walking.
  In cloud-bouncer the same class, with its base at floor level, is a **tray** lying directly on the
  ground, with no pedestal (*told*, D, 2026-12-21); name it tray<n>.  Tell them apart by a look.
- **Fan** (`EditorFanCover`), named fan<n>: a carryable fan, tech type `fan` (*told*, D,
  2026-12-13, escort-mission fan1).  Mounted, it is a round orange cage over blades, with a latch at each
  corner (*seen*, to-the-fortress, 2027-01-01).  A blower with `Cover Type` `Attached` holds a fan that can be taken
  off: aimed at it, the game offers "Detach Fan" (*seen*, same).  Name such a blower as gears (wall-gears<n>).
- **Angled gears** (`EditorFan` with a `Stream Angle`), named angled-gears<n>, or angled-blower<n> when its cover is
  fixed: a flat orange plate beside a tilted gear housing.  With no `Cover Type` it is bare gears that need a fan
  (*seen*, to-the-fortress).  It points along its rotated local +X, tilted up by `Stream Angle` (*file*, agrees with the
  pictures).
- **Buzzer** (`PassiveMine`), named buzzer<n> (*told*, D, 2026-12-13, escort-mission buzzer1):
  patrols its path markers back and forth, and rebounds from a closed gate (or a standing pine);
  passes screens (*told*, 2026-12-07).  A box can be placed on top of it, and is then a support for
  other objects.
- **Box** (`Cube`), named box<n>: a box (*told*, escort-mission box1).
- **Switch** (`EditorSwitch`), named switch<n>: wall-mounted (escort-mission switch1, 2 m up).
- **Tree** (`PineDestruction`), named tree<n>: while it stands it blocks a buzzer, as a gate does,
  and a beam in its path; not the agent or objects; cut down with an axe (*told*, escort-mission
  tree1).
- **Axe** (`TalosAxe`), named axe<n>: lies on the floor; cuts down a tree (*told*, escort-mission
  axe1).
- **Gun** (`EditorAutoTurret`), named gun<n>, tech type `gun`: a gatling gun on a yellow wall bracket, with a red aiming
  line (*seen*, guillotine gun1..3).  It faces along its rotated local +X (*file*, agrees with the pictures).
  `Min Yaw` and `Max Yaw` give how far it turns, `Fire Range` and `Max Kill Range` its reach in cm (*file*).
  A `Max Kill Range` of 0 means that it kills as far as it fires (*told*, D, 2026-12-27, garden-paradox gun1).
- **Horizontal screen** (`EditorPlasmaBarrier` rotated to lie flat; guillotine screen2): fills holes in a floor
  (*seen*).  Scripts cannot draw it as a line.
- **Second agent** (`TalosCharacter`), named agent2: a white robot body (*file*, *seen*, attic-twins).  The diagram script does not draw
  it; a build script adds it as an `extra` of kind agent.  How it behaves: `doc/talos-object-rules.md`, *Second agent*.
- **Latch built from hidden devices**: a plate wired to a trapdoor far outside the puzzle, with a box on it above a second plate.  One
  press drops the box, and the second plate then stays pressed.  So follow an `Activators` entry that leads outside the puzzle: it tells
  a press that must be held from one that is enough once (*file*, inferred, attic-twins).
- **Unknown class**: the script draws one as an orange
  diamond at its translation; check size and behaviour when first met.


## Not part of the puzzle

- **Trigger volume** (`DetectorArea`): invisible; one stands in intersect's entrance
  (*confirmed*, nothing seen there).  Ignored.
- **Wire marker** (`PuzzleEditorWireMarker`): the visible cables between devices.  The
  wiring itself is read from `Activators`.  Ignored.
- **Collectibles** (`PuzzleEditorTetromino`, stars) and their signs: drawn grey, not part
  of the puzzle, though one may control a lowering fence (intersect: tetromino 810).
- **Destructible ivy** (`DestructableIvy`): ignored.
- **Accessories** are not Talos objects: they do nothing in the puzzle (*told*, D, 2026-12-13,
  escort-mission).  Torches (`MedievalTorch_01`), light sources, water pools (`EditorWater`), signs
  (`QRCodePlaceholder`), iron fences standing on wall tops, low rims along pool edges, and the
  edge pieces of a pedestal built from walls (`Wall 3x6 e`).  A names file lists such wall and fence
  pieces under `ignore`, so they are not drawn.
- **Invisible wall** (`InvisibleWall`): in leap-of-faith, horizontal bars 0.6 m thick lying on
  the outer wall tops (rotation turns local Z level; `Scale3D` Z = length in m) (*file*).  They
  add nothing to the wall line.  Ignored.  In escort-mission (*told*, D, 2026-12-13): upright bars on the wall tops,
  blocks on the wall tops at ladder crossings (they do not stop the crossing), and small blocks on
  the floor are all accessories.
