;;; Filename: problem-escort-mission.lisp

;;; Talos Principle puzzle 'Escort Mission' (Escape from the Pit Reawakened, Workshop,
;;; In the Realm of Misfit Adventures).  A corridor of bays divided by gated cross walls
;;; runs from the agent's start in the central hall to the goal bay at its east end.  The
;;; agent must reach the goal bay's plate (location14).  buzzer1 rolls back and forth along
;;; the corridor's middle line between the nearest closed gates or obstacles, pressing the
;;; plates it passes; the agent can slip through a gate while buzzer1 holds it open.  The
;;; tools are a box hovering over a floor blower, a connector, a jammer, a fan, a tray on a
;;; pedestal, and an axe for felling the tree that blocks buzzer1's way.
;;; Analysis: doc/problems/escort-mission/problem-analysis.txt.
;;; Spec record: doc/problems/escort-mission/spec-analysis.txt.
;;;
;;; Design notes:
;;; - The level is given by coordinates: walls, gates, screens and windows as segments, and
;;;   chosen standing spots as locations (three of them in the air over the floor blowers
;;;   and floor gears).  Walking, sight and beams are derived from them; no route is
;;;   authored.
;;; - Plates, gates, receivers, blowers and what hovers in their streams follow from where
;;;   the agent and objects are, recomputed after every action, so the state records only
;;;   those, plus switch1, the tree, and buzzer1.
;;; - Nothing requires racing buzzer1: the agent can always wait for it.  So buzzer1 is kept
;;;   as the stretch of path between its two current stops, not as a position, and each
;;;   plate in that stretch counts as pressed from time to time.
;;; - gate19's override logic lies outside the level: a hidden red beam (transmitter4 to
;;;   receiver5) passes two hidden gates, gate20 open while pressure-plate12 is pressed and
;;;   gate21 open while pressure-plate13 is empty; gate19 is open while receiver5 is dark.
;;;   So gate19 closes only while the goal plate is pressed with nothing on pressure-plate13
;;;   (the "Emergency Door Override").  The hidden parts sit far outside the level, boxed in
;;;   by four walls, so nothing in the level sees, walks past or jams them (modelled for the
;;;   second sigil, told by D, 2026-12-17).
;;; - Repeated situations are merged.


(in-package :ww)


(ww-set *problem-name* escort-mission)
(ww-set *problem-type* planning)
(ww-set *solution-type* first)
(ww-set *tree-or-graph* graph)


;;; Names follow doc/problems/escort-mission/escort-mission-level.drawio.  Walls numbered
;;; from wall32 are the diagram's unnamed outer and inner walls, caps across the ends of the
;;; double gates, and the end posts of gates with no wall in line to extend.
(define-types
  agent (agent1)
  buzzer (buzzer1)
  tree (tree1)
  axe (axe1)
  box (box1)
  connector (connector1)
  jammer (jammer1)
  fan (fan1)
  tray (tray1)
  pedestal (pedestal1 pedestal2)
  switch (switch1)
  floor-blower (floor-blower1 floor-blower2)
  floor-gears (floor-gears1)
  wall-blower (wall-blower1)
  ladder (ladder1 ladder2 ladder3 ladder4)
  pressure-plate (pressure-plate1 pressure-plate2 pressure-plate3 pressure-plate4
                  pressure-plate5 pressure-plate6 pressure-plate7 pressure-plate8
                  pressure-plate9 pressure-plate10 pressure-plate11 pressure-plate12
                  pressure-plate13)
  transmitter (transmitter1 transmitter2 transmitter3 transmitter4)  ;transmitter4 hidden
  receiver (receiver1 receiver2 receiver3 receiver4 receiver5)        ;receiver5 hidden
  hue (red blue)
  gate (gate1 gate2 gate3 gate4 gate5 gate6 gate7 gate8 gate9 gate10 gate11 gate12 gate13
        gate14 gate15 gate16 gate17 gate18 gate19 gate20 gate21)  ;gate20, gate21 hidden
  screen (screen1)
  open-window (window3 window4 window5)
  grated-window (window1 window2)
  wall (wall1 wall2 wall3 wall4 wall5 wall6 wall7 wall8 wall9 wall10 wall11 wall12 wall13
        wall14 wall15 wall16 wall17 wall18 wall19 wall20 wall21 wall22 wall23 wall24 wall25
        wall26 wall28 wall32 wall33 wall34 wall35 wall36 wall37 wall38 wall39 wall40 wall41
        wall42 wall43 wall44 wall45 wall46 wall47 wall48 wall49 wall50 wall51 wall52 wall53
        wall54 wall55 wall56 wall57 wall58 wall59 wall60 wall61 wall62 wall63  ;wall60-63 hidden
        fence1 fence2 fence3)
  location (location1 location2 location3 location4 location5 location6 location7
            location8 location9 location10 location11 location12 location13 location14
            location15 location16 location17 location18 location19 location20 location21
            location22 location23 location24 location25 location26 location27 location28
            location29 location30 location31 location32 location33 location34 location35
            location36 location37 location38 location39 location40 location41
            location42))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech walkability)
(include-tech visibility)
(include-tech beam-direct)   ;transmitter1-3 -> receiver1, receiver2, receiver4
(include-tech beam-relay)    ;connector1
(include-tech gate)
(include-tech plate)
(include-tech switch)
(include-tech step)          ;onto plates and floor blowers; stance on pressure-plate3
(include-tech jump)          ;onto box1's top and the pedestals
(include-tech ladder)
(include-tech pedestal)
(include-tech tray)
(include-tech box)
(include-tech jammer)
(include-tech wall-blower)
(include-tech floor-blower)
(include-tech floor-gears)   ;fan1 mounts on floor-gears1
(include-tech buzzer)
(include-tech jump-in-place) ;jumping in place breaks a beam (D, 2026-12-15); receiver2 tray-only below (D, 2026-12-16)
(include-tech tree)
(include-tech axe)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Properties of this puzzle
  (beam-plate pressure-plate3)  ;transmitter3's beam passes over it

  ;; Where things start
  (has-location agent1 location1)
  (has-location box1 location38)      ;hovering in floor-blower2's stream
  (has-location connector1 location30)
  (has-location jammer1 location27)
  (on jammer1 pedestal2)
  (has-location tray1 location32)
  (on tray1 pedestal1)
  (has-location fan1 location34)
  (has-location axe1 location29)

  ;; buzzer1 rolls along the corridor's middle line, starting between gate12 and gate13
  (buzzer-path buzzer1 (location33 (gate1 gate2) (gate4 gate5) location35 (gate6 gate7)
                        location3 location6 gate9 gate10 location42 gate12 location4 gate13
                        location31 gate14 location10 location11 location28 location13 gate16
                        gate17 location34 location7 gate18 screen1 gate19 location14))
  (buzzer-stretch> buzzer1 gate12 gate13)
  ;; buzzer1 pressing pressure-plate12 closes gate19 behind it and keeps rebounding onto the
  ;; plate, unless pressure-plate13 is pressed (told, D, 2026-12-18; gate19's hidden logic)
  (buzzer-trap> buzzer1 gate19 pressure-plate12 (pressure-plate13))
  (buzzer-jump> buzzer1 location3 location6 pedestal2)  ;across gate8 (told, D, 2026-12-16)
  (buzzer-jump-gate> pedestal2 gate8)
  (buzzer-jump> buzzer1 location42 gate12 pedestal1)  ;riding agent jumps to and from pedestal1 (told, D, 2026-12-15)
  ;; Riding agent jumps over a closed gate ending the stretch (told, D, 2026-12-15): each
  ;; landing is the nearest location one gate group beyond.  gate9 is too tall to clear.
  (buzzer-gate-jumps> buzzer1 ((gate1 west location33) (gate1 east location15)
                               (gate4 west location15) (gate4 east location35)
                               (gate6 west location35) (gate6 east location3)
                               (gate9 west location6)  (gate9 east location41)
                               (gate10 west location41) (gate10 east location42)
                               (gate12 west location2) (gate12 east location4)
                               (gate13 west location4) (gate13 east location31)
                               (gate14 west location31) (gate14 east location10)
                               (gate16 west location13) (gate16 east location8)
                               (gate17 west location8) (gate17 east location34)
                               (gate18 west location7) (gate18 east location22)))

  ;; Fixed positions
  (has-position tree1 location28)
  (has-position pedestal1 location32)
  (has-position pedestal2 location27)
  (has-position pressure-plate1 location3)
  (has-position pressure-plate2 location6)
  (has-position pressure-plate3 location2)
  (has-position pressure-plate4 location4)
  (has-position pressure-plate5 location5)
  (has-position pressure-plate6 location10)
  (has-position pressure-plate7 location11)
  (has-position pressure-plate8 location13)
  (has-position pressure-plate9 location8)
  (has-position pressure-plate10 location9)
  (has-position pressure-plate11 location7)
  (has-position pressure-plate12 location14)
  (has-position pressure-plate13 location12)
  (has-position floor-blower1 location33)
  (aimed-at floor-blower1 location39)
  (has-position floor-blower2 location31)
  (aimed-at floor-blower2 location38)
  (has-position floor-gears1 location35)
  (aimed-at floor-gears1 location40)
  (floor-stream-jumps> location40 (location23))  ;west over gate4 and gate5 to the nearest location there, holding something or not (told, D, 2026-12-18; was location15)
  (has-position wall-blower1 location16)  ;at the strip's west end, blowing east
  (aimed-at wall-blower1 location18)
  (apparatus-coords> switch1 487/20 37/5)  ;on the wall beside gate6, worked from the floor (D, 2026-12-14)

  ;; Ladders, each climbed one way
  (has-position ladder1 location23)
  (traverse-via> location23 ((ladder1)) location24)
  (has-position ladder2 location25)
  (traverse-via> location25 ((ladder2)) location26)
  (has-position ladder3 location21)
  (traverse-via> location21 ((ladder3)) location22)
  (has-position ladder4 location22)
  (traverse-via> location22 ((ladder4)) location21)

  ;; Through window5 the agent places objects on pressure-plate5 (3 m, beyond derived reach)
  (reach-via location19 () location5)

  ;; Fixed beams, with the locations each passes over
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (location36) receiver1)
  (coupled transmitter2 receiver2)
  (beam-via transmitter2 (location41) receiver2)
  (coupled transmitter3 receiver4)
  (beam-via transmitter3 (location37 location2) receiver4)
  ;; gate19's hidden override beam (design notes), through gate20 and gate21
  (coupled transmitter4 receiver5)
  (beam-via transmitter4 (gate20 gate21) receiver5)

  ;; Wiring.  gate3, gate4 and gate5 have no controller: each opens only while jammed.
  ;; wall-blower1, floor-blower2 and floor-gears1 always run.
  (controls ((receiver1)) gate1 inverted)
  (controls ((receiver1)) gate2 inverted)
  (controls ((switch1)) gate6 normal)
  (controls ((switch1)) gate7 normal)
  (controls ((pressure-plate1 pressure-plate2)) gate8 normal)
  (controls ((receiver2)) gate9 inverted)
  ;; Jumping in place breaks receiver2's beam only with box1 on the held tray, not by the
  ;; agent's own body (told, D, 2026-12-16): the game's solution needs box1 on the tray
  (jump-in-place-tray-load-only> receiver2)
  (controls ((receiver3)) gate10 normal)
  ;; buzzer1 passing connector1's beam from pressure-plate3 to receiver3 darkens receiver3,
  ;; so gate10 closes as buzzer1 reaches it and turns it back (told, D, 2026-12-16).  The
  ;; beam crosses buzzer1's line near x 43.7, east of location42, so an object at location42
  ;; keeps buzzer1 west of the crossing (told, D, 2026-12-16)
  (buzzer-beam-cut> gate10 (location42) location2 receiver3)
  (controls ((pressure-plate3)) gate11 normal)
  (controls ((pressure-plate4)) gate12 normal)
  (controls ((receiver4)) gate13 normal)
  (controls ((pressure-plate5)) gate14 normal)
  (controls ((pressure-plate6 pressure-plate7)) gate15 normal)
  (controls ((pressure-plate8)) gate16 normal)
  (controls ((pressure-plate9 pressure-plate10)) gate17 normal)
  (controls ((pressure-plate11)) gate18 normal)
  (controls ((receiver5)) gate19 inverted)        ;hidden override (see the design notes)
  (controls ((pressure-plate12)) gate20 normal)    ;hidden
  (controls ((pressure-plate13)) gate21 inverted)  ;hidden
  (controls ((pressure-plate12)) floor-blower1 normal)

  ;; Locations (diagram metres).  The last three are in the air, in the floor streams.
  (location-coords> location1 57 5/2)       ;central hall, inside the entrance
  (location-coords> location2 93/2 5)       ;pressure-plate3
  (location-coords> location3 55/2 11)      ;pressure-plate1
  (location-coords> location4 51 11)        ;pressure-plate4
  (location-coords> location5 75 17)        ;pressure-plate5
  (location-coords> location6 61/2 11)      ;pressure-plate2
  (location-coords> location7 103 11)       ;pressure-plate11
  (location-coords> location8 183/2 17)     ;pressure-plate9
  (location-coords> location9 189/2 17)     ;pressure-plate10
  (location-coords> location10 151/2 11)    ;pressure-plate6
  (location-coords> location11 157/2 11)    ;pressure-plate7
  (location-coords> location12 223/2 6)     ;pressure-plate13
  (location-coords> location13 87 11)       ;pressure-plate8
  (location-coords> location14 223/2 11)    ;pressure-plate12, the goal
  (location-coords> location15 10 4)        ;bay 9..17 at window3
  (location-coords> location16 10 2)        ;blower strip, in front of wall-blower1
  (location-coords> location17 24 4)        ;bay 17..25 at window4
  (location-coords> location18 24 2)        ;blower strip, end of wall-blower1's stream
  (location-coords> location19 72 17)       ;bay 65..73 at window5
  (location-coords> location20 24 15/2)     ;switch1
  (location-coords> location21 104 5)       ;foot of ladder3, landing of ladder4
  (location-coords> location22 106 5)       ;landing of ladder3, foot of ladder4
  (location-coords> location23 16 5)        ;foot of ladder1
  (location-coords> location24 18 5)        ;landing of ladder1
  (location-coords> location25 32 5)        ;foot of ladder2
  (location-coords> location26 34 5)        ;landing of ladder2
  (location-coords> location27 29 35/2)     ;pedestal2
  (location-coords> location28 85 11)       ;tree1
  (location-coords> location29 43/2 33/2)   ;axe1's start
  (location-coords> location30 77 5)        ;connector1's start
  (location-coords> location31 69 11)       ;floor-blower2
  (location-coords> location32 45 35/2)     ;pedestal1
  (location-coords> location33 3 11)        ;floor-blower1
  (location-coords> location34 100 11)      ;fan1's start
  (location-coords> location35 37/2 11)     ;floor-gears1
  (location-coords> location36 13 17)       ;north strip x 9..17
  (location-coords> location37 43 5)        ;south strip x 41..45
  (location-coords> location38 69 11 4)     ;over floor-blower2
  (location-coords> location39 3 11 10)     ;over floor-blower1
  (location-coords> location40 37/2 11 5)   ;over floor-gears1
  (location-coords> location41 37 17)       ;under transmitter2's beam (D, 2026-12-14)
  (location-coords> location42 42 11)       ;buzzer1's line between gate10 and the beam crossing

  ;; Fixed beam apparatus, on the wall behind each
  (apparatus-coords> transmitter1 169/10 17 11/10)  ;faces west; beam 1.1 m up (told, D, 2026-12-18)
  (apparatus-coords> receiver1 91/10 17 11/10)      ;faces east; beam 1.1 m up (told, D, 2026-12-18)
  ;; transmitter2's beam runs at 2.6 m, just above an agent standing on a box (2.5 m), so
  ;; nothing at location41 reaches it (told, D, 2026-12-15; was 2.4 m from D, 2026-12-14)
  (apparatus-coords> transmitter2 409/10 17 13/5)   ;faces west
  (apparatus-coords> receiver2 331/10 17 13/5)      ;faces east
  (apparatus-coords> transmitter3 411/10 5)   ;faces east
  (apparatus-coords> receiver3 411/10 33/2)   ;faces east
  (apparatus-coords> receiver4 649/10 5)      ;faces west
  (apparatus-coords> transmitter4 200 200)    ;hidden, far outside the level; faces east
  (apparatus-coords> receiver5 210 200)       ;hidden; faces west
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (has-chroma transmitter2 red)
  (has-chroma receiver2 red)
  (has-chroma transmitter3 blue)
  (has-chroma receiver3 blue)
  (has-chroma receiver4 blue)
  (has-chroma transmitter4 red)
  (has-chroma receiver5 red)

  ;; Pedestal tops
  (has-height pedestal1 5/2)  ;top within pickup reach from box1 (told, D, 2026-12-15); was 27/10
  (has-height pedestal2 1)  ;told, D, 2026-12-16; was 7/5

  ;; Gate heights (told, D, 2026-12-15): gate9 is taller than every other gate and keeps
  ;; the 4 m default; the rest stand 3 m, low enough to jump over from box1 riding buzzer1
  (has-height gate1 3)
  (has-height gate2 3)
  (has-height gate3 3)
  (has-height gate4 3)
  (has-height gate5 3)
  (has-height gate6 3)
  (has-height gate7 3)
  (has-height gate8 3)
  (has-height gate10 3)
  (has-height gate11 3)
  (has-height gate12 3)
  (has-height gate13 3)
  (has-height gate14 3)
  (has-height gate15 3)
  (has-height gate16 3)
  (has-height gate17 3)
  (has-height gate18 3)
  (has-height gate19 3)
  (has-height gate20 3)
  (has-height gate21 3)

  ;; Outer walls, the entrance passage, and the blower strip behind the south wall
  (wall-segment> wall32 1 19 113 19)
  (wall-segment> wall33 1 3 1 19)
  (wall-segment> wall34 113 3 113 19)
  (wall-segment> wall26 1 3 9 3)
  (wall-segment> wall35 43/4 3 93/4 3)      ;the strip's north wall, between window3 and window4
  (wall-segment> wall28 99/4 3 111/4 3)
  (wall-segment> wall36 25 3 267/5 3)
  (wall-segment> wall37 303/5 3 113 3)
  (wall-segment> wall38 267/5 7/5 267/5 3)
  (wall-segment> wall39 303/5 7/5 303/5 3)
  (wall-segment> wall40 9 1/2 25 1/2)
  (wall-segment> wall24 9 1/5 9 16/5)
  (wall-segment> wall25 25 1/5 25 16/5)

  ;; Cross walls either side of each 8 m opening (y 7 to 15), each running to the moving part
  ;; of its gate
  (wall-segment> wall14 9 3 9 37/5)
  (wall-segment> wall1 9 73/5 9 19)
  (wall-segment> wall12 17 71/10 17 147/20)  ;above window1
  (wall-segment> wall2 17 73/5 17 19)
  (wall-segment> wall15 25 3 25 37/5)
  (wall-segment> wall3 25 73/5 25 19)
  (wall-segment> wall16 33 3 33 37/5)
  (wall-segment> wall4 33 73/5 33 19)
  (wall-segment> wall17 41 3 41 37/5)
  (wall-segment> wall5 41 73/5 41 19)
  (wall-segment> wall13 49 71/10 49 147/20)  ;above window2
  (wall-segment> wall6 49 73/5 49 19)
  (wall-segment> wall18 65 3 65 37/5)
  (wall-segment> wall7 65 73/5 65 19)
  (wall-segment> wall19 73 3 73 37/5)
  (wall-segment> wall20 81 3 81 7)
  (wall-segment> wall8 81 15 81 19)
  (wall-segment> wall21 89 3 89 37/5)
  (wall-segment> wall9 89 73/5 89 19)
  (wall-segment> wall22 97 3 97 37/5)
  (wall-segment> wall10 97 73/5 97 19)
  (wall-segment> wall23 105 3 105 37/5)
  (wall-segment> wall11 105 73/5 105 19)

  ;; Caps across each end of the double gates, standing for the end posts of both halves
  (wall-segment> wall41 89/10 37/5 91/10 37/5)
  (wall-segment> wall57 89/10 73/5 91/10 73/5)
  (wall-segment> wall43 169/10 147/20 171/10 147/20)
  (wall-segment> wall58 169/10 73/5 171/10 73/5)
  (wall-segment> wall45 249/10 37/5 251/10 37/5)
  (wall-segment> wall59 249/10 73/5 251/10 73/5)
  (wall-segment> wall60 195 195 215 195)      ;box around the hidden override parts
  (wall-segment> wall61 215 195 215 205)
  (wall-segment> wall62 215 205 195 205)
  (wall-segment> wall63 195 205 195 195)

  ;; Walls on y 15 from the cross walls to gate3 and gate8, over their end posts
  (wall-segment> wall42 9 15 47/5 15)
  (wall-segment> wall44 83/5 15 17 15)
  (wall-segment> wall46 25 15 127/5 15)

  ;; End posts of gates with no wall in line
  (wall-segment> wall47 73 73/5 73 15)        ;gate14, under window5
  (wall-segment> wall48 45 3 45 17/5)         ;gate11
  (wall-segment> wall49 45 33/5 45 7)
  (wall-segment> wall50 73 7 367/5 7)         ;gate15
  (wall-segment> wall51 403/5 7 81 7)
  (wall-segment> wall52 163/5 15 33 15)       ;gate8
  (wall-segment> wall53 110 8 110 42/5)       ;screen1
  (wall-segment> wall54 110 68/5 110 14)
  (wall-segment> wall55 551/5 8 551/5 42/5)   ;gate19
  (wall-segment> wall56 551/5 68/5 551/5 14)

  ;; Iron fences: the south strip x 41..45 and the goal bay's sides
  (wall-segment> fence3 41 7 45 7)
  (wall-segment> fence1 110 14 113 14)
  (wall-segment> fence2 110 8 113 8)
  (fence fence1)
  (fence fence2)
  (fence fence3)

  ;; Windows.  window1 and window2 fill the cross walls' south pieces at x 17 and x 49.
  (window-segment> window1 17 29/10 17 71/10)
  (window-segment> window2 49 29/10 49 71/10)
  (window-segment> window3 9 3 43/4 3)
  (window-segment> window4 93/4 3 25 3)
  (window-segment> window5 73 15 73 19)

  ;; Gates and screen1, their moving parts between the end posts
  (gate-segment> gate1 89/10 37/5 89/10 73/5)
  (gate-segment> gate2 91/10 37/5 91/10 73/5)
  (gate-segment> gate3 47/5 15 83/5 15)
  (gate-segment> gate4 169/10 147/20 169/10 73/5)
  (gate-segment> gate5 171/10 147/20 171/10 73/5)
  (gate-segment> gate6 249/10 37/5 249/10 73/5)
  (gate-segment> gate7 251/10 37/5 251/10 73/5)
  (gate-segment> gate8 127/5 15 163/5 15)
  (gate-segment> gate9 33 37/5 33 73/5)
  (gate-segment> gate10 41 37/5 41 73/5)
  (gate-segment> gate11 45 17/5 45 33/5)
  (gate-segment> gate12 49 147/20 49 73/5)
  (gate-segment> gate13 65 37/5 65 73/5)
  (gate-segment> gate14 73 37/5 73 73/5)
  (gate-segment> gate15 367/5 7 403/5 7)
  (gate-segment> gate16 89 37/5 89 73/5)
  (gate-segment> gate17 97 37/5 97 73/5)
  (gate-segment> gate18 105 37/5 105 73/5)
  (gate-segment> gate19 551/5 42/5 551/5 68/5)
  (gate-segment> gate20 204 199 204 201)      ;hidden
  (gate-segment> gate21 206 199 206 201)      ;hidden
  (screen-segment> screen1 110 42/5 110 68/5)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; GOAL ;;;;


;;; The agent reaches the goal bay's plate, under sigil1.
(define-goal
  (has-location agent1 location14))
