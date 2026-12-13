;;; Filename: problem-leap-of-faith.lisp

;;; Talos Principle puzzle 'Leap of Faith' (Escape from the Pit Reawakened, Workshop, World 5).
;;; The agent must reach sigil1 behind gate1.  gate1 opens while receiver1 is lit, receiver1
;;; is lit while gate2 is open, and gate2 opens while pressure-plate1 is pressed.  Pressing the
;;; plate starts wall-blower1, which carries stationary-mine1 onto the plate, killing any
;;; agent near it that no jammer protects.  The tools are one jammer, one tray on a pedestal,
;;; and a recorder allowing two recordings.
;;; Analysis: doc/problems/leap-of-faith/problem-analysis.txt.
;;; Spec record: doc/problems/leap-of-faith/spec-analysis.txt.
;;;
;;; Design notes:
;;; - The level is given by coordinates: walls, gates, screens and windows as segments, and a
;;;   few chosen standing spots as locations.  Walking, sight, jams and mine danger are all
;;;   derived from them by the included technologies; no route is authored.
;;; - Plates, gates, the receiver, the blower and the mine's position follow from where the
;;;   agents and objects are, recomputed after every action, so the state records only those.
;;; - The recorder's ghost and the copies of the objects it handles are ordinary objects
;;;   (agent1*, jammer1*, tray1*).  Their actions interleave with the live agent's, and every
;;;   action of either counts as one step.
;;; - screen4 ends an open recording when the ghost or the agent passes it.
;;; - Setting the jammer down without jamming is offered only where no jam is possible.
;;; - Repeated situations are merged.  A recording that could not be replayed is rejected
;;;   at its failing step, so it never displaces a valid route to the same situation.


(in-package :ww)


(ww-set *problem-name* leap-of-faith)
(ww-set *problem-type* planning)
(ww-set *solution-type* min-length)
(ww-set *tree-or-graph* graph)
(ww-set *depth-cutoff* 26)  ;the minimum plan length (acceptance search after pedestal fix O1, 2026-12-12)
(ww-set *max-recorder-cycles* 2)
(ww-set *recorder-prefix-pruning* t)


;;; Names follow doc/problems/leap-of-faith/leap-of-faith-level.drawio.  The starred objects
;;; are the recorder's ghost and the copies it handles.
(define-types
  agent (agent1 agent1*)
  jammer (jammer1 jammer1*)
  tray (tray1 tray1*)
  pedestal (pedestal1)
  recorder (recorder1)
  stationary-mine (stationary-mine1)
  wall-blower (wall-blower1)
  pressure-plate (pressure-plate1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (red)
  gate (gate1 gate2 gate3 gate4)
  screen (screen1 screen2 screen3 screen4)
  grated-window (window1 window2)
  wall (wall1 wall2 wall3 wall4 wall5 wall6 wall7 wall8 wall9 wall10 wall11 wall12 wall13
        wall14 wall15 wall16 lowering-fence1)
  location (location5 location7 location9 location10 location11 location12 location13
            location14 location15 location18))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech walkability)
(include-tech visibility)
(include-tech beam-direct)  ;transmitter1 -> receiver1
(include-tech gate)
(include-tech plate)
(include-tech step)  ;the agent steps onto pressure-plate1
(include-tech jump)  ;onto pedestal1 and onto a held tray
(include-tech pedestal)
(include-tech tray)
(include-tech jammer)
(include-tech wall-blower)
(include-tech stationary-mine)
(include-tech recorder)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Properties of this puzzle
  (shielded wall-blower1)          ;wall-blower1 cannot be jammed
  (recording-barrier screen4)      ;passing screen4 ends an open recording
  (jam-dominates-put jammer1)      ;set down unjamming only where nothing can be jammed
  (jam-dominates-put jammer1*)

  ;; Where things start.  The ghost and its copies appear only when the recorder starts.
  (has-location agent1 location5)
  (has-location jammer1 location12)
  (has-location tray1 location14)
  (on tray1 pedestal1)
  (has-location stationary-mine1 location11)
  (anchored-at stationary-mine1 location11)

  ;; Fixed positions
  (has-position pedestal1 location14)
  (has-position recorder1 location15)
  (has-position pressure-plate1 location10)
  (has-position wall-blower1 location11)  ;on wall1, facing south down x 19
  (aimed-at wall-blower1 location10)
  (stream-width wall-blower1 37/25)        ;1.48 m (level file), inside the plate corridor

  ;; Wiring.  gate3 and gate4 have no controller: each is open only while jammed.
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 () receiver1)
  (controls ((receiver1)) gate1 normal)
  (controls ((pressure-plate1)) gate2 normal)
  (controls ((pressure-plate1)) wall-blower1 normal)

  ;; Locations (diagram metres)
  (location-coords> location5 19 2)      ;entrance strip
  (location-coords> location7 8 6)       ;strip, outside screen1
  (location-coords> location9 32 28)     ;east corridor, outside screen2
  (location-coords> location10 19 24)    ;pressure-plate1
  (location-coords> location11 19 47)    ;stationary-mine1's start
  (location-coords> location12 4 48)     ;west corridor beyond gate4, jammer1's start
  (location-coords> location13 33/2 17)  ;sigil1, the goal
  (location-coords> location14 34 48)    ;east corridor beyond gate3, pedestal1
  (location-coords> location15 19 8)     ;recorder1
  (location-coords> location18 6 17)     ;west corridor, south of gate4

  ;; The fixed red beam across the box's north half, through gate2
  (apparatus-coords> transmitter1 141/10 21)  ;faces east
  (apparatus-coords> receiver1 239/10 21)     ;faces west
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)

  ;; Outer walls and the central area's walls.  The south wall's gap at x 17-21 is the
  ;; puzzle entrance.
  (wall-segment> wall1 1 49 37 49)
  (wall-segment> wall2 1 1 1 49)
  (wall-segment> wall3 31 29 31 49)
  (wall-segment> wall4 37 1 37 49)
  (wall-segment> wall5 7 7 7 47)
  (wall-segment> wall6 29 29 31 29)
  (wall-segment> wall7 31 7 31 27)
  (wall-segment> wall14 9 7 31 7)
  (wall-segment> wall15 1 1 17 1)
  (wall-segment> wall16 21 1 37 1)

  ;; The box (x 14-24, y 15-23).  lowering-fence1 is never lowered.
  (wall-segment> wall8 14 23 18 23)
  (wall-segment> wall9 14 15 14 23)
  (wall-segment> wall10 20 23 24 23)
  (wall-segment> wall11 24 15 24 23)
  (wall-segment> wall12 19 19 24 19)
  (wall-segment> wall13 14 15 20 15)
  (wall-segment> lowering-fence1 20 15 24 15)

  ;; The plate corridor's sides: jams and beams pass, agents do not
  (window-segment> window1 18 23 18 33)
  (window-segment> window2 20 23 20 33)

  ;; Gates and screens, each spanning its end posts
  (gate-segment> gate1 14 19 19 19)
  (gate-segment> gate2 22 19 22 23)
  (gate-segment> gate3 31 41 37 41)
  (gate-segment> gate4 1 41 7 41)
  (screen-segment> screen1 7 7 9 7)
  (screen-segment> screen2 31 27 31 29)
  (screen-segment> screen3 7 47 7 49)
  (screen-segment> screen4 18 33 20 33)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; GOAL ;;;;


;;; The agent collects sigil1 by standing at it.
(define-goal
  (has-location agent1 location13))
