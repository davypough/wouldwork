;;; escort-mission problem 2 -- accepted actions toward sigil2 (agent1 at location39).
;;; Problem 2 continues from problem 1's end state (doc/problem-advisor.md; told, D, 2026-12-17),
;;; so this file first replays Actions.lisp (problem 1, 130 actions) and then validates
;;; *accepted-actions-2* from that endpoint.  Load it after (stage escort-mission), in a
;;; separate top-level form.
(in-package :ww)

(load (merge-pathnames "doc/problems/escort-mission/Actions.lisp"
                       (asdf:system-source-directory :wouldwork)))

(defparameter *problem-1-end-state*
  (action-sequence-validation-final-state *accepted-validation*))

(defun problem-2-goal-fn (state)
  "Problem 2's goal: agent1 at location39, sigil2's hover location above floor-blower1."
  (find '(has-location agent1 location39) (list-database (problem-state.idb state))
        :test #'equal))

(defparameter *accepted-actions-2*
  '(;; SG1 buzzer1 trapped east of gate19 at location14 (pressing pressure-plate12, so
    ;; floor-blower1 blows), with fan1 on pressure-plate8 holding gate16 open so the agent
    ;; keeps access to both sides (D chose the trap, 2026-12-18)
    (MOVE AGENT1 ((WALK LOCATION14 (GATE18 GATE19 SCREEN1) LOCATION7)))
    (PICKUP-FAN AGENT1 FAN1 LOCATION7 LOCATION7)
    (MOVE AGENT1 ((WALK LOCATION7 (GATE16 GATE17) LOCATION28)))
    (PUT-FAN AGENT1 FAN1 PRESSURE-PLATE8 LOCATION13)
    (MOVE AGENT1 ((WALK LOCATION28 (GATE16 GATE17) LOCATION7)))
    (MOVE AGENT1 ((STEP (LOCATION7 GROUND) NIL (LOCATION7 PRESSURE-PLATE11))))
    (MOVE AGENT1 ((STEP (LOCATION7 PRESSURE-PLATE11) NIL (LOCATION7 GROUND))))
    ;; SG2 tray1 on pressure-plate4, opening gate12 to the west; box1 on pressure-plate5 opens
    ;; gate14 first (D chose the subgoal, 2026-12-18; breadth search, shortest at 8 moves)
    (MOVE AGENT1 ((WALK LOCATION7 (GATE17) LOCATION9)))
    (PICKUP-BOX AGENT1 BOX1 LOCATION9 LOCATION9)
    (MOVE AGENT1 ((WALK LOCATION9 (GATE16) LOCATION5)))
    (PUT-BOX AGENT1 BOX1 PRESSURE-PLATE5 LOCATION5)
    (MOVE AGENT1 ((WALK LOCATION5 (GATE16) LOCATION8)))
    (PICKUP-TRAY AGENT1 TRAY1 LOCATION8 LOCATION8)
    (MOVE AGENT1 ((WALK LOCATION8 (GATE13 GATE14 GATE16) LOCATION4)))
    (PUT-TRAY AGENT1 TRAY1 PRESSURE-PLATE4 LOCATION4)
    ;; SG3 box1, axe1 and fan1 at location35, fan1 mounted on floor-gears1 (D chose the
    ;; subgoal, 2026-12-18; one breadth search per object, 4 moves each).  box1 goes last:
    ;; the agent lifts it off pressure-plate5 from location19, west of gate14
    (MOVE AGENT1 ((WALK LOCATION4 (GATE13 GATE14) LOCATION28)))
    (PICKUP-FAN AGENT1 FAN1 LOCATION13 LOCATION28)
    (MOVE AGENT1 ((WALK LOCATION28 (GATE10 GATE12 GATE13 GATE14 GATE6 GATE7 GATE9) LOCATION35)))
    (MOUNT-FAN AGENT1 FAN1 FLOOR-GEARS1 LOCATION35)
    (MOVE AGENT1 ((WALK LOCATION35 (GATE10 GATE12 GATE13 GATE14 GATE6 GATE7 GATE9) LOCATION28)))
    (PICKUP-AXE AGENT1 AXE1 LOCATION28 LOCATION28)
    (MOVE AGENT1 ((WALK LOCATION28 (GATE10 GATE12 GATE13 GATE14 GATE6 GATE7 GATE9) LOCATION35)))
    (PUT-AXE AGENT1 AXE1 GROUND LOCATION35)
    (MOVE AGENT1 ((WALK LOCATION35 (GATE10 GATE12 GATE13 GATE6 GATE7 GATE9) LOCATION19)))
    (PICKUP-BOX AGENT1 BOX1 LOCATION5 LOCATION19)
    (MOVE AGENT1 ((WALK LOCATION19 (GATE10 GATE12 GATE13 GATE6 GATE7 GATE9) LOCATION35)))
    (PUT-BOX AGENT1 BOX1 GROUND LOCATION35)
    ;; SG4 box1 and axe1 at location36, axe1 on box1, so transmitter1's 1.1 m beam to
    ;; receiver1 is blocked and gate1 and gate2 open (D chose the subgoal, 2026-12-18; staged
    ;; breadth searches: gate3 open at 4, box1 at 6, axe1 at 6).  jammer1 jams gate3 from
    ;; location24; box1 and axe1 each ride fan1's stream and jump to location15
    (MOVE AGENT1 ((WALK LOCATION35 (GATE6 GATE7) LOCATION25)))
    (PICKUP-JAMMER AGENT1 JAMMER1 LOCATION25)
    (MOVE AGENT1 ((WALK LOCATION25 (GATE6 GATE7) LOCATION24)))
    (JAM-TARGET AGENT1 GATE3 JAMMER1 LOCATION24 GROUND)
    (MOVE AGENT1 ((WALK LOCATION24 NIL LOCATION35)))
    (PICKUP-BOX AGENT1 BOX1 LOCATION35 LOCATION35)
    (MOVE AGENT1 ((STEP (LOCATION35 GROUND) NIL (LOCATION35 FAN1))))
    (MOVE AGENT1 ((JUMP (LOCATION40 GROUND) NIL (LOCATION15 GROUND))))
    (MOVE AGENT1 ((WALK LOCATION15 (GATE3) LOCATION36)))
    (PUT-BOX AGENT1 BOX1 GROUND LOCATION36)
    (MOVE AGENT1 ((WALK LOCATION36 (GATE3) LOCATION23) (LADDER LOCATION23 (LADDER1) LOCATION24) (WALK LOCATION24 NIL LOCATION35)))
    (PICKUP-AXE AGENT1 AXE1 LOCATION35 LOCATION35)
    (MOVE AGENT1 ((STEP (LOCATION35 GROUND) NIL (LOCATION35 FAN1))))
    (MOVE AGENT1 ((JUMP (LOCATION40 GROUND) NIL (LOCATION15 GROUND))))
    (MOVE AGENT1 ((WALK LOCATION15 (GATE3) LOCATION36)))
    (PUT-AXE AGENT1 AXE1 BOX1 LOCATION36)
    ;; SG5 sigil2: the agent walks to location33 and steps onto floor-blower1, still blowing
    ;; while buzzer1 is trapped on pressure-plate12, which lifts it to location39 (D chose the
    ;; subgoal, 2026-12-18; breadth search, shortest at 2)
    (MOVE AGENT1 ((WALK LOCATION36 (GATE1 GATE2 GATE3) LOCATION33)))
    (MOVE AGENT1 ((STEP (LOCATION33 GROUND) NIL (LOCATION33 FLOOR-BLOWER1))))))

(loop for form in *accepted-actions-2*
      for index from 1
      for action = (find (first form) *actions* :key #'action.name)
      do (unless action
           (error "Problem 2 action ~D is unknown: ~S" index form))
         (unless (= (length (strip-display-connectives action (rest form)))
                    (length (action.effect-variables action)))
           (error "Problem 2 action ~D is malformed: ~S" index form)))

(defparameter *accepted-validation-2*
  (validate-action-sequence *problem-1-end-state* *accepted-actions-2*
                            :goal-test #'problem-2-goal-fn :verbose t))

(format t "~%Problem 2, ~D actions: success=~S goal-checked=~S goal-satisfied=~S failure-index=~S reason=~S~%"
        (length *accepted-actions-2*)
        (action-sequence-validation-success-p *accepted-validation-2*)
        (action-sequence-validation-goal-checked-p *accepted-validation-2*)
        (action-sequence-validation-goal-satisfied-p *accepted-validation-2*)
        (action-sequence-validation-failure-index *accepted-validation-2*)
        (action-sequence-validation-failure-reason *accepted-validation-2*))
(display-validation-state (action-sequence-validation-final-state *accepted-validation-2*))

(when (and (action-sequence-validation-success-p *accepted-validation-2*)
           (action-sequence-validation-goal-checked-p *accepted-validation-2*)
           (action-sequence-validation-goal-satisfied-p *accepted-validation-2*))
  (with-open-file (*standard-output*
                   (merge-pathnames "doc/problems/escort-mission/Validation-2.txt"
                                    (asdf:system-source-directory :wouldwork))
                   :direction :output :if-exists :supersede)
    (format t ";;; escort-mission problem 2 -- complete validated solution, ~D actions after problem 1's 130.~%"
            (length *accepted-actions-2*))
    (format t ";;; SUCCESS-P T; GOAL-CHECKED-P T; GOAL-SATISFIED-P T~%")
    (format t ";;; To re-validate: (stage escort-mission), then load Actions-2.lisp separately.~%")
    (let ((*print-case* :downcase)
          (*print-pretty* nil))
      (loop for form in *accepted-actions-2*
            for index from 1
            do (format t "~%  ~S" (list index form))))
    (format t "~2%Final state:~%")
    (display-validation-state (action-sequence-validation-final-state *accepted-validation-2*))))
