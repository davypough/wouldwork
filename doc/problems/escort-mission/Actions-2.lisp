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
    (move > agent1 moves via ((walk location14 (gate18 gate19 screen1) location7)))
    (pickup-fan > agent1 picks up fan1 at location7 from location7)
    (move > agent1 moves via ((walk location7 (gate16 gate17) location28)))
    (put-fan > agent1 puts fan1 on pressure-plate8 at location13)
    (move > agent1 moves via ((walk location28 (gate16 gate17) location7)))
    (move > agent1 moves via ((step (location7 ground) nil (location7 pressure-plate11))))
    (move > agent1 moves via ((step (location7 pressure-plate11) nil (location7 ground))))
    ;; SG2 tray1 on pressure-plate4, opening gate12 to the west; box1 on pressure-plate5 opens
    ;; gate14 first (D chose the subgoal, 2026-12-18; breadth search, shortest at 8 moves)
    (move > agent1 moves via ((walk location7 (gate17) location9)))
    (pickup-box > agent1 picks up box1 at location9 from location9)
    (move > agent1 moves via ((walk location9 (gate16) location5)))
    (put-box > agent1 puts box1 on pressure-plate5 at location5)
    (move > agent1 moves via ((walk location5 (gate16) location8)))
    (pickup-tray > agent1 picks up tray1 at location8 from location8)
    (move > agent1 moves via ((walk location8 (gate13 gate14 gate16) location4)))
    (put-tray > agent1 puts tray1 on pressure-plate4 at location4)
    ;; SG3 box1, axe1 and fan1 at location35, fan1 mounted on floor-gears1 (D chose the
    ;; subgoal, 2026-12-18; one breadth search per object, 4 moves each).  box1 goes last:
    ;; the agent lifts it off pressure-plate5 from location19, west of gate14
    (move > agent1 moves via ((walk location4 (gate13 gate14) location28)))
    (pickup-fan > agent1 picks up fan1 at location13 from location28)
    (move > agent1 moves via ((walk location28 (gate10 gate12 gate13 gate14 gate6 gate7 gate9) location35)))
    (mount-fan > agent1 mounts fan1 on floor-gears1 at location35)
    (move > agent1 moves via ((walk location35 (gate10 gate12 gate13 gate14 gate6 gate7 gate9) location28)))
    (pickup-axe > agent1 picks up axe1 at location28 from location28)
    (move > agent1 moves via ((walk location28 (gate10 gate12 gate13 gate14 gate6 gate7 gate9) location35)))
    (put-axe > agent1 puts axe1 on ground at location35)
    (move > agent1 moves via ((walk location35 (gate10 gate12 gate13 gate6 gate7 gate9) location19)))
    (pickup-box > agent1 picks up box1 at location5 from location19)
    (move > agent1 moves via ((walk location19 (gate10 gate12 gate13 gate6 gate7 gate9) location35)))
    (put-box > agent1 puts box1 on ground at location35)
    ;; SG4 box1 and axe1 at location36, axe1 on box1, so transmitter1's 1.1 m beam to
    ;; receiver1 is blocked and gate1 and gate2 open (D chose the subgoal, 2026-12-18; staged
    ;; breadth searches: gate3 open at 4, box1 at 6, axe1 at 6).  jammer1 jams gate3 from
    ;; location24; box1 and axe1 each ride fan1's stream and jump to location23
    (move > agent1 moves via ((walk location35 (gate6 gate7) location25)))
    (pickup-jammer > agent1 picks up jammer1 at location25)
    (move > agent1 moves via ((walk location25 (gate6 gate7) location24)))
    (jam-target > agent1 jams gate3 with jammer1 at location24 on ground)
    (move > agent1 moves via ((walk location24 nil location35)))
    (pickup-box > agent1 picks up box1 at location35 from location35)
    (move > agent1 moves via ((step (location35 ground) nil (location35 fan1))))
    (move > agent1 moves via ((jump (location40 ground) nil (location23 ground))))
    (move > agent1 moves via ((walk location23 (gate3) location36)))
    (put-box > agent1 puts box1 on ground at location36)
    (move > agent1 moves via ((walk location36 (gate3) location23) (ladder location23 (ladder1) location24) (walk location24 nil location35)))
    (pickup-axe > agent1 picks up axe1 at location35 from location35)
    (move > agent1 moves via ((step (location35 ground) nil (location35 fan1))))
    (move > agent1 moves via ((jump (location40 ground) nil (location23 ground))))
    (move > agent1 moves via ((walk location23 (gate3) location36)))
    (put-axe > agent1 puts axe1 on box1 at location36)
    ;; SG5 sigil2: the agent walks to location33 and steps onto floor-blower1, still blowing
    ;; while buzzer1 is trapped on pressure-plate12, which lifts it to location39 (D chose the
    ;; subgoal, 2026-12-18; breadth search, shortest at 2)
    (move > agent1 moves via ((walk location36 (gate1 gate2 gate3) location33)))
    (move > agent1 moves via ((step (location33 ground) nil (location33 floor-blower1))))))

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
