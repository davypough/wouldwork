;;; escort-mission -- accepted actions from the original start.
(in-package :ww)

(defparameter *accepted-actions*
  '(;; SG1 tray1 resting on pressure-plate3 (gate11, gate13 held open)
    (MOVE AGENT1 ((WALK LOCATION1 (GATE12) LOCATION2)))
    (MOVE AGENT1 ((STEP (LOCATION2 GROUND) NIL (LOCATION2 PRESSURE-PLATE3))))
    (SHIFT-STANCE AGENT1 PRESSURE-PLATE3 CLEAR-OF-THE-BEAMS)
    (MOVE AGENT1 ((STEP (LOCATION2 PRESSURE-PLATE3) NIL (LOCATION2 GROUND))))
    (TIME-BUZZER AGENT1 BUZZER1 GATE12 GATE13)
    (MOVE AGENT1 ((WALK LOCATION2 (GATE12) LOCATION4)))
    (PICKUP-BOX-FROM-BUZZER AGENT1 BOX1 BUZZER1 LOCATION4)
    (MOVE AGENT1 ((WALK LOCATION4 (GATE12) LOCATION32)))
    (PUT-BOX AGENT1 BOX1 GROUND LOCATION32)
    (MOVE AGENT1 ((JUMP (LOCATION32 GROUND) NIL (LOCATION32 BOX1))))
    (PICKUP-TRAY AGENT1 TRAY1 LOCATION32 LOCATION32)
    (MOVE AGENT1 ((JUMP (LOCATION32 BOX1) NIL (LOCATION32 GROUND))))
    (MOVE AGENT1 ((WALK LOCATION32 NIL LOCATION2)))
    (PUT-TRAY AGENT1 TRAY1 PRESSURE-PLATE3 LOCATION2)
    ;; SG2 agent1 holding connector1 (min-length search, cutoff 16, found 12)
    (MOVE AGENT1 ((WALK LOCATION2 NIL LOCATION32)))
    (PICKUP-BOX AGENT1 BOX1 LOCATION32 LOCATION32)
    (MOVE AGENT1 ((WALK LOCATION32 (GATE12 GATE13) LOCATION19)))
    (PUT-BOX AGENT1 BOX1 PRESSURE-PLATE5 LOCATION5)
    (MOVE AGENT1 ((WALK LOCATION19 (GATE14) LOCATION5)))
    (PICKUP-BOX AGENT1 BOX1 LOCATION5 LOCATION5)
    (TIME-BUZZER AGENT1 BUZZER1 GATE14 LOCATION28)
    (MOVE AGENT1 ((WALK LOCATION5 NIL LOCATION10)))
    (PUT-BOX AGENT1 BOX1 PRESSURE-PLATE6 LOCATION10)
    (TIME-BUZZER AGENT1 BUZZER1 LOCATION10 LOCATION28)
    (MOVE AGENT1 ((WALK LOCATION10 (GATE15) LOCATION30)))
    (PICKUP-CONNECTOR AGENT1 CONNECTOR1 LOCATION30)
    ;; SG3 receiver3 and receiver4 active via connector1 at pressure-plate3, agent free (min-length search, cutoff 12, found 10)
    (MOVE AGENT1 ((WALK LOCATION30 (GATE15) LOCATION10)))
    (PUT-CONNECTOR AGENT1 CONNECTOR1 GROUND LOCATION10)
    (PICKUP-BOX AGENT1 BOX1 LOCATION10 LOCATION10)
    (MOVE AGENT1 ((WALK LOCATION10 NIL LOCATION5)))
    (PUT-BOX AGENT1 BOX1 PRESSURE-PLATE5 LOCATION5)
    (MOVE AGENT1 ((WALK LOCATION5 NIL LOCATION10)))
    (PICKUP-CONNECTOR AGENT1 CONNECTOR1 LOCATION10)
    (MOVE AGENT1 ((WALK LOCATION10 (GATE12 GATE13 GATE14) LOCATION2)))
    (SELECT-TERMINI AGENT1 (RECEIVER4 RECEIVER3 TRANSMITTER3) CONNECTOR1 LOCATION2)
    (PUT-CONNECTOR AGENT1 CONNECTOR1 GROUND LOCATION2)))

(loop for form in *accepted-actions*
      for index from 1
      for action = (find (first form) *actions* :key #'action.name)
      do (unless action
           (error "Action ~D is unknown: ~S" index form))
         (unless (= (length (strip-display-connectives action (rest form)))
                    (length (action.effect-variables action)))
           (error "Action ~D is malformed: ~S" index form)))

(defparameter *accepted-validation*
  (validate-action-sequence *start-state* *accepted-actions*
                            :goal-test (symbol-function 'goal-fn) :verbose t))

(format t "~%~D actions: success=~S goal-checked=~S goal-satisfied=~S failure-index=~S reason=~S~%"
        (length *accepted-actions*)
        (action-sequence-validation-success-p *accepted-validation*)
        (action-sequence-validation-goal-checked-p *accepted-validation*)
        (action-sequence-validation-goal-satisfied-p *accepted-validation*)
        (action-sequence-validation-failure-index *accepted-validation*)
        (action-sequence-validation-failure-reason *accepted-validation*))
(display-validation-state (action-sequence-validation-final-state *accepted-validation*))

(defparameter *accepted-validators-p*
  (and (action-sequence-validation-goal-satisfied-p *accepted-validation*)
       (report-solution-validator-verdicts
         *accepted-actions* (action-sequence-validation-final-state *accepted-validation*))))

(when (and (action-sequence-validation-success-p *accepted-validation*)
           (action-sequence-validation-goal-checked-p *accepted-validation*)
           (action-sequence-validation-goal-satisfied-p *accepted-validation*)
           *accepted-validators-p*)
  (with-open-file (*standard-output*
                   (merge-pathnames "doc/problems/escort-mission/Validation.txt"
                                    (asdf:system-source-directory :wouldwork))
                   :direction :output :if-exists :supersede)
    (format t ";;; escort-mission -- complete validated solution, ~D actions.~%" (length *accepted-actions*))
    (format t ";;; SUCCESS-P T; GOAL-CHECKED-P T; GOAL-SATISFIED-P T; solution validators accepted~%")
    (format t ";;; To re-validate: (stage escort-mission), then evaluate this form separately.~%")
    (format t "(validate-solution :verbose")
    (let ((*print-case* :downcase)
          (*print-pretty* nil))
      (loop for form in *accepted-actions*
            for index from 1
            do (format t "~%  ~S" (list index form))))
    (format t ")~2%Final state:~%")
    (display-validation-state (action-sequence-validation-final-state *accepted-validation*))))
