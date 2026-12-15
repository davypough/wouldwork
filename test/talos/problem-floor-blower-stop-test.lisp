;;; Filename: problem-floor-blower-stop-test.lisp

;;; When a floor blower stops, what it held up lands back on it (D, 2026-12-10).  switch1 runs
;;; three blowers, and starts on:
;;;
;;;   blower1 holds up agent1, which lands on blower1 and must step off before it can walk
;;;     away, but goes straight up again if blower1 starts again;
;;;   blower2 holds up box1 with box2 on it: box1 lands on blower2, with box2 still on it;
;;;   blower3 holds up box3 and box4 separately.  Both cannot land on blower3, so both end on
;;;     the ground beside it.
;;;
;;; The goal also asks for switch1 off, since agent1 could otherwise just jump down from its
;;; hover (-floor-blowing's FLOOR-STREAM-EXIT-TRANSITIONS) and walk away with the blowers
;;; still running.
;;;
;;; Expected minimum path length: three -- agent1 turns switch1 off, steps off blower1, and
;;; walks to AWAY (or jumps down, turns switch1 off, and walks to AWAY).

(in-package :ww)


(ww-set *problem-name* floor-blower-stop-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  box (box1 box2 box3 box4)
  switch (switch1)
  floor-blower (blower1 blower2 blower3)
  location (base1 loft1 base2 loft2 base3 loft3 away))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech floor-blower)
(include-tech switch)
(include-tech step)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (switched-on switch1)
  (apparatus-coords> switch1 0 0)
  (controls ((switch1)) blower1 normal)
  (controls ((switch1)) blower2 normal)
  (controls ((switch1)) blower3 normal)
  (reach-via base1 () switch1)
  (reach-via loft1 () switch1)

  (has-position blower1 base1)
  (aimed-at blower1 loft1)
  (has-elevation loft1 2)
  (has-location agent1 loft1)

  (has-position blower2 base2)
  (aimed-at blower2 loft2)
  (has-location box1 loft2)
  (has-location box2 loft2)
  (on box2 box1)

  (has-position blower3 base3)
  (aimed-at blower3 loft3)
  (has-location box3 loft3)
  (has-location box4 loft3)

  (traverse-via base1 () away))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper stopped-blower-after (&rest actions)
  "The start state after ACTIONS, each of which must be legal."
  (let ((state *start-state*))
    (dolist (action actions state)
      (multiple-value-bind (next-state valid-p diagnostic)
          (apply-action-to-state action state nil)
        (unless valid-p
          (error "Floor blower stop test action failed: ~S (~S)" action diagnostic))
        (setf state next-state)))))


(define-test-helper stopped-blower-place (state object)
  "Where OBJECT is in STATE, as its location and what it rests on, if anything."
  (mapcar (lambda (relation)
            (third (find-if (lambda (fact)
                              (and (eq (first fact) relation)
                                   (eq (second fact) object)))
                            (database state))))
          '(has-location on)))


(define-test-claim loads-land-on-stopped-blower
  (equal (mapcar (lambda (object)
                   (stopped-blower-place *start-state* object))
                 '(agent1 box1 box2 box3 box4))
         '((loft1 nil) (loft2 nil) (loft2 box1) (loft3 nil) (loft3 nil)))
  (let ((stopped (stopped-blower-after '(toggle-switch agent1 switch1))))
    (equal (mapcar (lambda (object)
                     (stopped-blower-place stopped object))
                   '(agent1 box1 box2 box3 box4))
           '((base1 blower1) (base2 blower2) (base2 box1) (base3 nil) (base3 nil)))))


(define-test-claim landed-load-goes-up-again
  (let ((restarted (stopped-blower-after '(toggle-switch agent1 switch1)
                                         '(toggle-switch agent1 switch1))))
    (equal (mapcar (lambda (object)
                     (stopped-blower-place restarted object))
                   '(agent1 box1 box2 box3 box4))
           '((loft1 nil) (loft2 nil) (loft2 box1) (base3 nil) (base3 nil)))))


;;;; GOAL ;;;;


(define-goal
  (and (has-location agent1 away)
       (not (switched-on switch1))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-update-mutation stopped-blower-drops-to-ground drop-occupants!
  (?drive (either floor-gears floor-blower) ?destination location)
  (do (bind (has-position ?drive $g-location))
      (doall (?x support-occupant)
        (if (and (bind (has-location ?x $x-location))
                 (eql $x-location ?destination)
                 (not (bind (on ?x $support)))
                 (not (blower-active-for-object ?x ?drive)))
          (relocate-stack! ?x $g-location))))
  "Drops everything beside the blower.  agent1 then need not step off, and this
   characterization fails.")


(define-update-mutation stopped-blower-takes-first-load drop-occupants!
  (?drive (either floor-gears floor-blower) ?destination location)
  (do (bind (has-position ?drive $g-location))
      (doall (?x support-occupant)
        (if (and (bind (has-location ?x $x-location))
                 (eql $x-location ?destination)
                 (not (bind (on ?x $support)))
                 (not (blower-active-for-object ?x ?drive)))
          (do (relocate-stack! ?x $g-location)
              (if (cleartop ?drive ?x)
                (on ?x ?drive))))))
  "Lands whichever of two loads is considered first.  box3 or box4 then rests on blower3, and
   this characterization fails.")
