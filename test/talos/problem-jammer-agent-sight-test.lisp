;;; Filename: problem-jammer-agent-sight-test.lisp

;;; To jam a target, the agent must see it from where it stands, as well as the jammer from
;;; where it goes (told by D, 2026-12-10).  wall1, 11/4 high, hides all of gate1 from anyone
;;; on the ground at BEHIND.  BESIDE, within arm's reach of BEHIND, sees gate1 past the end
;;; of wall1.  Three agents start at BEHIND, each holding a jammer:
;;;
;;;   agent1, on the ground, must walk to BESIDE before it can jam gate1;
;;;   agent2, on box1, sees gate1 over wall1, so from there it may put jammer2 down at BESIDE
;;;     and jam gate1;
;;;   agent3, on the ground, holds a JAM-DOMINATES-PUT jammer.  Since it cannot jam gate1
;;;     from there, it may still put jammer3 down at BESIDE without jamming.
;;;
;;; Expected minimum path length: two -- agent1 moves to BESIDE, then jams gate1.

(in-package :ww)


(ww-set *problem-name* jammer-agent-sight-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3)
  location (behind beside)
  gate (gate1)
  wall (wall1)
  box (box1)
  jammer (jammer1 jammer2 jammer3))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech gate)
(include-tech jammer)
(include-tech walkability)
(include-tech reachability)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> behind 0 0)
  (location-coords> beside 0 2)
  (wall-segment> wall1 5 -3 5 9/4)
  (has-height wall1 11/4)
  (gate-segment> gate1 10 0 10 4)
  (has-location agent1 behind)
  (holding agent1 jammer1)
  (has-location box1 behind)
  (has-location agent2 behind)
  (on agent2 box1)
  (holding agent2 jammer2)
  (has-location agent3 behind)
  (holding agent3 jammer3)
  (jam-dominates-put jammer3))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper jammer-sight-action-applicable-p (state action-name args)
  "Whether the installed action ACTION-NAME accepts ARGS in STATE."
  (let ((action (find action-name *actions* :key #'action.name)))
    (and (member args (get-precondition-args action state) :test #'equal)
         (apply (action.pre-defun-name action) state args))))


(define-query jammer-agent-sight-scenarios-valid ()
  (and
    (jamming jammer1 gate1)
    (open gate1)
    ;; The jammer's place sees gate1 for all three agents; only the agent's own sight differs.
    (jammer-target-visible-at nil beside 1 gate1)
    (holding agent2 jammer2)
    (jammer-sight-action-applicable-p state 'jam-target '(agent2 gate1 beside))
    (holding agent3 jammer3)
    (has-location agent3 behind)
    (reachable nil beside behind)
    (not (jammer-sight-action-applicable-p state 'jam-target '(agent3 gate1 beside)))
    (jammer-sight-action-applicable-p state 'put-jammer '(agent3 jammer3 beside))))


(define-goal
  (jammer-agent-sight-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-action-precondition-mutation jam-target-ignores-agent-sight jam-target
  (and (bind (holding ?agent $any-jammer))
       (jammer $any-jammer)
       (not (shielded ?target))
       (bind (has-location ?agent $a-location))
       (reachable ?agent ?location $a-location)
       (not (jam-disallowed> $a-location ?location ?target))
       (assign $places (placement-options ?agent ?location $any-jammer))
       (assign $visible-places
               (jammer-visible-placement-options
                 ?agent ?location $any-jammer ?target $places))
       (not (null $visible-places)))
  "Drops JAM-TARGET's test of the agent's own sight.  agent3 can then jam a gate it cannot
   see and make this characterization fail.")


(define-query-mutation put-jammer-ignores-agent-sight put-jammer-placement-options
  (?agent agent ?a-location location ?location location ?jammer jammer)
  (do (assign $places (placement-options ?agent ?location ?jammer))
      (if (jam-dominates-put ?jammer)
        (do (assign $sightless-places nil)
            (ww-loop for $placement-option in $places
                     do (if (not (exists (?target target)
                                   (and (not (shielded ?target))
                                        (not (jam-disallowed> ?a-location ?location ?target))
                                        (jammer-target-visible-from-placement
                                          ?agent ?location $placement-option ?jammer ?target))))
                          (assign $sightless-places
                                  (cons $placement-option $sightless-places))))
            (nreverse $sightless-places))
        $places))
  "Withholds an inert placement for a jam the agent cannot see to make.  agent3 can then
   neither jam nor put jammer3 at BESIDE, and this characterization fails.")
