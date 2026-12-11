;;; Filename: problem-beside-selection-test.lisp

;;; An agent selects whatever it sees from where it stands (told by D), and that includes a
;;; connector standing beside it at its own location.  A model location stands for a small
;;; region, so the two always see each other.
;;;
;;;   agent1, on LEDGE, holds connector2; connector1 stands at LEDGE beside it.  A one-way
;;;     drop leads to FLOOR, from which LEDGE cannot be seen, so connector1 can be selected
;;;     only from LEDGE.  The pairing forms at put-down on FLOOR but carries no color.
;;;   connector3 stands at ELSEWHERE, which LEDGE cannot see: not selectable.
;;;
;;; Expected minimum path length: three -- agent1 selects connector1 at LEDGE, drops to
;;; FLOOR, and puts connector2 down there.

(in-package :ww)


(ww-set *problem-name* beside-selection-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (ledge floor elsewhere)
  connector (connector1 connector2 connector3)
  edge (drop-edge))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-relay)
(include-tech visibility)
(include-tech reachability)
(include-tech jump)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 ledge)
  (holding agent1 connector2)
  (has-location connector1 ledge)
  (has-location connector3 elsewhere)
  (traverse-via> ledge ((drop-edge)) floor))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim selection-of-connector-beside-agent
  (connectable-terminus *start-state* 'agent1 'ledge 'connector2 'connector1))


(define-test-claim no-selection-of-unseen-connector
  (not (connectable-terminus *start-state* 'agent1 'ledge 'connector2 'connector3)))


;;;; GOAL ;;;;


(define-goal
  (and (has-location agent1 floor)
       (has-location connector2 floor)
       (paired connector2 connector1)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation selection-needs-a-sightline-to-another-location connectable-terminus
  (?agent agent ?vantage location ?connector connector ?terminus terminus)
  (and (connector-pairing-allowed ?agent ?connector ?terminus)
       (not (paired ?connector ?terminus))
       (not (selected ?connector ?terminus))
       (connector ?terminus)
       (different ?terminus ?connector)
       (not (paired ?terminus ?connector))
       (< (connector-link-count ?terminus) *max-connector-pairings*)
       (bind (has-location ?terminus $terminus-location))
       (potentially-visible
         ?vantage (top ?agent) $terminus-location (top ?terminus)))
  "Asks for a sightline from the agent's location to the connector's, as before the fix.  A
   location has none to itself, so connector1 cannot be selected and this characterization
   fails.")
