;;; Filename: -mobility-action.lisp

;;; Central movement action.  Transparent traversal providers compute grounded routes
;;; without mutating state, while configuration-transition providers expose one explicit
;;; support-changing boundary at a time.  MOVE presents both as routes between normalized
;;; (location ground-or-support) configurations and applies exactly one result.
;;;
;;; A gate closes as soon as whatever holds it open is lost (D, 2026-12-09), so a gate open
;;; only because the moving agent's own body blocks a beam is closed before the agent can
;;; reach it.  Likewise a blower starts as soon as its receiver lights (D, 2026-12-10), so a
;;; stream held off only by the agent's body runs before the agent can cross its path.  And
;;; a gate closes as soon as the agent leaves the plate holding it open (told by D), whether
;;; it steps off or jumps or climbs straight from the plate (Differs 16 of the technology
;;; review).  Routes are first found in the state the agent leaves.  For a route through a
;;; gate or across a stream, MOVE then takes the agent's body out of the beams and off a
;;; plate it stands on (DEPART!), lets every device respond, and finds the route again.  If
;;; the destination is still reachable the route found then is used, possibly a longer one;
;;; otherwise the move is dropped.
;;;
;;; During recorder playback a gate may be open to a ghost, as it was when recorded, and
;;; closed to real objects.  A ghost carrying a real agent or object on its tray then goes
;;; through without it (told by D, 2026-12-10).  What the gate stops is left at the last
;;; location of the route before the gate, where it settles as a rider of a tray set down
;;; there would (CARRY-ALONG-ROUTE!, -support-settling).
;;;
;;; A route that passes a recording barrier while a recording is open ends the recording
;;; (told by D, 2026-12-11; Missing 1 of the technology review): ROUTE-ENDS-RECORDING asks
;;; -interaction-policy's PASSAGE-ENDS-RECORDING of each item the route crosses, and MOVE
;;; then follows its propagation with the recorder's END-RECORDING-AT-BARRIER!.
;;;
;;; REQUIRES:
;;;   nested   : -propagation; -mobility; -configuration-transition; -gate
;;;              (gate-open-for-object); -support-settling (settle-released-riders!);
;;;              -interaction-policy (passage-ends-recording)
;;;   soft     : end-recording-at-barrier!, installed by the recorder; called only when
;;;              PASSAGE-ENDS-RECORDING, which only the recorder makes true, holds.  Before
;;;              it, the agent BARRIER-REPLACING-AGENT names (a ghost's live agent) takes the
;;;              mover's destination configuration; if that agent holds anything the
;;;              successor is inconsistent (the game's handling of its cargo is unknown)
;;;   driver   : propagate-changes! (master), called by MOVE's effect and nested above
;;;              rather than assumed from a peer
;;; PROVIDES:
;;;   queries  : movement-results, movement-results-in-state, action-movement-results,
;;;              replay-movement-results, route-crosses-gate-or-stream, departure-route,
;;;              gate-stopped-riders, route-ends-recording
;;;   updates  : depart!, carry-along-route!
;;;   action   : move

(include-tech -propagation)
(include-tech -mobility)
(include-tech -configuration-transition)
(include-tech -gate)
(include-tech -support-settling)
(include-tech -interaction-policy)

(in-package :ww)


(define-optional-types
  gate tray floor-gears wall-gears angled-gears floor-blower wall-blower angled-blower
  pressure-plate toggle-plate)


(define-problem-helper grounded-movement-results-in-state
    (state agent source-location)
  "Return non-reflexive mobility results with normalized ground configurations."
  (loop for result in
          (funcall (symbol-function 'mobility-results)
                   state agent source-location)
        unless (eql (first result) source-location)
          collect (list (list (first result) 'ground)
                        (second result))))


(define-query movement-results-in-state (?agent agent ?source-configuration)
  ;; Grounded routes before explicit support transitions.  The source location comes from
  ;; HAS-LOCATION rather than the configuration, so no support reaches plain Lisp.
  (do (bind (has-location ?agent $source-location))
      (assign $routes
              (ww-loop for $transition in (configuration-transition-results ?agent)
                       collect (list (fourth $transition) (list $transition))))
      (if (eql (second ?source-configuration) 'ground)
        (append (grounded-movement-results-in-state state ?agent $source-location)
                $routes)
        $routes)))


(define-problem-helper replay-grounded-movement-result
    (state agent source-location route)
  "Check every supplied transparent segment of ROUTE from grounded SOURCE-LOCATION before
   constructing its endpoint.  A segment need not be the one search would choose, only a
   legal one: see MOBILITY-SEGMENT-REPLAYABLE-P.  An empty or closed route yields NIL."
  (let ((location source-location))
    (dolist (segment route)
      (unless (mobility-segment-replayable-p state agent location segment)
        (return-from replay-grounded-movement-result nil))
      (setf location (fourth segment)))
    (unless (eql location source-location)
      (list (list location 'ground) route))))


(define-query replay-movement-results (?agent agent ?source-configuration ?route)
  ;; Accept a legal transparent route from the ground, or one explicit support transition.
  (do (bind (has-location ?agent $source-location))
      (assign $grounded
              (if (eql (second ?source-configuration) 'ground)
                (replay-grounded-movement-result state ?agent $source-location ?route)))
      (if $grounded
        (list $grounded)
        (if (and (= (length ?route) 1)
                 (member (first ?route)
                         (configuration-provider-transitions ?agent ?source-configuration)
                         :test #'equal))
          (list (list (fourth (first ?route)) ?route))))))


(define-query action-movement-results (?agent agent ?source-configuration)
  ;; Use supplied MOVE routes during replay and canonical routes during search.
  (if (eq (first *replay-action*) 'move)
    (if (eq ?agent (second *replay-action*))
      (replay-movement-results ?agent ?source-configuration (third *replay-action*)))
    (movement-results-in-state ?agent ?source-configuration)))


(define-query movement-results (?agent agent)
  ;; A mapped ghost has no HAS-LOCATION until START-RECORDER forks it (rule 5), and an
  ;; agent that does not exist yet has no mobility.  Without this guard
  ;; AGENT-CONFIGURATION returns (NIL GROUND) -- BIND's failure is not propagated by DO --
  ;; and the configuration providers then compute an elevation for the NIL location.
  (if (bind (has-location ?agent $agent-location))
    (do (assign $source-configuration (agent-configuration ?agent))
        (assign $results
                (movement-results-in-state ?agent $source-configuration))
        $results)))


(define-query route-crosses-gate-or-stream (?route)
  ;; Whether some segment of ?ROUTE names a gate or a stream's drive among what it crosses:
  ;; either may be held open, or held off, by a beam that the moving agent's body blocks.
  (ww-loop for $segment in ?route
           thereis (ww-loop for $item in (third $segment)
                            thereis (or (gate $item)
                                        (floor-gears $item)
                                        (wall-gears $item)
                                        (angled-gears $item)
                                        (floor-blower $item)
                                        (wall-blower $item)
                                        (angled-blower $item)))))


(define-query route-ends-recording (?agent agent ?route)
  ;; Whether some segment of ?ROUTE crosses an item whose passage by ?AGENT ends an open
  ;; recording.
  (ww-loop for $segment in ?route
           thereis (ww-loop for $item in (third $segment)
                            thereis (passage-ends-recording ?agent $item))))


(define-query departure-route (?agent agent ?destination-configuration)
  ;; The route to ?DESTINATION-CONFIGURATION in the current state, or NIL.
  (do (assign $source-configuration (agent-configuration ?agent))
      (assign $results (action-movement-results ?agent $source-configuration))
      (second (assoc ?destination-configuration $results :test #'equal))))


(define-update depart! (?agent agent)
  ;; Take ?AGENT's body out of the beams, where it stands, and off a plate it stands on, and
  ;; let every device respond.  It is then put back on the plate, so that the route is found
  ;; again from where it starts, and the move itself takes it off.
  (do (departing ?agent)
      (assign $plate nil)
      (if (and (bind (on ?agent $support))
               (or (pressure-plate $support)
                   (toggle-plate $support)))
        (do (assign $plate $support)
            (not (on ?agent $support))))
      (propagate-changes!)
      (if $plate
        (on ?agent $plate))
      (not (departing ?agent))))


(define-update carry-along-route!
    (?agent agent ?destination-configuration ?route)
  ;; Move ?AGENT by ?ROUTE to ?DESTINATION-CONFIGURATION, with whatever its tray carries,
  ;; except what a gate on the way stops.
  (do (assign $left-behind nil)
      (if (and (bind (holding ?agent $held))
               (tray $held))
        (ww-loop for $segment in ?route
          do (assign $riders (gate-stopped-riders ?agent $segment))
             (if $riders
               (do (assign $stop (second $segment))
                   (if (listp $stop)
                     (assign $stop (first $stop)))
                   (bind (has-location ?agent $location))
                   (if (not (eql $stop $location))
                     (apply-agent-configuration! ?agent (list $stop 'ground)))
                   (assign $entries nil)
                   (ww-loop for $rider in $riders
                     do (assign $base (base $rider))
                        (push (list $rider $base) $entries)
                        (bind (on $rider $support))
                        (not (on $rider $support)))
                   (push (list $stop $entries) $left-behind)))))
      (apply-agent-configuration! ?agent ?destination-configuration)
      (ww-loop for $group in $left-behind
        do (settle-released-riders! (second $group) (first $group)))))


(define-query gate-stopped-riders (?agent agent ?segment)
  ;; What ?AGENT carries on its tray that a gate on ?SEGMENT stops, though it lets through
  ;; whatever that object rests on.
  (do (assign $riders nil)
      (assign $carried (support-group ?agent))
      (ww-loop for $gate in (third ?segment)
        when (gate $gate)
          do (ww-loop for $object in $carried
               do (if (and (not (eql $object ?agent))
                           (not (member $object $riders))
                           (bind (on $object $support))
                           (gate-open-for-object $support $gate)
                           (not (gate-open-for-object $object $gate)))
                    (push $object $riders))))
      $riders))


(define-action move
  1
  (?agent agent)
  (and (bind (has-location ?agent $agent-location))
       (assign $source-configuration (agent-configuration ?agent))
       (assign $movement-results
               (action-movement-results ?agent $source-configuration)))
  (">" ?agent "moves via" $route)
  (ww-loop for $result in $movement-results
           do (assert
                (assign $destination-configuration (first $result))
                (assign $route (second $result))
                (if (route-crosses-gate-or-stream $route)
                  (do (depart! ?agent)
                      (assign $route
                              (departure-route ?agent $destination-configuration))))
                (if $route
                  (carry-along-route!
                    ?agent $destination-configuration $route)
                  (inconsistent-state))
                (assign $ends-recording (route-ends-recording ?agent $route))
                (if $ends-recording
                  (do (assign $replacing (barrier-replacing-agent ?agent))
                      (if $replacing
                        (if (bind (holding $replacing $held))
                          (inconsistent-state)  ;what the game does with its cargo is unknown
                          (apply-agent-configuration! $replacing $destination-configuration)))))
                (finally (propagate-changes!))
                (if $ends-recording
                  (finally (end-recording-at-barrier! ?agent))))))
