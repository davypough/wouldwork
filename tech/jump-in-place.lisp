;;; Filename: jump-in-place.lisp

;;; Jumping in place to break a beam for a moment (told by D, 2026-12-15).
;;;
;;; An agent at a location a beam crosses, standing on the ground or on a box -- not on
;;; another support, not standing clear, not hovering -- can jump straight up
;;; *JUMP-IN-PLACE-HEIGHT* (0.5 m).  Its body rises, and so do a tray it holds and the
;;; tray's load.  If the agent's body or something on the tray, so raised, spans the beam's
;;; elevation at that location, the beam's receiver goes dark for a moment, and a closed
;;; gate that the darkness opens -- an inverted gate every energized clause of whose controls
;;; names such a receiver -- opens for a moment.  A jump from a box
;;; brings the agent down off it to the ground on the way through.
;;;
;;; A problem can name a receiver in JUMP-IN-PLACE-TRAY-LOAD-ONLY>: for that receiver's beam
;;; only the load on a held tray counts, and only in a jump from the ground (told by D,
;;; 2026-12-16, for escort-mission's receiver2, where the game's solution needs box1 on
;;; the tray).  JUMP-IN-PLACE is that jump followed by the agent's passage through
;;; the gate: one successor per destination the passage reaches beyond it, found as MOVE
;;; finds routes.  The agent goes through with its tray and the tray's load (told by D,
;;; 2026-12-16: box1 rides tray1 through gate9), as at buzzer1's momentary gates.  The
;;; gate is OPEN during the passage.  When the agent has passed, the receiver lights
;;; again and the gate closes: OPEN holds only inside this action's own effect, where the
;;; closing propagation (-gate's controls) clears it.
;;;
;;; Not counted: a jump from a pedestal, plate or hover.  Not modelled: a receiver also lit by another beam (it is
;;; taken to go dark), a normal-mode gate that a dark receiver would close, the jump
;;; breaking a beam with no gate to pass, and a recording ended by the passage.
;;;
;;; REQUIRES:
;;;   types     : agent, location, tray, gate, transmitter, receiver
;;;   nested    : -mobility-action (departure-route, carry-along-route!); -gate
;;;               (open); -controls (controls, energized); beam-direct
;;;               (fixed-beam-elevation-at, beam-via, active); -support-motion
;;;               (support-group); -passability (obstacle-clear, all-clear); -placement
;;;               (stream-drop-location)
;;; PROVIDES:
;;;   parameter : *jump-in-place-height*, 1/2 -- how high the jump raises the agent and load
;;;   relation  : (jump-in-place-tray-load-only> receiver) -- static, authored
;;;   queries   : jump-in-place-receivers, jump-in-place-raises, jump-in-place-gates, jump-in-place-moves,
;;;               jump-in-place-route
;;;   action    : jump-in-place

(include-tech -mobility-action)
(include-tech -gate)
(include-tech -controls)
(include-tech -support-motion)
(include-tech -passability)
(include-tech -placement)

(in-package :ww)


(define-optional-types tray box)


(define-static-relations
  (jump-in-place-tray-load-only> receiver))


(defparameter *jump-in-place-height* 1/2
  "How high an agent jumping in place raises the tray it holds, and the tray's load.")


(define-query jump-in-place-raises (?agent agent ?receiver receiver)
  ;; What ?AGENT's jump raises that counts against ?RECEIVER's beam: its body and the load on
  ;; a tray it holds, or only that load, from the ground, under JUMP-IN-PLACE-TRAY-LOAD-ONLY>.
  (do (assign $load nil)
      (if (and (bind (holding ?agent $held))
               (tray $held))
        (assign $load (remove $held (support-group $held))))
      (if (jump-in-place-tray-load-only> ?receiver)
        (if (not (bind (on ?agent $support)))
          $load)
        (cons ?agent $load))))


(define-query jump-in-place-receivers (?agent agent ?location location)
  ;; The lit receivers whose beam across ?LOCATION meets what ?AGENT's jump raises by
  ;; *JUMP-IN-PLACE-HEIGHT*.
  (do (assign $receivers nil)
      (doall (?transmitter transmitter)
        (doall (?receiver receiver)
          (if (and (active ?receiver)
                   (bind (beam-via ?transmitter $locations ?receiver))
                   (member ?location $locations))
            (do (assign $elevation (fixed-beam-elevation-at ?transmitter ?location ?receiver))
                (if (ww-loop for $object in (jump-in-place-raises ?agent ?receiver)
                             thereis (and (<= (+ (base $object) *jump-in-place-height*)
                                              $elevation)
                                          (<= $elevation
                                              (+ (top $object) *jump-in-place-height*))))
                  (push ?receiver $receivers))))))
      $receivers))


(define-query jump-in-place-gates (?receivers)
  ;; The closed gates that ?RECEIVERS going dark opens: inverted gates every energized
  ;; clause of whose controls names one of them.
  (do (assign $gates nil)
      (doall (?gate gate)
        (if (and (not (open ?gate))
                 (bind (controls $clauses ?gate $mode))
                 (eql $mode 'inverted)
                 (ww-loop for $clause in $clauses
                          always (or (ww-loop for $controller in $clause
                                              thereis (member $controller ?receivers))
                                     (ww-loop for $controller in $clause
                                              thereis (not (energized $controller))))))
          (push ?gate $gates)))
      $gates))


(define-query jump-in-place-moves (?agent agent ?location location ?receivers)
  ;; (gate destination) pairs: each location the agent reaches from ?LOCATION through a
  ;; gate the jump opens, every other obstacle on the way being clear, and that no clear
  ;; way reaches already.
  (do (assign $moves nil)
      (ww-loop for $gate in (jump-in-place-gates ?receivers)
               do (doall (?destination location)
                    (if (and (bind (traverse-via ?location $family ?destination))
                             (ww-loop for $clause in $family
                                      thereis (and (member $gate $clause)
                                                   (ww-loop for $obstacle in $clause
                                                            always (or (eql $obstacle $gate)
                                                                       (obstacle-clear ?agent $obstacle)))))
                             (not (ww-loop for $clause in $family
                                           thereis (all-clear ?agent $clause))))
                      (push (list $gate ?destination) $moves))))
      (reverse $moves)))


(define-query jump-in-place-route (?agent agent ?gate gate ?destination location)
  ;; With ?GATE momentarily open, MOVE's route to the ground at ?DESTINATION, if it passes
  ;; ?GATE.
  (do (assign $route (departure-route ?agent (list ?destination 'ground)))
      (if (ww-loop for $segment in $route
                   thereis (member ?gate (third $segment)))
        $route)))


(define-action jump-in-place
  1
  (?agent agent)
  (and (bind (has-location ?agent $location))
       (or (not (bind (on ?agent $support)))
           (box $support))
       (not (standing-clear ?agent))
       (not (stream-drop-location $location))
       (assign $receivers (jump-in-place-receivers ?agent $location))
       $receivers
       (assign $moves (ww-loop for ($gate $destination)
                                 in (jump-in-place-moves ?agent $location $receivers)
                               collect (list $gate $destination)))
       $moves)
  (">" ?agent "jumps in place at" $location "and goes through" $gate "to" $destination)
  (ww-loop for ($gate $destination) in $moves
           do (assert (open $gate)  ;for the passage only; the final propagation closes it
                      (if (bind (on ?agent $box))
                        (apply-agent-configuration! ?agent (list $location 'ground)))
                      (assign $route (jump-in-place-route ?agent $gate $destination))
                      (if $route
                        (carry-along-route! ?agent (list $destination 'ground) $route)
                        (inconsistent-state))
                      (finally (propagate-changes!)))))
