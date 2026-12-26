;;; Filename: buzzer.lisp

;;; Buzzer technology: a buzzer rolls back and forth along a fixed path, rebounding from
;;; the nearest stop on either side.  Rules told by D (2026-12-13/14, escort-mission
;;; buzzer1); design agreed by D, 2026-12-14 (problem-analysis.txt J2, J3, J5, J8):
;;;
;;;   1. Path.  BUZZER-PATH lists, from one end to the other, the ground locations on the
;;;      path and the gates and screens crossing it.  A sublist names gates standing too
;;;      close together for the buzzer to stop between them (a double gate); the group is
;;;      known by its first gate.  Beyond each end of the list is a fixed path end.
;;;   2. Stops.  A path end; a closed gate (a group: any of its gates closed); a path
;;;      location where a box, jammer, connector or stationary mine rests, or where a tree
;;;      stands (tree.lisp; a felled tree is no stop); a gate whose relayed beam the buzzer
;;;      cuts beside it (BUZZER-BEAM-CUT>, below).  The agent and
;;;      flat objects (tray, fan) are not stops.  Screens and open gates are passed.  A gate
;;;      held open only by the buzzer's own press still stops it, since BUZZER-PRESSES
;;;      asserts no DEPRESSED.
;;;   3. Stretch.  Nothing requires racing the buzzer: the agent can always wait for it.  So
;;;      time is not modelled, and the buzzer is stored as its stretch, the two stops
;;;      bounding it (BUZZER-STRETCH>), never its position.  Propagation widens the stretch
;;;      over bounds that are no longer stops, so equal stretches give equal states.
;;;   4. Side choice.  A stop appearing inside the stretch leaves the buzzer on the side the
;;;      agent chooses by timing.  Propagation cannot branch, so it marks the buzzer
;;;      unsettled (BUZZER-UNSETTLED, stamped with the state's time) and TIME-BUZZER picks
;;;      the side.  Any other action after an unsettled state drops that state: its
;;;      propagation finds a stamp from an earlier step.  While unsettled, the buzzer
;;;      presses nothing and takes no rider.
;;;   5. Presses.  BUZZER-PRESSES: each pressure plate inside a settled stretch is pressed
;;;      from time to time, one at a time; it never asserts DEPRESSED.  A toggle plate on a
;;;      buzzer path is rejected at init.  UPDATE-GATE-MOMENTARY-STATUS! marks a closed gate
;;;      MOMENTARILY-OPEN (-gate) when one such press, with the controllers already
;;;      energized, completes one of its normal-mode clauses; the agent can wait for the
;;;      press and pass (-passability), while the gate stays closed for the buzzer, beams,
;;;      reach and sight (J3).  Only one press counts at a time, so an AND gate needs an
;;;      object on its other plate; an inverted gate never opens from a press.
;;;   6. Hover pickup.  A settled buzzer with no rider whose stretch holds a floor drive's
;;;      location (a floor blower, or floor gears with a fan) takes a box hovering in that
;;;      drive's stream as its rider (BUZZER-RIDER): the buzzer is lifted under the box and
;;;      carries it on.  The rider has no location.
;;;   7. Taking the rider off.  PICKUP-BOX-FROM-BUZZER, from any reachable path location
;;;      inside the stretch, within the agent's pickup reach of the rider's bottom: that
;;;      location's level plus *BUZZER-TOP* (a 1 m body on the floor).
;;;   8. Riding agent (told by D, 2026-12-15; revises problem-analysis J8).  An agent
;;;      hovering unsupported at a floor drive's destination boards the rider whenever the
;;;      settled stretch holds that drive's location: the buzzer carrying the box rises under
;;;      it, and jumping down onto the box gives the same state (BOARD-BUZZER-RIDER).  The
;;;      riding agent is the buzzer's BUZZER-PASSENGER: like the rider it has no location and
;;;      is somewhere in the stretch.  It may hold anything but a tray (a held tray keeps a
;;;      location, and its riders with it).  While it rides, the rider cannot be taken off.
;;;      A settled stretch holding a screen drops the state, as for the rider alone (rule 7).
;;;   9. Getting off.  GET-OFF-BUZZER-RIDER, to the ground at any path location inside the
;;;      settled stretch: one successor per location.
;;;  10. Named jumps.  (BUZZER-JUMP> buzzer element next pedestal), authored in the spec, says
;;;      that from the rider, while it passes between the consecutive path elements ELEMENT
;;;      and NEXT, the agent can jump onto PEDESTAL's top and back down onto the rider (told
;;;      by D, 2026-12-15: pedestal1 is within a maximum jump of buzzer1's line, beyond
;;;      *horizontal-reach-limit*, which also bounds reach everywhere).  That gap lies in the
;;;      settled stretch when neither element is strictly beyond the stretch's bounds.  The
;;;      floor there is taken at the pedestal's level, so the rider's top is that level plus
;;;      *BUZZER-TOP* plus the box's height; the jump up may rise at most
;;;      *vertical-reach-limit* (JUMP-FROM-BUZZER-RIDER), and the jump down is unrestricted
;;;      (JUMP-ONTO-BUZZER-RIDER).  (BUZZER-JUMP-GATE> pedestal gate), authored in the spec,
;;;      says that the jump crosses GATE, so either jump needs that gate open or
;;;      momentarily open (told by D, 2026-12-16: pedestal2, 1 m high, behind gate8).
;;;  11. Jumping over a gate (told by D, 2026-12-15: from the rider the agent can jump over
;;;      every gate but gate9, which is taller).  (BUZZER-GATE-JUMPS> buzzer list), authored
;;;      in the spec, lists (gate side landing) entries: the gate names a path element (a
;;;      group by its first gate), SIDE is WEST or EAST, and LANDING is a ground location
;;;      just beyond that element on that side.  When that element is the settled stretch's
;;;      bound on that side, the buzzer rebounds beside it, and the agent can jump from the
;;;      rider over it to LANDING (JUMP-OVER-GATE-FROM-BUZZER-RIDER), provided every gate in
;;;      the element tops out at most *vertical-reach-limit* above the rider's top, taken
;;;      over the gate's own floor (that floor plus *BUZZER-TOP* plus the box's height).
;;;      One successor per qualifying entry.
;;;  12. Freezing (told by D, 2026-12-16).  A jammer can jam a buzzer: placed where both the
;;;      agent and the jammer see the buzzer, it stops the buzzer at a path location inside
;;;      the settled stretch, the one the agent picks by timing (JAM-BUZZER; the buzzer is
;;;      seen at that location, *BUZZER-TOP* up).  The frozen buzzer (BUZZER-FROZEN) holds a
;;;      pressure plate under it down steadily (ENERGIZED, overridden below), presses no
;;;      other plate, takes no hovering box and no boarding agent, and offers no named or
;;;      gate jump; its stored stretch is kept as the stops around the frozen location.  It
;;;      moves on again within that stretch when its jammer is picked up or loses sight of
;;;      it, and the jam ends then.  A patrolling mine freezes the same way (told by D,
;;;      2026-12-17); no patrolling-mine technology exists yet.  A jammed stationary mine is
;;;      not frozen: a wall blower's stream still carries it (told by D, 2026-12-17).
;;;  13. Box onto a frozen buzzer (told by D, 2026-12-16).  The agent can set a held,
;;;      unloaded box on top of a frozen buzzer with no rider, from a location that reaches
;;;      the frozen location, within the agent's placement reach of the buzzer's top
;;;      (PUT-BOX-ON-BUZZER); the box is then the rider.  D told the same for a frozen mine;
;;;      that is not modelled here.
;;;  14. Trapping by a gate (told by D, 2026-12-18: buzzer1 and gate19).  A gate closes as
;;;      soon as the buzzer presses a plate beyond it; the buzzer rebounds off the gate onto
;;;      the plate again and again, so the plate is pressed steadily and the gate stays
;;;      closed.  (BUZZER-TRAP> buzzer gate plate releases), authored in the spec, names the
;;;      gate, the plate, and the pressure plates any one of which, pressed, keeps the gate
;;;      open regardless; the spec states which, since the gate's closing may run through
;;;      beams that a press does not follow.  A settled, unfrozen buzzer with no rider or
;;;      passenger whose stretch holds both the open gate and the plate's location, with no
;;;      release plate energized, is trapped there (BUZZER-TRAPPED, at the plate's
;;;      location): its stretch runs from the gate to the next stop beyond the plate, it
;;;      holds the plate down steadily (ENERGIZED, overridden below) and presses nothing
;;;      else, and it cannot be jammed.  It is released when a release plate is energized;
;;;      the gate then opens and the stretch widens as usual.  One trap per buzzer, at a
;;;      single gate.
;;;
;;; Not modelled: a mine at a gate jump's landing (GET-OFF-BUZZER-RIDER ignores one too);
;;; trapping the buzzer on a plate between two objects (placing one of them on
;;; the plate presses it as steadily); the agent setting a box on the buzzer; the buzzer
;;; blocking any other beam, or a floor stream lifting it, in passing; buzzers stopping each other;
;;; a buzzer with a rider passing under another hovering box; a rider meeting a screen, which
;;; would knock it off at no known place, so a settled stretch holding a screen and a rider
;;; drops the state; more than one hovering box to take, or a loaded one (errors); an initial
;;; rider or unsettled buzzer, and the recorder (rejected at init).
;;;
;;; Timing exceptions (told by D, 2026-12-16): a load riding the agent's held tray goes
;;; through a momentarily open gate with the agent.  The agent can set a box hovering over
;;; a floor drive in the stretch and catch it on a tray just after the buzzer has passed,
;;; so the buzzer does not take a hovering box while an agent and a tray are at that
;;; drive's location (UPDATE-BUZZER-RIDER!); once they leave, the next pass takes it.
;;; Not modelled: the agent there with a tray letting the buzzer take the box instead.
;;;
;;; Beam cut (told by D, 2026-12-16): a buzzer rolling past a connector's beam to a receiver
;;; darkens the receiver for a moment, so a gate that receiver holds open closes just as the
;;; buzzer reaches it, and the buzzer rebounds.  (BUZZER-BEAM-CUT> gate between place
;;; receiver), authored in the spec, says that a beam from a connector at PLACE to RECEIVER
;;; crosses the buzzer's line next to GATE, beyond the path elements listed in BETWEEN; while
;;; a connector at PLACE is paired with RECEIVER and none of BETWEEN is a stop, GATE is a
;;; stop (rule 2) even when open.  A stop in BETWEEN keeps the buzzer off the crossing, so
;;; the gate stays open for it (told, D, 2026-12-16).  The agent still passes the open gate.
;;; One way (told, D, 2026-12-17): a buzzer on the gate's far side, away from the crossing,
;;; reaches the open gate before the beam, so it passes, cuts the beam beyond, and the gate
;;; closes behind it; thereafter the gate holds it on the crossing's side.  LET-BUZZER-PASS
;;; moves a settled stretch bounded by such a gate to the crossing's side.  It is an
;;; action, not propagation, because the agent can act first while the buzzer is still on
;;; the far side (as SG5's timed run relies on, problem analysis T10).
;;;
;;; REQUIRES:
;;;   types     : agent, location, buzzer (optional here)
;;;   nested    : -propagation (derived-state driver); -location (has-location);
;;;               -position (has-position); -holding (holding); -plate-types
;;;               (pressure-plate, toggle-plate); -gate (open, momentarily-open);
;;;               beam-relay (paired; only where BUZZER-BEAM-CUT> facts are given);
;;;               jammer (jammer; rule 12); -placement (placement-reachable,
;;;               placement-options, placement-elevation, place-held-object!);
;;;               -visibility (elevation-visible-for-object);
;;;               -controls (controls, energized); -gears-fan (aimed-at,
;;;               blower-active-for-object, floor drives); -vertical (location-elevation);
;;;               -support-occupancy (on); -support-elevation (*pickup-reach-limit*,
;;;               within-agent-pickup-reach); -interaction-policy
;;;               (object-manipulation-allowed); -reachability (reachable)
;;;   special   : *applying-init-action* (engine)
;;; PROVIDES:
;;;   types     : buzzer -- declared optional here; it joins no role union
;;;   relations : (buzzer-path buzzer $list) -- static
;;;               (buzzer-stretch> buzzer $symbol $symbol) -- west and east stop, or
;;;               PATH-START / PATH-END
;;;               (buzzer-unsettled buzzer $real) -- a side choice is due; the step's time
;;;               (buzzer-rider buzzer $box)
;;;               (buzzer-passenger buzzer $agent) -- the agent riding the rider
;;;               (buzzer-jump> buzzer $symbol $symbol pedestal) -- static; named jumps
;;;               (buzzer-jump-gate> pedestal $gate) -- static; a gate a named jump crosses
;;;               (buzzer-gate-jumps> buzzer $list) -- static; gate jumps, rule 11
;;;               (buzzer-beam-cut> gate $list location receiver) -- static; beam cut, a
;;;               single gate (not a double-gate group) and the path elements between it
;;;               and the crossing
;;;   queries   : buzzer-presses -- for passage; buzzer-stretch-elements,
;;;               buzzer-stretch-choices, buzzer-element-stop, buzzer-rider-reach,
;;;               buzzer-beam-pass-options
;;;   updates   : update-buzzer-stretch!, update-buzzer-rider!,
;;;               update-gate-momentary-status! (sole asserter of MOMENTARILY-OPEN)
;;;               (buzzer-frozen buzzer $symbol) -- jammed at a path location (rule 12)
;;;               (buzzer-trap> buzzer $gate $plate $list) -- static; a trap, rule 14
;;;               (buzzer-trapped buzzer $symbol) -- trapped on a plate's location (rule 14)
;;;               (buzzer-jammer buzzer $jammer) -- the jammer freezing it (JAMMING takes
;;;               only jammer.lisp's TARGET types)
;;;   queries   : energized (overrides -controls: a frozen buzzer's plate, rule 12)
;;;   actions   : time-buzzer, pickup-box-from-buzzer, board-buzzer-rider,
;;;               get-off-buzzer-rider, jump-from-buzzer-rider, jump-onto-buzzer-rider,
;;;               jump-over-gate-from-buzzer-rider, jam-buzzer, put-box-on-buzzer,
;;;               let-buzzer-pass
;;;   init check: buzzer-init-check

(include-tech -propagation)
(include-tech -location)
(include-tech -position)
(include-tech -holding)
(include-tech -plate-types)
(include-tech -gate)
(include-tech -controls)
(include-tech -gears-fan)
(include-tech -vertical)
(include-tech -support-occupancy)
(include-tech -support-elevation)
(include-tech -interaction-policy)
(include-tech -reachability)
(include-tech -visibility)

(in-package :ww)


(define-optional-types buzzer box jammer connector stationary-mine screen tree pedestal
                       floor-blower floor-gears tray receiver)


(define-static-relations
  (buzzer-path buzzer $list)
  (buzzer-jump> buzzer $symbol $symbol pedestal)
  (buzzer-jump-gate> pedestal $gate)
  (buzzer-gate-jumps> buzzer $list)
  (buzzer-beam-cut> gate $list location receiver)
  (buzzer-trap> buzzer $gate $plate $list))


(define-dynamic-relations
  (buzzer-stretch> buzzer $symbol $symbol)
  (buzzer-unsettled buzzer $real)
  (buzzer-rider buzzer $box)
  (buzzer-passenger buzzer $agent)
  (buzzer-frozen buzzer $symbol)
  (buzzer-trapped buzzer $symbol)
  (buzzer-jammer buzzer $jammer))


(define-derived-relations
  momentarily-open)


(defparameter *buzzer-top* 1
  "The buzzer's top above its path's floor: a 1 m body on the floor (told, D,
   2026-12-16; was 3/2, a 1 m body riding 0.5 m up, from a 2026-12-14 note).  A rider's
   bottom rests there.")


(define-init-check buzzer-init-check (literals)
  (:consumes location gate screen)
  (check-init-buzzers literals))


(define-init-check-helper check-init-buzzers (literals)
  "Require a valid path and stretch for every buzzer; reject an initial rider or unsettled
   buzzer, a toggle plate on a path, and the recorder."
  (when (init-type-instances 'buzzer)
    (when (init-type-instances 'recorder)
      (fail-init-check nil "~%A problem with a buzzer has a recorder.~%~
              The recorder does not model buzzers."))
    (dolist (literal (append (positive-init-literals-with-relation 'buzzer-rider literals)
                             (positive-init-literals-with-relation 'buzzer-passenger literals)
                             (positive-init-literals-with-relation 'buzzer-unsettled literals)
                             (positive-init-literals-with-relation 'buzzer-trapped literals)))
      (fail-init-check literal "~%A buzzer starts with a rider, a passenger, unsettled or trapped.~%~
              None is modelled in the initial state."))
    (let ((paths (init-literal-map 'buzzer-path literals 1 2))
          (stretches (make-hash-table :test #'eq)))
      (dolist (literal (positive-init-literals-with-relation 'buzzer-stretch> literals))
        (setf (gethash (second (init-literal-proposition literal)) stretches) literal))
      (dolist (buzzer (init-type-instances 'buzzer))
        (let ((path (gethash buzzer paths))
              (stretch (gethash buzzer stretches)))
          (unless path
            (fail-init-check nil "~%Buzzer ~S has no BUZZER-PATH." buzzer))
          (unless stretch
            (fail-init-check nil "~%Buzzer ~S has no BUZZER-STRETCH>." buzzer))
          (check-init-buzzer-path buzzer path)
          (check-init-buzzer-stretch stretch path)))
      (check-init-buzzer-jumps paths literals)
      (check-init-buzzer-gate-jumps paths literals)
      (check-init-buzzer-traps paths literals)
      (check-init-buzzer-toggle-plates paths literals))))


(define-init-check-helper check-init-buzzer-traps (paths literals)
  "Each BUZZER-TRAP> names a single gate on its buzzer's path, a pressure plate positioned
   at a path location, and a list of pressure plates; one trap per buzzer."
  (let ((seen nil)
        (positions (init-literal-map 'has-position literals 1 2)))
    (dolist (literal (positive-init-literals-with-relation 'buzzer-trap> literals))
      (destructuring-bind (buzzer gate plate releases) (rest (init-literal-proposition literal))
        (let ((path (gethash buzzer paths)))
          (when (member buzzer seen)
            (fail-init-check literal "~%Buzzer ~S has more than one BUZZER-TRAP>." buzzer))
          (push buzzer seen)
          (unless (and (init-type-member-p gate 'gate)
                       (member gate path))
            (fail-init-check literal "~%A BUZZER-TRAP> gate ~S is not a single gate on the ~
                    buzzer's path." gate))
          (unless (and (init-type-member-p plate 'pressure-plate)
                       (member (gethash plate positions) path))
            (fail-init-check literal "~%A BUZZER-TRAP> plate ~S is not a pressure plate at a ~
                    path location." plate))
          (unless (and (listp releases)
                       (every (lambda (release) (init-type-member-p release 'pressure-plate))
                              releases))
            (fail-init-check literal "~%A BUZZER-TRAP> release list ~S is not a list of ~
                    pressure plates." releases)))))))


(define-init-check-helper check-init-buzzer-jumps (paths literals)
  "Each BUZZER-JUMP> names two consecutive elements of its buzzer's path (a gate group by
   its first gate), west first."
  (dolist (literal (positive-init-literals-with-relation 'buzzer-jump> literals))
    (destructuring-bind (buzzer element next pedestal) (rest (init-literal-proposition literal))
      (declare (ignore pedestal))
      (let* ((names (mapcar (lambda (item) (if (consp item) (first item) item))
                            (gethash buzzer paths)))
             (index (position element names)))
        (unless (and index (eql (nth (1+ index) names) next))
          (fail-init-check literal "~%A BUZZER-JUMP> does not name two consecutive path ~
                  elements, west first."))))))


(define-init-check-helper check-init-buzzer-gate-jumps (paths literals)
  "Each BUZZER-GATE-JUMPS> entry is (gate side landing): GATE names a gate element of its
   buzzer's path (a group by its first gate), SIDE is WEST or EAST, LANDING a location."
  (dolist (literal (positive-init-literals-with-relation 'buzzer-gate-jumps> literals))
    (destructuring-bind (buzzer entries) (rest (init-literal-proposition literal))
      (let ((names (mapcar (lambda (item) (if (consp item) (first item) item))
                           (gethash buzzer paths))))
        (dolist (entry entries)
          (unless (and (consp entry)
                       (= (length entry) 3)
                       (member (first entry) names)
                       (init-type-member-p (first entry) 'gate)
                       (member (second entry) '(west east))
                       (init-type-member-p (third entry) 'location))
            (fail-init-check literal "~%A BUZZER-GATE-JUMPS> entry ~S is not (gate side ~
                    landing) with a gate on the path, WEST or EAST, and a location."
                             entry)))))))


(define-init-check-helper check-init-buzzer-path (buzzer path)
  "Each element is a location, gate or screen, or a list of two or more gates; no object
   appears twice."
  (dolist (element path)
    (unless (if (consp element)
              (and (rest element)
                   (every (lambda (gate) (init-type-member-p gate 'gate)) element))
              (or (init-type-member-p element 'location)
                  (init-type-member-p element 'gate)
                  (init-type-member-p element 'screen)))
      (fail-init-check nil "~%Buzzer ~S's path has an invalid element ~S.~%~
              An element is a location, gate or screen, or a list of two or more gates."
                       buzzer element)))
  (let ((objects (alexandria:flatten path)))
    (unless (alexandria:setp objects)
      (fail-init-check nil "~%Buzzer ~S's path names an object twice: ~S." buzzer path))))


(define-init-check-helper check-init-buzzer-stretch (literal path)
  "Each bound is PATH-START, PATH-END or a path element (a gate group by its first gate),
   the west bound before the east one."
  (destructuring-bind (west east) (cddr (init-literal-proposition literal))
    (let ((names (append '(path-start)
                         (mapcar (lambda (element)
                                   (if (consp element) (first element) element))
                                 path)
                         '(path-end))))
      (unless (and (member west names)
                   (member east names)
                   (< (position west names) (position east names)))
        (fail-init-check literal "~%A buzzer's stretch is not two path stops, west first.~%~
                Use PATH-START, PATH-END or path elements (a gate group by its first gate).")))))


(define-init-check-helper check-init-buzzer-toggle-plates (paths literals)
  "Reject a toggle plate at a path location: repeated presses leave no defined latch."
  (dolist (literal (positive-init-literals-with-relation 'has-position literals))
    (destructuring-bind (object place) (rest (init-literal-proposition literal))
      (when (and (init-type-member-p object 'toggle-plate)
                 (loop for path being the hash-values of paths
                       thereis (member place path)))
        (fail-init-check literal "~%Toggle plate ~S lies on a buzzer path.~%~
                A buzzer's repeated presses are modelled only for pressure plates."
                         object)))))


(define-problem-helper buzzer-sub-stretches (stops west east)
  "STOPS holds one flag per path element; WEST and EAST index the stored stretch's bounds
   (-1 and the path length for its ends).  Widen the stretch over bounds that are no longer
   stops, then return, as (west east) index pairs, the stop-free stretches between
   consecutive stops that overlap the stored one."
  (let ((count (length stops))
        (low west)
        (high east))
    (loop while (and (>= low 0) (not (nth low stops)))
          do (decf low))
    (loop while (and (< high count) (not (nth high stops)))
          do (incf high))
    (let ((cuts (append (list low)
                        (loop for index from (1+ low) below high
                              when (nth index stops)
                                collect index)
                        (list high))))
      (loop for (a b) on cuts
            while b
            when (and (< a east) (> b west))
              collect (list a b)))))


(define-problem-helper buzzer-bound-index (path bound)
  "BOUND's index in PATH: -1 for PATH-START, the path's length for PATH-END, otherwise
   the index of the element BOUND names (a gate group by its first gate)."
  (case bound
    (path-start -1)
    (path-end (length path))
    (otherwise (position bound path
                         :key (lambda (element)
                                (if (consp element) (first element) element))))))


(define-problem-helper buzzer-bound-name (path index)
  "The stop name for INDEX in PATH, inverting BUZZER-BOUND-INDEX."
  (cond ((= index -1) 'path-start)
        ((= index (length path)) 'path-end)
        (t (let ((element (nth index path)))
             (if (consp element) (first element) element)))))


(define-problem-helper buzzer-crossing-direction (path gate between)
  "+1 when BETWEEN, the path elements between GATE and its beam's crossing, lie after GATE
   in PATH, -1 when they lie before it, NIL when BETWEEN is empty (no side known)."
  (when between
    (let ((gate-index (buzzer-bound-index path gate))
          (between-index (position (first between) path)))
      (when (and gate-index between-index)
        (if (> between-index gate-index) 1 -1)))))


(define-problem-helper buzzer-bound-gate-p (bound)
  "Whether the stretch bound BOUND names a gate; PATH-START and PATH-END name no object."
  (and (member bound (gethash 'gate *types*)) t))


(define-problem-helper buzzer-step-bound-name (path gate direction)
  "The stop name of the path element one step from GATE in DIRECTION (+1 or -1)."
  (buzzer-bound-name path (+ (buzzer-bound-index path gate) direction)))


(define-update update-buzzer-stretch! ()
  ;; A stale unsettled stamp means an action other than TIME-BUZZER followed the split:
  ;; drop the state.  Otherwise settle the buzzer on its one possible stretch, or mark it
  ;; unsettled when a new stop leaves several.  A settled rider meeting a screen is not
  ;; modelled, so that state is dropped too.
  ;; A frozen buzzer keeps the stops around its location as its stretch, and is released
  ;; there when its jam no longer holds (rule 12).  A trapped buzzer keeps the stretch from
  ;; its trap's gate to the next stop beyond the plate until a release plate is energized;
  ;; a settled buzzer meeting its trap's conditions is trapped (rule 14).
  (doall (?buzzer buzzer)
    (do (assign $now (problem-state.time state))
        (if (and (bind (buzzer-trapped ?buzzer $old-trap-spot))
                 (buzzer-trap-released ?buzzer))
          (not (buzzer-trapped ?buzzer $old-trap-spot)))
        (if (bind (buzzer-trapped ?buzzer $trap-spot))
          (do (assign $trap-bounds (buzzer-trapped-stretch ?buzzer $trap-spot))
              (buzzer-stretch> ?buzzer (first $trap-bounds) (second $trap-bounds)))
        (if (bind (buzzer-frozen ?buzzer $spot))
          (do (if (not (buzzer-jam-holds ?buzzer $spot))
                (do (not (buzzer-frozen ?buzzer $spot))
                    (if (bind (buzzer-jammer ?buzzer $old-jammer))
                      (not (buzzer-jammer ?buzzer $old-jammer)))))
              (assign $bounds (buzzer-frozen-stretch ?buzzer $spot))
              (buzzer-stretch> ?buzzer (first $bounds) (second $bounds)))
        (if (and (bind (buzzer-unsettled ?buzzer $stamp))
                 (/= $stamp $now))
          (inconsistent-state)
          (do (assign $choices (buzzer-stretch-choices ?buzzer))
              (if (rest $choices)
                (if *applying-init-action*
                  (error "Buzzer ~A starts with a stop inside its stretch." ?buzzer)
                  (buzzer-unsettled ?buzzer $now))
                (do (assign $west (first (first $choices)))
                    (assign $east (second (first $choices)))
                    (buzzer-stretch> ?buzzer $west $east)
                    (if (bind (buzzer-unsettled ?buzzer $settled-stamp))
                      (not (buzzer-unsettled ?buzzer $settled-stamp)))))
              (if (and (bind (buzzer-rider ?buzzer $rider))
                       (not (bind (buzzer-unsettled ?buzzer $open-stamp)))
                       (ww-loop for $element in (buzzer-stretch-elements ?buzzer)
                                thereis (and (symbolp $element)
                                             (screen $element))))
                (inconsistent-state))
              (assign $new-trap-spot (buzzer-trap-entry ?buzzer))
              (if $new-trap-spot
                (do (buzzer-trapped ?buzzer $new-trap-spot)
                    (assign $new-trap-bounds (buzzer-trapped-stretch ?buzzer $new-trap-spot))
                    (buzzer-stretch> ?buzzer (first $new-trap-bounds)
                                     (second $new-trap-bounds)))))))))))


(define-update update-buzzer-rider! ()
  ;; A settled buzzer with no rider takes a box hovering in the stream of a floor drive
  ;; whose location is inside its stretch, unless an agent and a tray are at the drive's
  ;; location: the agent times the catch between passes (told by D, 2026-12-16).
  (doall (?buzzer buzzer)
    (if (and (not (bind (buzzer-unsettled ?buzzer $stamp)))
             (not (bind (buzzer-frozen ?buzzer $spot)))
             (not (bind (buzzer-trapped ?buzzer $trap-spot)))
             (not (bind (buzzer-rider ?buzzer $rider))))
      (do (assign $places (buzzer-stretch-elements ?buzzer))
          (assign $hovering nil)
          (doall (?drive (either floor-blower floor-gears))
            (if (and (bind (has-position ?drive $source))
                     (member $source $places)
                     (not (and (exists (?agent agent)
                                 (and (bind (has-location ?agent $agent-place))
                                      (eql $agent-place $source)))
                               (exists (?tray tray)
                                 (and (bind (has-location ?tray $tray-place))
                                      (eql $tray-place $source)))))
                     (bind (aimed-at ?drive $destination)))
              (doall (?box box)
                (if (and (bind (has-location ?box $box-place))
                         (eql $box-place $destination)
                         (not (bind (on ?box $support)))
                         (blower-active-for-object ?box ?drive))
                  (push ?box $hovering)))))
          (if (rest $hovering)
            (error "More than one box hovers in the stretch of buzzer ~A; not modelled."
                   ?buzzer))
          (ww-loop for $box in $hovering
                   do (if (exists (?load support-occupant)
                            (on ?load $box))
                        (error "A loaded box hovers in the stretch of buzzer ~A; not ~
                                modelled." ?buzzer))
                      (bind (has-location $box $box-location))
                      (not (has-location $box $box-location))
                      (buzzer-rider ?buzzer $box))))))


(define-update update-gate-momentary-status! ()
  ;; A closed gate is momentarily open iff some plate a settled buzzer presses, not
  ;; already pressed, completes a normal-mode clause of its controls with the controllers
  ;; now energized.  One press at a time (J3).
  (doall (?gate gate)
    (if (and (not (open ?gate))
             (bind (controls $clauses ?gate $mode))
             (eql $mode 'normal)
             (exists (?plate pressure-plate)
               (and (not (depressed ?plate))
                    (buzzer-presses ?plate)
                    (ww-loop for $clause in $clauses
                             thereis (and (member ?plate $clause)
                                          (ww-loop for $controller in $clause
                                                   always (or (eql $controller ?plate)
                                                              (energized $controller))))))))
      (momentarily-open ?gate)
      (not (momentarily-open ?gate)))))


(define-action time-buzzer
  ;; The agent's side choice at a new stop inside the buzzer's stretch: one successor per
  ;; stretch the buzzer may be left in.  Only this action may follow an unsettled state.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (buzzer-unsettled ?buzzer $stamp))
       (assign $choices (buzzer-stretch-choices ?buzzer)))
  (">" ?agent "times" ?buzzer "to stay between" $west "and" $east)
  (ww-loop for $choice in $choices
           do (assert (assign $west (first $choice))
                      (assign $east (second $choice))
                      (not (buzzer-unsettled ?buzzer $stamp))
                      (buzzer-stretch> ?buzzer $west $east)
                      (finally (propagate-changes!)))))


(define-query buzzer-beam-pass-options (?buzzer buzzer)
  ;; The one-way passages open to ?BUZZER (beam cut): for each bound of its stored stretch
  ;; that is an open gate stopping it, which only a beam cut does, with the crossing on the far side
  ;; of the gate from the stretch, a (west east gate) list giving the stretch's seed on the
  ;; crossing's side; propagation widens it to the next stops.
  (do (bind (buzzer-path ?buzzer $path))
      (bind (buzzer-stretch> ?buzzer $west $east))
      (assign $options nil)
      (if (and (eql (buzzer-bound-gate-p $east) t)  ;PATH-END is no object
               (gate $east)
               (open $east)
               (buzzer-element-stop $east)
               (exists (?connector connector)
                 (and (bind (has-location ?connector $east-place))
                      (exists (?receiver receiver)
                        (bind (buzzer-beam-cut> $east $east-between $east-place
                                                ?receiver)))))
               (eql (buzzer-crossing-direction $path $east $east-between) 1))
        (assign $options
                (cons (list $east (buzzer-step-bound-name $path $east 1) $east) $options)))
      (if (and (eql (buzzer-bound-gate-p $west) t)  ;PATH-START is no object
               (gate $west)
               (open $west)
               (buzzer-element-stop $west)
               (exists (?connector connector)
                 (and (bind (has-location ?connector $west-place))
                      (exists (?receiver receiver)
                        (bind (buzzer-beam-cut> $west $west-between $west-place
                                                ?receiver)))))
               (eql (buzzer-crossing-direction $path $west $west-between) -1))
        (assign $options
                (cons (list (buzzer-step-bound-name $path $west -1) $west $west) $options)))
      $options))


(define-action let-buzzer-pass
  ;; The agent waits while a settled buzzer passes an open beam-cut gate from its far side;
  ;; the gate closes behind it and the buzzer stays on the crossing's side.  One successor
  ;; per such gate bounding the stretch.
  1
  (?agent agent ?buzzer buzzer)
  (and (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-frozen ?buzzer $spot)))
       (not (bind (buzzer-trapped ?buzzer $trap-spot)))
       (assign $options (buzzer-beam-pass-options ?buzzer))
       $options)
  (">" ?agent "lets" ?buzzer "pass" $gate "and stay beyond it")
  (ww-loop for $option in $options
           do (assert (assign $new-west (first $option))
                      (assign $new-east (second $option))
                      (assign $gate (third $option))
                      (buzzer-stretch> ?buzzer $new-west $new-east)
                      (finally (propagate-changes!)))))


(define-action pickup-box-from-buzzer
  ;; Take the rider off from a reachable path location inside the stretch, within pickup
  ;; reach of the rider's bottom.  The first such location in path order is reported.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (buzzer-rider ?buzzer $box))
       (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-passenger ?buzzer $passenger)))
       (object-manipulation-allowed ?agent $box)
       (not (bind (holding ?agent $any-held-object)))
       (bind (has-location ?agent $a-location))
       (assign $from (buzzer-rider-reach ?agent ?buzzer $a-location))
       $from)
  (">" ?agent "takes" $box "off" ?buzzer "at" $from)
  (assert (holding ?agent $box)
          (not (buzzer-rider ?buzzer $box))
          (finally (propagate-changes!))))


(define-query buzzer-boardable (?agent agent ?buzzer buzzer)
  ;; ?BUZZER is settled, carries an unloaded rider and no passenger, and ?AGENT holds no
  ;; tray (rule 8).
  (and (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-frozen ?buzzer $spot)))
       (bind (buzzer-rider ?buzzer $box))
       (not (bind (buzzer-passenger ?buzzer $passenger)))
       (not (exists (?load support-occupant)
              (on ?load $box)))
       (not (and (bind (holding ?agent $held))
                 (tray $held)))))


(define-query buzzer-hover-drive (?buzzer buzzer ?location location)
  ;; A floor drive aimed at ?LOCATION whose own location lies inside ?BUZZER's stretch, or
  ;; NIL.
  (do (assign $places (buzzer-stretch-elements ?buzzer))
      (assign $found nil)
      (doall (?drive (either floor-blower floor-gears))
        (if (and (not $found)
                 (bind (aimed-at ?drive $destination))
                 (eql $destination ?location)
                 (bind (has-position ?drive $source))
                 (member $source $places))
          (assign $found ?drive)))
      $found))


(define-query buzzer-gap-covered (?buzzer buzzer ?element)
  ;; Whether the gap just past the path element ?ELEMENT lies inside ?BUZZER's stored
  ;; stretch: neither its west bound east of ?ELEMENT, nor its east bound west of the next.
  (do (bind (buzzer-path ?buzzer $path))
      (bind (buzzer-stretch> ?buzzer $west $east))
      (assign $index (buzzer-bound-index $path ?element))
      (and (<= (buzzer-bound-index $path $west) $index)
           (<= (1+ $index) (buzzer-bound-index $path $east)))))


(define-query buzzer-jump-gate-clear (?pedestal pedestal)
  ;; A named jump to or from ?PEDESTAL crosses no gate, or its gate is open or momentarily
  ;; open (rule 10).
  (or (not (bind (buzzer-jump-gate> ?pedestal $gate)))
      (open $gate)
      (momentarily-open $gate)))


(define-action board-buzzer-rider
  ;; Rule 8: from a hover over a floor drive inside the stretch, onto the rider's top.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (has-location ?agent $location))
       (not (bind (on ?agent $support)))
       (buzzer-boardable ?agent ?buzzer)
       (assign $drive (buzzer-hover-drive ?buzzer $location))
       $drive
       (bind (buzzer-rider ?buzzer $box)))
  (">" ?agent "boards" $box "riding" ?buzzer "over" $drive)
  (assert (not (has-location ?agent $location))
          (if (standing-clear ?agent)
            (not (standing-clear ?agent)))
          (buzzer-passenger ?buzzer ?agent)
          (finally (propagate-changes!))))


(define-action get-off-buzzer-rider
  ;; Rule 9: down to the ground at a path location inside the settled stretch.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (buzzer-passenger ?buzzer $passenger))
       (eql $passenger ?agent)
       (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (assign $places (ww-loop for $place in (buzzer-stretch-elements ?buzzer)
                                when (and (symbolp $place)
                                          (location $place))
                                  collect $place))
       $places)
  (">" ?agent "gets off" ?buzzer "at" $place)
  (ww-loop for $place in $places
           do (assert (not (buzzer-passenger ?buzzer ?agent))
                      (has-location ?agent $place)
                      (finally (propagate-changes!)))))


(define-action jump-from-buzzer-rider
  ;; Rule 10: from the rider up onto a named pedestal while passing it.
  1
  (?agent agent ?buzzer buzzer ?pedestal pedestal)
  (and (bind (buzzer-passenger ?buzzer $passenger))
       (eql $passenger ?agent)
       (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-frozen ?buzzer $spot)))
       (bind (buzzer-rider ?buzzer $box))
       (bind (buzzer-jump> ?buzzer $element $next ?pedestal))
       (buzzer-gap-covered ?buzzer $element)
       (buzzer-jump-gate-clear ?pedestal)
       (bind (has-position ?pedestal $site))
       (<= (- (top ?pedestal)
              (+ (location-elevation $site) *buzzer-top* (object-height $box)))
           *vertical-reach-limit*))
  (">" ?agent "jumps from" ?buzzer "onto" ?pedestal)
  (assert (not (buzzer-passenger ?buzzer ?agent))
          (has-location ?agent $site)
          (on ?agent ?pedestal)
          (finally (propagate-changes!))))


(define-action jump-onto-buzzer-rider
  ;; Rule 10: from a named pedestal down onto the rider while it passes.
  1
  (?agent agent ?buzzer buzzer ?pedestal pedestal)
  (and (on ?agent ?pedestal)
       (bind (has-location ?agent $site))
       (buzzer-boardable ?agent ?buzzer)
       (bind (buzzer-jump> ?buzzer $element $next ?pedestal))
       (buzzer-gap-covered ?buzzer $element)
       (buzzer-jump-gate-clear ?pedestal))
  (">" ?agent "jumps from" ?pedestal "onto the rider of" ?buzzer)
  (assert (not (on ?agent ?pedestal))
          (if (standing-clear ?agent)
            (not (standing-clear ?agent)))
          (not (has-location ?agent $site))
          (buzzer-passenger ?buzzer ?agent)
          (finally (propagate-changes!))))


(define-problem-helper buzzer-gate-jump-candidates (entries west east)
  "The (gate landing) pairs of the BUZZER-GATE-JUMPS> ENTRIES whose gate is the stretch's
   bound on the entry's side: WEST for a westward jump, EAST for an eastward one."
  (loop for (gate side landing) in entries
        when (eql gate (if (eq side 'west) west east))
          collect (list gate landing)))


(define-query buzzer-gate-jump-clear (?buzzer buzzer ?gate gate ?box box)
  ;; Whether an agent on ?BOX riding ?BUZZER clears the path element named ?GATE: every gate
  ;; in it tops out at most *vertical-reach-limit* above the rider's top (rule 11).
  (do (bind (buzzer-path ?buzzer $path))
      (assign $element (nth (buzzer-bound-index $path ?gate) $path))
      (assign $gates (if (consp $element) $element (list $element)))
      (assign $launch (+ (base ?gate) *buzzer-top* (object-height ?box)))
      (ww-loop for $member in $gates
               always (<= (- (top $member) $launch) *vertical-reach-limit*))))


(define-action jump-over-gate-from-buzzer-rider
  ;; Rule 11: from the rider over the closed gate bounding the stretch, to the ground beyond.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (buzzer-passenger ?buzzer $passenger))
       (eql $passenger ?agent)
       (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-frozen ?buzzer $spot)))
       (bind (buzzer-rider ?buzzer $box))
       (bind (buzzer-gate-jumps> ?buzzer $entries))
       (bind (buzzer-stretch> ?buzzer $west $east))
       (assign $landings (ww-loop for $pair in (buzzer-gate-jump-candidates $entries $west $east)
                                  for $landing = (second $pair)
                                  when (buzzer-gate-jump-clear ?buzzer (first $pair) $box)
                                    collect $landing))
       $landings)
  (">" ?agent "jumps from" ?buzzer "over the gate ending its stretch to" $landing)
  (ww-loop for $landing in $landings
           do (assert (not (buzzer-passenger ?buzzer ?agent))
                      (has-location ?agent $landing)
                      (finally (propagate-changes!)))))


(define-query buzzer-presses (?plate pressure-plate)
  ;; ?PLATE lies inside some settled buzzer's stretch, so it is pressed from time to time.
  ;; A frozen or trapped buzzer presses only its own plate, steadily (ENERGIZED).
  (and (bind (has-position ?plate $place))
       (exists (?buzzer buzzer)
         (and (not (bind (buzzer-unsettled ?buzzer $stamp)))
              (not (bind (buzzer-frozen ?buzzer $spot)))
              (not (bind (buzzer-trapped ?buzzer $trap-spot)))
              (member $place (buzzer-stretch-elements ?buzzer))))))


(define-query buzzer-rider-reach (?agent agent ?buzzer buzzer ?a-location location)
  ;; The first path location inside the stretch that ?AGENT reaches from ?A-LOCATION with
  ;; the rider's bottom within pickup reach; NIL when there is none.
  (do (assign $limit *pickup-reach-limit*)
      (assign $found nil)
      (ww-loop for $place in (buzzer-stretch-elements ?buzzer)
               until $found
               do (if (and (symbolp $place)
                           (location $place)
                           (reachable ?agent $place ?a-location))
                    (do (assign $rider-bottom (+ (location-elevation $place) *buzzer-top*))
                        (if (within-agent-pickup-reach ?agent $rider-bottom $limit)
                          (assign $found $place)))))
      $found))


(define-query buzzer-stretch-choices (?buzzer buzzer)
  ;; The stretches, as (west east) stop names, that the buzzer may be in under the current
  ;; stops: one when it is settled, several after a new stop inside its stored stretch.
  (do (bind (buzzer-path ?buzzer $path))
      (bind (buzzer-stretch> ?buzzer $west $east))
      (assign $stops (ww-loop for $element in $path
                              collect (buzzer-element-stop $element)))
      (ww-loop for $pair in (buzzer-sub-stretches $stops
                                                  (buzzer-bound-index $path $west)
                                                  (buzzer-bound-index $path $east))
               collect (list (buzzer-bound-name $path (first $pair))
                             (buzzer-bound-name $path (second $pair))))))


(define-query buzzer-stretch-elements (?buzzer buzzer)
  ;; The path elements strictly inside the buzzer's stored stretch, in path order; for a
  ;; frozen or trapped buzzer, only its location (rules 12 and 14).
  (if (or (bind (buzzer-frozen ?buzzer $spot))
          (bind (buzzer-trapped ?buzzer $spot)))
    (list $spot)
   (do (bind (buzzer-path ?buzzer $path))
      (bind (buzzer-stretch> ?buzzer $west $east))
      (assign $low (buzzer-bound-index $path $west))
      (assign $high (buzzer-bound-index $path $east))
      (ww-loop for $element in $path
               for $index from 0
               when (< $low $index $high)
                 collect $element))))


(define-query buzzer-element-stop (?element)
  ;; Whether the path element ?ELEMENT now stops a buzzer (rule 2).
  (if (consp ?element)
    (ww-loop for $gate in ?element
             thereis (not (open $gate)))
    (or (and (gate ?element)
             (not (open ?element)))
        (and (gate ?element)
             (exists (?connector connector)
               (and (bind (has-location ?connector $connector-place))
                    (exists (?receiver receiver)
                      (and (bind (buzzer-beam-cut> ?element $between $connector-place
                                                   ?receiver))
                           (paired ?connector ?receiver)
                           (not (ww-loop for $other in $between
                                         thereis (buzzer-element-stop $other))))))))
        (and (location ?element)
             (or (exists (?object (either box connector jammer stationary-mine))
                   (and (bind (has-location ?object $place))
                        (eql $place ?element)))
                 (exists (?tree tree)
                   (and (has-position ?tree ?element)
                        (not (felled ?tree)))))))))


;;;; TRAPPING BY A GATE (rule 14) ;;;;


(define-problem-helper buzzer-trap-bounds (path stops gate-index spot-index)
  "The (west east) stop names of a stretch trapped between the gate at GATE-INDEX and the
   next stop beyond the plate location at SPOT-INDEX, or the path's end."
  (if (> spot-index gate-index)
    (let ((high (1+ spot-index))
          (count (length stops)))
      (loop while (and (< high count) (not (nth high stops)))
            do (incf high))
      (list (buzzer-bound-name path gate-index) (buzzer-bound-name path high)))
    (let ((low (1- spot-index)))
      (loop while (and (>= low 0) (not (nth low stops)))
            do (decf low))
      (list (buzzer-bound-name path low) (buzzer-bound-name path gate-index)))))


(define-query buzzer-trapped-stretch (?buzzer buzzer ?spot)
  ;; The stretch a buzzer trapped at ?SPOT keeps: from its trap's gate to the next stop
  ;; beyond ?SPOT (rule 14).
  (do (bind (buzzer-path ?buzzer $path))
      (bind (buzzer-trap> ?buzzer $gate $plate $releases))
      (assign $stops (ww-loop for $element in $path
                              collect (buzzer-element-stop $element)))
      (buzzer-trap-bounds $path $stops (buzzer-bound-index $path $gate)
                          (buzzer-bound-index $path ?spot))))


(define-query buzzer-trap-released (?buzzer buzzer)
  ;; Some release plate of ?BUZZER's trap is energized, so its gate stays open (rule 14).
  (and (bind (buzzer-trap> ?buzzer $gate $plate $releases))
       (ww-loop for $release in $releases
                thereis (energized $release))))


(define-query buzzer-trap-entry (?buzzer buzzer)
  ;; The plate location where ?BUZZER is now trapped, or NIL: it is settled, unfrozen and
  ;; untrapped, with no rider or passenger, its stretch holds the open trap gate and the
  ;; plate's location, and no release plate is energized (rule 14).
  (if (and (bind (buzzer-trap> ?buzzer $gate $plate $releases))
           (not (bind (buzzer-unsettled ?buzzer $stamp)))
           (not (bind (buzzer-frozen ?buzzer $spot)))
           (not (bind (buzzer-trapped ?buzzer $trap-spot)))
           (not (bind (buzzer-rider ?buzzer $rider)))
           (not (bind (buzzer-passenger ?buzzer $passenger)))
           (bind (has-position $plate $place))
           (assign $elements (buzzer-stretch-elements ?buzzer))
           (member $gate $elements)
           (member $place $elements)
           (not (buzzer-trap-released ?buzzer)))
    $place))


;;;; FREEZING (rule 12) AND A BOX ONTO A FROZEN BUZZER (rule 13) ;;;;


(define-problem-helper buzzer-frozen-bounds (path stops index)
  "The (west east) stop names around the element at INDEX: the nearest stop on each side,
   or the path's end."
  (let ((low (1- index))
        (high (1+ index))
        (count (length stops)))
    (loop while (and (>= low 0) (not (nth low stops)))
          do (decf low))
    (loop while (and (< high count) (not (nth high stops)))
          do (incf high))
    (list (buzzer-bound-name path low) (buzzer-bound-name path high))))


(define-query buzzer-frozen-stretch (?buzzer buzzer ?spot)
  ;; The stretch a buzzer frozen at ?SPOT keeps: the stops around it (rule 12).
  (do (bind (buzzer-path ?buzzer $path))
      (assign $stops (ww-loop for $element in $path
                              collect (buzzer-element-stop $element)))
      (buzzer-frozen-bounds $path $stops (buzzer-bound-index $path ?spot))))


(define-query buzzer-visible-at (?view ?location location ?viewer-elevation ?spot)
  ;; Sight from ?VIEWER-ELEVATION over ?LOCATION to a buzzer at the path location ?SPOT,
  ;; seen at its top.
  (or (eql ?location ?spot)
      (elevation-visible-for-object
        ?view ?location ?viewer-elevation ?spot (+ (location-elevation ?spot) *buzzer-top*))))


(define-query buzzer-jam-holds (?buzzer buzzer ?spot)
  ;; Some placed jammer jamming ?BUZZER still sees it at ?SPOT (rule 12).
  (and (bind (buzzer-jammer ?buzzer $jammer))
       (bind (has-location $jammer $j-location))
       (buzzer-visible-at nil $j-location (top $jammer) ?spot)))


(define-query energized
    (?controller (either receiver pressure-plate toggle-plate switch))
  ;; -controls' ENERGIZED, overridden here: a pressure plate is also energized while a
  ;; frozen or trapped buzzer stands on its location (rules 12 and 14).  Keep the rest in
  ;; step with -controls.
  (or (and (receiver ?controller)
           (active ?controller))
      (and (pressure-plate ?controller)
           (or (depressed ?controller)
               (and (bind (has-position ?controller $plate-place))
                    (exists (?buzzer buzzer)
                      (or (and (bind (buzzer-frozen ?buzzer $spot))
                               (eql $spot $plate-place))
                          (and (bind (buzzer-trapped ?buzzer $trap-spot))
                               (eql $trap-spot $plate-place)))))))
      (and (toggle-plate ?controller)
           (latched ?controller))
      (and (switch ?controller)
           (switched-on ?controller))))


(define-query buzzer-jam-options
    (?agent agent ?a-location location ?location location ?jammer jammer ?buzzer buzzer)
  ;; The (spot placement) pairs for JAM-BUZZER: a path location inside the stretch that the
  ;; agent sees from ?A-LOCATION, and a placement at ?LOCATION from whose jammer top it is
  ;; seen too.
  (do (assign $places (placement-options ?agent ?location ?jammer))
      (assign $pairs nil)
      (ww-loop for $spot in (buzzer-stretch-elements ?buzzer)
               do (if (and (symbolp $spot)
                           (location $spot)
                           (buzzer-visible-at ?agent ?a-location (top ?agent) $spot))
                    (ww-loop for $option in $places
                             do (if (buzzer-visible-at
                                      ?agent ?location
                                      (+ (placement-elevation ?location $option)
                                         (object-height ?jammer))
                                      $spot)
                                  (push (list $spot $option) $pairs)))))
      (reverse $pairs)))


(define-action jam-buzzer
  ;; Rule 12: set the held jammer down where both the agent and the jammer see the buzzer,
  ;; freezing it at a path location inside its settled stretch: one successor per frozen
  ;; location and jammer placement.
  1
  (?agent agent ?buzzer buzzer ?location location)
  (and (bind (holding ?agent $jammer))
       (jammer $jammer)
       (not (bind (buzzer-unsettled ?buzzer $stamp)))
       (not (bind (buzzer-frozen ?buzzer $old-spot)))
       (not (bind (buzzer-trapped ?buzzer $trap-spot)))
       (not (bind (buzzer-passenger ?buzzer $passenger)))
       (bind (has-location ?agent $a-location))
       (placement-reachable ?agent ?location $a-location)
       (assign $pairs (buzzer-jam-options ?agent $a-location ?location $jammer ?buzzer))
       $pairs)
  (">" ?agent "jams" ?buzzer "at" $spot "with" $jammer "at" ?location "on" $place)
  (ww-loop for $pair in $pairs
           do (assert (assign $spot (first $pair))
                      (assign $place (second $pair))
                      (buzzer-jammer ?buzzer $jammer)
                      (buzzer-frozen ?buzzer $spot)
                      (place-held-object! ?agent $jammer ?location $place)
                      (finally (propagate-changes!)))))


(define-action put-box-on-buzzer
  ;; Rule 13: set the held box on top of a frozen buzzer with no rider.
  1
  (?agent agent ?buzzer buzzer)
  (and (bind (buzzer-frozen ?buzzer $spot))
       (not (bind (buzzer-rider ?buzzer $rider)))
       (bind (holding ?agent $box))
       (box $box)
       (not (exists (?load support-occupant)
              (on ?load $box)))
       (bind (has-location ?agent $a-location))
       (reachable ?agent $spot $a-location)
       (assign $buzzer-top (+ (location-elevation $spot) *buzzer-top*))
       (within-agent-placement-reach ?agent $buzzer-top))
  (">" ?agent "puts" $box "on" ?buzzer "frozen at" $spot)
  (assert (not (holding ?agent $box))
          (buzzer-rider ?buzzer $box)
          (finally (propagate-changes!))))
