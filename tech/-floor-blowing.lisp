;;; Filename: -floor-blowing.lisp

;;; Shared floor-blowing behavior for both forms of floor-directed blower:
;;;
;;;   * a removable fan mounted on floor-gears; and
;;;   * a fixed combined floor-blower.
;;;
;;; Floor-mounted fans and fixed floor blowers expose the same flush support surface.
;;; While blowing, they launch occupants to the drive's aimed-at destination and sustain
;;; them there.  When the stream stops, unsupported occupants at that destination fall
;;; back onto the stopped source (D, 2026-12-10), or to the ground at the drive's location
;;; when no fan is mounted there or the source's top is taken.  Two loads that fall together
;;; and cannot both land on the source go to the ground, since nothing says which would.  The
;;; public floor-gears.lisp and floor-blower.lisp
;;; technologies both include this file so a problem can name the kind of object it
;;; actually declares without duplicating the shared physics.
;;; Like every blower drive, each floor drive must have exactly one HAS-POSITION source and
;;; AIMED-AT destination; -gears-fan owns that shared completeness check beside AIMED-AT.
;;; Each floor drive must also have its own destination.  Hover state records the destination,
;;; not a launch-source relation, so sharing one destination would make the eventual drop-back
;;; source ambiguous; FLOOR-BLOWING-INIT-CHECK rejects that floor-only error.
;;; A floor stream rises vertically.  When both its positioned source and destination have
;;; LOCATION-COORDS>, the same check therefore requires their x/y coordinates to match.
;;; Whenever both endpoint levels are authored through coordinates or HAS-ELEVATION, the
;;; destination must also be strictly above the source.  Problems omitting either piece of
;;; geometry retain the abstract source/destination representation.
;;;
;;; A blower raised by HAS-HEIGHT (-height) lifts from its top, and what falls when the stream
;;; stops lands there; what is put down or jumps off at the hover lands on the ground around it.
;;;
;;; Only an agent or a box catches the stream, and a launched box carries its stack.  A
;;; jamming jammer or paired connector riding a box retains its relation through launch and
;;; fall; propagation re-derives the effect from its new location.  Any other object resting
;;; on the source is pushed aside onto the source location's ground (D, 2026-12-09).
;;;
;;; An agent riding the stream up holding a tray catches a box hovering at the destination
;;; on the tray rather than knocking it down (told by D, 2026-12-15); the box then rides the
;;; tray as any load does, through a jump off the hover too.
;;;
;;; An agent hovering unsupported at a floor drive's destination can jump off, back to the
;;; ground at the drive's location, holding something or not (told by D, 2026-12-14).  It
;;; lands beside the source, not on it, so it is not relaunched.  FLOOR-STREAM-EXIT-
;;; TRANSITIONS offers that jump to MOVE; danger at the landing is left to -threat's
;;; backstop, as for any transition.  Anything put down at a hover drops the same way, to the
;;; ground at the drive's location, unless it is put on something hovering there (told by D,
;;; 2026-12-14): this file overrides -placement's STREAM-DROP-LOCATION seam, which names
;;; that location and is also where the jump lands.
;;;
;;; A problem can name farther jumps off a hover (told by D, 2026-12-18: from floor-gears1's
;;; hover, west over gate4 and gate5, holding something or not).
;;; (FLOOR-STREAM-JUMPS> destination landings), authored in the spec, lists ground locations
;;; the agent can also jump to from that hover.  They are offered beside the drop to the
;;; drive's location, with no gate or distance test: the hover is above whatever lies
;;; between, and a jump down is unrestricted.
;;;
;;; A stream can hold a box higher than an agent (measured in cloud-bouncer, 2026-12-22: a
;;; box's base 1 m above an agent's feet).  (BOX-HOVER-ELEVATION> destination level), authored
;;; in the spec, gives the level of a box's base at that destination; without it a box hovers at
;;; the destination's own level, as an agent does.
;;;
;;; With a recorder, only bodies that meet affect each other in the stream: an arriving agent
;;; knocks down a hovering box, and an arriving box lifts a hovering occupant, of its own layer
;;; only.  A ghost's held tray is the exception, catching a live box as it carries one elsewhere.
;;;
;;; REQUIRES:
;;;   types     : agent, location
;;;   nested    : -gears-fan (types, mounting, shared blower state and cargo actions);
;;;               -vertical (base, location-coords>, has-elevation, and the
;;;               location-level seam overridden here); -configuration-transition
;;;               (the provider registry and MOVE's transition contract); -placement, via
;;;               -gears-fan (the stream-drop-location seam overridden here)
;;;   driver    : the derived propagation driver calls update-floor-blowing-status!
;;;               after update-blower-status!
;;; PROVIDES:
;;;   query     : location-level -- overrides -vertical's seam so an undeclared
;;;               floor-stream destination defaults to the in-air hover elevation 10.
;;;               LOCATION-ELEVATION itself is NOT overridden: it is -vertical's memoizing
;;;               entry point, and overriding it would discard the memo.  This override
;;;               reads only static relations -- LOCATION-COORDS>, HAS-ELEVATION, AIMED-AT
;;;               -- which is what keeps that memo sound
;;;   query     : unsupported-base -- overrides -vertical's seam for a hovering box
;;;   relation  : (box-hover-elevation> location $rational) -- static; see above
;;;   updates   : update-floor-blowing-status!, blow-occupants-away!, drop-occupants!,
;;;               knock-hovering-boxes!, catch-hovering-boxes!
;;;   query     : floor-stream-hovering-occupants
;;;   query     : stream-drop-location -- overrides -placement's seam: a floor drive's
;;;               location for its destination, else NIL.  Static relations only
;;;   relation  : (floor-stream-jumps> location $list) -- static; named jumps off a hover
;;;   provider  : floor-stream-exit-transitions, registered with -configuration-transition:
;;;               the jump off a hover, back to the ground at the drive's location, and
;;;               each named jump
;;;   init check: floor-blowing-init-check -- destinations have unique drive owners,
;;;               geometry-known lifts rise vertically, and each named jump leaves a
;;;               floor drive's destination for a list of locations

(include-tech -propagation)
(include-tech -gears-fan)
(include-tech -vertical)
(include-tech -configuration-transition)

(in-package :ww)


(define-optional-types agent box tray)


(define-static-relations
  (floor-stream-jumps> location $list)  ;hover destination, ground landings
  (box-hover-elevation> location $rational))  ;hover destination, level of a hovering box's base


(define-init-check floor-blowing-init-check (literals)
  (check-init-floor-destinations-have-unique-drives literals)
  (check-init-floor-drive-geometry literals)
  (check-init-floor-stream-jumps literals)
  (check-init-box-hover-elevations literals))


(define-init-check-helper check-init-box-hover-elevations (literals)
  "Each BOX-HOVER-ELEVATION> names a floor drive's AIMED-AT destination."
  (let ((destinations
          (loop for literal in (positive-init-literals-with-relation 'aimed-at literals)
                for (drive destination) = (rest (init-literal-proposition literal))
                when (init-floor-drive-p drive)
                  collect destination)))
    (dolist (literal (positive-init-literals-with-relation 'box-hover-elevation> literals))
      (let ((hover (second (init-literal-proposition literal))))
        (unless (member hover destinations)
          (fail-init-check literal "~%A BOX-HOVER-ELEVATION> names ~S, which no floor drive ~
                  is aimed at." hover))))))


(define-init-check-helper check-init-floor-stream-jumps (literals)
  "Each FLOOR-STREAM-JUMPS> names a floor drive's AIMED-AT destination and a nonempty list of
   locations."
  (let ((destinations
          (loop for literal in (positive-init-literals-with-relation 'aimed-at literals)
                for (drive destination) = (rest (init-literal-proposition literal))
                when (init-floor-drive-p drive)
                  collect destination)))
    (dolist (literal (positive-init-literals-with-relation 'floor-stream-jumps> literals))
      (destructuring-bind (hover landings) (rest (init-literal-proposition literal))
        (unless (member hover destinations)
          (fail-init-check literal "~%A FLOOR-STREAM-JUMPS> starts at ~S, which no floor ~
                  drive is aimed at." hover))
        (unless (and (consp landings)
                     (every (lambda (landing) (init-type-member-p landing 'location))
                            landings))
          (fail-init-check literal "~%A FLOOR-STREAM-JUMPS> landing list ~S is not a ~
                  nonempty list of locations." landings))))))


(define-init-check-helper check-init-floor-destinations-have-unique-drives (literals)
  "Reject two floor drives aimed at one destination, whose hover state could not retain a
   unique drop-back source."
  (let ((owners (make-hash-table :test #'eq)))
    (dolist (literal (positive-init-literals-with-relation 'aimed-at literals))
      (destructuring-bind (drive destination) (rest (init-literal-proposition literal))
        (when (init-floor-drive-p drive)
          (check-init-floor-destination-owner literal drive destination owners))))))


(define-init-check-helper init-floor-drive-p (drive)
  (or (init-type-member-p drive 'floor-gears)
      (init-type-member-p drive 'floor-blower)))


(define-init-check-helper check-init-floor-destination-owner
    (literal drive destination owners)
  (multiple-value-bind (owner presentp) (gethash destination owners)
    (when (and presentp (not (eql owner drive)))
      (fail-init-check
        literal
        "~%Floor drives must not share an AIMED-AT destination.~%~
         Destination:  ~S~%~
         First drive:  ~S~%~
         Second drive: ~S~%~
         A hovering occupant records only its destination, so it would have no unique ~
         source to return to when the streams stop."
        destination owner drive))
    (setf (gethash destination owners) drive)))


(define-init-check-helper check-init-floor-drive-geometry (literals)
  "Require a geometry-known floor stream to rise vertically above its source."
  (let ((positions (init-literal-map 'has-position literals 1 2))
        (coordinates (init-location-xy-map literals))
        (levels (init-location-level-map literals))
        (heights (init-literal-map 'has-height literals 1 2)))
    (dolist (literal (positive-init-literals-with-relation 'aimed-at literals))
      (destructuring-bind (drive destination) (rest (init-literal-proposition literal))
        (when (init-floor-drive-p drive)
          (let ((source (gethash drive positions)))
            (check-init-floor-drive-coordinate-pair
              literal drive source destination coordinates)
            (check-init-floor-drive-level-pair
              literal drive source destination levels (gethash drive heights 0))))))))


(define-init-check-helper check-init-floor-drive-coordinate-pair
    (literal drive source destination coordinates)
  (let ((source-point (and source (gethash source coordinates)))
        (destination-point (gethash destination coordinates)))
    (when (and source-point destination-point
               (not (equal source-point destination-point)))
      (fail-init-check
        literal
        "~%A coordinate-known floor stream must be vertical.~%~
         Drive:       ~S~%~
         Source:      ~S at ~S~%~
         Destination: ~S at ~S~%~
         Give its HAS-POSITION source and AIMED-AT destination the same x/y coordinates."
        drive source source-point destination destination-point))))


(define-init-check-helper check-init-floor-drive-level-pair
    (literal drive source destination levels height)
  (multiple-value-bind (source-level source-known-p) (gethash source levels)
    (multiple-value-bind (destination-level destination-known-p)
        (gethash destination levels)
      (when (and source-known-p destination-known-p
                 (not (< (+ source-level height) destination-level)))
        (fail-init-check
          literal
          "~%A level-known floor stream destination must be above its source, a raised ~
          blower's height included.~%~
           Drive:       ~S~%~
           Source:      ~S at level ~S~%~
           Destination: ~S at level ~S~%~
           Give the destination a strictly greater level."
          drive source source-level destination destination-level)))))


(define-query location-level (?location location)
  ;; Overrides -vertical's plain BASE lookup: an undeclared location that is some floor
  ;; drive's aimed-at destination floats at the default in-the-air hover level of 10.  An
  ;; authored level always wins, whether written as LOCATION-COORDS>'s third coordinate or
  ;; as HAS-ELEVATION.  Wall destinations remain ordinary ground locations.
  (if (or (bind (location-coords> ?location $x $y $z))
          (bind (has-elevation ?location $level)))
    (base ?location)
    (if (exists (?g (either floor-gears floor-blower))
          (and (bind (aimed-at ?g $dest))
               (eql $dest ?location)))
      10
      0)))


(define-query unsupported-base (?object vertical-object ?location location)
  ;; Overrides -vertical's seam: a box hovering where BOX-HOVER-ELEVATION> gives a level has
  ;; its base there.
  (if (and (box ?object)
           (bind (box-hover-elevation> ?location $level)))
    $level
    (fixed-base ?location)))


(define-update update-floor-blowing-status! ()
  ;; Pass 1 launches each occupant only when its environmental view says the source is
  ;; active.  In recorder problems, live occupants therefore read playback turning while
  ;; ghosts read recording turning.  Pass 2 applies the same distinction when deciding
  ;; whether an unsupported occupant remains sustained at a destination.
  (do (doall (?source (either fan floor-blower wall-blower angled-blower))
        (do (assign $drive (blower-drive ?source))
            (if (or (floor-gears $drive)
                    (floor-blower $drive))
              (blow-occupants-away! ?source $drive))))
      (doall (?g (either floor-gears floor-blower))
        (do (bind (aimed-at ?g $destination))
            (drop-occupants! ?g $destination)))))


(define-update blow-occupants-away!
    (?source (either fan floor-blower)
     ?drive (either floor-gears floor-blower))
  ;; Launch every active-view agent or box resting on the source, preserving any stack above
  ;; it.  Any other active-view occupant is pushed aside onto the ground at the source.  An
  ;; arriving agent first knocks a box hovering at the destination down to the ground at
  ;; the drive's location; an arriving box takes a hovering agent or box on its top, both
  ;; then hovering (told by D, 2026-12-14).  An arriving agent holding a tray instead
  ;; catches the hovering box on the tray (told by D, 2026-12-15).  A loaded box arriving
  ;; under a hovering occupant, or two hovering occupants, are not modelled.
  (do (bind (aimed-at ?drive $destination))
      (doall (?x support-occupant)
        (if (and (on ?x ?source)
                 (blower-active-for-object ?x ?drive))
          (do (not (on ?x ?source))
              (if (agent ?x)
                (do (if (and (bind (holding ?x $held))
                             (tray $held))
                      (catch-hovering-boxes! $destination $held))
                    (knock-hovering-boxes! ?drive $destination ?x)
                    (relocate-stack! ?x $destination)))
              (if (box ?x)
                (do (assign $hovering
                            (ww-loop for $occupant in (floor-stream-hovering-occupants $destination)
                                     when (support-use-allowed $occupant ?x)
                                       collect $occupant))
                    (if (rest $hovering)
                      (error "Several occupants hover at ~A; not modelled." $destination))
                    (if (and $hovering
                             (exists (?load support-occupant)
                               (on ?load ?x)))
                      (error "A loaded box rises under an occupant hovering at ~A; not ~
                              modelled." $destination))
                    (relocate-stack! ?x $destination)
                    (ww-loop for $rider in $hovering
                             do (on $rider ?x)))))))))


(define-update knock-hovering-boxes!
    (?drive (either floor-gears floor-blower) ?destination location ?agent agent)
  ;; Move each box hovering at ?DESTINATION, with anything on it, down to the ground at
  ;; ?DRIVE's location (told by D, 2026-12-14: an agent riding the stream up knocks it out),
  ;; unless it is of the other recorder layer than ?AGENT, which then passes through it.
  (do (bind (has-position ?drive $g-location))
      (doall (?box box)
        (if (and (bind (has-location ?box $place))
                 (eql $place ?destination)
                 (not (bind (on ?box $support)))
                 (support-occupancy-conflict-p ?agent ?box))
          (relocate-stack! ?box $g-location)))))


(define-update catch-hovering-boxes! (?destination location ?tray tray)
  ;; An agent riding the stream up holding ?TRAY catches the box hovering at ?DESTINATION,
  ;; with anything on it, on the tray (told by D, 2026-12-15).  BLOW-OCCUPANTS-AWAY! knocks
  ;; down a box the tray cannot take, then moves the tray and its new load up with the
  ;; agent.  Two hovering boxes the tray may carry are not modelled.
  (do (assign $boxes (ww-loop for $x in (floor-stream-hovering-occupants ?destination)
                              when (and (box $x)
                                        (support-use-allowed $x ?tray))
                                collect $x))
      (if (rest $boxes)
        (error "Several boxes hover at ~A; not modelled." ?destination))
      (assign $box (first $boxes))
      (if (and $box
               (cleartop ?tray $box))
        (on $box ?tray))))


(define-query floor-stream-hovering-occupants (?destination location)
  ;; The agents and boxes hovering unsupported at the floor-stream destination ?DESTINATION.
  (do (assign $hovering nil)
      (doall (?x (either agent box))
        (if (and (bind (has-location ?x $place))
                 (eql $place ?destination)
                 (not (bind (on ?x $support))))
          (push ?x $hovering)))
      $hovering))


(define-update drop-occupants!
    (?drive (either floor-gears floor-blower) ?destination location)
  ;; Return each unsupported stack base only when no floor drive aimed at this destination
  ;; is active in that object's environmental view.  It lands on the drive's source, unless
  ;; another that contends with it for the top is already there or has fallen with it.
  (do (bind (has-position ?drive $g-location))
      (assign $fallen nil)
      (doall (?x support-occupant)
        (if (and (not (fan ?x))
                 (bind (has-location ?x $x-location))
                 (eql $x-location ?destination)
                 (not (bind (on ?x $support)))
                 (not (exists (?active-drive (either floor-gears floor-blower))
                        (and (blower-active-for-object ?x ?active-drive)
                             (bind (aimed-at ?active-drive $active-destination))
                             (eql $active-destination ?destination)))))
          (do (relocate-stack! ?x $g-location)
              (push ?x $fallen))))
      (doall (?source (either fan floor-blower))
        (if (eql (blower-drive ?source) ?drive)
          (ww-loop for $x in $fallen
                   do (if (and (cleartop ?source $x)
                               (support-use-allowed $x ?source)
                               (ww-loop for $other in $fallen
                                        never (and (different $other $x)
                                                   (support-occupancy-conflict-p $x $other))))
                        (on $x ?source)))))))


(define-query stream-drop-location (?location location)
  ;; Overrides -placement's seam: the location of the floor drive aimed at ?LOCATION, where
  ;; what is put down there falls and where an agent jumping off lands.  Each destination
  ;; has a single drive (FLOOR-BLOWING-INIT-CHECK).
  (do (assign $drop nil)
      (doall (?drive (either floor-gears floor-blower))
        (if (and (bind (aimed-at ?drive $destination))
                 (eql $destination ?location))
          (bind (has-position ?drive $drop))))
      $drop))


(define-query floor-stream-exit-transitions (?agent agent ?source-configuration)
  ;; From a hover -- unsupported at a floor drive's destination -- the jump back down to the
  ;; ground at that drive's location, then each jump FLOOR-STREAM-JUMPS> names from there.
  (if (eql (second ?source-configuration) 'ground)
    (do (assign $hover (first ?source-configuration))
        (assign $drop (stream-drop-location $hover))
        (if $drop
          (cons (list 'jump ?source-configuration nil (list $drop 'ground))
                (if (bind (floor-stream-jumps> $hover $landings))
                  (ww-loop for $landing in $landings
                           collect (list 'jump ?source-configuration nil
                                         (list $landing 'ground)))))))))


(register-configuration-transition-provider 'floor-stream-exit-transitions)
