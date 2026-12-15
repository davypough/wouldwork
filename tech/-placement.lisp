;;; Filename: -placement.lisp

;;; Placement substrate: where a carried object may be set down -- a plate, a floor-mounted
;;; fan, a fixed floor/angled blower, a clear box top, another agent's currently-held tray,
;;; or bare ground -- gated by CLEARTOP for the object being placed, and by the agent's
;;; placement reach, which bounds how far
;;; above the agent a resting place may be but never how far below it.  A support already
;;; carrying an occupant of the other recorder layer still counts as clear: the layers are
;;; superimposed, so a live box may be set down on a plate a ghost box already stands on.
;;; The one same-layer occupant that does not stand in the way is the agent itself: standing
;;; on a box, a pressure plate or a tray another agent holds, it may set an object down
;;; there, and drops to the ground at its location (told by D, 2026-12-09).  A pedestal's
;;; top holds any number of occupants (-support-occupancy), so an agent standing on one
;;; sets an object down beside itself and stays (told by D, 2026-12-12).  The plate is never
;;; released.  This is one placement among
;;; the others: the object may still go on the ground or another support, the agent staying
;;; where it is.  A fan qualifies as
;;; a support only while mounted on gears: a loose fan is mere cargo, like a connector, and
;;; a wall-mounted fan has no has-location.  A fixed floor/angled blower exposes the same
;;; flush support surface through its fixed position.  A tray qualifies as a support only
;;; while held: grounded, it is inert, so only currently-held trays are ever offered.  Shared by every carried-object
;;; technology that must choose where a held object comes to rest: box, jammer, beam-relay,
;;; and a fan mounted on floor-gears.  Declared identically by each until now; this file owns it
;;; once.  Mounting a fan on gears is an attachment, not a support placement, so it is
;;; -gears-fan's own mount-fan action rather than a case here.
;;;
;;; Putting down at a hover (told by D, 2026-12-14): nothing rests on the bare air of a
;;; location held up only by a stream, so there the ground is never offered -- only the top
;;; of a support hovering there, such as a box.  An agent hovering at such a location instead
;;; drops what it puts down to the ground at the location below it, named as the
;;; placement's location: PLACEMENT-REACHABLE admits that location, and PLACEMENT-OPTIONS
;;; offers only the ground there.  STREAM-DROP-LOCATION is the seam naming the location
;;; below; it names none here, and -floor-blowing overrides it for floor-stream hovers.
;;;
;;; REQUIRES:
;;;   types     : agent, location
;;;   nested    : -vertical (top, location-elevation); -support-elevation
;;;               (within-agent-placement-reach); -support-occupancy
;;;               (support, on, cleartop); -location (has-location);
;;;               -position (has-position); -holding (cargo, holding);
;;;               -interaction-policy (object-manipulation-allowed,
;;;               support-use-allowed); -reachability (reachable)
;;; PROVIDES:
;;;   queries   : stream-drop-location -- overridable seam: the location below a hover, or
;;;               NIL (always NIL here)
;;;               placement-reachable -- REACHABLE, or the drop from the agent's hover to
;;;               the location below it; the reach precondition of every put action
;;;   queries   : placement-choice-allowed -- shared policy gate used by both option
;;;               generation and the placement update
;;;               placement-options  --  legal plate/fan/fixed-blower/box/tray/ground
;;;               placements at a location, excluding a given object (?self) as a
;;;               candidate support; only a floor-mounted fan and only a currently-held
;;;               tray are ever offered
;;;               placement-top-clear -- cleartop, discounting the agent itself on a box,
;;;               pressure plate or held tray
;;;               placement-elevation -- the resting base elevation produced by an option
;;;   expander  : dropped-agent-variants -- for backward search, guesses the agent back on
;;;               the top it gave up
;;;   update    : place-held-object! -- releases the object at the chosen destination,
;;;               dropping the agent to the ground if it was standing there.
;;;               Local tray releases settle riders through -support-settling before
;;;               propagation; remote releases retain relocation and ground unloading.
;;;   nested    : -support-motion via -configuration-transition, shared surface
;;;               enumeration and stack relocation; -support-settling, release selection.

(include-tech -configuration-transition)
(include-tech -support-settling)
(include-tech -vertical)
(include-tech -support-elevation)
(include-tech -support-occupancy)
(include-tech -location)
(include-tech -position)
(include-tech -holding)
(include-tech -interaction-policy)
(include-tech -reachability)

(in-package :ww)


(define-optional-types box tray pedestal fan floor-blower angled-blower)


(define-query placement-choice-allowed (?agent agent ?object cargo ?place)
  ;; ?place is either a support object or the Lisp marker GROUND.
  (and (object-manipulation-allowed ?agent ?object)
       (or (eql ?place 'ground)
           (and (support ?place)
                (support-use-allowed ?object ?place)))))


(define-query stream-drop-location (?location location)
  ;; The overridable seam behind a drop from a hover: the location directly below
  ;; ?LOCATION when ?LOCATION is held up only by a stream, else NIL.  -floor-blowing
  ;; redefines it for floor-stream hovers.  A redefinition may read only static relations.
  (do ?location nil))


(define-query placement-reachable (?agent agent ?location location ?a-location location)
  ;; Whether ?AGENT at ?A-LOCATION can set something down at ?LOCATION: ordinary reach, or
  ;; ?LOCATION is below the hover ?A-LOCATION, where what is put down drops to.
  (or (reachable ?agent ?location ?a-location)
      (eql ?location (stream-drop-location ?a-location))))


(define-query placement-options (?agent agent ?location location ?self cargo)
  ;; From a hover, the location below takes only the ground: a dropped object lands there.
  (if (and (bind (has-location ?agent $a-location))
           (eql ?location (stream-drop-location $a-location)))
    (if (placement-choice-allowed ?agent ?self 'ground)
      (list 'ground))
    (resting-placement-options ?agent ?location ?self)))


(define-query resting-placement-options (?agent agent ?location location ?self cargo)
  ;; The supports at ?LOCATION within placement reach, and the ground unless ?LOCATION is a
  ;; hover, where nothing rests on the bare air.
  (do (assign $places nil)
      (assign $surfaces (physical-supports-at ?location t))
      (ww-loop for $surface in $surfaces
        do (if (and (not (support-dependent-p $surface ?self nil))
                    (placement-top-clear ?agent $surface ?self)
                    (placement-choice-allowed ?agent ?self $surface)
                    (within-agent-placement-reach ?agent (top $surface)))
             (push $surface $places)))
      (if (and (not (stream-drop-location ?location))
               (placement-choice-allowed ?agent ?self 'ground)
               (within-agent-placement-reach ?agent (location-elevation ?location)))
        (push 'ground $places))
      $places))


(define-query placement-top-clear (?agent agent ?surface support ?object cargo)
  ;; Whether ?AGENT can set ?OBJECT down on top of ?SURFACE: the top is clear, or only
  ;; ?AGENT itself is in the way, standing on a box, pressure plate or held tray it then
  ;; leaves.  A pedestal's top is always clear (CLEARTOP).
  (or (cleartop ?surface ?object)
      (and (on ?agent ?surface)
           (or (box ?surface)
               (pressure-plate ?surface)
               (tray ?surface))
           (not (exists (?other support-occupant)
                  (and (different ?other ?object)
                       (different ?other ?agent)
                       (on ?other ?surface)
                       (support-occupancy-conflict-p ?object ?other)))))))


(define-query placement-elevation (?location location ?place)
  ;; ?place is either a support object or the Lisp marker GROUND.  This is the base level
  ;; an object will have after PLACE-HELD-OBJECT!, before its own height is added.
  (if (eql ?place 'ground)
    (location-elevation ?location)
    (top ?place)))


(define-update place-held-object!
    (?agent agent ?object cargo ?location location ?place)
  ;; Snapshot before releasing HOLDING: BASE must still see the original support.
  ;; Remote releases retain legacy unloading; only local releases select catches.
  (if (placement-choice-allowed ?agent ?object ?place)
    (do (assign $riders nil)
        (assign $local nil)
        (if (tray ?object)
          (do (bind (has-location ?agent $holder-location))
              (assign $local (eql $holder-location ?location))
              (assign $riders (tray-release-riders ?object $local))))
        (not (holding ?agent ?object))
        (has-location ?object ?location)
        (if (tray ?object)
          (relocate-tray-and-riders! ?object ?location))
        (ww-loop for $entry in $riders
          do (assign $rider (first $entry))
             (not (on $rider ?object)))
        (if (not (eql ?place 'ground))
          (do (if (and (on ?agent ?place)
                       (not (pedestal ?place)))  ;a pedestal keeps the agent beside the object
                (not (on ?agent ?place)))
              (on ?object ?place)))
        (if $local (settle-released-riders! $riders ?location)))
    (inconsistent-state)))


(define-problem-helper dropped-agent-variants (state)
  "Predecessor-leaf expander for the actions that set an object down.  STATE is a guessed
   predecessor; the agent it copies from the state after may have dropped off the top it
   put the object on.  For each agent on the ground holding something, one variant per box,
   pressure plate or tray another agent holds, at its location, with the agent back ON it.
   Not a pedestal: setting an object down there leaves the agent on it.
   Returns fresh copies; STATE is unchanged."
  (let ((locations (make-hash-table :test #'eq))
        (supported nil)
        (holders (make-hash-table :test #'eq))  ;held object -> holder
        (variants nil))
    (dolist (proposition (append (list-database (problem-state.idb state))
                                 (list-static-db)))
      (case (car proposition)
        ((has-location has-position)
          (setf (gethash (second proposition) locations) (third proposition)))
        (on
          (push (second proposition) supported))
        (otherwise
          (when (equal (gethash (car proposition) *bijective-canonical*) '(holding . 1))
            (setf (gethash (third proposition) holders) (second proposition))))))
    (dolist (agent (set-difference (alexandria:hash-table-values holders) supported)
                   variants)
      (dolist (type '(box pressure-plate tray))
        (dolist (support (gethash type *types*))
          (when (and (eql (gethash support locations) (gethash agent locations))
                     (not (eql (gethash support holders) agent)))
            (let ((variant (copy-problem-state state)))
              (add-proposition (list 'on agent support) (problem-state.idb variant))
              (invalidate-problem-state-hash variant)
              (push variant variants))))))))


(register-predecessor-leaf-expander 'put-box 'dropped-agent-variants)
(register-predecessor-leaf-expander 'put-jammer 'dropped-agent-variants)
(register-predecessor-leaf-expander 'jam-target 'dropped-agent-variants)
(register-predecessor-leaf-expander 'put-connector 'dropped-agent-variants)
(register-predecessor-leaf-expander 'put-fan 'dropped-agent-variants)
(register-predecessor-leaf-expander 'put-tray 'dropped-agent-variants)
