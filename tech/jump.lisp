;;; Filename: jump.lisp

;;; Jumping traversal kind, plus the explicit support-changing transitions only jumping
;;; provides.  A clause naming an EDGE, a WALL, or a floor drive (FLOOR-BLOWER or
;;; FLOOR-GEARS) is a jump, and this file registers the one
;;; predicate that decides it: the landing may rise no more than *vertical-reach-limit*
;;; above the launch, and every feature in the clause that is not currently passable must
;;; be low enough to clear within that same bound.  Level and downward landings are
;;; unrestricted.
;;;
;;; An edge is a static separator -- the vertical face between two levels -- so it names
;;; the jump without being vaulted: it stays in the segment's witness, but -traversal's
;;; TRAVERSAL-CLAUSE-PROFILE removes it from the features the clearance rules see.  A wall
;;; is a marker too, and stays a feature, since clearing it is the point.  A floor drive is
;;; a static marker like an edge: a clause naming it is a drop off the side of its stream,
;;; from the hovering AIMED-AT destination to ground beside it, where nothing else is drawn
;;; between the two.  An occupant is at that destination only while the stream holds it,
;;; so the drive needs no clearance test.  A wall drive's destination is ordinary ground,
;;; so wall drives are not markers.  In a bare-level
;;; problem, -traversal also hands this builder a walk-kind clause across a level
;;; difference, which is what an unnamed jumping edge used to mean.
;;;
;;; Jumping handles exclusively elevation-related moves: local support changes involve box
;;; tops, pedestal tops (a pedestal is a fixed box, found by HAS-POSITION), and trays
;;; currently held by another agent, and the top of a raised floor blower (-height), which is
;;; fixed like a pedestal (mounting and dismounting flush supports
;;; like plates and gears-mounted fans belongs to the step technology; a fan resting on a
;;; box top is not a jump landing).  A grounded tray remains inert.
;;; A jump across open floor to another top -- a box, pedestal, raised blower or held tray at a location
;;; near enough -- needs no clause (told by D, 2026-12-10).  -jump-coordinates finds which
;;; locations are near enough, so only a problem with coordinates has such jumps.  Every
;;; gate and screen on the way must be passable.  They are not offered from a plate, fan or
;;; blower: stepping off those is its own action, so that what the agent was holding open
;;; has closed before it goes on.
;;; Open gates and passable screens impose no clearance requirement.  Closed gates,
;;; non-passable screens, and walls contribute their top elevations; a multi-feature jump
;;; must clear the highest feature that is not currently passable.
;;;
;;; Each produced segment or transition is tagged JUMP when nothing required clearance, or
;;; VAULT when some feature genuinely did (accounting for passability) -- a move-type label
;;; a printed route displays alongside WALK, STAIRS, and LADDER.  It is a label on the
;;; segment, not a kind: both come from the one jump clause, and which one a crossing earns
;;; depends on the state it is evaluated in.
;;;
;;; REQUIRES:
;;;   types     : agent, location  --  box, tray, pedestal, wall, edge, floor-blower, and
;;;               floor-gears are declared optional here
;;;   nested    : -vertical (top, location-elevation);
;;;               -support-elevation (support occupancy and *vertical-reach-limit*, which
;;;               this file reuses rather than defining its own jump-specific parameter);
;;;               -passability (holding and
;;;               obstacle-clear, all-clear); -threat (safe-at-level); -traversal;
;;;               -mobility-action; -jump-coordinates (jump-via); -height
;;;               (raised-floor-blower)
;;; PROVIDES:
;;;   types     : box, tray, pedestal, wall, edge, floor-blower, floor-gears  --  declared
;;;               optional; jumping remains usable without them; jump-landing-support
;;;               (either box tray pedestal floor-blower); vaultable-object
;;;               (either gate screen wall)
;;;   kind      : jump, registered with -traversal
;;;   cache     : *vertical-reach-limit*, registered with -traversal's segment cache
;;;   queries   : jump-elevation-reachable, vaultable-object-passable,
;;;               jump-barrier-top-elevation, vaultable-object-list,
;;;               jump-required-clearance-height, jump-path-clear,
;;;               jump-landing-support-at, jump-support, jump-crossing-transition,
;;;               jump-open-floor-transition, jump-configuration-transitions
;;;   provider  : jump-configuration-transitions registered with
;;;               -configuration-transition
;;;   action    : move (grounded routes and support changes)

(include-tech -height)
(include-tech -vertical)
(include-tech -support-elevation)
(include-tech -passability)
(include-tech -threat)
(include-tech -traversal)
(include-tech -mobility-action)
(include-tech -jump-coordinates)

(in-package :ww)


(define-optional-types box tray pedestal wall edge floor-blower floor-gears)


(define-types
  jump-landing-support (either box tray pedestal floor-blower)  ;a floor blower only when raised
  vaultable-object (either gate screen wall))


(define-query jump-elevation-reachable
    (?agent agent ?source-elevation ?target-elevation)
  ;; Downward and level jumps are unrestricted.  An upward landing may rise no more than
  ;; *vertical-reach-limit* above the explicit source elevation.  Keeping the source
  ;; explicit lets mobility test an intermediate location without moving the agent there.
  (do ?agent
      (<= (- ?target-elevation ?source-elevation)
          *vertical-reach-limit*)))


(define-query vaultable-object-passable (?agent agent ?feature vaultable-object)
  ;; Gates and screens may be crossed without vaulting when their ordinary passability rule
  ;; permits it.  Walls always require clearance.
  (or (and (gate ?feature)
           (obstacle-clear ?agent ?feature))
      (and (screen ?feature)
           (obstacle-clear ?agent ?feature))))


(define-query jump-barrier-top-elevation (?feature vaultable-object)
  (top ?feature))


(define-query vaultable-object-list (?features)
  (ww-loop for $feature in ?features
           always (vaultable-object $feature)))


(define-query jump-required-clearance-height (?agent agent ?features)
  ;; Passable features need no clearance.  Every remaining feature is physically vaulted, so
  ;; the required clearance is the highest of their top elevations.  NIL means all features
  ;; are currently passable or the clause is empty.
  (do (assign $required nil)
      (ww-loop for $feature in ?features
               do (if (not (vaultable-object-passable ?agent $feature))
                    (do (assign $top (jump-barrier-top-elevation $feature))
                        (assign $required
                                (if $required
                                  (max $required $top)
                                  $top)))))
      $required))


(define-query jump-path-clear (?agent agent ?source-elevation ?features)
  ;; A vaultable barrier's top may rise no more than *vertical-reach-limit* above the
  ;; explicit launch elevation -- the same fixed bound JUMP-ELEVATION-REACHABLE applies to
  ;; a raised landing.  Clearing a barrier and rising in elevation are the same physical
  ;; constraint, independent of the jumping agent's own declared height; ?agent still
  ;; matters here only through VAULTABLE-OBJECT-PASSABLE's holding-state check.
  (and (vaultable-object-list ?features)
       (assign $required
               (jump-required-clearance-height ?agent ?features))
       (or (not $required)
           (<= (- $required ?source-elevation)
               *vertical-reach-limit*))))


(define-problem-helper jump-segment-for-clause
    (state agent source destination clause)
  "Return a normalized JUMP or VAULT segment when CLAUSE permits a crossing from SOURCE's
   level to DESTINATION's (see JUMP-CROSSING-MODE).  The witness is the whole canonical
   clause."
  (let ((mode (jump-crossing-mode
                state agent
                (funcall (symbol-function 'location-elevation) state source)
                destination
                (funcall (symbol-function 'location-elevation) state destination)
                clause)))
    (when mode
      (list mode source (canonical-enabling-means clause) destination))))


(define-problem-helper jump-crossing-mode
    (state agent source-elevation destination target-elevation clause)
  "Return VAULT or JUMP when CLAUSE's features can be cleared from SOURCE-ELEVATION, the
   landing at TARGET-ELEVATION is within reach, and DESTINATION is safe at that level --
   an agent landing on a top is above a floor mine's reach -- else NIL.  The
   label is VAULT when some feature genuinely required clearance for this agent, else JUMP.
   The features are the clause without its edges."
  (let ((features (canonical-enabling-means (second (traversal-clause-profile clause)))))
    (when (and
            (funcall (symbol-function 'jump-path-clear)
                     state agent source-elevation features)
            (funcall (symbol-function 'jump-elevation-reachable)
                     state agent source-elevation target-elevation)
            (funcall (symbol-function 'safe-at-level) state destination target-elevation))
      (if (funcall (symbol-function 'jump-required-clearance-height)
                   state agent features)
        'vault
        'jump))))


(register-traversal-kind 'jump 'jump-segment-for-clause
                         '(edge wall floor-blower floor-gears)
                         '(edge floor-blower floor-gears)
                         '(gate screen))


;; JUMP-ELEVATION-REACHABLE and JUMP-PATH-CLEAR both read *VERTICAL-REACH-LIMIT*, so it
;; belongs in -traversal's segment cache key: changing it at the REPL mid-session must not
;; be answered from segments computed under the old bound.
(register-traversal-cache-parameter '*vertical-reach-limit*)


;;;; SUPPORT-CHANGING TRANSITIONS ;;;;
;;;; Landing on or stepping off a support is a configuration change rather than a move
;;;; between locations, so it cannot go through -traversal's segment provider: a
;;;; transition's endpoints are (location place) configurations.  The authored facts are
;;;; the same ones, but only their jump-kind clauses are read here: a pair whose family
;;;; offers only a walk, a stairway or a climb offers no support landing (decision D7).


(define-query jump-landing-support-at
    (?agent agent ?support jump-landing-support ?location location)
  ;; A located box and a positioned pedestal always offer their tops.  A tray offers its
  ;; top only while another agent holds it: grounded trays are inert, and letting a holder
  ;; mount its own tray would create a recursive support cycle.  SUPPORT-USE-ALLOWED below
  ;; applies recorder-side policy separately, including live playback's use of a ghost-held
  ;; tray.
  (or (and (or (pedestal ?support)
               (raised-floor-blower ?support))
           (has-position ?support ?location))
      (and (has-location ?support ?location)
           (or (box ?support)
               (and (tray ?support)
                    (bind (holding $holder ?support))
                    (different $holder ?agent))))))


(define-query jump-support (?place)
  ;; Whether ?PLACE is a top an agent jumps from; a flush floor blower is stepped off.
  (and (jump-landing-support ?place)
       (or (not (floor-blower ?place))
           (raised-floor-blower ?place))))


(define-problem-helper jump-crossing-for-families
    (state agent source source-elevation destination target-elevation families)
  "The (mode witness) crossing to report from location SOURCE to DESTINATION, or NIL.
   FAMILIES are the symmetric and directed families authored for the pair; each offers its
   first permitted jump-kind clause.  Among those the least by label and witness wins.  The
   calling query attaches the supports at either end, so no support reaches plain Lisp."
  (let ((crossings
          (loop for family in families
                for crossing = (jump-crossing-for-family
                                 state agent source source-elevation
                                 destination target-elevation family)
                when crossing
                  collect crossing)))
    (first (sort crossings #'string< :key #'configuration-transition-key))))


(define-problem-helper jump-crossing-for-family
    (state agent source source-elevation destination target-elevation family)
  "The (mode witness) crossing of the first clause among FAMILY's jump-kind clauses, in
   canonical order, that permits one, or NIL.  The configuration twin of -traversal's
   TRAVERSAL-SEGMENT-FOR-FAMILY: the elevations are explicit because either end may be a
   support.  Kind is judged between the two locations, as for a grounded segment."
  (loop for clause in (traversal-family-kind-clauses
                        state source destination family 'jump)
        for mode = (jump-crossing-mode
                     state agent source-elevation destination target-elevation clause)
        when mode
          return (list mode (canonical-enabling-means clause))))


(define-query jump-crossing-transition
    (?agent agent ?source-configuration ?source location ?source-elevation
     ?destination-configuration ?destination location ?target-elevation)
  ;; The support-changing transition the authored traversal facts allow between the two
  ;; configurations, or NIL.  The locations come separately from the configurations so that
  ;; only fixed objects reach plain Lisp.
  (do (assign $families nil)
      (if (bind (traverse-via ?source $symmetric-family ?destination))
        (assign $families (cons $symmetric-family $families)))
      (if (bind (traverse-via> ?source $directed-family ?destination))
        (assign $families (cons $directed-family $families)))
      (if $families
        (do (assign $crossing
                    (jump-crossing-for-families
                      state ?agent ?source ?source-elevation
                      ?destination ?target-elevation $families))
            (if $crossing
              (list (first $crossing) ?source-configuration (second $crossing)
                    ?destination-configuration))))))


(define-query jump-open-floor-transition
    (?agent agent ?source-configuration ?source location ?source-elevation
     ?destination-configuration ?destination location ?target-elevation)
  ;; The transition straight across open floor to a top at ?DESTINATION, or NIL.
  (do (assign $source-place (second ?source-configuration))
      (if (and (or (eql $source-place 'ground)
                   (jump-support $source-place))
               (bind (jump-via ?source $barriers ?destination))
               (all-clear ?agent $barriers)
               (jump-elevation-reachable ?agent ?source-elevation ?target-elevation)
               (safe-at-level ?destination ?target-elevation))
        (list 'jump ?source-configuration $barriers ?destination-configuration))))


(define-query jump-configuration-transitions
    (?agent agent ?source-configuration)
  ;; The source location is read from HAS-LOCATION rather than the configuration, so that
  ;; it reaches plain Lisp free of the support the configuration names.
  (do (bind (has-location ?agent $source-location))
      (assign $source-place (second ?source-configuration))
      (assign $source-elevation
              (if (eql $source-place 'ground)
                (location-elevation $source-location)
                (top $source-place)))
      (assign $transitions nil)

      ;; Local mounts and transfers.  A box may itself be part of a stack; its top elevation
      ;; already follows that support chain through TOP.  A held tray's top similarly
      ;; follows its holder, while JUMP-LANDING-SUPPORT-AT excludes grounded and self-held
      ;; trays.
      (doall (?support jump-landing-support)
        (if (and (jump-landing-support-at
                   ?agent ?support $source-location)
                 (different ?support $source-place)
                 (cleartop ?support ?agent)
                 (support-use-allowed ?agent ?support)
                 (jump-elevation-reachable
                   ?agent $source-elevation (top ?support)))
          (assign $transitions
                  (cons
                    (list 'jump ?source-configuration nil
                          (list $source-location ?support))
                    $transitions))))

      ;; A local drop belongs to jump only from a raised jump support.  Flush plate/fan
      ;; dismounts are supplied by the step provider.
      (if (and (not (eql $source-place 'ground))
               (jump-support $source-place))
        (assign $transitions
                (cons
                  (list 'jump ?source-configuration nil
                        (list $source-location 'ground))
                  $transitions)))

      ;; Remote clear-support landings are configuration transitions whether the launch is
      ;; grounded or supported.  For a tray, the destination remains legal only while a
      ;; different agent holds it.  A written jump is preferred to one across open floor.
      (doall (?landing-support jump-landing-support)
        (if (and (if (or (pedestal ?landing-support)
                         (floor-blower ?landing-support))
                   (bind (has-position ?landing-support $destination))
                   (bind (has-location ?landing-support $destination)))
                 (different $source-location $destination)
                 (jump-landing-support-at
                   ?agent ?landing-support $destination)
                 (cleartop ?landing-support ?agent)
                 (support-use-allowed ?agent ?landing-support))
          (do (assign $landing (list $destination ?landing-support))
              (assign $landing-elevation (top ?landing-support))
              (assign $transition
                      (or (jump-crossing-transition
                            ?agent ?source-configuration $source-location $source-elevation
                            $landing $destination $landing-elevation)
                          (jump-open-floor-transition
                            ?agent ?source-configuration $source-location $source-elevation
                            $landing $destination $landing-elevation)))
              (if $transition
                (assign $transitions (cons $transition $transitions))))))

      ;; Only a supported source uses an authored jump clause to land on remote ground;
      ;; grounded versions of the same clauses belong to -traversal's segment provider.
      (if (not (eql $source-place 'ground))
        (doall (?destination location)
          (do (assign $transition
                      (jump-crossing-transition
                        ?agent ?source-configuration $source-location $source-elevation
                        (list ?destination 'ground) ?destination
                        (location-elevation ?destination)))
              (if $transition
                (assign $transitions (cons $transition $transitions))))))
      $transitions))


(register-configuration-transition-provider
  'jump-configuration-transitions)
