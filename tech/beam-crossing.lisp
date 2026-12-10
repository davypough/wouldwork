;;; Filename: beam-crossing.lisp

;;; Beam crossing technology: crossing points that cut beams when both authored beam
;;; segments reach the crossing.  A peer over -beam-substrate, adding only crossing-
;;; specific behavior; it does NOT pull in the direct beam line, so a problem wanting
;;; a direct line must include beam-direct as well.  If beam-relay is also included,
;;; relay beams participate through relay hook queries supplied by beam-relay.
;;; BEAM-CROSSING> is derived internally, lazily and once, from whichever facts populate
;;; CROSSINGS-ALONG-BEAM> -- hand-authored directly, or computed from coordinates via the
;;; nested -beam-crossing-coordinates substrate (see that file; problem-corner-topo uses the
;;; coordinate path).  A problem may still assert
;;; BEAM-CROSSING> itself; it is simply never read.
;;;
;;; Self-contained; spliced by (include-tech beam-crossing).
;;;
;;; REQUIRES:
;;;   types     : crossing is declared optional by the nested -beam-crossing-coordinates
;;;               substrate and stays empty; the pool is minted at init time and reached
;;;               through CURRENT-BEAM-CROSSINGS/GET-CURRENT-BEAM-CROSSINGS rather than through the
;;;               type extension, so no problem declares it; los-endpoint is declared by the nested
;;;               -beam-los-coordinates substrate (via -beam-crossing-coordinates);
;;;               transmitter is declared optional here (define-optional-types); gate comes
;;;               from nested -gate
;;;   driver    : propagate-consequences! must call update-crossing-status! before
;;;               update-relay-status! and/or update-receiver-status!.  The first is also
;;;               declared below in *PROPAGATION-PRECEDENCES*, since the two updates read
;;;               each other's facts and the derived order could otherwise light a new
;;;               connector before an existing beam can cut its feed
;;; PROVIDES:
;;;   nested    : -beam-crossing-coordinates (optional coordinate-based CROSSINGS-ALONG-BEAM>/
;;;               BEAM-CROSSINGS-BEFORE-GATE> input; itself nests -beam-los-coordinates for
;;;               LOS-ENDPOINT, APPARATUS-COORDS>, WALL-SEGMENT>, EDGE-SEGMENT>, GATE-SEGMENT>,
;;;               BOUNDARY-WALL, and LOS derivation);
;;;               -gate (gate optional type, (open gate) relation) -- shared with gate,
;;;               walkability (via -passability), reachability, visibility, and
;;;               beam-direct, which all nest -gate instead of hand-declaring it
;;;   types     : transmitter  --  declared optional here; other techs (gate,
;;;               walkability, visibility, reachability, beam-direct, -beam-substrate,
;;;               beam-relay, etc.) independently declare their own transmitter-alias
;;;               for their own pre-params; the bare and aliased forms resolve compatibly
;;;   relations : crossing-active, beam-crossings-unsettled, beam-crossing>, crossings-along-beam>,
;;;               beam-crossings-before-gate>, crossings-coincide>, crossing-parameter>,
;;;               occluder-parameter>,
;;;               current-beam-crossings
;;;   queries   : get-current-beam-crossings, current-crossing-set, beam-reaches-crossing,
;;;               beam-barrier-before-crossing, uncleared-barrier-between,
;;;               occupied-location-before,
;;;               settle-beam-crossings, standing-beam-crossings, crossings-reached,
;;;               endless-beam-crossings, possible-beam-crossings, beam-arrivals,
;;;               crossings-reached-by-others, beam-certainly-cut, same-relay-lighting,
;;;               crossings-of-live-beams,
;;;               compute-active-beam-crossings, arbitrate-beam-crossings, crossing-reaches,
;;;               crossing-priority, beam-source-distance, same-crossing-set,
;;;               beam-cut, beam-cut-in, beam-crossing-endpoints
;;;   update    : update-crossing-status!

(include-tech -propagation)
(include-tech -beam-substrate)
(include-tech -beam-crossing-coordinates)
(include-tech -gate)
(include-tech -beam-crossing-init-checks)

(in-package :ww)


(define-optional-types transmitter)


(pushnew '(update-crossing-status! update-relay-status!) *propagation-precedences*
         :test #'equal)


(define-dynamic-relations
  (crossing-active crossing)
  (beam-crossings-unsettled))  ;no stable set of crossings exists; the state is discarded


(define-derived-relations
  crossing-active beam-crossings-unsettled)


(define-static-relations
  (beam-crossing> crossing $los-endpoint $los-endpoint $los-endpoint $los-endpoint)
  (crossings-along-beam> los-endpoint $list los-endpoint)
  (beam-crossings-before-gate> los-endpoint $list gate los-endpoint)
  (crossings-coincide> crossing crossing)  ;same point on a shared beam, asserted both ways
  (crossing-parameter> crossing los-endpoint los-endpoint $rational)  ;along the beam, each way
  (occluder-parameter> location los-endpoint los-endpoint $rational)  ;along the beam, each way
  (current-beam-crossings $list))  ;the crossing pool itself, in crossing1, crossing2, ... order


;;;; UPDATE FUNCTIONS ;;;;


(define-update update-crossing-status! ()
  ;; Recompute this pass's active crossings.  Where two arrangements of the beams each hold
  ;; themselves in place, the one already there stays (D, 2026-11-10 and 2026-12-09), so
  ;; settling starts from STANDING-BEAM-CROSSINGS.  If that settles nothing, the beams may go
  ;; dark in turn without end (ENDLESS-BEAM-CROSSINGS), which is kept when nothing but the
  ;; beams themselves ever changes.  Failing that, settling starts again
  ;; from no crossings.  Stored CROSSING-ACTIVE facts change only once the set has settled;
  ;; if nothing settles, PROPAGATION-INVARIANT-VIOLATED discards the state, but only
  ;; after convergence, since an earlier pass may be reading stale facts.
  (do (mv-assign ($active $settled)
                 (settle-beam-crossings (standing-beam-crossings)))
      (if (not $settled)
        (mv-assign ($active $settled)
                   (endless-beam-crossings)))
      (if (not $settled)
        (mv-assign ($active $settled)
                   (settle-beam-crossings nil)))
      (if $settled
        (do (not (beam-crossings-unsettled))
            (doall (?x (get-current-beam-crossings))
              (if (member ?x $active)
                (crossing-active ?x)
                (not (crossing-active ?x)))))
        (beam-crossings-unsettled))))


;;;; QUERY FUNCTIONS ;;;;


(define-query get-current-beam-crossings ()
  ;; The crossing pool, as a runtime lookup rather than a compile-time type extension.
  ;; Every DOALL over crossings in this file iterates (get-current-beam-crossings) instead of
  ;; the bare CROSSING type, because TRANSLATE-DOALL resolves a bare type name into a
  ;; literal domain at load time -- when INSTALL-QUERY calls TRANSLATE -- and the pool
  ;; isn't known until -beam-crossing-coordinates' ESTABLISH-BEAM-COORDINATES has computed
  ;; the geometry during init.  Naming a query in the type slot selects TRANSLATE-DOALL's
  ;; other branch, which evaluates the domain against state on each call.  This must
  ;; therefore stay a DEFINE-QUERY: the branch is selected by membership in *QUERY-NAMES*,
  ;; so demoting it to a plain DEFUN would silently revert every caller to an empty
  ;; compile-time domain.  Returns nil when nothing has asserted CURRENT-BEAM-CROSSINGS, which
  ;; makes each such DOALL skip its body -- the same inert behavior a problem with no
  ;; crossings gets today.
  (do (bind (current-beam-crossings $beam-crossings))
      $beam-crossings))


(define-query current-crossing-set ()
  (do (assign $active nil)
      (doall (?x (get-current-beam-crossings))
        (if (crossing-active ?x)
          (assign $active (cons ?x $active))))
      $active))


(define-query settle-beam-crossings (?start)
  ;; Iterate from the crossings in ?START to a set that reproduces itself.  Returns
  ;; (values crossings t), or (values crossings nil) when none was found.
  (do (assign $active ?start)
      (assign $previous nil)
      (assign $have-previous nil)
      (assign $settled nil)
      (ww-loop for $iteration from 1 to 10
               do (assign $next (compute-active-beam-crossings $active))
                  (if (same-crossing-set $next $active)
                    (do (assign $active $next)
                        (assign $settled t)
                        (return t))
                    (if (and $have-previous
                             (same-crossing-set $next $previous))
                      (do (assign $candidate (union $active $next))
                          (assign $validated (compute-active-beam-crossings $candidate))
                          (if (same-crossing-set $validated $candidate)
                            (do (assign $active $candidate)
                                (assign $settled t))
                            (do (assign $arbitrated (arbitrate-beam-crossings $candidate))
                                (assign $arb-validated (compute-active-beam-crossings $arbitrated))
                                (if (same-crossing-set $arb-validated $arbitrated)
                                  (do (assign $active $arbitrated)
                                      (assign $settled t)))))
                          (return nil))
                      (do (assign $previous $active)
                          (assign $have-previous t)
                          (assign $active $next)))))
      (values $active $settled)))


(define-query standing-beam-crossings ()
  ;; The crossings among the beams of the relays already lit, before any other relay lights.
  ;; A connector just put down is still dark, so a beam already crossing its feed cuts it.
  (do (assign $lighting (current-relay-lighting))
      (assign $active (current-crossing-set))
      (ww-loop for $iteration from 1 to 10
               do (assign $next (crossings-reached $active $lighting))
                  (if (same-crossing-set $next $active)
                    (return t)
                    (assign $active $next)))
      $active))


(define-query endless-beam-crossings ()
  ;; Crossings for beams that go dark in turn without end: three beams crossing in a
  ;; triangle, each stopped by the next, as seen in intersect.  Each such beam is always
  ;; stopped at one of its crossings or another, so nothing at its end ever lights, and all
  ;; its crossings can be taken as active (told by D, 2026-12-09).  Returns (values
  ;; crossings t), or (values crossings nil) when some beam gets through now and then, which
  ;; is not modelled.
  (do (assign $lighting (current-relay-lighting))
      (assign $crossings nil)
      (assign $settled nil)
      (ww-loop for $iteration from 1 to 10
               do (mv-assign ($crossings $always-cut)
                             (possible-beam-crossings $lighting))
                  (if (not $always-cut)
                    (return nil))
                  (assign $next (compute-relay-lighting $crossings))
                  (if (same-relay-lighting $next $lighting)
                    (do (assign $settled t)
                        (return t)))
                  (assign $lighting $next))
      (values $crossings $settled)))


(define-query possible-beam-crossings (?lighting)
  ;; The crossings both of whose beams reach them at some time, with the relays in ?LIGHTING
  ;; lit, as (values crossings always-cut); ALWAYS-CUT is false when some beam that comes
  ;; and goes at a crossing could also get through to its end.  A beam reaches a crossing
  ;; unless another beam reaches an earlier one on it, so the arrivals that are certain and
  ;; those that are possible bound each other, and are narrowed in turn.
  (do (assign $candidates (crossings-of-live-beams ?lighting))
      (assign $certain nil)
      (assign $possible nil)
      (ww-loop for $iteration from 0 to (* 2 (length $candidates))
               do (assign $possible (beam-arrivals $certain $candidates ?lighting))
                  (assign $next (beam-arrivals $possible $candidates ?lighting))
                  (if (= (length $next) (length $certain))
                    (return t))
                  (assign $certain $next))
      (assign $crossings nil)
      (assign $always-cut t)
      (ww-loop for $crossing in $candidates
               do (mv-assign ($f1 $t1 $f2 $t2) (beam-crossing-endpoints $crossing))
                  (assign $arrival1 (list $crossing $f1 $t1))
                  (assign $arrival2 (list $crossing $f2 $t2))
                  (if (and (member $arrival1 $possible :test #'equal)
                           (member $arrival2 $possible :test #'equal))
                    (do (assign $crossings (cons $crossing $crossings))
                        (if (not (or (and (member $arrival1 $certain :test #'equal)
                                          (member $arrival2 $certain :test #'equal))
                                     (and (beam-certainly-cut $f1 $t1 $certain)
                                          (beam-certainly-cut $f2 $t2 $certain))))
                          (assign $always-cut nil)))))
      (values $crossings $always-cut)))


(define-query beam-arrivals (?arrivals ?crossings ?lighting)
  ;; The arrivals (crossing from to) of beams at ?CROSSINGS, taking a beam to be stopped at
  ;; each crossing that some other beam in ?ARRIVALS arrives at.
  (do (assign $reached nil)
      (ww-loop for $crossing in ?crossings
               do (mv-assign ($f1 $t1 $f2 $t2) (beam-crossing-endpoints $crossing))
                  (if (beam-reaches-crossing
                        $f1 $t1 $crossing
                        (crossings-reached-by-others $f1 $t1 ?arrivals) ?lighting)
                    (assign $reached (cons (list $crossing $f1 $t1) $reached)))
                  (if (beam-reaches-crossing
                        $f2 $t2 $crossing
                        (crossings-reached-by-others $f2 $t2 ?arrivals) ?lighting)
                    (assign $reached (cons (list $crossing $f2 $t2) $reached))))
      $reached))


(define-query crossings-reached-by-others
    (?from los-endpoint ?to los-endpoint ?arrivals)
  ;; The crossings in ?ARRIVALS that a beam other than ?FROM -> ?TO arrives at.
  (ww-loop for $arrival in ?arrivals
           when (not (and (eql (second $arrival) ?from)
                          (eql (third $arrival) ?to)))
             collect (first $arrival)))


(define-query beam-certainly-cut (?from los-endpoint ?to los-endpoint ?certain)
  ;; Whether some other beam is certain to arrive at a crossing on the beam ?FROM -> ?TO,
  ;; which is then stopped there if not before.
  (do (bind (crossings-along-beam> ?from $ids ?to))
      (ww-loop for $crossing in (crossings-reached-by-others ?from ?to ?certain)
               thereis (member $crossing $ids))))


(define-query same-relay-lighting (?left ?right)
  ;; Whether the same relays are lit in the same hues; records are (relay hue ...).
  (and (= (length ?left) (length ?right))
       (ww-loop for $record in ?left
                always (eql (second $record)
                            (second (assoc (first $record) ?right))))))


(define-query beam-reaches-crossing
    (?from los-endpoint
     ?to los-endpoint
     ?xing crossing
     ?active
     ?lighting)
  ;; Resolve the live orientation first.  Fixed direct beams are live only in their
  ;; natural transmitter -> receiver orientation; relay beams are supplied by beam-relay.
  ;; An active crossing earlier on the beam blocks ?xing unless the two coincide: crossings
  ;; at the same point never block each other.  A closed gate, a wall, edge or boundary
  ;; segment the beam does not clear, or a body standing in its path blocks every crossing
  ;; beyond it.
  (do (assign $reaches nil)
      (assign $src nil)
      (assign $dst nil)
      (assign $elevations (beam-live-for-cutting ?from ?to ?lighting))
      (if $elevations
        (do (assign $src ?from)
            (assign $dst ?to))
        (do (assign $elevations (beam-live-for-cutting ?to ?from ?lighting))
            (if $elevations
              (do (assign $src ?to)
                  (assign $dst ?from)))))
      (if $src
        (do (assign $blocked
                    (beam-barrier-before-crossing
                      $src $dst ?xing (first $elevations) (second $elevations)))
            (assign $reached nil)
            (doall (?gate gate)
              (if (and (bind (beam-crossings-before-gate> $src $before ?gate $dst))
                       (not (open ?gate))
                       (not (member ?xing $before)))
                (assign $blocked t)))
            (if (bind (crossings-along-beam> $src $ids $dst))
              (ww-loop for $e in $ids
                       do (if (eql $e ?xing)
                            (assign $reached t)
                            (if (and (not $reached)
                                     (member $e ?active)
                                     (not (crossings-coincide> $e ?xing)))
                              (assign $blocked t)))))
            (if (not $blocked)
              (assign $reaches t))))
      $reaches))


(define-query beam-barrier-before-crossing
    (?src los-endpoint ?dst los-endpoint ?xing crossing ?src-elevation ?dst-elevation)
  ;; What stops the live beam ?SRC -> ?DST, with the given endpoint elevations, short of
  ;; ?XING: the barrier record of a wall, edge or boundary segment it does not clear, or
  ;; (:body <location>) for a body in its path; nil when nothing does.  Gates are judged by
  ;; BEAM-CROSSINGS-BEFORE-GATE>.  An apparatus sightline stores its barrier records from
  ;; the location end only, so a beam leaving an apparatus reads them reversed, with both
  ;; parameters measured from the location.
  (do (bind (crossing-parameter> ?xing ?src ?dst $xing-parameter))
      (assign $barrier nil)
      (if (bind (los-barrier-crossings> ?src $crossings ?dst))
        (assign $barrier
                (uncleared-barrier-between
                  $crossings 0 $xing-parameter ?src-elevation ?dst-elevation))
        (if (bind (los-barrier-crossings> ?dst $crossings ?src))
          (assign $barrier
                  (uncleared-barrier-between
                    $crossings (- 1 $xing-parameter) 1 ?dst-elevation ?src-elevation))))
      (if (not $barrier)
        (assign $barrier
                (occupied-location-before
                  ?src ?dst $xing-parameter ?src-elevation ?dst-elevation)))
      $barrier))


(define-query occupied-location-before
    (?src los-endpoint ?dst los-endpoint ?parameter ?src-elevation ?dst-elevation)
  ;; (:body <location>) for a location on the beam's sightline, before beam parameter
  ;; ?PARAMETER, where a beam-blocker spans the beam's elevation; nil otherwise.  The same
  ;; occlusion test the beam's lighting uses.
  (do (assign $occupied nil)
      (if (bind (los-via ?src $occluders ?dst))
        (ww-loop for $occluder in $occluders
                 do (if (and (not $occupied)
                             (bind (occluder-parameter> $occluder ?src ?dst $occluder-parameter))
                             (< $occluder-parameter ?parameter)
                             (beam-blocker-occludes-location
                               $occluder
                               (beam-elevation-at-location
                                 $occluder ?src ?src-elevation ?dst ?dst-elevation)))
                      (assign $occupied (list :body $occluder)))))
      $occupied))


(define-query uncleared-barrier-between
    (?crossings ?low ?high ?near-elevation ?far-elevation)
  ;; A non-gate barrier record strictly between beam parameters ?LOW and ?HIGH that the
  ;; beam does not clear, or nil.
  (do (assign $barrier nil)
      (ww-loop for $crossing in ?crossings
               do (if (and (not $barrier)
                           (not (eql (first $crossing) :gate))
                           (< ?low (third $crossing) ?high)
                           (not (barrier-crossing-clear-for-object
                                  nil $crossing ?near-elevation ?far-elevation)))
                    (assign $barrier $crossing)))
      $barrier))


(define-query compute-active-beam-crossings (?active)
  ;; The crossings reached after relighting every relay, given the crossings in ?ACTIVE.
  (do (assign $lighting (compute-relay-lighting ?active))
      (crossings-reached ?active $lighting)))


(define-query crossings-reached (?active ?lighting)
  ;; The crossings both of whose beams reach them, given the crossings in ?ACTIVE.
  (do (assign $reached nil)
      (ww-loop for $crossing in (crossings-of-live-beams ?lighting)
               do (if (crossing-reaches $crossing ?active ?lighting)
                    (assign $reached (cons $crossing $reached))))
      $reached))


(define-query crossings-of-live-beams (?lighting)
  ;; The crossings both of whose beams are live, whether or not either beam gets that far.
  ;; Few beams are live at once, so this spares CROSSING-REACHES most of the pool.
  (do (ensure-beam-crossing-cache)
      (assign $met-once nil)
      (assign $met-twice nil)
      (ww-loop for $beam in (gethash :beams *beam-crossing-cache*)
               do (assign $from (first $beam))
                  (assign $to (second $beam))
                  (if (or (beam-live-for-cutting $from $to ?lighting)
                          (beam-live-for-cutting $to $from ?lighting))
                    (do (bind (crossings-along-beam> $from $ids $to))
                        (ww-loop for $crossing in $ids
                                 do (if (member $crossing $met-once)
                                      (assign $met-twice (cons $crossing $met-twice))
                                      (assign $met-once (cons $crossing $met-once)))))))
      $met-twice))


(define-query arbitrate-beam-crossings (?candidate)
  ;; Resolve cascade-coupled candidate sets by distance priority.
  (do (assign $kept nil)
      (assign $remaining ?candidate)
      (ww-loop for $round from 1 to (length ?candidate)
               do (assign $lighting (compute-relay-lighting $kept))
                  (assign $best nil)
                  (assign $best-priority most-positive-fixnum)
                  (doall (?x (get-current-beam-crossings))
                    (if (and (member ?x $remaining)
                             (crossing-reaches ?x $kept $lighting))
                      (do (assign $priority (crossing-priority ?x $lighting))
                          (if (or (< $priority $best-priority)
                                  (and (= $priority $best-priority)
                                       (or (not $best)
                                           (string< (symbol-name ?x) (symbol-name $best)))))
                            (do (assign $best ?x)
                                (assign $best-priority $priority))))))
                  (if (not $best)
                    (return t)
                    (do (assign $kept (cons $best $kept))
                        (assign $remaining (remove $best $remaining)))))
      $kept))


(defparameter *beam-crossing-cache* nil
  "Hash table mapping a crossing to its (from1 to1 from2 to2) endpoint list, and :BEAMS to
   the list of every canonical beam's (from to), lazily
   derived from CROSSINGS-ALONG-BEAM> on first use and memoized for the rest of the run --
   CROSSINGS-ALONG-BEAM> is static and never changes after initialization, so the mapping
   never needs to be recomputed.")


(define-query beam-crossing-endpoints (?xing crossing)
  ;; Returns (values from1 to1 from2 to2) for ?xing -- the two beams that meet there --
  ;; equivalent to (bind (beam-crossing> ?xing from1 to1 from2 to2)), but derived from
  ;; CROSSINGS-ALONG-BEAM> regardless of whether BEAM-CROSSING> itself was ever authored.
  (do (ensure-beam-crossing-cache)
      (assign $endpoints (gethash ?xing *beam-crossing-cache*))
      (values (first $endpoints) (second $endpoints) (third $endpoints) (fourth $endpoints))))


(define-query ensure-beam-crossing-cache ()
  ;; Populates *beam-crossing-cache* once, from the already-authored CROSSINGS-ALONG-BEAM>
  ;; facts, purely symbolically -- no coordinates.  For each declared crossing, finds the
  ;; (canonical) beams whose crossings-along-beam> list mentions it; errors if that count
  ;; isn't exactly 2, which would indicate crossings-along-beam> itself is inconsistent.
  (if (not *beam-crossing-cache*)
    (do (assign $beams (beam-crossing-canonical-beams))
        (assign $cache (make-hash-table :test 'eq))
        (setf (gethash :beams $cache) $beams)
        (doall (?crossing (get-current-beam-crossings))
          (do (assign $containing (beam-crossing-beams-for-crossing ?crossing $beams))
              (if (/= (length $containing) 2)
                (error "Crossing ~A appears on ~A canonical beam(s); expected exactly 2."
                       ?crossing (length $containing)))
              (assign $beam1 (first $containing))
              (assign $beam2 (second $containing))
              (setf (gethash ?crossing $cache)
                    (list (first $beam1) (second $beam1) (first $beam2) (second $beam2)))))
        (setf *beam-crossing-cache* $cache))))


(define-query beam-crossing-canonical-beams ()
  ;; Every (from . to) pair with an authored CROSSINGS-ALONG-BEAM> entry, keeping only one
  ;; direction for beams authored bidirectionally.  Bidirectional authoring (both (from to)
  ;; and (to from) present) is detected structurally -- by the presence of the reverse
  ;; entry -- rather than by endpoint type, so this works for any los-endpoint composition
  ;; a problem declares.  Errors if a bidirectional pair's two authored lists disagree.
  (do (assign $beams nil)
      (doall (?from los-endpoint)
        (doall (?to los-endpoint)
          (if (bind (crossings-along-beam> ?from $ids ?to))
            (do (assign $mirrored (bind (crossings-along-beam> ?to $reverse-ids ?from)))
                (if (or (not $mirrored)
                        (string< (symbol-name ?from) (symbol-name ?to)))
                  (do (if (and $mirrored (not (equal $ids (reverse $reverse-ids))))
                        (error "CROSSINGS-ALONG-BEAM> for ~A -> ~A and its reverse ~A -> ~A ~
                                disagree: ~A vs (reverse ~A)."
                               ?from ?to ?to ?from $ids $reverse-ids))
                      (push (list ?from ?to) $beams)))))))
      $beams))


(define-query beam-crossing-beams-for-crossing (?crossing crossing ?beams)
  ;; The canonical beams (drawn from ?beams) whose crossings-along-beam> list contains
  ;; ?crossing.  Correctly-authored data yields exactly two.
  (do (assign $containing nil)
      (ww-loop for $beam in ?beams
               do (assign $from (first $beam))
                  (assign $to (second $beam))
                  (bind (crossings-along-beam> $from $ids $to))
                  (if (member ?crossing $ids)
                    (push $beam $containing)))
      $containing))


(define-query beam-crossing-invariant-violated ()
  (beam-crossings-unsettled))


(define-query crossing-reaches (?xing crossing ?active ?lighting)
  (do (mv-assign ($f1 $t1 $f2 $t2) (beam-crossing-endpoints ?xing))
      (and (beam-reaches-crossing $f1 $t1 ?xing ?active ?lighting)
           (beam-reaches-crossing $f2 $t2 ?xing ?active ?lighting))))


(define-query crossing-priority (?xing crossing ?lighting)
  (do (mv-assign ($f1 $t1 $f2 $t2) (beam-crossing-endpoints ?xing))
      (assign $d1 (beam-source-distance $f1 ?lighting))
      (assign $d2 (beam-source-distance $f2 ?lighting))
      (if (< $d1 $d2)
        $d2
        $d1)))


(define-query beam-source-distance (?from los-endpoint ?lighting)
  (if (transmitter ?from)
    0
    (beam-relay-source-distance ?from ?lighting)))


(define-query same-crossing-set (?left ?right)
  (and (= (length ?left) (length ?right))
       (ww-loop for $crossing in ?left
                always (member $crossing ?right))))


(define-query beam-cut
    (?from beam-node
     ?to beam-node)
  ;; True iff some committed crossing on this directed beam currently cuts it.
  (do (assign $cut nil)
      (if (bind (crossings-along-beam> ?from $ids ?to))
        (ww-loop for $e in $ids
                 do (if (crossing-active $e)
                      (assign $cut t))))
      $cut))


(define-query beam-cut-in
    (?from beam-node
     ?to beam-node
     ?active)
  ;; Candidate-set analog of beam-cut.
  (do (assign $cut nil)
      (if (bind (crossings-along-beam> ?from $ids ?to))
        (ww-loop for $e in $ids
                 do (if (member $e ?active)
                      (assign $cut t))))
      $cut))

(register-worker-read-memo '*beam-crossing-cache* :nil)
