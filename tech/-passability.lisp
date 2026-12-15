;;; Filename: -passability.lisp

;;; Passability substrate: whether an agent may pass each obstacle or enabling
;;; implement on a traversal edge.  Shared by walking, stairs, jumping, and ladder traversal.
;;;
;;; Gate, screen, and ladder are owned outright here.  The gears and fixed-blower leaf
;;; types are reserved as a fourth obstacle kind through a null-object default hook,
;;; STREAM-OBSTACLE-CLEAR, so a
;;; technology like -stream-passability can override just that one slot instead of
;;; redefining OBSTACLE-CLEAR whole -- the same pattern -beam-substrate uses for its
;;; peers.  The leaf types are declared optional here without nesting -gears-fan, so a
;;; walking-only problem never pulls in mounting machinery it doesn't use.
;;;
;;; REQUIRES:
;;;   types     : agent
;;;   nested    : -holding (cargo, holding); -gate (gate optional type, (open gate) relation)
;;; PROVIDES:
;;;   types     : screen, ladder, the three gears leaves, and the three fixed-blower leaves -- declared
;;;               optional, populated for real only when a problem declares those leaves
;;;   queries   : obstacle-clear, all-clear, and actor-aware null-object defaults for
;;;               stream-obstacle-clear, stream-misses-walker and stream-ride-landing
;;;               (overridden by -stream-passability)
;;;   functions : canonical-enabling-means

(include-tech -holding)
(include-tech -gate)

(in-package :ww)


(define-optional-types
  screen ladder floor-gears wall-gears angled-gears
  floor-blower wall-blower angled-blower)


(define-problem-helper canonical-enabling-means (means)
  "Return a stable set representation for a flat conjunction of enabling means."
  (sort (copy-list (remove-duplicates means :test #'eq))
        #'string< :key #'symbol-name))


(define-query all-clear (?agent agent ?obstacles)
  ;; The empty list is clear.  Otherwise every listed obstacle or enabling
  ;; implement must be usable by the agent. ?obstacles is computed Lisp list data.
  (ww-loop for $obstacle in ?obstacles
           always (obstacle-clear ?agent $obstacle)))


(define-query obstacle-clear
    (?agent agent
     ?obstacle (either gate screen ladder
                       floor-gears wall-gears angled-gears
                       floor-blower wall-blower angled-blower))
  ;; An open gate passes, and so does a momentarily open one (-gate): the agent waits for
  ;; the press that opens it (told by D, 2026-12-14).  A screen or ladder passes only when the agent is
  ;; empty-handed.  A gears obstacle defers to stream-obstacle-clear, whose default
  ;; passes everything until a technology like -stream-passability overrides it with
  ;; real stream logic.
  (or (and (gate ?obstacle)
           (or (gate-open-for-object ?agent ?obstacle)
               (momentarily-open ?obstacle)))
      (and (screen ?obstacle)
           (not (bind (holding ?agent $any-held-object))))
      (and (ladder ?obstacle)
           (not (bind (holding ?agent $any-held-object))))
      (and (or (floor-gears ?obstacle)
               (wall-gears ?obstacle)
               (angled-gears ?obstacle)
               (floor-blower ?obstacle)
               (wall-blower ?obstacle)
               (angled-blower ?obstacle))
           (stream-obstacle-clear ?agent ?obstacle))))


;;;; NULL-OBJECT DEFAULT HOOK ;;;;
;;;; Overridden by whichever technology owns a gears obstacle's real clearance rule.
;;;; When every gears leaf type is empty, obstacle-clear's gears branch never binds and
;;;; this default is never called.


(define-query stream-obstacle-clear
    (?agent agent
     ?obstacle (either floor-gears wall-gears angled-gears
                       floor-blower wall-blower angled-blower))
  (do ?agent ?obstacle t))


(define-query stream-misses-walker (?agent agent ?obstacle ?level)
  ;; Whether ?OBSTACLE is a stream that passes wholly above or below ?AGENT walking at
  ;; ?LEVEL, so that it bars no walk.  Overridden by -stream-passability, where wall streams
  ;; exist; until then nothing is missed.
  (do ?agent ?obstacle ?level nil))


(define-query stream-ride-landing (?agent agent ?destination ?level)
  ;; The clear flush support that a running stream ending at ?DESTINATION would land ?AGENT
  ;; on, stepping into it at ?LEVEL; NIL when there is none.  Overridden by
  ;; -stream-passability, where wall streams exist.
  (do ?agent ?destination ?level nil))
