;;; Filename: -support-elevation.lisp

;;; Support-elevation policy: how far an agent can reach vertically.  This file no longer
;;; computes any geometry -- -vertical owns all of it.
;;;
;;; SUPPORT-TOP-ELEVATION and its held-tray special case TRAY-TOP-ELEVATION were exactly
;;; -vertical's TOP over the SUPPORT domain: a box's top is its base plus its height; a
;;; fan, tray, plate, or fixed blower is zero-thickness, so its top is its base; and a
;;; held tray's base is already its holder's top, which is what the special case computed
;;; by hand.  OCCUPANT-ELEVATION was BASE restricted to SUPPORT-OCCUPANT, minus the
;;; HOLDING branch: it resolved ON, then fell through to the occupant's own location.
;;; That branch is unreachable for every occupant it was called on, since held cargo
;;; loses its HAS-LOCATION -- and the one exception, a tray, is excluded from pickup while
;;; held and is zero-thickness anyway.  Callers use BASE and TOP directly.
;;;
;;; What remains is policy rather than geometry, and stays: the reach limit is a rule
;;; about what an agent may do, not a fact about where anything is.
;;;
;;; REQUIRES:
;;;   nested  : -vertical (base)
;;; PROVIDES:
;;;   parameter : *vertical-reach-limit*, default 1 -- the maximum elevation gap an agent
;;;               can act across vertically: lifting cargo below its own elevation,
;;;               working a switch or wall-mounted fan above or below it,
;;;               raising cargo onto a higher resting place, or jumping up onto a higher
;;;               support or clearing a barrier (jump.lisp reuses this parameter rather than
;;;               defining its own).  Independent of the agent's own declared height.  A
;;;               problem may override it with DEFPARAMETER after including its parent tech.
;;;   parameter : *pickup-reach-limit*, default 3/2 -- how far above its own elevation an
;;;               agent can pick cargo up, read by -pickup's PICKUP-CLEAR; overridable alike
;;;   parameter : *jump-in-place-height*, default 1/2 -- how high a jump in place raises the
;;;               agent and what it carries, read by jump-in-place, jump-pickup and
;;;               jump-beam-cut; overridable alike (1.25 m measured in cloud-bouncer)
;;;   queries   : within-agent-vertical-reach (symmetric, for switches and wall-mounted fans),
;;;               within-agent-pickup-reach (for picking cargo up),
;;;               within-agent-placement-reach (one-sided, for setting down)
;;;   function  : vertical-reach-limit-relevant-p -- conservative diagnostic for whether
;;;               manipulation or jumping has a structurally possible nonzero comparison

(include-tech -vertical)

(in-package :ww)


(defparameter *vertical-reach-limit* 1
  "Maximum elevation gap across which an agent may manipulate, land, or clear a barrier.")


(defparameter *pickup-reach-limit* 3/2
  "Maximum elevation above an agent's own at which it may pick cargo up.")


(defparameter *jump-in-place-height* 1/2
  "How high an agent jumping in place raises itself, the tray it holds, and the tray's load.")


(define-optional-types box fan tray switch)


(define-query within-agent-vertical-reach (?agent agent ?target-elevation)
  ;; The fixture convention, used by anything fixed an agent must reach to manipulate (a
  ;; switch, or a wall-mounted fan's gears): measure from the agent's standing elevation,
  ;; capped by *vertical-reach-limit* in either direction, independent of the agent's own
  ;; declared height.  Picking cargo up reaches higher (PICKUP-CLEAR, -pickup), and setting
  ;; it down uses WITHIN-AGENT-PLACEMENT-REACH.
  (<= (abs (- ?target-elevation (base ?agent)))
      *vertical-reach-limit*))


(define-query within-agent-pickup-reach (?agent agent ?object-elevation ?upper-limit)
  ;; The picking-up convention: no more than ?UPPER-LIMIT above the agent's standing
  ;; elevation, chosen by PICKUP-CLEAR, nor more than *vertical-reach-limit* below it.  The
  ;; object comes as an elevation rather than by name: arithmetic on the object itself would
  ;; make the symmetry check drop every family of interchangeable cargo.
  (<= (- *vertical-reach-limit*)
      (- ?object-elevation (base ?agent))
      ?upper-limit))


(define-query within-agent-placement-reach (?agent agent ?target-elevation)
  ;; The setting-down convention, one-sided where picking up is not: an agent can lower or
  ;; drop cargo any distance below its own standing elevation, since gravity does the work,
  ;; but can only raise a resting place *vertical-reach-limit* above itself.  Recovering what
  ;; it dropped is PICKUP-CLEAR's test, bounded below by the same limit, so a drop down a
  ;; ledge is deliberately not reversible from where the agent stands.
  (<= (- ?target-elevation (base ?agent))
      *vertical-reach-limit*))


;;;; PARAMETER RELEVANCE ;;;;


(define-problem-helper vertical-reach-technology-present-p (technology)
  (member technology *spliced-tech-names* :test #'string=))


(define-problem-helper vertical-reach-values-vary-p (values)
  (and values
       (some (lambda (value)
               (/= value (first values)))
             (rest values))))


(define-problem-helper vertical-reach-object-values (state objects query)
  (mapcar (lambda (object)
            (funcall (symbol-function query) state object))
          objects))


(define-problem-helper vertical-reach-offset-values
    (state base-values objects)
  (loop for object in objects
        append
          (let ((height
                  (funcall (symbol-function 'object-height) state object)))
            (mapcar (lambda (base-value)
                      (+ base-value height))
                    base-values))))


(define-problem-helper vertical-reach-fixed-supports ()
  (loop for type in '(pressure-plate toggle-plate floor-blower angled-blower)
        append (init-type-instances type)))


(define-problem-helper vertical-reach-other-cargo-p (object cargo)
  (some (lambda (candidate)
          (not (eq candidate object)))
        cargo))


(define-problem-helper vertical-reach-box-support-values
    (state location-values cargo)
  (loop for box in (init-type-instances 'box)
        when (vertical-reach-other-cargo-p box cargo)
          append
            (vertical-reach-offset-values state location-values (list box))))


(define-problem-helper vertical-reach-held-tray-values
    (state location-values agents cargo)
  (when (and (> (length agents) 1)
             (some (lambda (tray)
                     (vertical-reach-other-cargo-p tray cargo))
                   (init-type-instances 'tray)))
    (vertical-reach-offset-values state location-values agents)))


(define-problem-helper vertical-reach-fan-support-values
    (state location-values cargo)
  (when (or (init-type-instances 'floor-gears)
            (init-type-instances 'angled-gears))
    (loop for fan in (init-type-instances 'fan)
          when (vertical-reach-other-cargo-p fan cargo)
            append
              (vertical-reach-offset-values state location-values (list fan)))))


(define-problem-helper vertical-reach-gears-values (state)
  (when (and (vertical-reach-technology-present-p "-gears-fan")
             (init-type-instances 'fan))
    (vertical-reach-object-values state (init-type-instances 'gears)
                                  'blower-elevation)))


(define-problem-helper vertical-reach-manipulation-values (state)
  (let* ((locations (init-type-instances 'location))
         (agents (init-type-instances 'agent))
         (cargo (init-type-instances 'cargo))
         (location-values
           (vertical-reach-object-values state locations 'location-elevation))
         (values
           (append
             location-values
             (vertical-reach-object-values state agents 'base)
             (vertical-reach-object-values state cargo 'base)
             (vertical-reach-object-values
               state (init-type-instances 'switch) 'base)
             (vertical-reach-gears-values state))))
    (when (vertical-reach-technology-present-p "-placement")
      (setf values
            (append
              values
              (vertical-reach-object-values
                state (vertical-reach-fixed-supports) 'top)
              (vertical-reach-box-support-values
                state location-values cargo)
              (vertical-reach-fan-support-values
                state location-values cargo)
              (vertical-reach-held-tray-values
                state location-values agents cargo))))
    values))


(define-problem-helper vertical-reach-manipulation-relevant-p (state)
  (and (init-type-instances 'agent)
       (or (init-type-instances 'cargo)
           (init-type-instances 'switch))
       (vertical-reach-values-vary-p
         (vertical-reach-manipulation-values state))))


(define-problem-helper vertical-reach-symbols-in-tree (tree)
  (cond
    ((null tree) nil)
    ((atom tree) (list tree))
    (t (append (vertical-reach-symbols-in-tree (first tree))
               (vertical-reach-symbols-in-tree (rest tree))))))


(define-problem-helper vertical-reach-jump-feature-relevant-p
    (state family source-values)
  (let ((vaultable-objects (init-type-instances 'vaultable-object)))
    (some
      (lambda (feature)
        (and (member feature vaultable-objects)
             (some
               (lambda (source-value)
                 (> (funcall (symbol-function 'top) state feature)
                    source-value))
               source-values)))
      (vertical-reach-symbols-in-tree family))))


(define-problem-helper vertical-reach-jump-fact-relevant-p (state fact)
  "True when FACT, a (relation source family destination) traversal literal, offers a jump
   the limit can decide: some clause of FACT's family is of jump kind, and either the
   landing rises or a vaultable feature in those clauses stands above a launch level.  Only
   jump-kind clauses count -- a walk, stairway or climb over the same pair is never
   bounded by *VERTICAL-REACH-LIMIT*.  Called only when jump is spliced, so -traversal's
   clause kinds are present; SYMBOL-FUNCTION because this file does not nest it."
  (destructuring-bind (relation source family destination) fact
    (let* ((jump-clauses
             (funcall (symbol-function 'traversal-family-kind-clauses)
                      state source destination family 'jump))
           (source-value
             (funcall (symbol-function 'location-elevation) state source))
           (destination-value
             (funcall (symbol-function 'location-elevation) state destination))
           (source-values
             (if (eq relation 'traverse-via)
               (list source-value destination-value)
               (list source-value)))
           (landing-rises-p
             (if (eq relation 'traverse-via)
               (/= source-value destination-value)
               (> destination-value source-value))))
      (and jump-clauses
           (or landing-rises-p
               (vertical-reach-jump-feature-relevant-p
                 state jump-clauses source-values))))))


(define-problem-helper vertical-reach-positive-height-box-p (state)
  (some (lambda (box)
          (> (funcall (symbol-function 'object-height) state box) 0))
        (init-type-instances 'box)))


(define-problem-helper vertical-reach-jumping-relevant-p (state)
  (and (vertical-reach-technology-present-p "jump")
       (init-type-instances 'agent)
       (or
         (vertical-reach-positive-height-box-p state)
         (some
           (lambda (fact)
             (and (member (first fact) '(traverse-via traverse-via>))
                  (vertical-reach-jump-fact-relevant-p state fact)))
           (list-static-db)))))


(define-problem-helper vertical-reach-limit-relevant-p (state)
  "True when the staged model gives the limit a structurally possible nonzero comparison.
   This deliberately over-approximates reachability; deciding whether such a state is actually
   reachable would require planning."
  (or (vertical-reach-manipulation-relevant-p state)
      (vertical-reach-jumping-relevant-p state)))
