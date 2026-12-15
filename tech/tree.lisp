;;; Filename: tree.lisp

;;; Tree technology: a tree standing at a fixed location (escort-mission tree1, class
;;; PineDestruction).  Rules told by D (2026-12-13/14); design agreed by D, 2026-12-14:
;;;
;;;   1. While it stands, a tree stops a buzzer, as a closed gate does (buzzer.lisp's
;;;      BUZZER-ELEMENT-STOP), and blocks every beam and sightline passing over its
;;;      location, at any height (-beam-occlusion).
;;;   2. It never blocks the agent or objects: walking, reach and placement do not read it.
;;;   3. Cut down, it is FELLED for good and blocks nothing.  Nothing removes FELLED.
;;;   4. CUT-TREE: an agent holding an axe (axe.lisp) at the tree's location cuts down a
;;;      standing tree.  A ghost cutting a tree is not modelled: the recorder is rejected.
;;;
;;; REQUIRES:
;;;   types     : agent, location; axe (optional here, from axe.lisp)
;;;   nested    : -position (has-position); -location (has-location); -holding (holding);
;;;               -propagation (propagate-changes!)
;;; PROVIDES:
;;;   types     : tree -- declared optional here; joins -position's fixed-position-object
;;;   relations : (felled tree) -- persistent; absent means standing
;;;   action    : cut-tree
;;;   init check: tree-init-check -- every tree has a HAS-POSITION location, never a
;;;               HAS-LOCATION; no recorder

(include-tech -position)
(include-tech -location)
(include-tech -holding)
(include-tech -propagation)

(in-package :ww)


(define-optional-types tree axe)


(define-dynamic-relations
  (felled tree))


(define-init-check tree-init-check (literals)
  (check-init-tree-positions literals))


(define-init-check-helper check-init-tree-positions (literals)
  "Require each tree to be positioned with HAS-POSITION, never located with HAS-LOCATION."
  (when (and (init-type-instances 'tree)
             (init-type-instances 'recorder))
    (fail-init-check nil "~%A problem with a tree has a recorder.~%~
            A ghost cutting a tree is not modelled."))
  (let ((positions (init-literal-map 'has-position literals 1 2)))
    (dolist (tree (init-type-instances 'tree))
      (unless (gethash tree positions)
        (fail-init-check nil "~%Tree ~S has no HAS-POSITION location." tree)))
    (dolist (literal (positive-init-literals-with-relation 'has-location literals))
      (when (init-type-member-p (second (init-literal-proposition literal)) 'tree)
        (fail-init-check literal "~%A tree has a HAS-LOCATION fact.~%~
                A tree is fixed: give its place with HAS-POSITION.")))))


(define-action cut-tree
  ;; Cut down a standing tree with a held axe, standing at the tree's location.
  1
  (?agent agent ?tree tree)
  (and (not (felled ?tree))
       (bind (holding ?agent $axe))
       (axe $axe)
       (bind (has-location ?agent $a-location))
       (has-position ?tree $a-location))
  (">" ?agent "cuts down" ?tree "with" $axe)
  (assert (felled ?tree)
          (finally (propagate-changes!))))
