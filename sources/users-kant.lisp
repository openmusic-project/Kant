;;;;=========================================================
;;;;  Kant - your own segmentation methods
;;;;  after users-kant.lisp, (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;; A method is declared with
;;;
;;;   (my-new-method-seg  '("name" function "symbol" ((parameter default) ...)))
;;;   (my-new-method-arch '("name" function "symbol" ((parameter default) ...)))
;;;
;;; the first one for the measures, the second one for the archi-measures.
;;; It is then available in the menu of the editor, and in the box kant-method.
;;;
;;; The function receives the analysis (nil from a box), the list of events and the
;;; parameters, and returns the list of the indices of the events to be marked.
;;;
;;; What can be read in an event:
;;;   (onset event)      position, from the beginning of the archi-measure (ms)
;;;   (dur event)        duration (ms)
;;;   (vrai-dur event)   duration, negative for a rest
;;;   (silence event)    true for a rest
;;;   (pitch event)      midicents
;;;   (velocity event)
;;;   (voice event)      number of the voice, from 0
;;;
;;; WARNING: don't use the same symbol for two methods.

;;; Example: segmentation with thresholds on duration, velocity and pitch

#|
(defun new-segmentation-method (self ev-list d-seuil v-seuil p-seuil)
  (declare (ignore self))
  (loop for event in ev-list
        for index from 0
        when (or (> (dur event) d-seuil)
                 (> (pitch event) p-seuil)
                 (> (velocity event) v-seuil))
        collect index))

(my-new-method-seg '("seuils" new-segmentation-method "%"
                     ((d-seuil 300) (v-seuil 64) (p-seuil 7200))))
|#
