;;;;=========================================================
;;;;  Kant - the KANT library of PatchWork, for OpenMusic 8
;;;;
;;;;  Original library: KANT PATCH-WORK
;;;;  (c) 1994 IRCAM, Representations Musicales
;;;;
;;;;  See README.md for the workflow and the differences with
;;;;  the PatchWork version.
;;;;=========================================================

(in-package :om)

;;; Former name of the library: the patches saved with it ask for "PWKant".
(add-lib-alias "PWKant" "Kant")

(defvar *kant-files* nil)

(setf *kant-files*
      (list (om-relative-path '("sources") "package")
            (om-relative-path '("sources") "events")        ; kant-before.lisp
            (om-relative-path '("sources") "measures")      ; kant.lisp (tempo, measures)
            (om-relative-path '("sources") "segmentation")  ; segmentation, archi-method, list-method
            (om-relative-path '("sources") "patterns")      ; pattern-system.lisp
            (om-relative-path '("sources") "quantify")      ; kant.lisp (Quanti)
            (om-relative-path '("sources") "boxes")         ; the OM boxes
            (om-relative-path '("sources") "analysis-classes")
            (om-relative-path '("sources") "analysis")      ; C-kant, kant-editor, kant-menu
            (om-relative-path '("sources") "users-kant")    ; users-kant.lisp
            (om-relative-path '("sources") "old-names")))  ; for the patches made with PWKant

(mapc #'compile&load *kant-files*)

(fill-library
 '(("Segmentation" nil nil (kant::kant-peaks-max
                           kant::kant-peaks-min
                           kant::kant-chords
                           kant::kant-rests
                           kant::kant-standard
                           kant::kant-patterns
                           kant::kant-method) nil)
   ("Quantification" nil nil (kant::kant-quantify
                              kant::kant-measures
                              kant::kant-tempi) nil)
   ("Tools" nil nil (kant::kant-seq
                     kant::kant-align
                     kant::kant-profile) nil)
   ("Editor" nil (kant-analysis) (kant::set-kant
                                    kant::kant-markers
                                    kant::kant-voice) nil)))

(doc-library "Kant: quantification by segmentation into archi-measures and measures.
Port of the PatchWork KANT library (c) 1994 IRCAM." )
