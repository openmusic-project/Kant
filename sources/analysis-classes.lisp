;;;;=========================================================
;;;;  Kant - classes of the analysis used in the score editors
;;;;=========================================================

;;; They are in the package OM: OM looks for the slots of a class in the package of
;;; its name when it copies an instance, and it calls the accessors named like the
;;; slots when it saves it.

(in-package :om)

(defclass! kant-segment-data ()
  ((kant-tempo :accessor kant-tempo :accessor kant::data-tempo :initarg :kant-tempo :initform nil :documentation "wanted tempo, or nil: the most precise one")
   (kant-times :accessor kant-times :accessor kant::data-times :initarg :kant-times :initform 1 :documentation "subdivision of the beat")
   (kant-unit :accessor kant-unit :accessor kant::data-unit :initarg :kant-unit :initform 4 :documentation "measures in quarters (4) or eighths (8)")
   (kant-minsd :accessor kant-minsd :accessor kant::data-minsd :initarg :kant-minsd :initform 300 :documentation "minimum duration of a measure (ms)")
   (kant-tol1 :accessor kant-tol1 :accessor kant::data-tol1 :initarg :kant-tol1 :initform nil :documentation "tolerance on durations")
   (kant-tol2 :accessor kant-tol2 :accessor kant::data-tol2 :initarg :kant-tol2 :initform nil :documentation "tolerance on beats")
   (kant-max/ :accessor kant-max/ :accessor kant::data-max/ :initarg :kant-max/ :initform 8 :documentation "maximum subdivision")
   (kant-max-mode :accessor kant-max-mode :accessor kant::data-max-mode :initarg :kant-max-mode :initform 1 :documentation "1: total, 2: relative")
   (kant-forbid :accessor kant-forbid :accessor kant::data-forbid :initarg :kant-forbid :initform nil :documentation "forbidden subdivisions")
   (kant-precis :accessor kant-precis :accessor kant::data-precis :initarg :kant-precis :initform 0.2 :documentation "precision")
   ;; results
   (kant-found-tempo :accessor kant-found-tempo :accessor kant::data-found-tempo :initarg :kant-found-tempo :initform nil)
   (kant-measures :accessor kant-measures :accessor kant::data-measures :initarg :kant-measures :initform nil)
   (kant-bounds :accessor kant-bounds :accessor kant::data-bounds :initarg :kant-bounds :initform nil)
   (kant-beats :accessor kant-beats :accessor kant::data-beats :initarg :kant-beats :initform nil)
   (kant-updated :accessor kant-updated :accessor kant::data-updated :initarg :kant-updated :initform nil)))

(defclass! kant-segment (marker-segment) ())

(defclass! kant-analysis (abstract-analysis)
  ((kant-marks :accessor kant-marks :accessor kant::analysis-marks :initarg :kant-marks :initform nil
          :documentation "markers of the measures: list of (symbol time time...)")
   (kant-selection :accessor kant::selected-marks :initform nil))     ; list of (symbol time)
  (:documentation "The KANT analysis of PatchWork: archi-measures and measures."))
