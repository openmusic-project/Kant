;;;;=========================================================
;;;;  Kant - former names of the boxes and classes
;;;;=========================================================

;;; The library was first named PWKant. The patches made with it refer to these names.

(in-package :om)

;;; KANT-DATA is a class of OM: hence KANT-SEGMENT-DATA.
(loop for (old new) in '((pwkant-analysis kant-analysis)
                         (pwkant-segment kant-segment)
                         (pwkant-data kant-segment-data))
      do (setf (find-class old) (find-class new)))

(loop for (old new) in '((kant::pw-kant kant::kant-quantify)
                         (kant::set-pwkant kant::set-kant)
                         (kant::pwkant-markers kant::kant-markers)
                         (kant::pwkant-voice kant::kant-voice))
      do (setf (fdefinition old) (fdefinition new)))
