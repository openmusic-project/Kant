;;;;=========================================================
;;;;  Kant - events and parts
;;;;  after kant-before.lisp, (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;; All times are in milliseconds (PatchWork used 1/100 s).
;;;
;;; NOTE   (dur pitch velocity chord)
;;;        dur is negative for a rest; chord is the OM chord, or nil
;;; PART   a list of notes: one voice
;;; PARTS  a list of parts, all of the same total duration
;;; EVENT  (onset dur voice weight silence pitch velocity)
;;;        what the segmentation methods work on

;;;-----------------------------
;;; notes
;;;-----------------------------

(defun make-note (dur &optional (pitch 6000) (velocity 100) chord)
  (if (minusp dur)
      (list dur 0 0 nil)
    (list dur pitch velocity chord)))

(defun note-dur (note) (first note))
(defun note-pitch (note) (second note))
(defun note-velocity (note) (third note))
(defun note-chord (note) (fourth note))
(defun note-length (note) (abs (first note)))
(defun rest-p (note) (minusp (first note)))

(defun with-length (note length)
  "Same note with another absolute duration."
  (cons (if (rest-p note) (- length) length) (rest note)))

(defun part-length (part)
  (reduce '+ part :key 'note-length))

(defun parts-length (parts)
  (reduce 'max parts :key 'part-length :initial-value 0))

(defun pad-parts (parts)
  "Completes the shorter parts with a rest."
  (let ((total (parts-length parts)))
    (mapcar #'(lambda (part)
                (let ((missing (- total (part-length part))))
                  (if (plusp missing)
                      (append part (list (make-note (- missing))))
                    part)))
            parts)))

;;;-----------------------------
;;; events
;;;-----------------------------

(defun mk-event (onset dur voice-nb weight &optional (pitch 6000) (velocity 100))
  (list onset dur voice-nb weight (minusp dur) pitch velocity))

(defun onset (event) (first event))
(defun vrai-dur (event) "duration, negative for a rest" (second event))
(defun dur (event) (abs (second event)))
(defun voice (event) (third event))
(defun weight (event) (fourth event))
(defun silence (event) (fifth event))
(defun pitch (event) (sixth event))
(defun velocity (event) (seventh event))

(defun mk-event-list (parts)
  "All the events of PARTS in time order, followed by one event of null duration
per part which marks the end."
  (let* ((parts (pad-parts parts))
         (total (parts-length parts))
         (events nil))
    (loop for part in parts
          for voice-nb from 0 do
          (let ((time 0) (weight 10))
            (dolist (note part)
              (push (mk-event time (note-dur note) voice-nb weight
                              (note-pitch note) (note-velocity note))
                    events)
              (incf time (note-length note))
              (setf weight 0))))
    (setf events (stable-sort (nreverse events) '< :key 'onset))
    (append events
            (loop for voice-nb from 0 below (length parts)
                  collect (mk-event total 0 voice-nb 10)))))

(defun reduce-event-list (ev-list)
  "Each event gets as duration the interval to the next one, all voices merged."
  (append (loop for (ev next) on ev-list
                while next
                collect (let ((new (copy-list ev)))
                          (setf (second new) (- (onset next) (onset ev)))
                          new))
          (last ev-list)))

(defun part-onsets (part)
  (let ((time 0))
    (loop for note in part
          collect time
          do (incf time (note-length note)))))

(defun event-onsets (parts)
  "Distinct onsets of PARTS, the final one included."
  (remove-duplicates (mapcar 'onset (mk-event-list parts)) :test '=))

;;;-----------------------------
;;; times
;;;-----------------------------

(defun sort-times (times)
  (sort (remove-duplicates (copy-list times) :test '=) '<))

(defun time-intervals (times)
  (loop for (a b) on times while b collect (- b a)))

(defun nearest (time onsets)
  (reduce #'(lambda (a b) (if (< (abs (- b time)) (abs (- a time))) b a)) onsets))

(defun snap-markers (markers parts)
  "Markers are always placed on an event, as in the PatchWork editor."
  (when markers
    (let ((onsets (event-onsets parts)))
      (sort-times (mapcar #'(lambda (m) (nearest m onsets)) markers)))))

;;;-----------------------------
;;; cutting into archi-measures
;;;-----------------------------

;;; When a note is held over a marker, what remains is attacked again after the
;;; marker if it is longer than this; otherwise it is given to the next note.
(defparameter *min-held-duration* 100)

(defun split-part (part markers)
  "Cuts PART at each of MARKERS (increasing times, inside the part)."
  (let ((result nil) (current nil) (time 0))
    (loop while part do
          (let* ((note (pop part))
                 (end (+ time (note-length note))))
            ;; markers passed without any note starting before them
            (loop while (and markers (<= (first markers) time)) do
                  (push (nreverse current) result)
                  (setf current nil)
                  (pop markers))
            (if (and markers (> end (first markers)))
                (let* ((marker (first markers))
                       (held (- end marker)))
                  (push (with-length note (- marker time)) current)
                  (setf time marker)
                  (if (or (> held *min-held-duration*) (null part))
                      (push (with-length note held) part)
                    (setf part (cons (with-length (first part)
                                                  (+ held (note-length (first part))))
                                     (rest part)))))
              (progn
                (push note current)
                (setf time end)))))
    (push (nreverse current) result)
    (loop for nil in markers do (push nil result))
    (nreverse result)))

(defun split-parts (parts markers)
  "-> list of (begin end parts), one for each archi-measure."
  (let* ((parts (pad-parts parts))
         (total (parts-length parts))
         (inner (remove-if-not #'(lambda (m) (< 0 m total)) (sort-times markers)))
         (bounds (append (list 0) inner (list total)))
         (cut (mapcar #'(lambda (part) (split-part part inner)) parts)))
    (loop for (begin end) on bounds
          for i from 0
          while end
          collect (list begin end
                        (mapcar #'(lambda (pieces) (nth i pieces)) cut)))))
