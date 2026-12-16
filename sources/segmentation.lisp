;;;;=========================================================
;;;;  Kant - segmentation methods
;;;;  after segmentation.lisp, archi-method.lisp, list-method.lisp and
;;;;  kant.lisp (compute-peaks), (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;;-----------------------------
;;; table of the methods
;;;-----------------------------

;;; METHOD  (name function symbol ((parameter default) ...))
;;; The function receives an object (the analysis, or nil when it is called from a
;;; box), the list of events and the values of the parameters; it returns the
;;; indices of the events where a marker has to be placed.

(defvar *list-method-seg* nil "methods for the measures")
(defvar *list-method-arch* nil "methods for the archi-measures")

(defun add-method-to (list method)
  (append (remove (first method) list :key 'first :test 'string-equal)
          (list method)))

(defun my-new-method-seg (method)
  (setf *list-method-seg* (add-method-to *list-method-seg* method)))

(defun my-new-method-arch (method)
  (setf *list-method-arch* (add-method-to *list-method-arch* method)))

(defun find-kant-method (name)
  (or (find name *list-method-seg* :key 'first :test 'string-equal)
      (find name *list-method-arch* :key 'first :test 'string-equal)))

(defun run-method (object function parts archi-markers parameters)
  "Applies a segmentation method inside each archi-measure -> times of the markers."
  (let* ((parts (pad-parts parts))
         (total (parts-length parts)))
    (sort-times
     (loop for (begin nil sub-parts) in (split-parts parts (snap-markers archi-markers parts))
           append (let ((events (mk-event-list sub-parts)))
                    (loop for index in (apply function object events parameters)
                          for event = (and index (nth index events))
                          when (and event (< (+ begin (onset event)) total))
                          collect (+ begin (onset event))))))))

;;;-----------------------------
;;; peaks
;;;-----------------------------

(defun get-peaks (values &key min plateaux (threshold 0))
  "VALUES: list of (index value)"
  (let* ((edge (list 0 (if min 1e+5 0)))
         (list (append (list edge) values (list edge))))
    (loop for ((nil previous) (i current) (nil next)) on list
          repeat (length values)
          when (if min
                   (and (or (and plateaux (>= previous current))
                            (> previous current))
                        (<= current next))
                 (and (>= current threshold)
                      (or (and plateaux (<= previous current))
                          (< previous current))
                      (>= current next)))
          collect (list i current))))

(defun compute-peaks (values niter min &key (threshold 0))
  "Indices of the peaks; each iteration keeps the peaks of the previous peaks."
  (let ((peaks (loop for v in values for i from 0 collect (list i v)))
        (plateaux nil))
    (loop repeat niter
          for new = (get-peaks peaks :min min :plateaux plateaux :threshold threshold)
          until (equal new peaks)
          do (setf peaks new plateaux t))
    (mapcar 'first peaks)))

(defun density-function (events window)
  (loop for tail on events
        for limit = (+ (onset (first tail)) window)
        collect (loop for event in tail
                      while (<= (onset event) limit)
                      sum (if (zerop (dur event)) 0 (/ 1000.0d0 (dur event))))))

(defparameter *density-window* 650)

(defun compute-peakmax (object events smooth threshold)
  "The longest events."
  (declare (ignore object))
  (compute-peaks (mapcar 'dur (reduce-event-list events)) smooth nil :threshold threshold))

(defun compute-peakmin (object events smooth)
  "The places where the density is the highest."
  (declare (ignore object))
  (compute-peaks (density-function events *density-window*) smooth nil :threshold 1))

;;;-----------------------------
;;; chords, rests
;;;-----------------------------

(defun onset-clusters (events delta)
  "Groups of events which are less than DELTA after the first one of the group."
  (let ((clusters nil))
    (loop while events do
          (let* ((limit (+ (onset (first events)) delta))
                 (rest (member-if #'(lambda (ev) (> (onset ev) limit)) events)))
            (push (ldiff events rest) clusters)
            (setf events rest)))
    (nreverse clusters)))

(defun compute-chords (object events delta)
  "The simultaneous attacks (between several voices)."
  (declare (ignore object))
  (let ((end (onset (first (last events)))))
    (loop for cluster in (onset-clusters events delta)
          when (and (rest cluster)
                    (< (onset (first (last cluster))) end))
          collect (position (onset (first cluster)) events :key 'onset :test '=))))

(defun compute-silences (object events min-dur)
  "The rests which last at least MIN-DUR."
  (declare (ignore object))
  (loop for event in events
        for i from 0
        when (and (silence event) (>= (dur event) min-dur))
        collect i))

;;;-----------------------------
;;; selection on the values
;;;-----------------------------

(defun value-matches-p (value condition)
  "CONDITION: nil, a number, or a list (min max)"
  (cond ((null condition) t)
        ((numberp condition) (= value condition))
        (t (<= (first condition) value (second condition)))))

(defun compute-standard (object events &optional dur-cond pitch-cond vel-cond)
  "Events whose duration, pitch and velocity are equal to, or between, given values."
  (declare (ignore object))
  (when (or dur-cond pitch-cond vel-cond)
    (loop for event in (butlast events (count 0 events :key 'dur :from-end t))
          for i from 0
          when (and (value-matches-p (dur event) dur-cond)
                    (value-matches-p (pitch event) pitch-cond)
                    (value-matches-p (velocity event) vel-cond))
          collect i)))

;;;-----------------------------

(my-new-method-seg '("peaks max" compute-peakmax "*" ((smooth 1) (thresh 10))))
(my-new-method-seg '("peaks min" compute-peakmin "v" ((smooth 1))))
(my-new-method-seg '("chords"    compute-chords "o" ((delta 10))))
(my-new-method-seg '("rests"     compute-silences "@" ((dur 10))))
(my-new-method-seg '("standard"  compute-standard "+" ((duration nil) (pitch nil) (velocity nil))))

(my-new-method-arch '("rests"    compute-silences "@" ((dur 1000))))
(my-new-method-arch '("standard" compute-standard "+" ((duration nil) (pitch nil) (velocity nil))))
