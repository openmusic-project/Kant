;;;;=========================================================
;;;;  Kant - tempo search and construction of the measures
;;;;  after kant-before.lisp (tolerant-gcd) and kant.lisp (fun-m2, mk-auto-to,
;;;;  chan-tempi), (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;;-----------------------------
;;; approximate gcd
;;;-----------------------------

(defun tolerant-gcd (values grid-ratio &key halves (smallest 1.0d0))
  "Floating gcd of VALUES, each value being known with a relative tolerance GRID-RATIO.
With HALVES, a value may also be a multiple of half the gcd when there is no other
solution (PatchWork's tolerant-gcd2, used for measures in eighth notes).
SMALLEST is the lower limit of the gcd."
  (labels ((grid-above (val) (* val (1+ grid-ratio)))
           (grid-below (val) (- val (* val grid-ratio)))
           (gcd-try (values gcd-min gcd-max)
             (when (<= gcd-min gcd-max)
               (if (null values)
                   (/ (+ gcd-min gcd-max) 2)
                 (let* ((val-below (grid-below (first values)))
                        (val-above (grid-above (first values)))
                        (quo-min (ceiling val-below gcd-max))
                        (quo-max (floor val-above gcd-min))
                        (ratio 1))
                   (when (and halves (< quo-max quo-min))
                     (setf quo-min (ceiling val-below (/ gcd-max 2))
                           quo-max (floor val-above (/ gcd-min 2))
                           ratio 2))
                   (loop for quotient from (max 1 quo-min) to quo-max do
                         (let ((found (gcd-try (rest values)
                                               (max gcd-min (* ratio (/ val-below quotient)))
                                               (min gcd-max (* ratio (/ val-above quotient))))))
                           (when found (return-from gcd-try found)))))))))
    (let ((values (sort-times (remove-if-not 'plusp values))))
      (when values
        (gcd-try values smallest (grid-above (first values)))))))

;;;-----------------------------
;;; tempo candidates
;;;-----------------------------

(defparameter *min-kant-tempo* 40)
(defparameter *max-kant-tempo* 300)

;;; CANDIDATE  (tempo tol1 tol2 gcd beats)
;;; the beat is (gcd * beats) / times

(defun tempo-candidates (intervals &key tol1 tol2 (times 1) (unit 4) (step 0.02d0))
  "Tempi which explain the INTERVALS between the measure markers, from the most
precise to the most tolerant one.
TOL1 is the tolerance on the intervals, TOL2 the tolerance on the number of beats;
a range of tolerances is explored when they are nil."
  (let ((found nil)
        (max-tol1 (or tol1 0.3d0))
        (max-tol2 (or tol2 0.3d0)))
    (loop for t1 = (or tol1 0.01d0) then (+ t1 step)
          while (<= t1 max-tol1) do
          (let ((gcd (tolerant-gcd intervals t1 :halves (= unit 8))))
            (when gcd
              (let ((quotients (mapcar #'(lambda (val) (/ val gcd)) intervals)))
                (loop for t2 = (or tol2 0.04d0) then (+ t2 step)
                      while (<= t2 max-tol2) do
                      (let* ((beats (max 0 (round (or (tolerant-gcd quotients t2 :smallest 0.1d0) 1))))
                             (beat (/ (* gcd beats) times))
                             (tempo (if (plusp beat) (round 60000 beat) 1)))
                        (when (and (plusp beats)
                                   (<= *min-kant-tempo* tempo *max-kant-tempo*)
                                   (not (find tempo found :key 'first)))
                          (push (list tempo t1 t2 gcd beats) found)))
                      (when tol2 (loop-finish))))))
          (when tol1 (loop-finish)))
    (nreverse found)))

(defun nearest-candidate (tempo candidates)
  (let ((best (first candidates)))
    (dolist (c (rest candidates) best)
      (when (< (abs (- (first c) tempo)) (abs (- (first best) tempo)))
        (setf best c)))))

;;;-----------------------------
;;; measures of one archi-measure
;;;-----------------------------

(defun merge-intervals (bounds minsd)
  "Joins each interval shorter than MINSD with the next one. As in PatchWork the
result of such a fusion is kept as it is, even when it is still short."
  (let ((kept (list (pop bounds))))
    (loop while bounds do
          (when (and (< (- (first bounds) (first kept)) minsd) (rest bounds))
            (pop bounds))
          (push (pop bounds) kept))
    (nreverse kept)))

(defstruct archi
  begin          ; position in the sequence (ms)
  end
  parts          ; the notes, with the durations aligned on the tempo
  bounds         ; markers which are kept: the bar lines (ms, in the original time)
  measures       ; time signatures
  tempo
  beats          ; positions of the beats (ms, in the original time)
  candidates)    ; all the tempi which were found

(defparameter *tempo-change-limit* 5)

(defun archi-intervals (begin end markers minsd)
  "Bar lines of the archi-measure, relative to BEGIN."
  (merge-intervals
   (append (list 0)
           (loop for m in (sort-times markers)
                 when (< begin m end) collect (- m begin))
           (list (- end begin)))
   minsd))

(defun mk-archi (begin end parts markers
                       &key tempo tol1 tol2 (times 1) (unit 4) (minsd 300))
  "Finds the tempo and the measures of an archi-measure, and aligns its notes on them.
TEMPO: a number, the nearest candidate is taken (and corrected to that very tempo if
it is less than 5 away); nil, the most precise candidate; a function, which receives
the list of candidates and returns one of them, or nil to cancel."
  (let* ((bounds (archi-intervals begin end markers minsd))
         (intervals (time-intervals bounds))
         (candidates (tempo-candidates intervals :tol1 tol1 :tol2 tol2 :times times :unit unit))
         (chosen (cond ((functionp tempo)
                        (or (funcall tempo candidates)
                            (return-from mk-archi nil)))
                       ((null candidates) nil)
                       ((numberp tempo) (nearest-candidate tempo candidates))
                       (t (first candidates))))
         (found-tempo (if chosen (first chosen) (if (numberp tempo) tempo 60)))
         (final-tempo (if (and (numberp tempo)
                               (<= (abs (- tempo found-tempo)) *tempo-change-limit*))
                          (rational tempo)
                        found-tempo))
         (beat (/ 60000 (rational found-tempo)))        ; to count the beats
         (new-beat (/ 60000 final-tempo)))              ; to write them
    (unless candidates
      (format t "~&Kant: no tempo between ~D and ~D for the archi-measure at ~D ms; using ~D. Try another value for <times> or add markers.~%"
              *min-kant-tempo* *max-kant-tempo* (round begin) found-tempo))
    (let* ((counts (mapcar #'(lambda (interval)
                               (measure-beats interval beat unit times chosen (or tol1 0.01d0)))
                           intervals))
           ;; new position of the bar lines
           (new-bounds (let ((time 0))
                         (cons 0 (mapcar #'(lambda (count) (incf time (* (first count) new-beat)))
                                         counts)))))
      (make-archi :begin begin :end end
                  :parts (mapcar #'(lambda (part) (align-part part bounds new-bounds)) parts)
                  :bounds (mapcar #'(lambda (b) (+ begin b)) bounds)
                  :measures (mapcar 'second counts)
                  :tempo final-tempo
                  :beats (loop for (b1 b2) on bounds
                               for (count) in counts
                               while b2
                               append (loop for i from 0 below count
                                            collect (+ begin b1 (/ (* i (- b2 b1)) count))))
                  :candidates candidates))))

(defun measure-beats (interval beat unit times candidate tol1)
  "-> (number-of-beats time-signature)"
  (flet ((in-quarters ()
           (let ((n (max 1 (round interval beat))))
             (list n (list n 4)))))
    (if (or (= unit 4) (null candidate))
        (in-quarters)
      ;; unit = 8: an interval which is not a multiple of the gcd is counted in eighths
      (let* ((gcd (fourth candidate))
             (n (round interval gcd))
             (deviation (if (zerop n) 1 (abs (1- (/ interval (* n gcd)))))))
        (if (>= (- deviation tol1) 0.005)
            (let ((n (max 1 (round interval (/ (* gcd (fifth candidate)) times 2)))))
              (list (/ n 2)
                    (if (evenp n) (list (/ n 2) 4) (list n 8))))
          (in-quarters))))))

(defun align-part (part bounds new-bounds)
  "Stretches the notes of PART so that BOUNDS fall on NEW-BOUNDS."
  (flet ((new-time (time)
           (loop for (b1 b2) on bounds
                 for (n1 n2) on new-bounds
                 when (or (null (cddr (member b1 bounds))) (< time b2))
                 return (+ n1 (* (- time b1) (/ (- n2 n1) (- b2 b1)))))))
    (let ((time 0))
      (mapcar #'(lambda (note)
                  (let ((start (new-time time)))
                    (incf time (note-length note))
                    (with-length note (- (new-time time) start))))
              part))))

;;;-----------------------------
;;; the whole sequence
;;;-----------------------------

(defun nth-or-last (n value)
  "VALUE can be a list, with one item for each archi-measure."
  (if (consp value) (nth (min n (1- (length value))) value) value))

(defun mk-archis (parts archi-markers markers &rest keys &key tempo &allow-other-keys)
  (let ((parts (pad-parts parts))
        (keys (copy-list keys)))
    (remf keys :tempo)
    (loop for (begin end sub-parts) in (split-parts parts (snap-markers archi-markers parts))
          for i from 0
          for archi = (apply 'mk-archi begin end sub-parts (snap-markers markers parts)
                             :tempo (nth-or-last i tempo) keys)
          when archi collect archi)))

(defun join-archis (archis)
  "-> parts, measures, tempi (one tempo for each measure)"
  (values (when archis
            (apply 'mapcar 'append (mapcar 'archi-parts archis)))
          (loop for a in archis append (archi-measures a))
          (loop for a in archis
                append (make-list (length (archi-measures a))
                                  :initial-element (archi-tempo a)))))
