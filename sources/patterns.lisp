;;;;=========================================================
;;;;  Kant - search of patterns
;;;;  after pattern-system.lisp, (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;; A pattern describes how each event compares with the one before it:
;;;   >  <  =      the duration is longer, shorter, equal
;;;   >p <p =p     the same for the pitch
;;;   >v <v =v     the same for the velocity
;;;   ?            anything
;;; and can be built with
;;;   (a b c)      a sequence
;;;   (a *)  (a +) a repeated any number of times, at least once
;;;   (a b or)     one of them
;;;   (a b and)    all of them at the same place

;;;-----------------------------
;;; coding of the events
;;;-----------------------------

(defun distinct-events (events)
  "-> list of (onset duration pitch velocity), one for each different onset.
When several voices start together the highest pitch and velocity are taken.
Rests count as events, with pitch and velocity nil."
  (let ((groups nil))
    (dolist (ev events)
      (if (and groups (= (onset ev) (onset (first (first groups)))))
          (push ev (first groups))
        (push (list ev) groups)))
    (setf groups (nreverse groups))
    (loop for (group next) on groups
          while next
          collect (let ((notes (remove-if 'silence group)))
                    (list (onset (first group))
                          (- (onset (first next)) (onset (first group)))
                          (and notes (reduce 'max notes :key 'pitch))
                          (and notes (reduce 'max notes :key 'velocity)))))))

(defun compare-values (values err-ratio err-abs)
  "-> list of < > =, J when the difference is below the error (it matches anything),
NIL when there is nothing to compare."
  (loop for (a b) on values
        while (rest values)
        do (pop values)
        collect (cond ((or (null a) (null b)) nil)
                      ((or (< (abs (- b a)) err-abs)
                           (and (/= a 0) (< (abs (- 1 (/ b a))) err-ratio)))
                       'j)
                      ((= a b) '=)
                      ((> b a) '>)
                      (t '<))))

;;;-----------------------------
;;; matching
;;;-----------------------------

(defun symbol-is (symbol &rest names)
  (and symbol (symbolp symbol)
       (member (symbol-name symbol) names :test 'string-equal)))

(defun match-symbol (sym k durs pitches velocities)
  (let* ((name (symbol-name sym))
         (code (nth k (cond ((symbol-is sym ">P" "<P" "=P") pitches)
                            ((symbol-is sym ">V" "<V" "=V") velocities)
                            (t durs)))))
    (and code
         (or (symbol-is sym "?")
             (eq code 'j)
             (char= (char name 0) (char (symbol-name code) 0))))))

(defun match-pattern (pattern k durs pitches velocities)
  "Number of codes which PATTERN matches from position K, or nil."
  (labels ((match (pat k)
             (cond
              ((null pat) 0)
              ((atom pat) (and (match-symbol pat k durs pitches velocities) 1))
              (t (let ((operator (first (last pat))) (operands (butlast pat)))
                   (cond
                    ((symbol-is operator "OR")
                     (some #'(lambda (p) (match p k)) operands))
                    ((symbol-is operator "AND")
                     (let ((lengths (mapcar #'(lambda (p) (match p k)) operands)))
                       (and lengths (every 'identity lengths) (reduce 'min lengths))))
                    ((symbol-is operator "*" "+")
                     (let ((length 0) (count 0))
                       (loop for n = (match operands (+ k length))
                             while (and n (plusp n))
                             do (incf length n) (incf count))
                       (and (or (symbol-is operator "*") (plusp count)) length)))
                    (t (let ((length 0))
                         (dolist (p pat length)
                           (let ((n (match p (+ k length))))
                             (if n (incf length n) (return nil)))))))))))) 
    (match pattern k)))

(defun find-patterns (pattern durs pitches velocities min-notes max-notes)
  "-> list of (first-note end-note)"
  (let ((i 0) (n (length durs)) (found nil))
    (when (<= min-notes max-notes)
      (loop while (< i n) do
            (let ((length (match-pattern pattern i durs pitches velocities)))
              (if (and length (plusp length) (>= (1+ length) min-notes))
                  (let ((notes (min (1+ length) max-notes)))
                    (push (list i (+ i notes)) found)
                    (incf i (max 1 notes)))
                (incf i)))))
    (nreverse found)))

(defun pattern-spans (events pattern &key (min-notes 0) (max-notes 10) (error-% 0) (error-ms 0))
  "-> list of (begin end) times"
  (let* ((events (distinct-events events))
         (durs (mapcar 'second events))
         (onsets (mapcar 'first events))
         (last (1- (length events))))
    (when (and pattern (plusp last))
      (loop for (start end)
            in (find-patterns pattern
                              (butlast (compare-values durs (/ error-% 100) error-ms))
                              (compare-values (mapcar 'third events) 0 0)
                              (compare-values (mapcar 'fourth events) (/ error-% 100) 0)
                              min-notes max-notes)
            collect (list (nth start onsets) (nth (min end last) onsets))))))

(defun compute-patterns (object events pattern min-notes max-notes error-% error-ms)
  "As a segmentation method: the markers are the beginnings and the ends."
  (declare (ignore object))
  (loop for time in (sort-times (apply 'append
                                       (pattern-spans events pattern
                                                      :min-notes min-notes :max-notes max-notes
                                                      :error-% error-% :error-ms error-ms)))
        collect (position time events :key 'onset :test '=)))

(my-new-method-seg '("patterns" compute-patterns "#"
                     ((pattern (> <)) (min-notes 0) (max-notes 10) (error-% 0) (error-ms 0))))
