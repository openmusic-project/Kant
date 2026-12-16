;;;;=========================================================
;;;;  Kant - from OM objects to parts, and from parts to voices
;;;;  after kant.lisp (Quanti, ponga-pitch), (c) 1994 IRCAM
;;;;=========================================================

(in-package "KANT")

;;;-----------------------------
;;; OM objects -> parts
;;;-----------------------------

(defun chord->note (dur chord)
  (make-note dur
             (reduce 'max (om::lmidic chord))
             (reduce 'max (om::lvel chord))
             chord))

(defun chord-seq->part (self)
  "Same conventions as TRUE-DURATIONS: one voice, a chord stops at the next one,
the gaps are rests. Gaps of 1 ms are ignored."
  (let ((part nil) (time 0))
    (loop for (chord next) on (om::get-chords self)
          for (onset next-onset) on (om::lonset self)
          for durs in (om::ldur self)
          do (let* ((room (if next (- next-onset onset) nil))
                    (dur (reduce 'min durs))
                    (dur (if (and room (>= dur (1- room))) room dur)))
               (when (> onset time)
                 (if (or part (> (- onset time) 1))
                     (push (make-note (- time onset)) part)))
               (when (plusp dur)
                 (push (chord->note dur chord) part))
               (setf time (+ onset dur))))
    (nreverse part)))

(defmethod get-parts ((self om::chord-seq)) (list (chord-seq->part self)))

(defmethod get-parts ((self om::voice))
  (list (chord-seq->part (om::objfromobjs self (make-instance 'om::chord-seq)))))

(defmethod get-parts ((self om::superposition))
  (loop for voice in (om::inside self) append (get-parts voice)))

(defmethod get-parts ((self list))
  "a list of durations, a list of lists of durations, or a list of objects"
  (cond ((null self) nil)
        ((numberp (first self))
         (list (loop for dur in self
                     unless (zerop dur)
                     collect (make-note (rational dur) 6000 100
                                        (and (plusp dur) (om::mki 'om::chord))))))
        (t (loop for item in self append (get-parts item)))))

(defmethod get-parts ((self t))
  (om::om-beep-msg (format nil "Kant does not apply to ~A" (type-of self)))
  (om::om-abort))

;;;-----------------------------
;;; parts -> OM objects
;;;-----------------------------

(defun note-chord-copy (note)
  (if (note-chord note)
      (om::clone (note-chord note))
    (make-instance 'om::chord
                   :lmidic (list (note-pitch note)) :lvel (list (note-velocity note)))))

(defun part->chord-seq (part)
  (let ((notes (loop for note in part
                     for onset in (part-onsets part)
                     unless (rest-p note)
                     collect (list onset note))))
    (make-instance 'om::chord-seq
                   :lmidic (mapcar #'(lambda (n) (om::lmidic (note-chord-copy (second n)))) notes)
                   :lvel (mapcar #'(lambda (n) (om::lvel (note-chord-copy (second n)))) notes)
                   :lchan (mapcar #'(lambda (n) (om::lchan (note-chord-copy (second n)))) notes)
                   :lonset (mapcar #'(lambda (n) (round (first n))) notes)
                   :ldur (mapcar #'(lambda (n)
                                     (list (- (round (+ (first n) (note-dur (second n))))
                                              (round (first n)))))
                                 notes))))

(defun parts->object (parts)
  (if (rest parts)
      (make-instance 'om::multi-seq :chord-seqs (mapcar 'part->chord-seq parts))
    (part->chord-seq (first parts))))

;;;-----------------------------
;;; quantification
;;;-----------------------------

(defun relative-max (max/ measures)
  "Max-R: MAX/ is the maximum subdivision of a quarter note, whatever the
denominator of the measure is. -> one value for each measure"
  (labels ((adapt (value divisor)
             (if (listp value)
                 (mapcar #'(lambda (v) (adapt v divisor)) value)
               (max 2 (floor value divisor)))))
    (loop for (nil denominator) in measures
          for i from 0
          collect (let ((value (adapt (if (consp max/) (nth-or-last i max/) max/)
                                      (/ denominator 4))))
                    (if (listp value) value (list value))))))

(defun quantify-durations (durs tempi measures max/ forbid precis)
  ;; OMG-QUANTIFY keeps the grace notes, as PatchWork did. It is not available in
  ;; the first versions of OM 8.
  (let ((quantifier (find-symbol "OMG-QUANTIFY" :om)))
    (if (and quantifier (fboundp quantifier))
        (funcall quantifier durs tempi measures max/ forbid 0 precis)
      (om::omquantify durs tempi measures max/ forbid 0 precis))))

(defun voice-tempo (tempi)
  "Writes a tempo only where it changes."
  (om::format-omtempo 1/4 (loop for (previous tempo) on (cons nil tempi)
                                for i from 0 below (length tempi)
                                collect (if (eql previous tempo) nil tempo))))

(defun part->voice (part measures tempi max/ forbid precis)
  (let ((part (remove 0 part :key 'note-dur :test '=)))
    (make-instance 'om::voice
                   :tree (if (every 'rest-p part)
                             (list '? (loop for (n d) in measures collect (list (list n d) (list (- n)))))
                           (quantify-durations (mapcar #'(lambda (n) (float (note-dur n) 1.0d0)) part)
                                               tempi measures max/ forbid precis))
                   :chords (loop for note in part
                                 unless (rest-p note) collect (note-chord-copy note))
                   :tempo (voice-tempo tempi))))

(defun quantify-archis (archis &key (max/ 8) forbid (precis 0.2) relative-max)
  "-> a voice, or a poly when there are several parts"
  (multiple-value-bind (parts measures tempi) (join-archis archis)
    (when parts
      (let* ((max/ (if relative-max (relative-max max/ measures) max/))
             (voices (mapcar #'(lambda (part)
                                 (part->voice part measures tempi max/ forbid precis))
                             parts)))
        (if (rest voices)
            (make-instance 'om::poly :voices voices)
          (first voices))))))

;;;-----------------------------
;;; alignment of the attacks between voices
;;;-----------------------------

(defun align-onsets (parts delta &optional archi-markers)
  "The notes of the different voices which are less than DELTA apart are placed on
their mean position. The boundaries of the archi-measures do not move."
  (let* ((parts (pad-parts parts))
         (total (parts-length parts))
         (fixed (append (list 0 total) (snap-markers archi-markers parts)))
         (moves (loop for cluster in (onset-clusters (mk-event-list parts) delta)
                      for first = (onset (first cluster))
                      for last = (onset (first (last cluster)))
                      when (and (/= first last)
                                (notany #'(lambda (time) (<= first time last)) fixed))
                      collect (list first last
                                    (/ (reduce '+ cluster :key 'onset) (length cluster))))))
    (mapcar
     #'(lambda (part)
         (let ((kept nil) (last-move nil))
           (loop for note in part
                 for onset in (part-onsets part) do
                 (let ((move (find-if #'(lambda (m) (<= (first m) onset (second m))) moves)))
                   (cond ((null move) (push (list onset note) kept))
                         ;; only one note of each voice is kept in a group
                         ((not (eq move last-move)) (push (list (third move) note) kept)))
                   (setf last-move move)))
           (setf kept (nreverse kept))
           (loop for ((onset note) next) on kept
                 collect (with-length note (- (if next (first next) total) onset)))))
     parts)))
