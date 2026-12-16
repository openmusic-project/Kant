;;;;=========================================================
;;;;  Kant - OpenMusic boxes
;;;;=========================================================

(in-package "KANT")

(defun om-list (object)
  (if (listp object) object (list object)))

;;;-----------------------------
;;; input
;;;-----------------------------

(om::defmethod! kant-seq ((durs list) &optional pitches velocities)
  :icon 252
  :initvals '((1000 500 -500 1000) nil nil)
  :indoc '("durations, or list of lists of durations (ms)" "pitches (midicents)" "velocities")
  :doc "Builds a chord-seq (or a multi-seq, with a list of lists) from durations, pitches and velocities: the three inputs of the PatchWork module.

<durs> are in milliseconds; a negative duration is a rest.
<pitches> and <velocities> have one value for each note (rests excluded); the missing values are 6000 and 100. A pitch can be a list (chord)."
  (let ((voices (if (listp (first durs)) durs (list durs)))
        (pitches (if (listp (first durs)) pitches (list pitches)))
        (velocities (if (listp (first durs)) velocities (list velocities))))
    (parts->object
     (loop for voice in voices
           for i from 0
           collect (let ((pits (nth i pitches)) (vels (nth i velocities)))
                     (loop for dur in voice
                           unless (zerop dur)
                           collect (if (minusp dur)
                                       (make-note (rational dur))
                                     (let* ((pitch (om-list (or (pop pits) 6000)))
                                            (vel (om-list (or (pop vels) 100)))
                                            (chord (make-instance 'om::chord :lmidic pitch :lvel vel)))
                                       (chord->note (rational dur) chord)))))))))

;;;-----------------------------
;;; segmentation
;;;-----------------------------

(om::defmethod! kant-peaks-max ((self t) &optional (smooth 1) (thresh 10) archi)
  :icon 252
  :initvals '(nil 1 10 nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "number of iterations" "minimum duration (ms)" "archi-measure markers (ms)")
  :doc "Markers (ms) on the events which are longer than their neighbours.

<smooth> is the number of iterations: with 2, the peaks of the list of peaks are kept, etc.
<thresh> is the minimum duration of a peak.
<archi> the archi-measures are treated separately."
  (run-method nil 'compute-peakmax (get-parts self) archi (list smooth thresh)))

(om::defmethod! kant-peaks-min ((self t) &optional (smooth 1) archi)
  :icon 252
  :initvals '(nil 1 nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "number of iterations" "archi-measure markers (ms)")
  :doc "Markers (ms) on the events where the density (short durations) is the highest.

<smooth> is the number of iterations: with 2, the peaks of the list of peaks are kept, etc.
<archi> the archi-measures are treated separately."
  (run-method nil 'compute-peakmin (get-parts self) archi (list smooth)))

(om::defmethod! kant-chords ((self t) &optional (delta 10) archi)
  :icon 252
  :initvals '(nil 10 nil)
  :indoc '("a multi-seq, poly, or lists of durations" "tolerance (ms)" "archi-measure markers (ms)")
  :doc "Markers (ms) where several notes are attacked in less than <delta> ms.
Chords inside one voice do not count: it is useful with several voices."
  (run-method nil 'compute-chords (get-parts self) archi (list delta)))

(om::defmethod! kant-rests ((self t) &optional (dur 10) archi)
  :icon 252
  :initvals '(nil 10 nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "minimum duration (ms)" "archi-measure markers (ms)")
  :doc "Markers (ms) on the rests which last at least <dur> ms."
  (run-method nil 'compute-silences (get-parts self) archi (list dur)))

(om::defmethod! kant-standard ((self t) &optional dur pitch velocity archi)
  :icon 252
  :initvals '(nil nil nil nil nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "duration (ms)" "pitch (midicents)" "velocity" "archi-measure markers (ms)")
  :doc "Markers (ms) on the events which have the given duration, pitch and velocity.

Each condition is either a number, a list (min max), or nil (no condition). For a chord, the highest pitch and velocity are considered."
  (run-method nil 'compute-standard (get-parts self) archi (list dur pitch velocity)))

(om::defmethod! kant-patterns ((self t) (pattern list)
                               &optional (min-notes 0) (max-notes 10) (error-% 0) (error-ms 0) archi)
  :icon 252
  :numouts 2
  :initvals '(nil (> <) 0 10 0 0 nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "pattern" "minimum number of notes" "maximum number of notes"
           "tolerance for equality (%)" "tolerance for equality (ms)" "archi-measure markers (ms)")
  :doc "Finds a pattern of durations, pitches or velocities.
First output: markers (ms) at the beginnings and ends of the patterns. Second output: the list of (begin end).

Each symbol compares an event with the previous one:
  >  <  =     longer, shorter, equal duration
  >p <p =p    higher, lower, equal pitch
  >v <v =v    louder, softer, equal velocity
  ?           anything
They can be combined:
  (> < =)     sequence
  (< *)       repeated 0 or more times
  (< +)       repeated 1 or more times
  (> >p or)   one or the other
  (> >p and)  both

Two durations (or velocities) whose difference is below <error-%> or <error-ms> match any symbol."
  (let ((spans (loop for (begin nil parts) in (let ((parts (pad-parts (get-parts self))))
                                                (split-parts parts (snap-markers archi parts)))
                     append (loop for (t1 t2)
                                  in (pattern-spans (mk-event-list parts) pattern
                                                    :min-notes min-notes :max-notes max-notes
                                                    :error-% error-% :error-ms error-ms)
                                  collect (list (+ begin t1) (+ begin t2))))))
    (values (sort-times (apply 'append spans)) spans)))

(om::defmethod! kant-method ((self t) (name string) &optional parameters archi)
  :icon 252
  :initvals '(nil "peaks max" nil nil)
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "name of the method" "values of its parameters" "archi-measure markers (ms)")
  :doc "Markers (ms) given by any segmentation method, by name: the ones of the library or the ones which you add with my-new-method-seg and my-new-method-arch (see the file sources/users-kant.lisp).
Without <parameters> the default values are used."
  (let ((method (find-kant-method name)))
    (if method
        (run-method nil (second method) (get-parts self) archi
                    (or parameters (mapcar 'second (fourth method))))
      (om::om-beep-msg (format nil "Kant: no method ~S. Methods: ~{~S~^, ~}" name
                               (mapcar 'first (append *list-method-seg* *list-method-arch*)))))))

;;;-----------------------------
;;; tempo and measures
;;;-----------------------------

(om::defmethod! kant-tempi ((self t) (archi list) (markers list)
                            &optional (times 1) (unit 4) (minsd 300) tol1 tol2)
  :icon 252
  :initvals '(nil nil nil 1 4 300 nil nil)
  :menuins '((4 (("_/4" 4) ("_/8" 8))))
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "archi-measure markers (ms)" "measure markers (ms)"
           "subdivision of the beat" "measures in quarters or eighths" "minimum duration of a measure (ms)"
           "tolerance on durations (0.01-0.3)" "tolerance on beats (0.04-0.3)")
  :doc "For each archi-measure, the list of the possible tempi with their tolerances: (tempo tol1 tol2), from the most precise to the most tolerant.
Choose among them for the <tempo> input of kant-quantify and kant-measures. See kant-quantify for the other inputs."
  (mapcar #'(lambda (a)
              (mapcar #'(lambda (c)
                          (list (first c)
                                (/ (round (second c) 0.01) 100.0)
                                (/ (round (third c) 0.01) 100.0)))
                      (archi-candidates a)))
          (mk-archis (get-parts self) archi markers
                     :times times :unit unit :minsd minsd :tol1 tol1 :tol2 tol2)))

(om::defmethod! kant-measures ((self t) (archi list) (markers list)
                               &optional tempo (times 1) (unit 4) (minsd 300) tol1 tol2)
  :icon 252
  :numouts 3
  :initvals '(nil nil nil nil 1 4 300 nil nil)
  :menuins '((5 (("_/4" 4) ("_/8" 8))))
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "archi-measure markers (ms)" "measure markers (ms)"
           "tempo, or one tempo for each archi-measure" "subdivision of the beat" "measures in quarters or eighths"
           "minimum duration of a measure (ms)" "tolerance on durations (0.01-0.3)" "tolerance on beats (0.04-0.3)")
  :doc "Like kant-quantify, without the final quantification. Outputs:
 1. the durations, aligned on the measures (a list, or a list for each voice)
 2. the measures
 3. the tempi (one for each measure)
They can be used in omquantify."
  (multiple-value-bind (parts measures tempi)
      (join-archis (mk-archis (get-parts self) archi markers
                              :tempo tempo :times times :unit unit :minsd minsd
                              :tol1 tol1 :tol2 tol2))
    (let ((durs (mapcar #'(lambda (part)
                            (mapcar #'(lambda (n) (float (note-dur n))) part))
                        parts)))
      (values (if (rest durs) durs (first durs)) measures tempi))))

(om::defmethod! kant-quantify ((self t) (archi list) (markers list)
                               &optional tempo (max/ 8) forbid (precis 0.2) (max-mode 1)
                               (times 1) (unit 4) (minsd 300) tol1 tol2)
  :icon 252
  :initvals '(nil nil nil nil 8 nil 0.2 1 1 4 300 nil nil)
  :menuins '((7 (("Max-T" 1) ("Max-R" 2))) (9 (("_/4" 4) ("_/8" 8))))
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "archi-measure markers (ms)" "measure markers (ms)"
           "tempo, or one tempo for each archi-measure"
           "maximum subdivision" "forbidden subdivisions" "precision (0.0-1.0)" "maximum: total or relative"
           "subdivision of the beat" "measures in quarters or eighths" "minimum duration of a measure (ms)"
           "tolerance on durations (0.01-0.3)" "tolerance on beats (0.04-0.3)")
  :doc "Quantification with the KANT method: the sequence is cut into archi-measures (one tempo each), and the archi-measures into measures; the tempo and the time signatures are deduced from the positions of the markers.
Returns a voice, or a poly when <self> has several voices.

<archi>    positions (ms) where a new archi-measure begins. Nil: there is only one.
<markers>  positions (ms) of the bar lines. They can come from kant-peaks-max, kant-rests, kant-patterns etc.; append the lists to combine several methods.
           All the markers are moved to the nearest event.
<tempo>    several tempi are generally possible (see kant-tempi). Nil takes the most precise one. With a number, the one which is the nearest to this value is taken, even if it is less precise; if the difference is 5 or less, this very value is used.
           A list gives one value for each archi-measure.
<max/> <forbid> <precis>  as in omquantify; lists with one item for each measure are accepted.
<max-mode> Max-T: max/ applies to the beat. Max-R: it is relative to the quarter note.
<times>    the beat which is found is divided by this number. Useful when no tempo is found between 40 and 300.
<unit>     _/8 allows measures in eighth notes.
<minsd>    the markers which would make a shorter measure are ignored.
<tol1> <tol2> tolerances for the search of the tempo. Nil: automatic."
  (quantify-archis (mk-archis (get-parts self) archi markers
                              :tempo tempo :times times :unit unit :minsd minsd
                              :tol1 tol1 :tol2 tol2)
                   :max/ max/ :forbid forbid :precis precis :relative-max (= max-mode 2)))

;;;-----------------------------
;;; tools
;;;-----------------------------

(om::defmethod! kant-align ((self t) &optional (delta 50) archi)
  :icon 252
  :initvals '(nil 50 nil)
  :indoc '("a multi-seq, poly, or lists of durations" "maximum distance (ms)" "archi-measure markers (ms)")
  :doc "Aligns the notes of the different voices which are attacked in less than <delta> ms: they are moved to their mean position. In each voice, only the first note of such a group is kept.
The boundaries of the archi-measures do not move. Returns a multi-seq."
  (parts->object (align-onsets (get-parts self) delta archi)))

(om::defmethod! kant-profile ((self t) &optional (parameter :duration))
  :icon 252
  :initvals '(nil :duration)
  :menuins '((1 (("Duration" :duration) ("Pitch" :pitch) ("Velocity" :velocity))))
  :indoc '("a chord-seq, multi-seq, voice, poly, or durations" "parameter")
  :doc "BPF of the durations, pitches or velocities of the events along the time (the bpf command of the PatchWork editor), to help the choice of the archi-measures."
  (let ((events (butlast (reduce-event-list (mk-event-list (get-parts self))))))
    (unless (eq parameter :duration) (setf events (remove-if 'silence events)))
    (make-instance 'om::bpf
                   :point-list (mapcar #'(lambda (ev)
                                           (om::om-make-point
                                            (round (onset ev))
                                            (round (ecase parameter
                                                     (:duration (dur ev))
                                                     (:pitch (pitch ev))
                                                     (:velocity (velocity ev))))))
                                       events))))
