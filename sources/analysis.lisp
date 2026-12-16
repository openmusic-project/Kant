;;;;=========================================================
;;;;  Kant - the editor
;;;;  after C-kant.lisp, kant-editor.lisp, kant-menu.lisp, marcas.lisp
;;;;  and kant.lisp, (c) 1994 IRCAM
;;;;=========================================================

;;; The PatchWork editor is replaced by an analysis for the "Segmentation" mode of
;;; the chord-seq and multi-seq editors:
;;;   the segments of the analysis are the archi-measures,
;;;   the markers of the measures are in the MARKS slot of the analysis.

(in-package "KANT")

;;; The classes are in analysis-classes.lisp

(defmethod om::compatible-analysis-p ((self om::kant-analysis) (object om::chord-seq)) t)
(defmethod om::compatible-analysis-p ((self om::kant-analysis) (object om::multi-seq)) t)
(defmethod om::compatible-analysis-p ((self om::kant-analysis) (object om::poly)) nil)
(defmethod om::compatible-analysis-p ((self om::kant-analysis) (object t)) nil)

(defmethod om::default-segment-class ((self om::kant-analysis)) 'om::kant-segment)
(defmethod om::analyse-segments-p ((self om::kant-analysis)) t)

(defun copy-params (data)
  (make-instance 'om::kant-segment-data
                 :kant-tempo (data-tempo data) :kant-times (data-times data) :kant-unit (data-unit data)
                 :kant-minsd (data-minsd data) :kant-tol1 (data-tol1 data) :kant-tol2 (data-tol2 data)
                 :kant-max/ (data-max/ data) :kant-max-mode (data-max-mode data)
                 :kant-forbid (data-forbid data) :kant-precis (data-precis data)))

(defun all-segments (analysis) (om::analysis-segments analysis))
(defun segment-time (segment) (om::mrk-time segment))

(defmethod om::analysis-init ((self om::kant-analysis) object)
  (unless (find 0 (all-segments self) :key 'segment-time :test '=)
    (setf (om::analysis-segments self)
          (cons (make-instance 'om::kant-segment :mrk-time 0) (all-segments self))))
  (call-next-method))

(defmethod om::analysis-init-segment ((self om::kant-analysis) (segment om::kant-segment))
  ;; a new archi-measure takes the parameters of the previous one
  (unless (om::segment-data segment)
    (let ((previous (om::previous-segment segment)))
      (setf (om::segment-data segment)
            (if (and previous (om::segment-data previous))
                (copy-params (om::segment-data previous))
              (make-instance 'om::kant-segment-data))))))

(defun outdate (analysis)
  (dolist (segment (all-segments analysis))
    (when (om::segment-data segment)
      (setf (data-updated (om::segment-data segment)) nil))))

(defmethod om::analysis-update ((self om::kant-analysis) object)
  (outdate self)
  (call-next-method))

(defmethod om::delete-from-analysis ((self om::kant-analysis) (segment om::kant-segment))
  ;; the sequence always begins with an archi-measure
  (unless (zerop (segment-time segment))
    (outdate self)
    (call-next-method)))

(defmethod om::reset-object-analysis ((self om::kant-analysis))
  (setf (analysis-marks self) nil
        (selected-marks self) nil
        (om::selected-segments self) nil)
  (call-next-method))

;;;-----------------------------
;;; markers
;;;-----------------------------

;;; The markers which are added by hand, or chosen with + and *. When there are some,
;;; they are the only ones which are used; if not, all the markers are used.
(defparameter *user-symbol* ".")

(defun get-marks (analysis symbol)
  (rest (assoc symbol (analysis-marks analysis) :test 'string=)))

(defun set-marks (analysis symbol times)
  (setf (analysis-marks analysis)
        (append (remove symbol (analysis-marks analysis) :key 'first :test 'string=)
                (when times (list (cons symbol (sort-times times))))))
  (setf (selected-marks analysis) nil)
  (outdate analysis))

(defun active-marks (analysis)
  (or (get-marks analysis *user-symbol*)
      (sort-times (apply 'append (mapcar 'rest (analysis-marks analysis))))))

(defun archi-times (analysis) (mapcar 'segment-time (all-segments analysis)))

(defun analysis-parts (analysis) (pad-parts (get-parts (om::analysis-object analysis))))

(defun add-archi (analysis time)
  (unless (find time (archi-times analysis) :test '=)
    (outdate analysis)
    (om::add-in-analysis analysis (make-instance 'om::kant-segment :mrk-time time))))

(defun add-user-mark (analysis time)
  "The first marker which is added by hand does not discard the other ones."
  (set-marks analysis *user-symbol* (cons time (active-marks analysis))))

(defun delete-selected-marks (analysis)
  (let ((selection (selected-marks analysis)))
    (dolist (symbol (remove-duplicates (mapcar 'first selection) :test 'string=))
      (set-marks analysis symbol
                 (set-difference (get-marks analysis symbol)
                                 (loop for (s time) in selection
                                       when (string= s symbol) collect time)
                                 :test '=)))))

(defun shift-selected-marks (analysis step)
  "Moves the selected markers to the next (1) or previous (-1) event."
  (let* ((onsets (butlast (event-onsets (analysis-parts analysis))))
         (selection (selected-marks analysis))
         (moved (loop for (symbol time) in selection
                      collect (let ((pos (position (nearest time onsets) onsets :test '=)))
                                (list symbol
                                      (nth (max 0 (min (1- (length onsets)) (+ pos step))) onsets))))))
    (loop for (symbol . times) in (copy-list (analysis-marks analysis))
          when (find symbol selection :key 'first :test 'string=)
          do (set-marks analysis symbol
                        (append (remove-if #'(lambda (time) (find (list symbol time) selection :test 'equalp)) times)
                                (loop for (s time) in moved when (string= s symbol) collect time))))
    (setf (selected-marks analysis) (remove-duplicates moved :test 'equalp))))

(defun combine-selected-marks (analysis operation)
  "UNION or INTERSECTION of the selected markers with the ones added by hand."
  (let ((times (remove-duplicates (mapcar 'second (selected-marks analysis)) :test '=)))
    (set-marks analysis *user-symbol*
               (funcall operation (get-marks analysis *user-symbol*) times :test '=))))

(defun apply-method (analysis method level parameters)
  "LEVEL is :arch or :seg. For the measures, only the selected archi-measures are
modified when there is a selection."
  (destructuring-bind (name function symbol &rest ignore) method
    (declare (ignore name ignore))
    (let ((parts (analysis-parts analysis)))
      (if (eq level :arch)
          (dolist (time (run-method analysis function parts nil parameters))
            (add-archi analysis time))
        (let ((times (run-method analysis function parts (archi-times analysis) parameters))
              (segments (om::selected-segments analysis)))
          (flet ((in-selection (time)
                   (or (null segments)
                       (some #'(lambda (s) (and (<= (om::segment-begin s) time)
                                                (< time (om::segment-end s))))
                             segments))))
            (set-marks analysis symbol
                       (append (remove-if #'in-selection (get-marks analysis symbol))
                               (remove-if-not #'in-selection times)))))))))

;;;-----------------------------
;;; analysis
;;;-----------------------------

(defun analysis-pieces (analysis)
  "-> list of (segment begin end parts)"
  (let* ((parts (analysis-parts analysis))
         (onsets (event-onsets parts))
         (segments (all-segments analysis)))
    (loop for (begin end sub-parts) in (split-parts parts (snap-markers (archi-times analysis) parts))
          collect (list (or (find begin segments
                                  :key #'(lambda (s) (nearest (segment-time s) onsets)) :test '=)
                            (first segments))
                        begin end sub-parts))))

(defun piece-archi (analysis piece &optional choice)
  (destructuring-bind (segment begin end parts) piece
    (let ((data (om::segment-data segment)))
      (mk-archi begin end parts (snap-markers (active-marks analysis) (analysis-parts analysis))
                :tempo (or choice (data-tempo data))
                :times (data-times data) :unit (data-unit data) :minsd (data-minsd data)
                :tol1 (data-tol1 data) :tol2 (data-tol2 data)))))

(defmethod om::analyse-one-segment ((self om::kant-analysis) (segment om::kant-segment) object)
  (declare (ignore object))
  (let ((piece (find segment (analysis-pieces self) :key 'first))
        (data (om::segment-data segment)))
    (when piece
      (let ((archi (piece-archi self piece)))
        (setf (data-found-tempo data) (archi-tempo archi)
              (data-measures data) (archi-measures archi)
              (data-bounds data) (mapcar 'round (archi-bounds archi))
              (data-beats data) (mapcar 'round (archi-beats archi))
              (data-updated data) t)))))

(defun per-measure (data archi)
  "-> max/, forbid, precis: one value for each measure"
  (let ((n (length (archi-measures archi)))
        (max/ (data-max/ data)) (forbid (data-forbid data)) (precis (data-precis data)))
    (values (if (= (data-max-mode data) 2)
                (relative-max max/ (archi-measures archi))
              (loop for i from 0 below n collect (om-list (nth-or-last i max/))))
            ;; nil would mean "like the last measure" for omquantify
            (loop for i from 0 below n
                  collect (or (if (consp (first forbid)) (nth-or-last i forbid) forbid)
                              (list 99999)))
            (loop for i from 0 below n collect (om-list (nth-or-last i precis))))))

(defun analysis-voice (analysis)
  (let ((archis nil) (max/ nil) (forbid nil) (precis nil))
    (dolist (piece (analysis-pieces analysis))
      (let ((archi (piece-archi analysis piece)))
        (multiple-value-bind (m f p) (per-measure (om::segment-data (first piece)) archi)
          (push archi archis) (push m max/) (push f forbid) (push p precis))))
    (flet ((join (lists) (apply 'append (reverse lists))))
      (quantify-archis (reverse archis) :max/ (join max/) :forbid (join forbid) :precis (join precis)))))

;;;-----------------------------
;;; drawing
;;;-----------------------------

(defparameter *marks-top* 12 "position of the first line of markers")
(defparameter *marks-step* 14)

(defun mark-y (view row)
  (+ (om::om-v-scroll-position view) *marks-top* (* row *marks-step*)))

(defun draw-mark (symbol x y)
  (if (string= symbol *user-symbol*)
      (om::om-fill-ellipse x y 4 4)
    (om::om-draw-string (- x 3) (+ y 4) symbol)))

(defmethod om::draw-analysis-segments ((self om::kant-analysis) (view om::scorepanel) &optional tmin tmax)
  (om::om-with-focused-view view
    (dolist (segment (all-segments self))
      (when (and (<= (om::segment-begin segment) tmax) (>= (om::segment-end segment) tmin))
        (om::draw-one-analysis-segment segment self view)))
    ;; one line for each method
    (om::om-with-font om::*om-default-font3b*
      (loop for (symbol . times) in (analysis-marks self)
            for row from 0 do
            (dolist (time times)
              (when (<= tmin time tmax)
                (om::om-with-fg-color nil (if (find (list symbol time) (selected-marks self) :test 'equalp)
                                               om::*om-red2-color* om::*om-black-color*)
                  (draw-mark symbol (om::time-to-pixels view time) (mark-y view row)))))))))

(defmethod om::draw-segment ((self om::kant-segment) view)
  (let ((x (om::time-to-pixels view (segment-time self)))
        (top (om::om-v-scroll-position view)))
    (om::om-with-fg-color nil om::*om-steel-blue-color*
      (om::om-with-line-size (if (om::selected self) 4 2)
        (om::om-draw-line x top x (+ top (om::h view)))))
    (when (om::selected self)
      (om::om-draw-hilite-rect x top (- (om::time-to-pixels view (om::segment-end self)) x) (om::h view)))))

(defmethod om::draw-segment-data ((self om::kant-analysis) (segment om::kant-segment) view)
  (let* ((data (om::segment-data segment))
         (bottom (+ (om::om-v-scroll-position view) (om::h view))))
    (when (and data (data-measures data))
      (om::om-with-fg-color nil (if (data-updated data) om::*om-red2-color* om::*om-gray-color*)
        (om::om-with-font om::*om-default-font1b*
          (om::om-draw-string (+ 4 (om::time-to-pixels view (segment-time segment))) (- bottom 34)
                              (format nil "~A = ~D" (if (= (data-unit data) 8) "1/4 (_/8)" "1/4")
                                      (round (data-found-tempo data))))
          (loop for time in (data-bounds data)
                for (beats unit) in (data-measures data)
                do (let ((x (om::time-to-pixels view time)))
                     (om::om-with-line-size 1
                       (om::om-draw-line x (- bottom 110) x (- bottom 10)))
                     (om::om-draw-string (+ x 4) (- bottom 20) (format nil "~D/~D" beats unit)))))
        (om::om-with-line-size 1
          (dolist (time (data-beats data))
            (let ((x (om::time-to-pixels view time)))
              (om::om-draw-line x (- bottom 16) x (- bottom 10)))))))))

(defmethod om::segment-data-tostring ((self om::kant-analysis) segment)
  (let ((data (om::segment-data segment)))
    (if (and data (data-measures data))
        (format nil "~D ~A" (round (data-found-tempo data)) (data-measures data))
      "")))

;;;-----------------------------
;;; dialogs
;;;-----------------------------

(defun read-value (string)
  "NIL when nothing is written."
  (let ((*read-eval* nil) (*package* (find-package "KANT")))
    (values (read-from-string string nil nil))))

(defun ask-values (title fields)
  "FIELDS: list of (label value). -> the values, or :cancel"
  (let* ((height (+ 100 (* 32 (length fields))))
         (win (om::om-make-window 'om::om-dialog :position :centered :window-title title
                                  :size (om::om-make-point 380 height)))
         (texts nil) (y 16))
    (loop for (label value) in fields do
          (om::om-add-subviews
           win (om::om-make-dialog-item 'om::om-static-text (om::om-make-point 20 y) (om::om-make-point 220 22)
                                        (string-downcase (format nil "~A" label))
                                        :font om::*om-default-font1*))
          (push (om::om-make-dialog-item 'om::om-editable-text (om::om-make-point 245 y) (om::om-make-point 100 14)
                                         (if value (let ((*package* (find-package "KANT")))
                                                     (string-downcase (format nil "~S" value)))
                                           "")
                                         :font om::*om-default-font1*)
                texts)
          (om::om-add-subviews win (first texts))
          (incf y 32))
    (setf texts (reverse texts))
    (om::om-add-subviews
     win
     (om::om-make-dialog-item 'om::om-button (om::om-make-point 160 (+ y 20)) (om::om-make-point 80 20) "Cancel"
                              :di-action #'(lambda (item) (declare (ignore item))
                                             (om::om-return-from-modal-dialog win :cancel)))
     (om::om-make-dialog-item 'om::om-button (om::om-make-point 260 (+ y 20)) (om::om-make-point 80 20) "OK"
                              :default-button t
                              :di-action #'(lambda (item) (declare (ignore item))
                                             (let ((values (ignore-errors
                                                             (list (mapcar #'(lambda (text)
                                                                               (read-value (om::om-dialog-item-text text)))
                                                                           texts)))))
                                               (if values
                                                   (om::om-return-from-modal-dialog win (first values))
                                                 (om::om-beep))))))
    ;; nil is returned when the window is closed
    (or (om::om-modal-dialog win) :cancel)))

(defun ask-choice (title prompt choices)
  "CHOICES: list of (label value). -> a value, or nil"
  (let* ((win (om::om-make-window 'om::om-dialog :position :centered :window-title title
                                  :size (om::om-make-point 320 330)))
         (list (om::om-make-dialog-item 'om::om-single-item-list (om::om-make-point 20 46) (om::om-make-point 280 210)
                                        "" :range (mapcar 'first choices) :scrollbars t)))
    (om::om-add-subviews
     win
     (om::om-make-dialog-item 'om::om-static-text (om::om-make-point 20 14) (om::om-make-point 280 24)
                              prompt :font om::*om-default-font1*)
     list
     (om::om-make-dialog-item 'om::om-button (om::om-make-point 110 280) (om::om-make-point 80 20) "Cancel"
                              :di-action #'(lambda (item) (declare (ignore item))
                                             (om::om-return-from-modal-dialog win nil)))
     (om::om-make-dialog-item 'om::om-button (om::om-make-point 210 280) (om::om-make-point 80 20) "OK"
                              :default-button t
                              :di-action #'(lambda (item) (declare (ignore item))
                                             (om::om-return-from-modal-dialog
                                              win (second (assoc (om::om-get-selected-item list) choices
                                                                 :test 'equal))))))
    (om::om-modal-dialog win)))

(defparameter *data-fields*
  '(("tempo (nil: the most precise)" data-tempo)
    ("beat divided by" data-times)
    ("measures in: 4 or 8" data-unit)
    ("minimum measure (ms)" data-minsd)
    ("tolerance on durations (0.01-0.3)" data-tol1)
    ("tolerance on beats (0.04-0.3)" data-tol2)
    ("max/" data-max/)
    ("max/ 1: total, 2: relative" data-max-mode)
    ("forbid" data-forbid)
    ("precision (0.0-1.0)" data-precis)))

(defun valid-data-p (values)
  (destructuring-bind (tempo times unit minsd tol1 tol2 max/ max-mode forbid precis) values
    (and (or (null tempo) (and (realp tempo) (plusp tempo)))
         (realp times) (plusp times) (member unit '(4 8)) (realp minsd)
         (or (null tol1) (and (realp tol1) (< 0 tol1 1))) (or (null tol2) (and (realp tol2) (< 0 tol2 1)))
         max/ (or (realp max/) (and (listp max/) (every 'realp max/)))
         (member max-mode '(1 2)) (listp forbid)
         precis (or (realp precis) (and (listp precis) (every 'realp precis))))))

(defun ask-data (segments)
  "Parameters of one or several archi-measures -> t if they were changed"
  (when segments
    (let ((values (ask-values "KANT parameters"
                              (loop for (label reader) in *data-fields*
                                    collect (list label (funcall reader (om::segment-data (first segments))))))))
      (cond ((eq values :cancel) nil)
            ((not (valid-data-p values))
             (om::om-beep-msg "Kant: invalid parameters") nil)
            (t (dolist (segment segments)
                 (let ((data (om::segment-data segment)))
                   (loop for (nil writer) in *data-fields*
                         for value in values
                         do (funcall (fdefinition (list 'setf writer)) value data))
                   (setf (data-updated data) nil)))
               t)))))

(defun ask-tempo (analysis segment)
  "The list of the possible tempi. The one which is chosen becomes the tempo of the archi-measure."
  (let ((piece (find segment (analysis-pieces analysis) :key 'first))
        (candidates nil))
    (when piece
      (piece-archi analysis piece #'(lambda (found) (setf candidates found) nil))
      (if (null candidates)
          (om::om-message-dialog (format nil "No tempo between ~D and ~D. Change the parameters or the markers."
                                         *min-kant-tempo* *max-kant-tempo*))
        (let ((tempo (ask-choice "KANT tempi" "tempo   (tolerances: durations, beats)"
                                 (loop for (tempo tol1 tol2) in candidates
                                       collect (list (format nil "~D   (~,2F  ~,2F)" tempo tol1 tol2) tempo)))))
          (when tempo
            (setf (data-tempo (om::segment-data segment)) tempo)
            (om::analyse-one-segment analysis segment (om::analysis-object analysis))))))))

;;;-----------------------------
;;; actions in the editor
;;;-----------------------------

(defun current-analysis (panel)
  (let ((analysis (first (om::list! (om::analysis (om::object (om::editor panel)))))))
    (when (typep analysis 'om::kant-analysis) analysis)))

(defun refresh (panel)
  (om::update-panel panel)
  (om::om-invalidate-view (om::title-bar (om::editor panel))))

(defun selected-or-all (analysis)
  (or (om::selected-segments analysis) (all-segments analysis)))

(defun analyse-segments (analysis segments)
  (dolist (segment segments)
    (om::analyse-one-segment analysis segment (om::analysis-object analysis))))

(defun ask-method (panel analysis method level)
  (let* ((parameters (fourth method))
         (values (if parameters (ask-values (first method) parameters) nil)))
    (unless (eq values :cancel)
      (apply-method analysis method level values)
      (refresh panel))))

(defun align-object (panel analysis)
  "Aligns the attacks of the different voices (see the box kant-align)."
  (let ((object (om::analysis-object analysis)))
    (if (not (typep object 'om::multi-seq))
        (om::om-beep-msg "Kant: this command aligns the voices of a multi-seq")
      (let ((delta (ask-values "Align chords" '(("maximum distance (ms)" 50)))))
        (when (and (listp delta) (realp (first delta)))
          (let ((new (parts->object (align-onsets (get-parts object) (first delta) (archi-times analysis)))))
            (loop for voice in (om::inside object)
                  for new-voice in (om::inside new)
                  do (setf (om::lmidic voice) (om::lmidic new-voice)
                           (om::lvel voice) (om::lvel new-voice)
                           (om::lchan voice) (om::lchan new-voice)
                           (om::ldur voice) (om::ldur new-voice)
                           (om::lonset voice) (om::lonset new-voice)))
            (om::analysis-update analysis object)
            (om::report-modifications (om::editor panel))
            (om::update-panel panel t)))))))

(defparameter *kant-help*
  '((#+macosx "cmd+clic" #-macosx "ctrl+clic" "Add Archi-measure Marker")
    (#+macosx "cmd+shift+clic" #-macosx "ctrl+shift+clic" "Add Measure Marker")
    (("clic") "Select Archi-measure or Marker")
    (("shift" "clic") "Extend Selection of Markers")
    (("clic" "clic") "Parameters / Whole Line")
    ("del" "Delete Selection")
    ("lr" "Move Selected Markers")
    (("+") "Add Selected Markers to the Chosen Ones")
    (("*") "Intersection with the Chosen Markers")
    (("a") "Tempo and Measures (Selection or All)")
    (("A") "Tempo and Measures (All)")
    (("t") "Choose Tempo")
    (("i") "Parameters")
    (("=") "Align Voices")
    (("n") "Change Name")
    (("d") "Delete Analysis")
    ("space" "Play/Stop")))

(defun handle-key (panel analysis char)
  "-> nil when the key is not for this analysis"
  (flet ((marks (function &rest args)
           (if (selected-marks analysis)
               (apply function analysis args)
             (om::om-beep))))
    (case char
      (:om-key-delete (if (selected-marks analysis)
                          (delete-selected-marks analysis)
                        (om::delete-selected-segments analysis)))
      (:om-key-left (marks 'shift-selected-marks -1))
      (:om-key-right (marks 'shift-selected-marks 1))
      (#\+ (marks 'combine-selected-marks 'union))
      (#\* (marks 'combine-selected-marks 'intersection))
      (#\a (analyse-segments analysis (selected-or-all analysis)))
      (#\A (analyse-segments analysis (all-segments analysis)))
      (#\t (ask-tempo analysis (first (selected-or-all analysis))))
      (#\i (ask-data (selected-or-all analysis)))
      (#\= (align-object panel analysis))
      (#\h (om::show-help-window "Commands for the KANT Analysis" (list *kant-help*) 400))
      ((:om-key-tab :om-key-esc #\n #\d #\Space) (return-from handle-key nil))
      (otherwise (om::om-beep)))
    (refresh panel)
    t))

;;; :around methods: nothing of OM is redefined, and the other analyses are not affected

(defmethod om::analysis-handle-key-event :around ((self om::chordseqpanel) char)
  (let ((analysis (current-analysis self)))
    (when (and analysis (eq char :om-key-esc))
      (setf (selected-marks analysis) nil))
    (or (and analysis (handle-key self analysis char))
        (call-next-method))))

(defmethod om::handle-add-kant-click :around ((self om::chordseqpanel))
  (unless (current-analysis self) (call-next-method)))

(defmethod om::handle-add-click-analysis :around ((self om::chordseqpanel) where)
  (let ((analysis (current-analysis self)))
    (if (null analysis)
        (call-next-method)
      (let* ((onsets (butlast (event-onsets (analysis-parts analysis))))
             (time (and onsets (nearest (om::pixels-to-time self (om::om-point-h where)) onsets))))
        (when time
          (if (om::om-shift-key-p)
              (add-user-mark analysis time)
            (add-archi analysis time))
          (refresh self))))))

(defmethod om::segment-clicked-p ((self om::kant-segment) panel pos)
  (let ((x (om::om-point-h pos)))
    (and (<= (om::time-to-pixels panel (om::segment-begin self)) x)
         (< x (om::time-to-pixels panel (om::segment-end self))))))

(defun clicked-mark (analysis panel pos)
  "-> (symbol time)"
  (let ((x (om::om-point-h pos)) (y (om::om-point-v pos)))
    (loop for (symbol . times) in (analysis-marks analysis)
          for row from 0
          when (<= (abs (- y (mark-y panel row))) (floor *marks-step* 2))
          do (let ((time (find-if #'(lambda (time) (<= (abs (- x (om::time-to-pixels panel time))) 5)) times)))
               (when time (return (list symbol time)))))))

(defmethod om::handle-segment-click ((self om::kant-analysis) segment panel pos)
  (let ((mark (clicked-mark self panel pos)))
    (cond ((null mark)
           (setf (selected-marks self) nil))
          (t
           (om::off-analysis-selection panel)
           (setf (selected-marks self)
                 (if (om::om-shift-key-p)
                     (if (find mark (selected-marks self) :test 'equalp)
                         (remove mark (selected-marks self) :test 'equalp)
                       (cons mark (selected-marks self)))
                   (list mark)))))))

(defmethod om::handle-segment-doubleclick ((self om::kant-analysis) (segment om::kant-segment) panel pos)
  (let ((mark (clicked-mark self panel pos)))
    (if mark
        (setf (selected-marks self)
              (mapcar #'(lambda (time) (list (first mark) time)) (get-marks self (first mark))))
      (ask-data (list segment)))
    (om::update-panel panel)))

;;;-----------------------------
;;; menu
;;;-----------------------------

(defmethod om::get-analysis-menu-items ((self om::kant-analysis) &optional editor)
  (if (null editor)
      t
    (let ((panel (om::panel editor)))
      (flet ((item (title function &optional (enabled t))
               (om::om-new-leafmenu title #'(lambda () (funcall function) (refresh panel)) nil enabled))
             (methods-menu (title methods level)
               (om::om-make-menu title
                                 (list (mapcar #'(lambda (method)
                                                   (om::om-new-leafmenu
                                                    (format nil "~A   ~A" (first method) (third method))
                                                    #'(lambda () (ask-method panel self method level))))
                                               methods)))))
        (list
         (list (methods-menu "Archi-measures" *list-method-arch* :arch)
               (methods-menu "Measures" *list-method-seg* :seg))
         (list (item "Tempo and Measures" #'(lambda () (analyse-segments self (selected-or-all self))))
               (item "Choose Tempo..." #'(lambda () (ask-tempo self (first (selected-or-all self)))))
               (item "Parameters..." #'(lambda () (ask-data (selected-or-all self)))))
         (list (item "Align Voices..." #'(lambda () (align-object panel self))
                     (typep (om::analysis-object self) 'om::multi-seq))
               (item "Delete Measure Markers" #'(lambda ()
                                                  (setf (analysis-marks self) nil
                                                        (selected-marks self) nil)
                                                  (outdate self)))))))))

;;;-----------------------------
;;; boxes
;;;-----------------------------

(defun find-kant (object &optional (n 0))
  (let ((found (remove-if-not #'(lambda (a) (typep a 'om::kant-analysis))
                              (om::list! (om::analysis object)))))
    (or (nth n found)
        (progn (om::om-beep-msg "Kant: there is no KANT analysis in this object") nil))))

(om::defmethod! set-kant ((self t) &optional archi markers tempo (max/ 8) forbid (precis 0.2)
                          (max-mode 1) (times 1) (unit 4) (minsd 300) tol1 tol2)
  :icon 252
  :initvals '(nil nil nil nil 8 nil 0.2 1 1 4 300 nil nil)
  :menuins '((7 (("Max-T" 1) ("Max-R" 2))) (9 (("_/4" 4) ("_/8" 8))))
  :indoc '("a chord-seq or a multi-seq" "archi-measure markers (ms)" "measure markers (ms)"
           "tempo, or one tempo for each archi-measure"
           "maximum subdivision" "forbidden subdivisions" "precision (0.0-1.0)" "maximum: total or relative"
           "subdivision of the beat" "measures in quarters or eighths" "minimum duration of a measure (ms)"
           "tolerance on durations (0.01-0.3)" "tolerance on beats (0.04-0.3)")
  :doc "Returns a copy of <self> with a KANT analysis made of these markers and parameters.
Connect it to a chord-seq (or multi-seq) box, open the editor and choose the mode Segmentation to see it and to edit it; then use kant-voice.
The inputs are the ones of kant-quantify. They are all optional."
  (let* ((object (if (or (typep self 'om::poly)
                         (not (typep self '(or om::chord-seq om::multi-seq))))
                     (parts->object (get-parts self))
                   (om::clone self)))
         (analysis (make-instance 'om::kant-analysis))
         (parts (pad-parts (get-parts object))))
    (om::set-object-analysis object (list analysis))
    (dolist (time (snap-markers archi parts))
      (when (< 0 time (parts-length parts)) (add-archi analysis time)))
    (when markers (set-marks analysis *user-symbol* (snap-markers markers parts)))
    (loop for segment in (all-segments analysis)
          for i from 0
          do (setf (om::segment-data segment)
                   (make-instance 'om::kant-segment-data
                                  :kant-tempo (nth-or-last i tempo) :kant-times times :kant-unit unit
                                  :kant-minsd minsd :kant-tol1 tol1 :kant-tol2 tol2 :kant-max/ max/
                                  :kant-max-mode max-mode :kant-forbid forbid :kant-precis precis)))
    (when parts (analyse-segments analysis (all-segments analysis)))
    object))

(om::defmethod! kant-markers ((self om::analyse-object) &optional symbol)
  :icon 252
  :numouts 3
  :initvals '(nil nil)
  :indoc '("a chord-seq or multi-seq with a KANT analysis" "symbol of a method, as a string")
  :doc "The contents of the KANT analysis of <self>:
 1. the archi-measure markers (ms)
 2. the measure markers (ms) which are used, or the ones of the method <symbol> (* peaks max, v peaks min, o chords, @ rests, + standard, # patterns)
 3. the tempo of each archi-measure
They can be connected to kant-quantify."
  (let ((analysis (find-kant self)))
    (when analysis
      (values (archi-times analysis)
              (if symbol (get-marks analysis (string symbol)) (active-marks analysis))
              (mapcar #'(lambda (s) (data-tempo (om::segment-data s))) (all-segments analysis))))))

(om::defmethod! kant-voice ((self om::analyse-object))
  :icon 252
  :initvals '(nil)
  :indoc '("a chord-seq or multi-seq with a KANT analysis")
  :doc "Quantification of <self> with its KANT analysis (see the mode Segmentation of the editor).
Returns a voice, or a poly for a multi-seq."
  (let ((analysis (find-kant self)))
    (when analysis (analysis-voice analysis))))
