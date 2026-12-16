;;;; The sequence of the PatchWork example ExKant.pw.
;;;; Load this file in OM after the library, or copy the expressions in a patch.

(in-package :om)

;; durations in ms
(defparameter *kant-example-durs*
  (mapcar #'(lambda (d) (* 10 d))
          '(80 62 15 15 62 80 62 15 15 62 80 78 283/5 84/5 79/5 264/5 334/5 261/5 72/5 71/5 259/5
            66 76 256/5 93/5 83/5 218/5 268/5 212/5 69/5 67/5 208/5 52 74 229/5 102/5 87/5 172/5
            202/5 163/5 66/5 63/5 157/5 38 72 202/5 111/5 91/5 126/5 136/5 114/5 63/5 59/5 106/5 24
            70 35 24 19 16 14 13 12 11 11 10 70 35 24 19 16 14 13 12 11 11 10
            70 35 24 19 16 14 13 12 11 11 10 70 35 24 19 16 14 13 12 11 11 10)))

(defparameter *kant-example-archi* '(5480 10330 15300 21140 23490 25840 28190))

(defun kant-example-seq ()
  (kant::kant-seq *kant-example-durs*))

;; with boxes
(defun kant-example-voice (&optional tempo)
  (let ((seq (kant-example-seq)))
    (kant::kant-quantify seq *kant-example-archi*
                         (kant::kant-peaks-max seq 1 10 *kant-example-archi*)
                         tempo)))

;; with the editor: put this in a chord-seq box, open it and choose the mode Segmentation
(defun kant-example-analysis ()
  (let ((seq (kant-example-seq)))
    (kant::set-kant seq *kant-example-archi*
                    (kant::kant-peaks-max seq 1 10 *kant-example-archi*))))
