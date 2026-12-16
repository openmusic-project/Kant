;;;;=========================================================
;;;;  Kant - package
;;;;=========================================================

;;; Only COMMON-LISP is used: the event accessors (onset, dur, voice, pitch...)
;;; would otherwise collide with OM generic functions of the same name.

(defpackage "KANT"
  (:nicknames "PWKANT")     ; former name, for the patches saved with it
  (:use "COMMON-LISP")
  (:export
   ;; boxes
   "KANT-QUANTIFY" "KANT-MEASURES" "KANT-TEMPI"
   "KANT-PEAKS-MAX" "KANT-PEAKS-MIN" "KANT-CHORDS" "KANT-RESTS"
   "KANT-STANDARD" "KANT-PATTERNS" "KANT-METHOD"
   "KANT-SEQ" "KANT-ALIGN" "KANT-PROFILE"
   "SET-KANT" "KANT-MARKERS" "KANT-VOICE"
   ;; former names of boxes (old-names.lisp)
   "PW-KANT" "SET-PWKANT" "PWKANT-MARKERS" "PWKANT-VOICE"
   ;; for user methods
   "MY-NEW-METHOD-SEG" "MY-NEW-METHOD-ARCH"
   "ONSET" "DUR" "VRAI-DUR" "VOICE" "WEIGHT" "SILENCE" "PITCH" "VELOCITY"))
