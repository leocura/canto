;;;; canto-stage5.lisp — CANTO Stage 5: Proof-of-Harmony MIDI Emitter (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Maps verified P-IR prosody onto the Neo-Riemannian Tonnetz (PLR ~ D_12),
;;;; Tymoczko's L1 voice-leading orbifold, and Euler's Gradus Suavitatis,
;;;; emitting a 4-track Standard MIDI File (Format 1) as an audible proof.
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage5.lisp                         ; compile built-in RateLimiter -> canto-proof.mid
;;;;   sbcl --script canto-stage5.lisp in.canto -o proof.mid   ; compile .canto DSL through 6-layer tower -> MIDI
;;;;   sbcl --script canto-stage5.lisp --pir in.pir -o out.mid ; verify P-IR directly -> MIDI

(eval-when (:compile-toplevel :load-toplevel :execute)
  (labels ((load-without-main (filename)
             (let ((path (merge-pathnames filename
                                          (or *load-truename* *default-pathname-defaults*))))
               (with-open-file (in path :direction :input :external-format :utf-8)
                 (let ((*package* (find-package '#:cl-user)))
                   (loop for form = (read in nil :eof)
                         until (eq form :eof)
                         unless (and (consp form)
                                     (symbolp (car form))
                                     (string= (symbol-name (car form)) "MAIN")
                                     (null (cdr form)))
                           do (eval form)))))))
    (unless (find-package '#:canto.stage1) (load-without-main "canto-stage1.lisp"))
    (unless (find-package '#:canto.stage2) (load-without-main "canto-stage2.lisp"))
    (unless (find-package '#:canto.stage3) (load-without-main "canto-stage3.lisp"))
    (unless (find-package '#:canto.stage4) (load-without-main "canto-stage4.lisp"))))

(defpackage #:canto.stage5
  (:use #:cl)
  (:export #:compile-pir-to-midi
           #:compile-dsl-to-midi
           #:triad-pitch-classes
           #:plr-transform
           #:tymoczko-l1-distance
           #:gradus-suavitatis))

(in-package #:canto.stage5)

;;; ---------------------------------------------------------------------------
;;; 1. Neo-Riemannian Tonnetz (PLR ~ D_12), Tymoczko L1 Metric & Euler Gradus
;;; ---------------------------------------------------------------------------

(defparameter *pc-names* #("C" "C#" "D" "Eb" "E" "F" "F#" "G" "Ab" "A" "Bb" "B"))

(defstruct triad
  root  ; pitch class 0..11
  mode) ; :major or :minor

(defun format-triad (tr)
  (format nil "~A~A"
          (aref *pc-names* (mod (triad-root tr) 12))
          (if (eq (triad-mode tr) :minor) "m" "")))

(defun triad-pitch-classes (tr)
  "Return the 3 pitch classes (mod 12) of TR."
  (let ((r (mod (triad-root tr) 12)))
    (if (eq (triad-mode tr) :major)
        (list r (mod (+ r 4) 12) (mod (+ r 7) 12))
        (list r (mod (+ r 3) 12) (mod (+ r 7) 12)))))

(defun plr-transform (tr op)
  "Apply Neo-Riemannian involution (:P :L :R) or cadential dominant (:D) on the Tonnetz."
  (let ((r (mod (triad-root tr) 12))
        (m (triad-mode tr)))
    (ecase op
      (:P (make-triad :root r :mode (if (eq m :major) :minor :major)))
      (:L (if (eq m :major)
              (make-triad :root (mod (+ r 4) 12) :mode :minor)
              (make-triad :root (mod (+ r 8) 12) :mode :major)))
      (:R (if (eq m :major)
              (make-triad :root (mod (+ r 9) 12) :mode :minor)
              (make-triad :root (mod (+ r 3) 12) :mode :major)))
      (:D (make-triad :root (mod (+ r 7) 12) :mode :major)))))

(defun pc-distance (a b)
  "Circular distance on Z_12."
  (let ((d (mod (- a b) 12)))
    (min d (- 12 d))))

(defun tymoczko-l1-distance (tr1 tr2)
  "Minimum L1 voice-leading work on the orbifold T^3 / S_3 between TR1 and TR2."
  (destructuring-bind (a1 a2 a3) (triad-pitch-classes tr1)
    (destructuring-bind (b1 b2 b3) (triad-pitch-classes tr2)
      (let ((perms (list (list b1 b2 b3) (list b1 b3 b2)
                         (list b2 b1 b3) (list b2 b3 b1)
                         (list b3 b1 b2) (list b3 b2 b1))))
        (reduce #'min
                (mapcar (lambda (p)
                          (+ (pc-distance a1 (first p))
                             (pc-distance a2 (second p))
                             (pc-distance a3 (third p))))
                        perms))))))

(defun gradus-suavitatis (n)
  "Euler's Gradus Suavitatis Gamma(n) = 1 + sum((p_i - 1) * e_i) for integer ratio LCM n."
  (let ((rem n)
        (score 1)
        (d 2))
    (loop while (<= (* d d) rem)
          do (loop while (zerop (mod rem d))
                   do (incf score (1- d))
                      (setf rem (truncate rem d)))
             (incf d))
    (when (> rem 1)
      (incf score (1- rem)))
    score))

(defun triad-gradus (tr)
  "Euler Gradus Suavitatis of a just-intonation major (4:5:6 -> LCM 60) or minor (10:12:15 -> LCM 60) triad."
  (declare (ignore tr))
  ;; Both pure major (4:5:6) and minor (10:12:15) triads have LCM 60 -> Gamma(60) = 9
  (gradus-suavitatis 60))

;;; ---------------------------------------------------------------------------
;;; 2. Prosody -> Harmonic & Melodic Realization
;;; ---------------------------------------------------------------------------

(defun detect-rhyme-scheme (stanza)
  "Classify verified stanza lines as :ABAB, :AABB, or :COUPLET."
  (let ((lines (canto.stage1::pir-stanza-lines stanza)))
    (if (= (length lines) 4)
        (let ((t1 (canto.stage1::lookup-rhyme-tail (canto.stage1::pir-line-terminal-token (first lines))))
              (t2 (canto.stage1::lookup-rhyme-tail (canto.stage1::pir-line-terminal-token (second lines)))))
          (if (and t1 t2 (string= t1 t2)) :AABB :ABAB))
        :COUPLET)))

(defun stanza-has-slant-p (stanza diags)
  (let ((name (canto.stage1::pir-stanza-name stanza)))
    (some (lambda (d)
            (and (string= (canto.stage1::diagnostic-code d) "W0104")
                 (string= (canto.stage1::diagnostic-stanza d) name)))
          diags)))

(defun build-stanza-chords (stanza stanza-idx diags)
  "Map stanza index & rhyme scheme to a closed Tonnetz PLR progression.
Returns (values chord-list plr-word tonic)."
  ;; Cycle keys around the Circle of Fifths starting on D minor (pc 2)
  (let* ((tonic-pc (mod (+ 2 (* 7 stanza-idx)) 12))
         (tonic    (make-triad :root tonic-pc :mode :minor))
         (scheme   (detect-rhyme-scheme stanza))
         (slant-p  (stanza-has-slant-p stanza diags)))
    (multiple-value-bind (chords word)
        (ecase scheme
          (:ABAB
           ;; i ->[L] VI ->[R] iv ->[D] V  (closes to i)
           (let* ((c1 tonic)
                  (c2 (plr-transform c1 :L))
                  (c3 (plr-transform c2 :R))
                  (c4 (plr-transform c1 :D)))
             (values (list c1 c2 c3 c4) "id -> L -> R -> D -> id")))
          (:AABB
           ;; i ->[R] III ->[L] VI(or v) ->[D] V
           (let* ((c1 tonic)
                  (c2 (plr-transform c1 :R))
                  (c3 (plr-transform c1 :L))
                  (c4 (plr-transform c1 :D)))
             (values (list c1 c2 c3 c4) "id -> R -> L -> D -> id")))
          (:COUPLET
           (values (list tonic (plr-transform tonic :D)) "id -> D -> id")))
      ;; If W0104 SlantRhymeCast occurred, apply P (Parallel modal mixture) to bar 3
      (when (and slant-p (>= (length chords) 3))
        (setf (third chords) (plr-transform (third chords) :P))
        (setf word (concatenate 'string word " [P-cast]")))
      (values chords word tonic))))

(defun harmonic-minor-scale (tonic-pc)
  "Harmonic minor pitch classes for smooth Baroque passing tones."
  (mapcar (lambda (iv) (mod (+ tonic-pc iv) 12)) '(0 2 3 5 7 8 11)))

(defun nearest-midi-pitch (target-midi allowed-pcs &key (min-p 60) (max-p 81))
  "Select the MIDI note in [MIN-P, MAX-P] whose pitch class is in ALLOWED-PCS
and minimizes |pitch - TARGET-MIDI| (Tymoczko voice-leading smoothness)."
  (let ((best nil)
        (best-dist 999))
    (loop for p from min-p to max-p
          when (member (mod p 12) allowed-pcs)
            do (let ((d (abs (- p target-midi))))
                 (when (< d best-dist)
                   (setf best p best-dist d))))
    (or best target-midi)))

(defun opcode-contour-bias (opcode)
  "Small melodic contour nudge per opcode so different instructions shape distinct motifs."
  (let ((op (string-downcase opcode)))
    (cond
      ((string= op "xor")  -2)
      ((string= op "add")   2)
      ((string= op "sub")  -3)
      ((string= op "and")   1)
      ((string= op "shl")   4)
      ((string= op "cmp")  -1)
      ((string= op "load")  3)
      ((string= op "store") -2)
      ((string= op "mul")   5)
      ((string= op "div")  -4)
      ((string= op "fadd")  3)
      ((string= op "br")   -1)
      ((string= op "call")  4)
      (t 0))))

(defun voice-triad-close (tr &key (center 53))
  "Voice triad TR in smooth close position around MIDI pitch CENTER."
  (let ((pcs (triad-pitch-classes tr)))
    (sort (mapcar (lambda (pc) (nearest-midi-pitch center (list pc) :min-p 48 :max-p 67))
                  pcs)
          #'<)))

;;; ---------------------------------------------------------------------------
;;; 3. Standard MIDI File (SMF Format 1) Binary Encoder (Zero Dependencies)
;;; ---------------------------------------------------------------------------

(defstruct midi-ev
  tick   ; absolute tick (integer >= 0)
  order  ; tie-breaker (0 = note-off, 1 = meta/program, 2 = note-on)
  bytes) ; list of (unsigned-byte 8)

(defun u16-be (n)
  (list (ldb (byte 8 8) n) (ldb (byte 8 0) n)))

(defun u32-be (n)
  (list (ldb (byte 8 24) n) (ldb (byte 8 16) n)
        (ldb (byte 8 8) n)  (ldb (byte 8 0) n)))

(defun encode-vlq (n)
  "Encode non-negative integer N as a MIDI Variable-Length Quantity."
  (let ((bytes (list (logand n #x7F)))
        (val (ash n -7)))
    (loop while (> val 0)
          do (push (logior #x80 (logand val #x7F)) bytes)
             (setf val (ash val -7)))
    bytes))

(defun ascii-bytes (str)
  (map 'list #'char-code str))

(defun meta-track-name (name)
  (let ((b (ascii-bytes name)))
    (append (list #xFF #x03) (encode-vlq (length b)) b)))

(defun meta-tempo (bpm)
  (let ((us (round (/ 60000000 bpm))))
    (list #xFF #x51 #x03
          (ldb (byte 8 16) us)
          (ldb (byte 8 8) us)
          (ldb (byte 8 0) us))))

(defun meta-time-sig-4-4 ()
  (list #xFF #x58 #x04 #x04 #x02 #x18 #x08))

(defun ev-program-change (ch prog)
  (list (logior #xC0 ch) (logand prog #x7F)))

(defun ev-note-on (ch pitch vel)
  (list (logior #x90 ch) (logand pitch #x7F) (logand vel #x7F)))

(defun ev-note-off (ch pitch)
  (list (logior #x80 ch) (logand pitch #x7F) 0))

(defun add-note (events-ref tick dur ch pitch vel)
  (push (make-midi-ev :tick tick :order 2 :bytes (ev-note-on ch pitch vel)) (car events-ref))
  (push (make-midi-ev :tick (+ tick dur) :order 0 :bytes (ev-note-off ch pitch)) (car events-ref)))

(defun build-track-chunk (events)
  "Sort absolute-tick MIDI-EV list, delta-encode, append End-of-Track, and wrap in MTrk."
  (let* ((sorted (sort (copy-list events)
                       (lambda (a b)
                         (if (= (midi-ev-tick a) (midi-ev-tick b))
                             (< (midi-ev-order a) (midi-ev-order b))
                             (< (midi-ev-tick a) (midi-ev-tick b))))))
         (body '())
         (prev-tick 0))
    (dolist (ev sorted)
      (let ((delta (- (midi-ev-tick ev) prev-tick)))
        (setf prev-tick (midi-ev-tick ev))
        (dolist (b (encode-vlq delta)) (push b body))
        (dolist (b (midi-ev-bytes ev)) (push b body))))
    ;; End of Track: delta 0, FF 2F 00
    (dolist (b '(#x00 #xFF #x2F #x00)) (push b body))
    (setf body (nreverse body))
    (append (ascii-bytes "MTrk") (u32-be (length body)) body)))

(defun write-smf (pathname tracks &key (ppq 480))
  "Write a Format 1 Standard MIDI File to PATHNAME."
  (let ((header (append (ascii-bytes "MThd")
                        (u32-be 6)
                        (u16-be 1)
                        (u16-be (length tracks))
                        (u16-be ppq))))
    (with-open-file (out pathname
                         :direction :output
                         :element-type '(unsigned-byte 8)
                         :if-exists :supersede)
      (dolist (b header) (write-byte b out))
      (dolist (trk tracks)
        (dolist (b trk) (write-byte b out))))))

;;; ---------------------------------------------------------------------------
;;; 4. Full P-IR -> Proof-of-Harmony MIDI Compiler
;;; ---------------------------------------------------------------------------

(defun compile-pir-to-midi (pir-text output-path &key (bpm 104) (allow-slant-coercion nil))
  "Verify PIR-TEXT with Stage 1, synthesize a 4-track Baroque Proof-of-Harmony MIDI file,
and print the Tonnetz / Tymoczko / Euler mathematical certificate."
  (multiple-value-bind (ok diags)
      (canto.stage1:verify-pir pir-text :allow-slant-coercion allow-slant-coercion)
    (unless ok
      (dolist (d diags)
        (format *error-output* "~A~%" (canto.stage1::format-diagnostic d)))
      (format *error-output* "Harmonic Proof ABORTED: Homological boundary dc != 0 (Stage 1 errors).~%")
      (return-from compile-pir-to-midi (values nil diags)))
    (let* ((stanzas (canto.stage1:parse-pir pir-text))
           (ppq 480)
           (beat ppq)
           (bar (* 4 beat))
           ;; 4 tracks wrapped in cons cells for push accumulation
           (t0-meta   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "CANTO Proof-of-Harmony"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (meta-tempo bpm))
                                  (make-midi-ev :tick 0 :order 1 :bytes (meta-time-sig-4-4)))))
           (t1-melody (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Cantus Firmus (Harpsichord)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 0 6)))))  ; GM 6: Harpsichord
           (t2-chords (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Tonnetz Pad (Strings)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 1 48))))) ; GM 48: Strings
           (t3-bass   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Continuo Bass (Cello)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 2 42))))) ; GM 42: Cello
           (cur-tick 0)
           (last-melody 69) ; A4 anchor
           (total-l1 0)
           (total-gradus 0)
           (chord-count 0))
      (format t "~%=== CANTO Stage 5: Proof-of-Harmony Certificate ===~%")
      (loop for stanza in stanzas
            for s-idx from 0
            for lines = (canto.stage1::pir-stanza-lines stanza)
            do (multiple-value-bind (chords plr-word tonic)
                   (build-stanza-chords stanza s-idx diags)
                 (let ((scale (harmonic-minor-scale (triad-root tonic)))
                       (stanza-l1 0))
                   ;; Compute Tymoczko L1 orbifold work across the closed cycle (including return to tonic)
                   (loop for (c1 c2) on (append chords (list tonic))
                         while c2
                         do (incf stanza-l1 (tymoczko-l1-distance c1 c2)))
                   (incf total-l1 stanza-l1)
                   (format t "Stanza ~D (~A):~%" (1+ s-idx) (canto.stage1::pir-stanza-name stanza))
                   (format t "  Tonnetz Path : ~{~A~^ -> ~} -> ~A  [~A]~%"
                           (mapcar #'format-triad chords) (format-triad tonic) plr-word)
                   (format t "  Orbifold L1  : ~D semitones (parsimonious closed 1-cycle, dc = 0)~%" stanza-l1)
                   ;; Realize each line as 1 bar of 4/4
                   (loop for ln in lines
                         for l-idx from 0
                         for chord = (nth (mod l-idx (length chords)) chords)
                         for chord-pcs = (triad-pitch-classes chord)
                         for voiced = (voice-triad-close chord :center 55)
                         for bass-p = (+ 36 (triad-root chord))
                         for bar-start = cur-tick
                         do (incf total-gradus (triad-gradus chord))
                            (incf chord-count)
                            ;; Track 2: Sustained String Ensemble Tonnetz triad
                            (dolist (p voiced)
                              (add-note t2-chords bar-start (- bar 20) 1 p 56))
                            ;; Track 3: Cello Continuo (Half-note root + fifth/octave on beat 3)
                            (add-note t3-bass bar-start (- (* 2 beat) 20) 2 bass-p 78)
                            (add-note t3-bass (+ bar-start (* 2 beat)) (- (* 2 beat) 20) 2
                                      (+ bass-p 7) 70)
                            ;; Track 1: Harpsichord Cantus Firmus (4 ops = 4 beats)
                            (loop for op in (canto.stage1::pir-line-ops ln)
                                  for b-idx from 0
                                  for mnem = (canto.stage1::pir-op-opcode op)
                                  for stress = (canto.stage1::opcode-stress mnem)
                                  for target = (+ last-melody (opcode-contour-bias mnem))
                                  for allowed = (if (= stress 1) chord-pcs scale)
                                  for pitch = (nearest-midi-pitch target allowed :min-p 62 :max-p 81)
                                  for vel = (if (= stress 1) 96 68)
                                  for note-tick = (+ bar-start (* b-idx beat))
                                  do (add-note t1-melody note-tick (- beat 30) 0 pitch vel)
                                     ;; Ornate baroque eighth-note passing turn on unstressed da beats
                                     (when (= stress 0)
                                       (let ((pass (or (loop for p from (1+ pitch) to 81
                                                             when (member (mod p 12) scale)
                                                               return p)
                                                       (loop for p from (1- pitch) downto 62
                                                             when (member (mod p 12) scale)
                                                               return p))))
                                         (when pass
                                           (add-note t1-melody (+ note-tick (truncate beat 2))
                                                     (- (truncate beat 2) 20) 0 pass 58))))
                                     (setf last-melody pitch))
                            (incf cur-tick bar))
                   ;; Cadential Fermata: resolve final dominant V -> tonic i for 1 full bar
                   (let ((final-voiced (voice-triad-close tonic :center 55))
                         (final-bass (+ 36 (triad-root tonic)))
                         (final-mel (nearest-midi-pitch last-melody (list (triad-root tonic)) :min-p 62 :max-p 77)))
                     (add-note t1-melody cur-tick (- bar 20) 0 final-mel 92)
                     (dolist (p final-voiced)
                       (add-note t2-chords cur-tick (- bar 20) 1 p 60))
                     (add-note t3-bass cur-tick (- bar 20) 2 final-bass 84)
                     (incf cur-tick bar)))))
      (format t "  Euler Gradus : ~,2F mean (pure triad optimum = 9.00)~%"
              (if (> chord-count 0) (/ total-gradus chord-count) 0.0))
      (format t "  Status       : Q.E.D. (MIDI Proof written to ~A)~%~%" output-path)
      (write-smf output-path
                 (list (build-track-chunk (car t0-meta))
                       (build-track-chunk (car t1-melody))
                       (build-track-chunk (car t2-chords))
                       (build-track-chunk (car t3-bass)))
                 :ppq ppq)
      (values output-path diags))))

(defun compile-dsl-to-midi (dsl-source output-path &key (arch :aarch64) (bpm 104) (allow-slant-coercion nil))
  "Compile CANTO DSL through the full 6-layer tower (Stage 4), then emit a MIDI Proof of Harmony."
  (multiple-value-bind (asm pir errs)
      (canto.stage4:compile-dsl-through-tower dsl-source
                                              :arch arch
                                              :allow-slant-coercion allow-slant-coercion)
    (declare (ignore asm))
    (when errs
      (dolist (e errs) (format *error-output* "~A~%" e))
      (return-from compile-dsl-to-midi (values nil errs)))
    (compile-pir-to-midi pir output-path
                         :bpm bpm
                         :allow-slant-coercion allow-slant-coercion)))

;;; ---------------------------------------------------------------------------
;;; 5. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((input-file nil)
        (output-file "canto-proof.mid")
        (pir-mode nil)
        (allow-slant nil)
        (bpm 104)
        (args (cli-args)))
    (loop while args
          for arg = (pop args)
          do (cond
               ((string= arg "-o") (setf output-file (pop args)))
               ((string= arg "--bpm") (setf bpm (parse-integer (pop args))))
               ((string= arg "--pir") (setf pir-mode t))
               ((string= arg "--allow-slant-coercion") (setf allow-slant t))
               (t (setf input-file arg))))
    (cond
      ((null input-file)
       ;; Built-in 2-stanza RateLimiter suite -> canto-proof.mid
       (compile-dsl-to-midi canto.stage4::*multi-rule-dsl* output-file
                            :bpm bpm :allow-slant-coercion allow-slant))
      (pir-mode
       (compile-pir-to-midi (canto.stage1::read-file-string input-file) output-file
                            :bpm bpm :allow-slant-coercion allow-slant))
      (t
       (compile-dsl-to-midi (canto.stage1::read-file-string input-file) output-file
                            :bpm bpm :allow-slant-coercion allow-slant)))))

(main)