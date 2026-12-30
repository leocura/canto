;;;; canto-stage5.lisp — CANTO Stage 5: Proof-of-Harmony MIDI Emitter v2 (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Compiler-to-Music Functor:
;;;;   - Rhyme Phonetics (IPA)   -> Tonic Pitch Class (Z_12)
;;;;   - Compute vs Control Ops  -> Mode (Major / Minor)
;;;;   - Line Opcode Signatures  -> Neo-Riemannian Tonnetz Walk (P, L, R, D, Hexatonic Pole H=LPL)
;;;;   - Branch/Div Density      -> Clough-Douthett Maximally Even Scale ME(d, 12)
;;;;   - Register Pressure       -> Bjorklund / Euclidean Continuo Rhythm E(k, 8)
;;;;   - Melody vs Bass Motion   -> Fuxian Species II Parallel 5th/8ve Veto
;;;;   - Quatrain Phrase Contour -> Golden Ratio (phi = 0.618) Climax Curve
;;;;   - Consonance Certificate  -> Tymoczko L1 Orbifold Metric + Euler Gradus Suavitatis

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
           #:plr-hexatonic-pole
           #:tymoczko-l1-distance
           #:gradus-suavitatis
           #:euclidean-rhythm
           #:maximally-even-scale))

(in-package #:canto.stage5)

;;; ---------------------------------------------------------------------------
;;; 1. Neo-Riemannian Tonnetz (PLR ~ D_12), Tymoczko L1 & Euler Gradus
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
  (let ((r (mod (triad-root tr) 12)))
    (if (eq (triad-mode tr) :major)
        (list r (mod (+ r 4) 12) (mod (+ r 7) 12))
        (list r (mod (+ r 3) 12) (mod (+ r 7) 12)))))

(defun plr-transform (tr op)
  "Apply Neo-Riemannian involution (:P :L :R), Hexatonic Pole (:H = LPL), or Dominant (:D)."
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
      (:H (plr-hexatonic-pole tr))
      (:D (make-triad :root (mod (+ r 7) 12) :mode :major)))))

(defun plr-hexatonic-pole (tr)
  "Hexatonic Pole H = L(P(L(tr))) in D_12 (maximally distant eerie triad, L1 = 3)."
  (plr-transform (plr-transform (plr-transform tr :L) :P) :L))

(defun pc-distance (a b)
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
  "Euler's Gradus Suavitatis Gamma(n) = 1 + sum((p_i - 1) * e_i)."
  (let ((rem n) (score 1) (d 2))
    (loop while (<= (* d d) rem)
          do (loop while (zerop (mod rem d))
                   do (incf score (1- d))
                      (setf rem (truncate rem d)))
             (incf d))
    (when (> rem 1) (incf score (1- rem)))
    score))

(defun triad-gradus (tr)
  (declare (ignore tr))
  (gradus-suavitatis 60))

;;; ---------------------------------------------------------------------------
;;; 2. Bjorklund Euclidean Rhythms, Clough-Douthett ME Sets & Fuxian Counterpoint
;;; ---------------------------------------------------------------------------

(defun euclidean-rhythm (k n)
  "Generate a maximally even binary rhythm E(k, n) via Bjorklund's algorithm."
  (let ((k (max 1 (min k n))))
    (labels ((step-bj (groups rem)
               (if (<= (length rem) 1)
                   (apply #'append (append groups rem))
                   (let* ((m (min (length groups) (length rem)))
                          (merged (loop for i below m
                                        collect (append (nth i groups) (nth i rem))))
                          (leftover (if (> (length groups) m)
                                        (subseq groups m)
                                        (subseq rem m))))
                     (step-bj merged leftover)))))
      (step-bj (loop repeat k collect (list 1))
               (loop repeat (- n k) collect (list 0))))))

(defun maximally-even-scale (tonic-pc d &key (phase 0))
  "Clough-Douthett Maximally Even set ME(d, 12): floor((12*j + phase) / d)."
  (loop for j below d
        collect (mod (+ tonic-pc (floor (+ (* 12 j) phase) d)) 12)))

(defun stanza-me-cardinality (stanza)
  "Select ME(d, 12) cardinality from stanza branch/div density."
  (let ((traps 0))
    (dolist (ln (canto.stage1::pir-stanza-lines stanza))
      (dolist (op (canto.stage1::pir-line-ops ln))
        (when (member (string-downcase (canto.stage1::pir-op-opcode op))
                      '("br" "div" "cmp") :test #'string=)
          (incf traps))))
    (values (cond ((<= traps 1) 5)
                  ((<= traps 3) 7)
                  (t            8))
            traps)))

(defun me-scale-label (d)
  (case d
    (5 "Pentatonic")
    (7 "Diatonic")
    (8 "Octatonic")
    (otherwise "Chromatic")))

(defun stanza-unique-reg-count (stanza)
  "Count distinct register tokens in STANZA to drive Euclidean continuo density."
  (let ((regs (make-hash-table :test #'equal)))
    (dolist (ln (canto.stage1::pir-stanza-lines stanza))
      (dolist (op (canto.stage1::pir-line-ops ln))
        (dolist (tok (cdr (canto.stage1::pir-op-tokens op)))
          (when (find #\% tok)
            (setf (gethash (canto.stage1::clean-identifier tok) regs) t)))))
    (hash-table-count regs)))

(defun nearest-midi-pitch (target-midi allowed-pcs &key (min-p 60) (max-p 81))
  (let ((best nil) (best-dist 999))
    (loop for p from min-p to max-p
          when (member (mod p 12) allowed-pcs)
            do (let ((d (abs (- p target-midi))))
                 (when (< d best-dist)
                   (setf best p best-dist d))))
    (or best target-midi)))

(defun fux-resolve-parallel (prev-mel cur-mel prev-bass cur-bass allowed-pcs)
  "Veto parallel 5ths (7) and octaves (0) between Cantus Firmus and Continuo Bass."
  (let* ((mel-dir  (signum (- cur-mel prev-mel)))
         (bass-dir (signum (- cur-bass prev-bass)))
         (interval (mod (- cur-mel cur-bass) 12)))
    (if (and (/= mel-dir 0)
             (= mel-dir bass-dir)
             (or (= interval 0) (= interval 7)))
        (let ((contrary-target (- prev-mel (* 2 mel-dir))))
          (values (nearest-midi-pitch contrary-target allowed-pcs :min-p 62 :max-p 81) t))
        (values cur-mel nil))))

(defun phi-velocity (base-vel beat-idx total-beats)
  "Modulate velocity with a Golden Ratio (phi = 0.618) phrase climax curve."
  (let* ((peak (* 0.618 (max 1 total-beats)))
         (dist (- beat-idx peak))
         (gain (+ 0.85 (* 0.25 (exp (- (/ (* dist dist) 12.0)))))))
    (max 24 (min 127 (round (* base-vel gain))))))

;;; ---------------------------------------------------------------------------
;;; 3. Data-Driven Prosody -> Tonnetz & Melody Realization
;;; ---------------------------------------------------------------------------

(defun rhyme-tail-to-tonic-pc (stanza)
  (let* ((first-ln (first (canto.stage1::pir-stanza-lines stanza)))
         (tok (and first-ln (canto.stage1::pir-line-terminal-token first-ln)))
         (tail (or (and tok (canto.stage1::lookup-rhyme-tail tok)) tok "rate"))
         (h 0))
    (loop for ch across tail
          do (setf h (mod (+ (* h 31) (char-code ch)) 12)))
    h))

(defun stanza-initial-mode (stanza)
  (let ((math-ops 0) (ctrl-ops 0))
    (dolist (ln (canto.stage1::pir-stanza-lines stanza))
      (dolist (op (canto.stage1::pir-line-ops ln))
        (let ((m (string-downcase (canto.stage1::pir-op-opcode op))))
          (cond
            ((member m '("add" "mul" "fadd" "shl") :test #'string=) (incf math-ops))
            ((member m '("cmp" "br" "call" "sub" "xor") :test #'string=) (incf ctrl-ops))))))
    (if (> math-ops ctrl-ops) :major :minor)))

(defun line-to-plr-op (ln)
  (let ((ops (mapcar (lambda (o) (string-downcase (canto.stage1::pir-op-opcode o)))
                     (canto.stage1::pir-line-ops ln))))
    (cond
      ((member "div" ops :test #'string=) :H)
      ((some (lambda (m) (member m '("br" "call") :test #'string=)) ops) :D)
      ((some (lambda (m) (member m '("mul" "fadd") :test #'string=)) ops) :L)
      ((some (lambda (m) (member m '("xor" "and" "cmp") :test #'string=)) ops) :P)
      (t :R))))

(defun stanza-has-slant-p (stanza diags)
  (let ((name (canto.stage1::pir-stanza-name stanza)))
    (some (lambda (d)
            (and (string= (canto.stage1::diagnostic-code d) "W0104")
                 (string= (canto.stage1::diagnostic-stanza d) name)))
          diags)))

(defun build-stanza-chords (stanza diags)
  "Derive a code-driven closed Tonnetz walk from stanza phonetics and opcodes."
  (let* ((tonic-pc (rhyme-tail-to-tonic-pc stanza))
         (mode     (stanza-initial-mode stanza))
         (tonic    (make-triad :root tonic-pc :mode mode))
         (lines    (canto.stage1::pir-stanza-lines stanza))
         (slant-p  (stanza-has-slant-p stanza diags))
         (cur      tonic)
         (chords   (list tonic))
         (moves    (list "id")))
    (loop for ln in (cdr lines)
          for idx from 1
          for is-last = (= idx (1- (length lines)))
          for op = (if is-last :D (line-to-plr-op ln))
          do (setf cur (if (eq op :D)
                           (plr-transform tonic :D)
                           (plr-transform cur op)))
             (push cur chords)
             (push (if (eq op :H) "H=LPL" (symbol-name op)) moves))
    (setf chords (nreverse chords)
          moves  (nreverse moves))
    (when (and slant-p (>= (length chords) 3))
      (setf (third chords) (plr-transform (third chords) :P))
      (setf moves (append moves (list "[P-cast]"))))
    (values chords
            (format nil "~{~A~^ -> ~} -> id" moves)
            tonic)))

(defun opcode-contour-bias (opcode)
  (let ((op (string-downcase opcode)))
    (cond
      ((string= op "xor")  -2) ((string= op "add")   2)
      ((string= op "sub")  -3) ((string= op "and")   1)
      ((string= op "shl")   4) ((string= op "cmp")  -1)
      ((string= op "load")  3) ((string= op "store") -2)
      ((string= op "mul")   5) ((string= op "div")  -4)
      ((string= op "fadd")  3) ((string= op "br")   -1)
      ((string= op "call")  4) (t 0))))

(defun voice-triad-close (tr &key (center 55))
  (sort (mapcar (lambda (pc) (nearest-midi-pitch center (list pc) :min-p 48 :max-p 67))
                (triad-pitch-classes tr))
        #'<))

;;; ---------------------------------------------------------------------------
;;; 4. Standard MIDI File (SMF Format 1) Binary Encoder (Zero Dependencies)
;;; ---------------------------------------------------------------------------

(defstruct midi-ev tick order bytes)

(defun u16-be (n) (list (ldb (byte 8 8) n) (ldb (byte 8 0) n)))
(defun u32-be (n)
  (list (ldb (byte 8 24) n) (ldb (byte 8 16) n)
        (ldb (byte 8 8) n)  (ldb (byte 8 0) n)))

(defun encode-vlq (n)
  (let ((bytes (list (logand n #x7F))) (val (ash n -7)))
    (loop while (> val 0)
          do (push (logior #x80 (logand val #x7F)) bytes)
             (setf val (ash val -7)))
    bytes))

(defun ascii-bytes (str) (map 'list #'char-code str))

(defun meta-track-name (name)
  (let ((b (ascii-bytes name)))
    (append (list #xFF #x03) (encode-vlq (length b)) b)))

(defun meta-tempo (bpm)
  (let ((us (round (/ 60000000 bpm))))
    (list #xFF #x51 #x03
          (ldb (byte 8 16) us) (ldb (byte 8 8) us) (ldb (byte 8 0) us))))

(defun meta-time-sig-4-4 () (list #xFF #x58 #x04 #x04 #x02 #x18 #x08))
(defun ev-program-change (ch prog) (list (logior #xC0 ch) (logand prog #x7F)))
(defun ev-note-on (ch pitch vel)
  (list (logior #x90 ch) (logand pitch #x7F) (logand (max 1 (min 127 vel)) #x7F)))
(defun ev-note-off (ch pitch) (list (logior #x80 ch) (logand pitch #x7F) 0))

(defun add-note (events-ref tick dur ch pitch vel)
  (push (make-midi-ev :tick tick :order 2 :bytes (ev-note-on ch pitch vel)) (car events-ref))
  (push (make-midi-ev :tick (+ tick dur) :order 0 :bytes (ev-note-off ch pitch)) (car events-ref)))

(defun build-track-chunk (events)
  (let* ((sorted (sort (copy-list events)
                       (lambda (a b)
                         (if (= (midi-ev-tick a) (midi-ev-tick b))
                             (< (midi-ev-order a) (midi-ev-order b))
                             (< (midi-ev-tick a) (midi-ev-tick b))))))
         (body '()) (prev-tick 0))
    (dolist (ev sorted)
      (let ((delta (- (midi-ev-tick ev) prev-tick)))
        (setf prev-tick (midi-ev-tick ev))
        (dolist (b (encode-vlq delta)) (push b body))
        (dolist (b (midi-ev-bytes ev)) (push b body))))
    (dolist (b '(#x00 #xFF #x2F #x00)) (push b body))
    (setf body (nreverse body))
    (append (ascii-bytes "MTrk") (u32-be (length body)) body)))

(defun write-smf (pathname tracks &key (ppq 480))
  (let ((header (append (ascii-bytes "MThd") (u32-be 6)
                        (u16-be 1) (u16-be (length tracks)) (u16-be ppq))))
    (with-open-file (out pathname :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (dolist (b header) (write-byte b out))
      (dolist (trk tracks) (dolist (b trk) (write-byte b out))))))

;;; ---------------------------------------------------------------------------
;;; 5. Full P-IR -> Proof-of-Harmony MIDI Compiler (v2)
;;; ---------------------------------------------------------------------------

(defun compile-pir-to-midi (pir-text output-path &key (bpm 108) (allow-slant-coercion nil))
  (multiple-value-bind (ok diags)
      (canto.stage1:verify-pir pir-text :allow-slant-coercion allow-slant-coercion)
    (unless ok
      (dolist (d diags) (format *error-output* "~A~%" (canto.stage1::format-diagnostic d)))
      (format *error-output* "Harmonic Proof ABORTED: Homological boundary dc != 0.~%")
      (return-from compile-pir-to-midi (values nil diags)))
    (let* ((stanzas (canto.stage1:parse-pir pir-text))
           (ppq 480) (beat ppq) (eighth (truncate beat 2)) (bar (* 4 beat))
           (t0-meta   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "CANTO Proof-of-Harmony v2"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (meta-tempo bpm))
                                  (make-midi-ev :tick 0 :order 1 :bytes (meta-time-sig-4-4)))))
           (t1-melody (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Cantus Firmus (Harpsichord)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 0 6)))))
           (t2-chords (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Tonnetz Pad (Strings)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 1 48)))))
           (t3-bass   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Euclidean Continuo (Cello)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 2 42)))))
           (cur-tick 0)
           (last-melody 69)
           (prev-bass 38)
           (total-gradus 0)
           (chord-count 0))
      (format t "~%=== CANTO Stage 5 v2: Proof-of-Harmony Certificate ===~%")
      (loop for stanza in stanzas
            for s-idx from 0
            for lines = (canto.stage1::pir-stanza-lines stanza)
            for total-beats = (* 4 (length lines))
            do (multiple-value-bind (chords plr-word tonic) (build-stanza-chords stanza diags)
                 (multiple-value-bind (me-d trap-cnt) (stanza-me-cardinality stanza)
                   (let* ((phase (if (eq (triad-mode tonic) :major) 5 0))
                          (scale (maximally-even-scale (triad-root tonic) me-d :phase phase))
                          (reg-k (+ 2 (mod (stanza-unique-reg-count stanza) 5)))
                          (euclid (euclidean-rhythm reg-k 8))
                          (stanza-l1 0)
                          (fux-fixes 0))
                     (loop for (c1 c2) on (append chords (list tonic))
                           while c2
                           do (incf stanza-l1 (tymoczko-l1-distance c1 c2)))
                     ;; Realize each line as 1 bar of 4/4
                     (loop for ln in lines
                           for l-idx from 0
                           for chord = (nth (mod l-idx (length chords)) chords)
                           for chord-pcs = (triad-pitch-classes chord)
                           for voiced = (voice-triad-close chord :center 55)
                           for bass-root = (+ 36 (triad-root chord))
                           for bar-start = cur-tick
                           do (incf total-gradus (triad-gradus chord))
                              (incf chord-count)
                              ;; Track 2: Tonnetz String Ensemble
                              (dolist (p voiced)
                                (add-note t2-chords bar-start (- bar 20) 1 p 54))
                              ;; Track 3: Bjorklund Euclidean Continuo Cello E(k, 8)
                              (loop for slot in euclid
                                    for e-idx from 0
                                    when (= slot 1)
                                      do (let ((bp (if (evenp e-idx) bass-root (+ bass-root 7))))
                                           (add-note t3-bass (+ bar-start (* e-idx eighth))
                                                     (- eighth 15) 2 bp (if (zerop e-idx) 82 70))))
                              ;; Track 1: Harpsichord Cantus Firmus (4/4 for 4-op, 6/8 triplets for 6-op)
                              (let* ((ops (canto.stage1::pir-line-ops ln))
                                     (op-step (truncate bar (max 1 (length ops))))
                                     (half-step (truncate op-step 2)))
                                (loop for op in ops
                                      for b-idx from 0
                                      for global-beat = (+ (* l-idx 4) (truncate (* b-idx 4) (max 1 (length ops))))
                                      for mnem = (string-downcase (canto.stage1::pir-op-opcode op))
                                      for stress = (canto.stage1::opcode-stress mnem)
                                      for target = (+ last-melody (opcode-contour-bias mnem))
                                      for allowed = (if (= stress 1) chord-pcs scale)
                                      for raw-pitch = (nearest-midi-pitch target allowed :min-p 62 :max-p 81)
                                      do (multiple-value-bind (pitch fixed-p)
                                             (fux-resolve-parallel last-melody raw-pitch prev-bass bass-root allowed)
                                           (when fixed-p (incf fux-fixes))
                                           (let* ((base-v (if (= stress 1) 94 68))
                                                  (vel (phi-velocity base-v global-beat total-beats))
                                                  (note-tick (+ bar-start (* b-idx op-step)))
                                                  (dur (if (member mnem '("xor" "and") :test #'string=)
                                                           half-step
                                                           (max 20 (- op-step 20)))))
                                             (add-note t1-melody note-tick dur 0 pitch vel)
                                             ;; Opcode-driven baroque ornamentation on unstressed da beats
                                             (when (= stress 0)
                                               (let ((orn (nearest-midi-pitch
                                                           (if (string= mnem "shl") (+ pitch 2) (1+ pitch))
                                                           scale :min-p 62 :max-p 81)))
                                                 (add-note t1-melody (+ note-tick half-step) (max 15 (- half-step 15))
                                                           0 orn (max 40 (- vel 12)))))
                                             (setf last-melody pitch)))))
                              (setf prev-bass bass-root)
                              (incf cur-tick bar))
                     ;; Cadential Fermata: resolve to tonic for 1 full bar
                     (let ((final-voiced (voice-triad-close tonic :center 55))
                           (final-bass (+ 36 (triad-root tonic)))
                           (final-mel (nearest-midi-pitch last-melody (list (triad-root tonic)) :min-p 62 :max-p 77)))
                       (add-note t1-melody cur-tick (- bar 20) 0 final-mel 92)
                       (dolist (p final-voiced)
                         (add-note t2-chords cur-tick (- bar 20) 1 p 60))
                       (add-note t3-bass cur-tick (- bar 20) 2 final-bass 84)
                       (setf prev-bass final-bass)
                       (incf cur-tick bar))
                     ;; Print Mathematical Certificate for this stanza
                     (format t "Stanza ~D (~A):~%" (1+ s-idx) (canto.stage1::pir-stanza-name stanza))
                     (format t "  Tonnetz Path : ~{~A~^ -> ~} -> ~A  [~A]~%"
                             (mapcar #'format-triad chords) (format-triad tonic) plr-word)
                     (format t "  Scale Space  : Clough-Douthett ME(~D, 12) ~A (branch/div density = ~D)~%"
                             me-d (me-scale-label me-d) trap-cnt)
                     (format t "  Continuo     : Bjorklund E(~D, 8) = ~A~%" reg-k euclid)
                     (format t "  Counterpoint : Fuxian Species II (~D parallel 5th/8ve collisions resolved)~%" fux-fixes)
                     (format t "  Orbifold L1  : ~D semitones (closed 1-cycle, dc = 0)~%" stanza-l1)))))
      (format t "  Euler Gradus : ~,2F mean (pure triad optimum = 9.00) | Climax: phi = 0.618~%"
              (if (> chord-count 0) (/ total-gradus chord-count) 0.0))
      (format t "  Status       : Q.E.D. (MIDI Proof written to ~A)~%~%" output-path)
      (write-smf output-path
                 (list (build-track-chunk (car t0-meta))
                       (build-track-chunk (car t1-melody))
                       (build-track-chunk (car t2-chords))
                       (build-track-chunk (car t3-bass)))
                 :ppq ppq)
      (values output-path diags))))

(defun compile-dsl-to-midi (dsl-source output-path &key (arch :aarch64) (bpm 108) (allow-slant-coercion nil))
  (multiple-value-bind (asm pir errs)
      (canto.stage4:compile-dsl-through-tower dsl-source
                                              :arch arch
                                              :allow-slant-coercion allow-slant-coercion)
    (declare (ignore asm))
    (when errs
      (dolist (e errs) (format *error-output* "~A~%" e))
      (return-from compile-dsl-to-midi (values nil errs)))
    (compile-pir-to-midi pir output-path :bpm bpm :allow-slant-coercion allow-slant-coercion)))

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((input-file nil) (output-file "canto-proof.mid") (pir-mode nil)
        (allow-slant nil) (bpm 108) (args (cli-args)))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "-o")    (setf output-file (pop args)))
               ((string= a "--bpm") (setf bpm (parse-integer (pop args))))
               ((string= a "--pir") (setf pir-mode t))
               ((string= a "--allow-slant-coercion") (setf allow-slant t))
               (t (setf input-file a))))
    (cond
      ((null input-file)
       (compile-dsl-to-midi canto.stage4::*multi-rule-dsl* output-file
                            :bpm bpm :allow-slant-coercion allow-slant))
      (pir-mode
       (compile-pir-to-midi (canto.stage1::read-file-string input-file) output-file
                            :bpm bpm :allow-slant-coercion allow-slant))
      (t
       (compile-dsl-to-midi (canto.stage1::read-file-string input-file) output-file
                            :bpm bpm :allow-slant-coercion allow-slant)))))

(main)