;;;; canto-stage5.lisp — CANTO Stage 5: Acoustic Binary Attestation MIDI Emitter v3 (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Compiler-to-Music Mapping:
;;;;   - Rhyme Phonetics (IPA)   -> Tonic Pitch Class (Z_12)
;;;;   - Compute vs Control Ops  -> Mode (Major / Minor)
;;;;   - Line Opcode Signatures  -> Neo-Riemannian Tonnetz Walk (P, L, R, Hexatonic Pole H=LPL)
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
    (unless (find-package '#:canto.stage1) (load-without-main "canto-stage1.lisp"))))

(defpackage #:canto.stage5
  (:use #:cl)
  (:export #:compile-pir-to-midi
           #:triad-pitch-classes
           #:plr-transform
           #:plr-hexatonic-pole
           #:apply-plr-word
           #:shortest-plr-path
           #:tymoczko-l1-distance
           #:gradus-suavitatis
           #:vertical-gradus
           #:euclidean-rhythm
           #:maximally-even-scale
           #:voice-triad-parsimonious
           #:chord-local-scale
           #:stanza-function-group
           #:run-stage5-tests))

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
  "Apply Neo-Riemannian involution (:P :L :R) or Hexatonic Pole (:H = LPL) in D_12."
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
      (:H (plr-hexatonic-pole tr)))))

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

(defun triad-equal-p (t1 t2)
  (and (= (mod (triad-root t1) 12) (mod (triad-root t2) 12))
       (eq (triad-mode t1) (triad-mode t2))))

(defun apply-plr-word (tr ops)
  "Apply a sequence of D_12 generators (:P :L :R :H) to TR."
  (let ((cur tr))
    (dolist (op ops cur)
      (setf cur (plr-transform cur op)))))

(defun parse-plr-seal (seal-str)
  "Parse a compact seal string like \"LP\" or \"id\" into a list of PLR keywords."
  (let ((s (string-upcase (canto.stage1::trim-ws (or seal-str "")))))
    (cond
      ((or (zerop (length s)) (string= s "ID") (string= s "-")) nil)
      (t (loop for ch across s
               collect (ecase ch
                         (#\P :P)
                         (#\L :L)
                         (#\R :R)
                         (#\H :H)))))))

(defun format-plr-seal (ops)
  (if (null ops)
      "id"
      (with-output-to-string (out)
        (dolist (op ops)
          (write-string (symbol-name op) out)))))

(defun shortest-plr-path (start-tr target-tr)
  "BFS on the 24-triad D_12 Tonnetz Cayley graph to find the shortest resolving word."
  (when (triad-equal-p start-tr target-tr)
    (return-from shortest-plr-path nil))
  (let ((visited (make-hash-table :test #'equal))
        (queue (list (cons start-tr nil))))
    (setf (gethash (cons (mod (triad-root start-tr) 12) (triad-mode start-tr)) visited) t)
    (loop while queue
          for (cur . path) = (pop queue)
          do (dolist (op '(:P :L :R :H))
               (let* ((nxt (plr-transform cur op))
                      (key (cons (mod (triad-root nxt) 12) (triad-mode nxt)))
                      (npath (append path (list op))))
                 (when (triad-equal-p nxt target-tr)
                   (return-from shortest-plr-path npath))
                 (unless (gethash key visited)
                   (setf (gethash key visited) t)
                   (setf queue (append queue (list (cons nxt npath))))))))))

;;; Canonical 5-limit Just Intonation ratios (numerator . denominator) for semitones 0..11
(defparameter *ji-5limit-ratios*
  #((1 . 1)    ; 0: unison / octave
    (16 . 15)  ; 1: minor 2nd
    (9 . 8)    ; 2: major 2nd
    (6 . 5)    ; 3: minor 3rd
    (5 . 4)    ; 4: major 3rd
    (4 . 3)    ; 5: perfect 4th
    (45 . 32)  ; 6: tritone
    (3 . 2)    ; 7: perfect 5th
    (8 . 5)    ; 8: minor 6th
    (5 . 3)    ; 9: major 6th
    (9 . 5)    ; 10: minor 7th
    (15 . 8))) ; 11: major 7th

(defun vertical-gradus (midi-pitches)
  "Compute octave-aware Euler's Gradus Suavitatis over the composite 5-limit JI ratio of MIDI-PITCHES.
Preserves octave factors (2^k) so Gamma(2) = 2 for an octave rather than collapsing mod 12."
  (if (null midi-pitches)
      1
      (let* ((base (reduce #'min midi-pitches))
             (offsets (remove-duplicates (mapcar (lambda (p) (- p base)) midi-pitches)))
             (ratios (mapcar (lambda (off)
                               (multiple-value-bind (octs rem) (floor off 12)
                                 (let ((base-nd (aref *ji-5limit-ratios* rem)))
                                   (cons (* (car base-nd) (ash 1 octs)) (cdr base-nd)))))
                             offsets))
             (common-den (reduce #'lcm (mapcar #'cdr ratios) :initial-value 1))
             (scaled (mapcar (lambda (nd) (* (car nd) (truncate common-den (cdr nd)))) ratios))
             (g (reduce #'gcd scaled))
             (reduced (mapcar (lambda (x) (truncate x g)) scaled))
             (composite-n (reduce #'lcm reduced :initial-value 1)))
        (gradus-suavitatis composite-n))))

(defun triad-gradus (tr)
  "Compute Euler's Gradus Suavitatis for an isolated triad."
  (vertical-gradus (triad-pitch-classes tr)))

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

(defun me-scale-phase (d mode)
  "Select the Clough-Douthett phase for ME(d, 12) so the tonic triad is always contained:
  ME(5, 12): phase 0 = Major Pentatonic (0 2 4 7 9), phase 3 = Minor Pentatonic (0 3 5 7 10)
  ME(7, 12): phase 5 = Ionian (0 2 4 5 7 9 11), phase 2 = Aeolian (0 2 3 5 7 8 10)
  ME(8, 12): phase 0 = Half-Whole Octatonic (0 1 3 4 6 7 9 10, contains both major & minor triads)."
  (case d
    (5 (if (eq mode :major) 0 3))
    (7 (if (eq mode :major) 5 2))
    (8 0)
    (otherwise 0)))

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

(defun next-scale-neighbor (pitch allowed-pcs &key (dir 1) (min-p 62) (max-p 81))
  "Find the closest strictly higher (dir>0) or lower (dir<0) pitch in ALLOWED-PCS."
  (let ((found nil))
    (if (> dir 0)
        (loop for p from (1+ pitch) to max-p
              when (member (mod p 12) allowed-pcs)
                do (setf found p) (return))
        (loop for p from (1- pitch) downto min-p
              when (member (mod p 12) allowed-pcs)
                do (setf found p) (return)))
    (or found
        ;; At range boundary, step in the opposite direction instead of colliding on PITCH
        (if (> dir 0)
            (loop for p from (1- pitch) downto min-p
                  when (member (mod p 12) allowed-pcs)
                    do (return p))
            (loop for p from (1+ pitch) to max-p
                  when (member (mod p 12) allowed-pcs)
                    do (return p)))
        (if (< pitch max-p) (1+ pitch) (1- pitch)))))

(defun fux-resolve-parallel (prev-mel cur-mel prev-bass cur-bass allowed-pcs)
  "Veto true parallel 5ths (7 -> 7) and parallel octaves/unisons (0 -> 0) in similar motion."
  (let* ((mel-dir  (signum (- cur-mel prev-mel)))
         (bass-dir (signum (- cur-bass prev-bass)))
         (prev-int (mod (- prev-mel prev-bass) 12))
         (cur-int  (mod (- cur-mel cur-bass) 12)))
    (if (and (/= mel-dir 0)
             (= mel-dir bass-dir)
             (or (and (= prev-int 0) (= cur-int 0))
                 (and (= prev-int 7) (= cur-int 7))))
        (let* ((contrary-target (- prev-mel (* 2 mel-dir)))
               (safe-pcs (remove-if (lambda (pc)
                                      (let ((iv (mod (- pc (mod cur-bass 12)) 12)))
                                        (or (= iv 0) (= iv 7))))
                                    allowed-pcs))
               (pool (or safe-pcs allowed-pcs)))
          (values (nearest-midi-pitch contrary-target pool :min-p 62 :max-p 81) t))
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
            ((member m '("add" "mul" "fadd" "f80op" "shl" "lea") :test #'string=) (incf math-ops))
            ((member m '("cmp" "test" "br" "call" "sub" "xor" "neg" "fneg" "not" "bswap") :test #'string=) (incf ctrl-ops))))))
    (if (> math-ops ctrl-ops) :major :minor)))

(defun line-token-hash (ln)
  "Deterministic polynomial hash over every opcode and operand token in LN.
Ensures constant, register, or branch-target tampering alters the D_12 Tonnetz walk."
  (let ((h 2166136261))
    (dolist (op (canto.stage1::pir-line-ops ln))
      (dolist (tok (canto.stage1::pir-op-tokens op))
        (loop for ch across (string-downcase tok)
              do (setf h (logand #xFFFFFFFF (* (logxor h (char-code ch)) 16777619))))
        (setf h (logand #xFFFFFFFF (* (logxor h #xFF) 16777619)))))
    h))

(defun line-to-plr-word (ln)
  "Map LN's opcodes and operand digest to a non-canceling 2-move D_12 word (12 distinct moves/line).
Reduces single-line constant-tamper collision rate from 25% (mod 4) to ~8.3%."
  (let* ((ops (mapcar (lambda (o) (string-downcase (canto.stage1::pir-op-opcode o)))
                      (canto.stage1::pir-line-ops ln)))
         (h (line-token-hash ln))
         (base-idx (cond
                     ((some (lambda (m) (member m '("div" "fdiv") :test #'string=)) ops) 3)
                     ((some (lambda (m) (member m '("mul" "fadd" "fsub" "fmul" "f80op" "f80cvt" "memcpy" "memzero") :test #'string=)) ops) 1)
                     ((some (lambda (m) (member m '("br" "call") :test #'string=)) ops) 2)
                     ((some (lambda (m) (member m '("xor" "and" "cmp" "test" "cmov" "neg" "fneg" "not" "bswap" "cast" "fcvt") :test #'string=)) ops) 0)
                     (t 2)))
         (gens #(:P :L :R :H))
         (i1 (mod (+ base-idx (mod h 4)) 4))
         ;; Second generator strictly differs from first so X*X = id never self-cancels
         (i2 (mod (+ i1 1 (mod (ash h -2) 3)) 4)))
    (list (aref gens i1) (aref gens i2))))

(defun line-to-plr-op (ln)
  "Return the primary D_12 generator for LN."
  (first (line-to-plr-word ln)))

(defun stanza-has-slant-p (stanza diags)
  (let ((name (canto.stage1::pir-stanza-name stanza)))
    (some (lambda (d)
            (and (string= (canto.stage1::diagnostic-code d) "W0104")
                 (string= (canto.stage1::diagnostic-stanza d) name)))
          diags)))

(defun build-stanza-chords (stanza diags &key (expected-seal nil expected-seal-supplied-p))
  "Derive an unforced D_12 Tonnetz walk from stanza phonetics, opcodes, and operands.
In signing mode (EXPECTED-SEAL not supplied), computes the exact algebraic inverse seal
in D_12 that resolves back to TONIC (dc = 0).
In verification mode (EXPECTED-SEAL supplied), applies EXPECTED-SEAL to the walked end
triad without forcing closure: tampering leaves final-triad != tonic (dc != 0)."
  (let* ((tonic-pc (rhyme-tail-to-tonic-pc stanza))
         (mode     (stanza-initial-mode stanza))
         (tonic    (make-triad :root tonic-pc :mode mode))
         (lines    (canto.stage1::pir-stanza-lines stanza))
         (slant-p  (stanza-has-slant-p stanza diags))
         (cur      tonic)
         (chords   '())
         (moves    '()))
    (dolist (ln lines)
      (let ((word (line-to-plr-word ln)))
        (setf cur (apply-plr-word cur word))
        (push cur chords)
        (push (format-plr-seal word) moves)))
    (setf chords (nreverse chords)
          moves  (nreverse moves))
    (when (and slant-p (>= (length chords) 3))
      (setf (third chords) (plr-transform (third chords) :P))
      (setf cur (plr-transform cur :P))
      (setf moves (append moves (list "[P-cast]"))))
    (let* ((computed-seal (shortest-plr-path cur tonic))
           (seal-ops (if expected-seal-supplied-p
                         (parse-plr-seal expected-seal)
                         computed-seal))
           (final-triad (apply-plr-word cur seal-ops))
           (closed-p (triad-equal-p final-triad tonic))
           (seal-str (format-plr-seal seal-ops)))
      (values chords
              (format nil "id -> ~{~A~^ -> ~} -> [seal:~A]" moves seal-str)
              tonic
              final-triad
              seal-str
              closed-p))))

(defun opcode-contour-bias (opcode)
  (let ((op (string-downcase opcode)))
    (cond
      ((string= op "xor")     -2) ((string= op "add")      2)
      ((string= op "sub")     -3) ((string= op "and")      1)
      ((string= op "shl")      4) ((string= op "cmp")     -1) ((string= op "test")   -1)
      ((string= op "neg")     -2) ((string= op "fneg")    -2)
      ((string= op "not")     -1) ((string= op "bswap")    2)
      ((string= op "cast")     1) ((string= op "fcvt")     1) ((string= op "lea")     1)
      ((string= op "load")     3) ((string= op "store")   -2)
      ((string= op "f80load")  3) ((string= op "f80store") -2) ((string= op "f80mov")  1)
      ((string= op "f80op")    4) ((string= op "f80neg")  -2) ((string= op "f80cvt")  1)
      ((string= op "memcpy")   2) ((string= op "memzero") -2)
      ((string= op "mul")      5) ((string= op "div")     -4)
      ((string= op "fadd")     3) ((string= op "fsub")    -2)
      ((string= op "fmul")     5) ((string= op "fdiv")    -4)
      ((string= op "cmov")     1) ((string= op "br")      -1)
      ((string= op "call")     4) (t 0))))

(defun voice-triad-close (tr &key (center 55))
  (sort (mapcar (lambda (pc) (nearest-midi-pitch center (list pc) :min-p 48 :max-p 67))
                (triad-pitch-classes tr))
        #'<))

(defun all-midi-in-range (pc min-p max-p)
  (loop for p from min-p to max-p
        when (= (mod p 12) (mod pc 12))
          collect p))

(defun voice-triad-parsimonious (tr prev-voiced &key (min-p 48) (max-p 69))
  "Find the non-crossing 3-voice realization (v1 < v2 < v3) of TR in [MIN-P..MAX-P]
that minimizes total L1 voice-leading distance from PREV-VOICED (tying common tones)."
  (if (or (null prev-voiced) (/= (length prev-voiced) 3))
      (voice-triad-close tr :center 57)
      (destructuring-bind (p1 p2 p3) prev-voiced
        (destructuring-bind (c1 c2 c3) (triad-pitch-classes tr)
          (let ((perms (list (list c1 c2 c3) (list c1 c3 c2)
                             (list c2 c1 c3) (list c2 c3 c1)
                             (list c3 c1 c2) (list c3 c2 c1)))
                (best nil)
                (best-cost 999999))
            (dolist (perm perms)
              (let ((cands1 (all-midi-in-range (first perm) min-p max-p))
                    (cands2 (all-midi-in-range (second perm) min-p max-p))
                    (cands3 (all-midi-in-range (third perm) min-p max-p)))
                (dolist (v1 cands1)
                  (dolist (v2 cands2)
                    (when (< v1 v2)
                      (dolist (v3 cands3)
                        (when (< v2 v3)
                          (let ((cost (+ (abs (- v1 p1))
                                         (abs (- v2 p2))
                                         (abs (- v3 p3))
                                         ;; Slight preference for balanced spacing (<= 14 semitones span)
                                         (if (> (- v3 v1) 16) 4 0))))
                            (when (< cost best-cost)
                              (setf best-cost cost
                                    best (list v1 v2 v3)))))))))))
            (or best (voice-triad-close tr :center 57)))))))

(defun chord-local-scale (tr me-d)
  "Derive a Clough-Douthett ME(ME-D, 12) passing scale anchored to TR's own root & mode,
preventing chromatic clashes between melody passing tones and a modulated Tonnetz triad."
  (let ((phase (me-scale-phase me-d (triad-mode tr))))
    (maximally-even-scale (triad-root tr) me-d :phase phase)))

(defun stanza-function-group (stanza-name)
  "Extract the owning C function name from a CANTO stanza label (e.g. 'sum8_entry_s1' -> 'sum8')."
  (let* ((s (or stanza-name "anon"))
         (markers '("_entry" "_ritornello" "_then_" "_else_" "_endif_" "_loop_" "_body_" "_done_"
                    "_for_" "_do_" "_sw_" "_tern_" "_land_" "_lor_" "_clbl_" "_s0" "_s1"
                    "_s2" "_s3" "_s4" "_s5" "_s6" "_s7" "_s8" "_s9"))
         (cut (length s)))
    (dolist (mk markers)
      (let ((pos (search mk s :test #'char-equal)))
        (when (and pos (> pos 0) (< pos cut))
          (setf cut pos))))
    (subseq s 0 cut)))

(defun stanza-role-kind (stanza-name)
  "Classify stanza control-flow role for motific transformation: :ritornello, :prime, :inverted, or :retrograde."
  (let ((s (string-downcase (or stanza-name ""))))
    (cond
      ((search "ritornello" s) :ritornello)
      ((or (search "_loop_" s) (search "_for_" s) (search "_do_" s)) :retrograde)
      ((or (search "_then_" s) (search "_else_" s) (search "_sw_" s) (search "_tern_" s)) :inverted)
      (t :prime))))

(defun modulate-related-key (home-triad stanza-offset is-last-in-fn &optional is-ritornello-p)
  "Keep stanzas within a function in closely related tonalities (I -> V -> vi/III -> IV -> I).
Ritornello refrains always return to the function's home tonic (concerto grosso tutti)."
  (let ((r (triad-root home-triad))
        (m (triad-mode home-triad)))
    (if (or is-ritornello-p is-last-in-fn (zerop stanza-offset))
        home-triad
        (case (mod stanza-offset 4)
          (1 (make-triad :root (mod (+ r 7) 12) :mode m))                                    ; Dominant (V / v)
          (2 (if (eq m :major)
                 (make-triad :root (mod (+ r 9) 12) :mode :minor)                             ; Relative minor (vi)
                 (make-triad :root (mod (+ r 3) 12) :mode :major)))                           ; Relative major (III)
          (3 (make-triad :root (mod (+ r 5) 12) :mode m))                                    ; Subdominant (IV / iv)
          (otherwise home-triad)))))

(defun derive-function-motif (fn-name)
  "Hash FN-NAME into a singable 4-beat baroque subject (small stepwise/triadic intervals)."
  (let ((h 2166136261)
        (pool #(-2 -1 0 1 2 3 -3 1)))
    (loop for ch across (or fn-name "canto")
          do (setf h (logand #xFFFFFFFF (* (logxor h (char-code ch)) 16777619))))
    (vector (aref pool (mod h 8))
            (aref pool (mod (ash h -3) 8))
            (aref pool (mod (ash h -6) 8))
            (aref pool (mod (ash h -9) 8)))))

(defun motif-step-for-beat (motif role beat-idx)
  "Fetch the beat's melodic interval under :ritornello, :prime, :inverted, or :retrograde transformation."
  (let ((idx (mod beat-idx (length motif))))
    (ecase role
      ((:prime :ritornello) (aref motif idx))
      (:inverted            (- (aref motif idx)))
      (:retrograde          (aref motif (- (1- (length motif)) idx))))))

(defun choose-walking-bass (chord prev-bass mel-dir &key (min-p 36) (max-p 52))
  "Select root or 1st-inversion (3rd) bass note in [MIN-P..MAX-P] favoring stepwise & contrary motion."
  (let* ((pcs (triad-pitch-classes chord))
         (root-pc (first pcs))
         (third-pc (second pcs))
         (cands (append (all-midi-in-range root-pc min-p max-p)
                        (all-midi-in-range third-pc min-p max-p)))
         (best nil)
         (best-score 999999))
    (dolist (p cands)
      (let* ((dist (abs (- p prev-bass)))
             (b-dir (signum (- p prev-bass)))
             (is-inv (= (mod p 12) third-pc))
             (score (+ dist
                       (if (and (/= mel-dir 0) (= b-dir mel-dir)) 3 0) ; prefer contrary motion
                       (if is-inv 1 0)                                 ; slight preference for root
                       (if (> dist 7) 6 0))))                          ; avoid big bass leaps
        (when (< score best-score)
          (setf best-score score best p))))
    (or best (+ 36 root-pc))))

(defun pir-op-is-pad-p (op)
  "True if OP is a prosodic padding instruction (uses %pad operand)."
  (some (lambda (tok) (string-equal (canto.stage1::clean-identifier tok) "pad"))
        (cdr (canto.stage1::pir-op-tokens op))))

(defun emit-authentic-cadence (t1-melody t2-chords t3-bass cur-tick bar
                               tonic final-triad prev-voiced prev-bass last-melody closed-p)
  "Emit a 2-bar baroque authentic cadence:
  Bar 1: Dominant 7th (V7) with a 4-3 suspension resolving on beat 3.
  Bar 2: Resolution to FINAL-TRIAD (matches TONIC iff dc = 0; tampered dc != 0 produces clash).
Returns (values new-tick new-voiced new-bass new-mel cadence-gradus)."
  (let* ((half (truncate bar 2))
         (dom-root (mod (+ (triad-root tonic) 7) 12))
         (dom-triad (make-triad :root dom-root :mode :major))
         (dom-voiced (voice-triad-parsimonious dom-triad prev-voiced))
         (dom-bass (choose-walking-bass dom-triad prev-bass 0))
         (dom-7th-pc (mod (+ dom-root 10) 12))
         (susp-4th-pc (mod (+ dom-root 5) 12))
         (res-3rd-pc (mod (+ dom-root 4) 12))
         ;; Bar 1: V7 with 4-3 suspension in melody (beat 1-2 = 4th, beat 3-4 = leading tone 3rd)
         (susp-mel (nearest-midi-pitch last-melody (list susp-4th-pc) :min-p 62 :max-p 79))
         (res-mel  (nearest-midi-pitch (1- susp-mel) (list res-3rd-pc) :min-p 62 :max-p 79))
         (dom-7th-voice (nearest-midi-pitch (second dom-voiced) (list dom-7th-pc) :min-p 50 :max-p 67)))
    ;; Bar 1: Dominant 7th pad + bass + 4-3 suspension melody
    (dolist (p dom-voiced)
      (add-note t2-chords cur-tick (- bar 20) 1 p 56))
    (add-note t2-chords (+ cur-tick half) (- half 20) 1 dom-7th-voice 50)
    (add-note t3-bass cur-tick (- half 15) 2 dom-bass 80)
    (add-note t3-bass (+ cur-tick half) (- half 15) 2
              (nearest-midi-pitch dom-bass (list dom-root) :min-p 36 :max-p 48) 78)
    (add-note t1-melody cur-tick (- half 15) 0 susp-mel 86)
    (add-note t1-melody (+ cur-tick half) (- half 15) 0 res-mel 90)
    ;; Bar 2: Resolution to FINAL-TRIAD
    (let* ((bar2-tick (+ cur-tick bar))
           (final-voiced (voice-triad-parsimonious final-triad dom-voiced))
           (final-bass (+ 36 (triad-root tonic)))
           (final-mel (nearest-midi-pitch res-mel
                                          (list (triad-root final-triad))
                                          :min-p 62 :max-p 79))
           (cadence-vg (vertical-gradus (cons final-bass (cons final-mel final-voiced)))))
      (add-note t1-melody bar2-tick (- bar 20) 0 final-mel (if closed-p 92 108))
      (dolist (p final-voiced)
        (add-note t2-chords bar2-tick (- bar 20) 1 p (if closed-p 58 76)))
      (add-note t3-bass bar2-tick (- bar 20) 2 final-bass 84)
      (values (+ bar2-tick bar) final-voiced final-bass final-mel cadence-vg))))

(defun emit-half-cadence (t1-melody t2-chords t3-bass cur-tick bar
                          tonic prev-voiced prev-bass last-melody)
  "Emit a 1-bar baroque half-cadence resting on Dominant (V) at loop-exit boundaries,
preserving forward harmonic momentum toward the function's final authentic cadence.
Returns (values new-tick new-voiced new-bass new-mel cadence-gradus)."
  (let* ((half (truncate bar 2))
         (dom-root (mod (+ (triad-root tonic) 7) 12))
         (dom-triad (make-triad :root dom-root :mode :major))
         (dom-voiced (voice-triad-parsimonious dom-triad prev-voiced))
         (dom-bass (choose-walking-bass dom-triad prev-bass 0))
         (dom-mel (nearest-midi-pitch last-melody (triad-pitch-classes dom-triad)
                                      :min-p 62 :max-p 79))
         (cadence-vg (vertical-gradus (cons dom-bass (cons dom-mel dom-voiced)))))
    (dolist (p dom-voiced)
      (add-note t2-chords cur-tick (max 20 (- bar 20)) 1 p 54))
    (add-note t3-bass cur-tick (max 20 (- half 15)) 2 dom-bass 78)
    (add-note t3-bass (+ cur-tick half) (max 20 (- half 15)) 2
              (nearest-midi-pitch dom-bass (list dom-root) :min-p 36 :max-p 48) 72)
    (add-note t1-melody cur-tick (max 20 (- bar 25)) 0 dom-mel 82)
    (values (+ cur-tick bar) dom-voiced dom-bass dom-mel cadence-vg)))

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

(defun meta-text (text)
  (let ((b (ascii-bytes text)))
    (append (list #xFF #x01) (encode-vlq (length b)) b)))

(defun meta-tempo (bpm)
  (let ((us (round (/ 60000000 bpm))))
    (list #xFF #x51 #x03
          (ldb (byte 8 16) us) (ldb (byte 8 8) us) (ldb (byte 8 0) us))))

(defun meta-time-sig (num den-pow2)
  "SMF Time Signature meta event for NUM / 2^DEN-POW2 (den-pow2=2 -> /4, den-pow2=3 -> /8)."
  (list #xFF #x58 #x04 (logand num #xFF) (logand den-pow2 #xFF) #x18 #x08))
(defun meta-time-sig-4-4 () (meta-time-sig 4 2))
(defun meta-time-sig-6-8 () (meta-time-sig 6 3))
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

(defun read-file-bytes (pathname)
  (with-open-file (in pathname :direction :input :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun read-u32-be-vec (buf pos)
  (logior (ash (aref buf pos) 24)
          (ash (aref buf (+ pos 1)) 16)
          (ash (aref buf (+ pos 2)) 8)
          (aref buf (+ pos 3))))

(defun read-vlq-vec (buf pos limit)
  (let ((val 0) (p pos))
    (loop while (< p limit)
          for b = (aref buf p)
          do (incf p)
             (setf val (logior (ash val 7) (logand b #x7F)))
             (when (zerop (logand b #x80))
               (return (values val p))))
    (values val p)))

(defun ascii-match-p (buf pos str)
  (let ((slen (length str)))
    (and (<= (+ pos slen) (length buf))
         (loop for i below slen
               always (= (aref buf (+ pos i)) (char-code (char str i)))))))

(defun bytes-to-ascii (buf start end)
  (let ((s (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (setf (char s j) (code-char (aref buf i))))
    s))

(defun stamp-midi-elf-binding (midi-path text-sha256 text-bytes)
  "Embed a non-musical SMF Track 0 FF 01 Text Meta-Event binding MIDI-PATH to ELF .text SHA-256 and byte length."
  (let* ((buf (read-file-bytes midi-path))
         (n (length buf)))
    (unless (and (>= n 22)
                 (ascii-match-p buf 0 "MThd")
                 (ascii-match-p buf 14 "MTrk"))
      (error "Not a valid SMF MIDI file: ~A" midi-path))
    (let* ((trk0-len (read-u32-be-vec buf 18))
           (trk0-end (min n (+ 22 trk0-len)))
           ;; Strip existing leading CANTO-ELF-BIND event at tick 0 if re-stamping
           (strip-end 22))
      (when (and (< (+ 22 3) trk0-end)
                 (= (aref buf 22) #x00)
                 (= (aref buf 23) #xFF)
                 (= (aref buf 24) #x01))
        (multiple-value-bind (mlen p) (read-vlq-vec buf 25 trk0-end)
          (when (and (<= (+ p mlen) trk0-end)
                     (ascii-match-p buf p "CANTO-ELF-BIND v1 "))
            (setf strip-end (+ p mlen)))))
      (let* ((payload (format nil "CANTO-ELF-BIND v1 .text-sha256=~A .text-bytes=~D"
                              (string-downcase text-sha256) text-bytes))
             (ev-bytes (cons #x00 (meta-text payload)))
             (new-trk0-len (+ (- trk0-len (- strip-end 22)) (length ev-bytes)))
             (len-bytes (u32-be new-trk0-len)))
        (with-open-file (out midi-path :direction :output
                                       :element-type '(unsigned-byte 8)
                                       :if-exists :supersede)
          (write-sequence buf out :start 0 :end 18)
          (dolist (b len-bytes) (write-byte b out))
          (dolist (b ev-bytes) (write-byte b out))
          (write-sequence buf out :start strip-end :end n))
        payload))))

(defun extract-midi-elf-binding (midi-path)
  "Extract (values sha256 text-bytes raw-payload) from SMF Track 0 FF 01 CANTO-ELF-BIND meta-event, or NIL."
  (let* ((buf (read-file-bytes midi-path))
         (n (length buf)))
    (unless (and (>= n 22)
                 (ascii-match-p buf 0 "MThd")
                 (ascii-match-p buf 14 "MTrk"))
      (return-from extract-midi-elf-binding (values nil nil "invalid-smf")))
    (let* ((trk0-len (read-u32-be-vec buf 18))
           (trk0-end (min n (+ 22 trk0-len)))
           (p 22))
      (loop while (< p trk0-end)
            do (multiple-value-bind (delta np) (read-vlq-vec buf p trk0-end)
                 (declare (ignore delta))
                 (setf p np))
               (when (>= p trk0-end) (return))
               (let ((b (aref buf p)))
                 (cond
                   ((= b #xFF)
                    (incf p)
                    (when (>= p trk0-end) (return))
                    (let ((mtype (aref buf p)))
                      (incf p)
                      (multiple-value-bind (mlen np) (read-vlq-vec buf p trk0-end)
                        (setf p np)
                        (when (and (= mtype #x01) (<= (+ p mlen) trk0-end))
                          (let ((s (bytes-to-ascii buf p (+ p mlen))))
                            (when (and (>= (length s) 18)
                                       (string= s "CANTO-ELF-BIND v1 " :end1 18))
                              (let ((sha nil) (sz nil))
                                (dolist (tok (canto.stage1::split-char (subseq s 18) #\Space))
                                  (cond
                                    ((and (> (length tok) 13)
                                          (string= tok ".text-sha256=" :end1 13))
                                     (setf sha (string-downcase (subseq tok 13))))
                                    ((and (> (length tok) 12)
                                          (string= tok ".text-bytes=" :end1 12))
                                     (setf sz (parse-integer (subseq tok 12) :junk-allowed t)))))
                                (when (and sha sz)
                                  (return-from extract-midi-elf-binding (values sha sz s)))))))
                        (incf p mlen))))
                   (t (return)))))
      (values nil nil "missing-binding"))))

;;; ---------------------------------------------------------------------------
;;; 5. Full P-IR -> Proof-of-Harmony MIDI Compiler (v2)
;;; ---------------------------------------------------------------------------

(defun emit-nonoverlapping-ornament (track note-tick half-step pitch scale mnem vel)
  "Emit a strictly non-overlapping baroque passing tone or 3-note mordent in the second half-beat."
  (let* ((orn-start (+ note-tick half-step))
         (upper (next-scale-neighbor pitch scale :dir 1 :min-p 62 :max-p 81))
         (use-mordent (or (member mnem '("shl" "xor") :test #'string=)
                          (= (nearest-midi-pitch (1+ pitch) scale :min-p 62 :max-p 81) pitch))))
    (if (and use-mordent (>= half-step 60))
        ;; 3-note baroque upper mordent: upper -> pitch -> upper (strictly non-overlapping)
        (let* ((slice (truncate half-step 3))
               (sub-dur (max 10 (- slice 8)))
               (orn-vel (max 40 (- vel 10))))
          (add-note track orn-start sub-dur 0 upper orn-vel)
          (add-note track (+ orn-start slice) sub-dur 0 pitch (max 40 (- vel 6)))
          (add-note track (+ orn-start (* 2 slice)) (max 10 (- (- half-step (* 2 slice)) 8))
                    0 upper orn-vel))
        (add-note track orn-start (max 15 (- half-step 15))
                  0 upper (max 40 (- vel 12))))))

(defun stanza-meter-kind (lines)
  "Classify stanza dominant poetic meter for Baroque time-signature & timbral realization."
  (cond
    ((some (lambda (ln) (= (length (canto.stage1::pir-line-ops ln)) 6)) lines)
     :anapestic-6-8)
    ((some (lambda (ln)
             (equal (mapcar (lambda (op)
                              (canto.stage1::opcode-stress
                               (string-downcase (canto.stage1::pir-op-opcode op))))
                            (canto.stage1::pir-line-ops ln))
                    '(1 0 0 1)))
           lines)
     :choriambic-4-4)
    (t :iambic-4-4)))

(defun meter-kind-program (mkind)
  "Map stanza meter to Baroque General MIDI lead voice:
  4/4 Iambic     -> 6  (Harpsichord)
  4/4 Choriambic -> 19 (Positiv/Church Organ)
  6/8 Anapestic  -> 24 (Baroque Lute / Acoustic Guitar)."
  (ecase mkind
    (:iambic-4-4     6)
    (:choriambic-4-4 19)
    (:anapestic-6-8  24)))

(defun meter-kind-label (mkind)
  (ecase mkind
    (:iambic-4-4     "4/4 Iambic")
    (:choriambic-4-4 "4/4 Choriambic")
    (:anapestic-6-8  "6/8 Anapestic Gigue")))

(defun format-ts-counts (ts-counts)
  "Format bar time-signature counts sorted by denominator then numerator."
  (let ((pairs '()))
    (maphash (lambda (k v) (push (cons k v) pairs)) ts-counts)
    (setf pairs (sort pairs (lambda (a b)
                              (let ((ka (car a)) (kb (car b)))
                                (if (= (cdr ka) (cdr kb))
                                    (< (car ka) (car kb))
                                    (< (cdr ka) (cdr kb)))))))
    (format nil "~{~A~^, ~}"
            (mapcar (lambda (entry)
                      (format nil "~D/~D=~D" (caar entry) (cdar entry) (cdr entry)))
                    pairs))))

(defun pir-op-is-chord-p (mnem)
  "Return T if P-IR opcode MNEM is a 2-wide SIMD chord (double-stop) instruction."
  (member mnem '("vmov" "vadd" "vsub" "vmul" "vload" "vstore") :test #'string=))

(defun meta-poly-kind (poly-str)
  "Map @meta poly=... tag string to a Stage 5 polyphony keyword."
  (when (and (stringp poly-str) (> (length poly-str) 0))
    (cond
      ((string= poly-str "canon")            :canon)
      ((string= poly-str "fugue")            :fugue)
      ((string= poly-str "dswp-prod")        :dswp-prod)
      ((string= poly-str "dswp-2stage-cons") :dswp-2stage-cons)
      ((string= poly-str "ps-dswp-cons")     :ps-dswp-cons)
      (t nil))))

(defun fn-group-polyphony-kind (fn-group)
  "Return polyphony keyword if FN-GROUP is an outlined multi-core worker, else NIL."
  (cond
    ((and (>= (length fn-group) 14) (string= (subseq fn-group 0 14) "__canto_canon_")) :canon)
    ((and (>= (length fn-group) 14) (string= (subseq fn-group 0 14) "__canto_fugue_")) :fugue)
    ((and (>= (length fn-group) 16) (string= (subseq fn-group 0 16) "__canto_dswp_ps_"))
     (if (and (>= (length fn-group) 3) (string= (subseq fn-group (- (length fn-group) 3)) "_v0"))
         :dswp-prod :ps-dswp-cons))
    ((and (>= (length fn-group) 16) (string= (subseq fn-group 0 16) "__canto_dswp_2s_"))
     (if (and (>= (length fn-group) 3) (string= (subseq fn-group (- (length fn-group) 3)) "_v0"))
         :dswp-prod :dswp-2stage-cons))
    ((and (>= (length fn-group) 13) (string= (subseq fn-group 0 13) "__canto_dswp_")) :fugue)
    (t nil)))

(defun stanza-resolved-fn-group (stanza)
  (or (canto.stage1:pir-stanza-meta-get stanza "fn")
      (stanza-function-group (canto.stage1::pir-stanza-name stanza))))

(defun stanza-resolved-poly-kind (stanza fn-group)
  (or (meta-poly-kind (canto.stage1:pir-stanza-meta-get stanza "poly"))
      (fn-group-polyphony-kind fn-group)))

(defun stanza-resolved-role (stanza)
  (let ((mr (canto.stage1:pir-stanza-meta-get stanza "role")))
    (cond
      ((and mr (string= mr "ritornello")) :ritornello)
      ((and mr (string= mr "loop"))       :retrograde)
      ((and mr (string= mr "branch"))     :inverted)
      ((and mr (string= mr "epilogue"))   :prime)
      (t (stanza-role-kind (canto.stage1::pir-stanza-name stanza))))))

(defun stanza-resolved-loop-depth (stanza)
  (let ((d (canto.stage1:pir-stanza-meta-get stanza "depth")))
    (if d (or (parse-integer d :junk-allowed t) 0) 0)))

(defun stanza-resolved-calls (stanza)
  (let ((c (canto.stage1:pir-stanza-meta-get stanza "calls")))
    (if c (or (parse-integer c :junk-allowed t) 0) 0)))

(defun stanza-raw-role (stanza)
  (canto.stage1:pir-stanza-meta-get stanza "role"))

(defun calls-orchestration-tier (call-cnt)
  "Classify function call-graph weight into Baroque orchestration texture:
  0      -> :chamber    (intimate leaf kernel: Slow Strings + Cello)
  1..2   -> :concertino (small ensemble: String Ensemble + Cello)
  >= 3   -> :tutti      (concerto grosso dispatcher: String Ensemble + Contrabass)."
  (cond
    ((>= call-cnt 3) :tutti)
    ((>= call-cnt 1) :concertino)
    (t :chamber)))

(defun fugue-voice-shift (fn-group)
  "Derive a contrapuntal transposition interval (in semitones) from a fugue voice suffix _vK."
  (let* ((pos (search "_v" fn-group :from-end t))
         (vid (if pos (or (parse-integer fn-group :start (+ pos 2) :junk-allowed t) 0) 0)))
    (case (mod vid 3)
      (0 7)    ; Answer at the 5th
      (1 -5)   ; Subdominant countersubject
      (otherwise 12)))) ; Octave stretto

(defun compile-pir-to-midi (pir-text output-path &key (bpm 108) (allow-slant-coercion nil) (expected-seals nil) (isa :fixed32) (meter-mode :strict) (quiet nil))
  (multiple-value-bind (ok diags)
      (canto.stage1:verify-pir pir-text :allow-slant-coercion allow-slant-coercion :isa isa)
    (unless ok
      (dolist (d diags) (format *error-output* "~A~%" (canto.stage1::format-diagnostic d)))
      (format *error-output* "Harmonic Proof ABORTED: Homological boundary dc != 0.~%")
      (return-from compile-pir-to-midi (values nil diags)))
    (let* ((stanzas (canto.stage1:parse-pir pir-text))
           (soft-p (eq meter-mode :soft))
           (ppq 480) (beat ppq) (eighth (truncate beat 2)) (bar (* 4 beat))
           (t0-meta   (list (list (make-midi-ev :tick 0 :order 1
                                                :bytes (meta-track-name
                                                        (if soft-p
                                                            "CANTO Proof-of-Harmony v4 (honest soft)"
                                                            "CANTO Proof-of-Harmony v4 (strict)")))
                                  (make-midi-ev :tick 0 :order 1 :bytes (meta-tempo bpm)))))
           (t1-melody (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Cantus Firmus (Harpsichord)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 0 6)))))
           (t2-chords (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Tonnetz Pad (Strings)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 1 48)))))
           (t3-bass   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Euclidean Continuo (Cello)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 2 42)))))
           (t4-poly   (list (list (make-midi-ev :tick 0 :order 1 :bytes (meta-track-name "Polyphonic Answer (Violin)"))
                                  (make-midi-ev :tick 0 :order 1 :bytes (ev-program-change 3 40)))))
           (cur-tick 0)
           (cur-ts-num nil)
           (cur-ts-den nil)
           (cur-mel-prog 6)
           (cur-chord-prog 48)
           (cur-bass-prog 42)
           (last-melody 69)
           (prev-bass 40)
           (prev-voiced nil)
           (total-gradus 0)
           (peak-gradus 0)
           (beat-samples 0)
           (total-vl-move 0)
           (vl-transitions 0)
           (total-ornaments 0)
           (total-chords 0)
           (total-ritornellos 0)
           (total-ritornello-tutti 0)
           (total-poly-notes 0)
           (total-ostinato-bars 0)
           (total-diminution-notes 0)
           (total-half-cadences 0)
           (cnt-chamber 0)
           (cnt-concertino 0)
           (cnt-tutti 0)
           (has-cfg-meta-p nil)
           (poly-canon-groups (make-hash-table :test #'equal))
           (poly-fugue-groups (make-hash-table :test #'equal))
           (poly-dswp-2s-groups (make-hash-table :test #'equal))
           (poly-ps-dswp-groups (make-hash-table :test #'equal))
           (total-mel-beats 0)
           (cnt-iambic 0)
           (cnt-choriamb 0)
           (cnt-anapestic 0)
           (elided-pads 0)
           (elided-bars 0)
           (ts-counts (make-hash-table :test #'equal))
           (fn-home-keys (make-hash-table :test #'equal))
           (fn-stanza-idx (make-hash-table :test #'equal))
           (all-seals '())
           (all-closed-p t))
      (flet ((ensure-time-sig (num den-pow2)
               (unless (and cur-ts-num (= cur-ts-num num) (= cur-ts-den den-pow2))
                 (push (make-midi-ev :tick cur-tick :order 1
                                     :bytes (meta-time-sig num den-pow2))
                       (car t0-meta))
                 (setf cur-ts-num num
                       cur-ts-den den-pow2))))
        (unless quiet
          (format t "~%=== CANTO Stage 5 v4: Baroque Contrapuntal & Harmonic Attestation (~A) ===~%"
                  (if soft-p "honest soft" "strict")))
        (loop for rest-stz on stanzas
              for stanza = (car rest-stz)
              for next-stanza = (cadr rest-stz)
              for s-idx from 0
              for sname = (canto.stage1::pir-stanza-name stanza)
              for fn-group = (stanza-resolved-fn-group stanza)
              for poly-kind = (stanza-resolved-poly-kind stanza fn-group)
              for next-fn-group = (when next-stanza (stanza-resolved-fn-group next-stanza))
              for is-last-in-fn = (or (null next-stanza) (not (string= fn-group next-fn-group)))
              for fn-offset = (let ((n (gethash fn-group fn-stanza-idx 0)))
                                (setf (gethash fn-group fn-stanza-idx) (1+ n))
                                n)
              for motif = (derive-function-motif fn-group)
              for role = (stanza-resolved-role stanza)
              for raw-role = (stanza-raw-role stanza)
              for is-ritornello = (eq role :ritornello)
              for is-entry = (and raw-role (string= raw-role "entry"))
              for loop-depth = (stanza-resolved-loop-depth stanza)
              for next-loop-depth = (if next-stanza (stanza-resolved-loop-depth next-stanza) 0)
              for is-loop-exit = (and (not is-last-in-fn) (> loop-depth 0) (< next-loop-depth loop-depth))
              for call-cnt = (stanza-resolved-calls stanza)
              for orch-tier = (calls-orchestration-tier call-cnt)
              for lines = (canto.stage1::pir-stanza-lines stanza)
              for meter-kind = (stanza-meter-kind lines)
              for has-6op = (eq meter-kind :anapestic-6-8)
              for stanza-bar = (if has-6op (* 6 eighth) bar)
              for total-beats = (* (if has-6op 6 4) (length lines))
              for climax-beat = (round (* 0.618 (max 1 total-beats)))
              for want-prog = (meter-kind-program meter-kind)
              for has-seal = (and expected-seals (< s-idx (length expected-seals)))
              do (when is-ritornello (incf total-ritornellos))
                 (when (canto.stage1:pir-stanza-meta stanza)
                   (setf has-cfg-meta-p t)
                   (ecase orch-tier
                     (:chamber    (incf cnt-chamber))
                     (:concertino (incf cnt-concertino))
                     (:tutti      (incf cnt-tutti)))
                   (let ((want-chord-prog (if (eq orch-tier :chamber) 49 48))
                         (want-bass-prog  (if (eq orch-tier :tutti) 43 42)))
                     (when (/= want-chord-prog cur-chord-prog)
                       (push (make-midi-ev :tick cur-tick :order 1 :bytes (ev-program-change 1 want-chord-prog))
                             (car t2-chords))
                       (setf cur-chord-prog want-chord-prog))
                     (when (/= want-bass-prog cur-bass-prog)
                       (push (make-midi-ev :tick cur-tick :order 1 :bytes (ev-program-change 2 want-bass-prog))
                             (car t3-bass))
                       (setf cur-bass-prog want-bass-prog))))
                 (ecase meter-kind
                   (:iambic-4-4     (incf cnt-iambic))
                   (:choriambic-4-4 (incf cnt-choriamb))
                   (:anapestic-6-8  (incf cnt-anapestic)))
                 (when (/= want-prog cur-mel-prog)
                   (push (make-midi-ev :tick cur-tick :order 1 :bytes (ev-program-change 0 want-prog))
                         (car t1-melody))
                   (setf cur-mel-prog want-prog))
                 (multiple-value-bind (chords plr-word raw-tonic raw-final-triad seal-str closed-p)
                     (if has-seal
                         (build-stanza-chords stanza diags :expected-seal (nth s-idx expected-seals))
                         (build-stanza-chords stanza diags))
                   (push seal-str all-seals)
                   (unless closed-p (setf all-closed-p nil))
                   ;; Function-level tonal anchor: transpose realization into closely related key
                   ;; while preserving exact D12 relative Tonnetz intervals & tamper drift!
                   (let* ((home-key (or (gethash fn-group fn-home-keys)
                                        (setf (gethash fn-group fn-home-keys) raw-tonic)))
                          (target-tonic (modulate-related-key home-key fn-offset is-last-in-fn is-ritornello))
                          (shift (mod (- (triad-root target-tonic) (triad-root raw-tonic)) 12))
                          (tonic (make-triad :root (mod (+ (triad-root raw-tonic) shift) 12)
                                             :mode (triad-mode raw-tonic)))
                          (final-triad (make-triad :root (mod (+ (triad-root raw-final-triad) shift) 12)
                                                   :mode (triad-mode raw-final-triad)))
                          (shifted-chords (mapcar (lambda (c)
                                                    (make-triad :root (mod (+ (triad-root c) shift) 12)
                                                                :mode (triad-mode c)))
                                                  chords)))
                   (multiple-value-bind (me-d trap-cnt) (stanza-me-cardinality stanza)
                     (let* ((euclid-n (if has-6op 6 8))
                            (reg-k (if has-6op
                                       (+ 2 (mod (stanza-unique-reg-count stanza) 4))
                                       (+ 2 (mod (stanza-unique-reg-count stanza) 5))))
                            (euclid (euclidean-rhythm reg-k euclid-n))
                            (stanza-l1 0)
                            (stanza-gradus-sum 0)
                            (stanza-gradus-cnt 0)
                            (stanza-gradus-max 0)
                            (fux-fixes 0))
                       (loop for (c1 c2) on (append (list tonic) shifted-chords (list final-triad))
                             while c2
                             do (incf stanza-l1 (tymoczko-l1-distance c1 c2)))
                       ;; Realize each line as 1 bar (strict: 4/4 or 6/8; soft: honest spliced k/4 or k/8)
                       (loop for ln in lines
                             for l-idx from 0
                             for raw-ops = (canto.stage1::pir-line-ops ln)
                             for ops = (if soft-p (remove-if #'pir-op-is-pad-p raw-ops) raw-ops)
                             for chord = (nth (mod l-idx (length shifted-chords)) shifted-chords)
                             for next-chord = (if (< (1+ l-idx) (length shifted-chords))
                                                  (nth (1+ l-idx) shifted-chords)
                                                  final-triad)
                             for chord-pcs = (triad-pitch-classes chord)
                             for local-scale = (chord-local-scale chord me-d)
                             for voiced = (voice-triad-parsimonious chord prev-voiced)
                             for mel-trend = (motif-step-for-beat motif role l-idx)
                             for bar-bass = (choose-walking-bass chord prev-bass mel-trend)
                             for next-bass = (choose-walking-bass next-chord bar-bass 0)
                             do (when soft-p
                                  (incf elided-pads (- (length raw-ops) (length ops))))
                                (if (and soft-p (null ops))
                                    (incf elided-bars)
                                    (let* ((bar-start cur-tick)
                                           (n-ops (max 1 (length ops)))
                                           (ts-num (if soft-p n-ops (if has-6op 6 4)))
                                           (ts-den (if has-6op 3 2))
                                           (op-step (if soft-p
                                                        (if has-6op eighth beat)
                                                        (truncate stanza-bar n-ops)))
                                           (line-bar (if soft-p (* n-ops op-step) stanza-bar))
                                           (half-step (truncate op-step 2))
                                           (line-euclid-n (if soft-p
                                                              (if has-6op n-ops (* n-ops 2))
                                                              euclid-n))
                                           (eff-reg-k (min line-euclid-n (+ reg-k (min loop-depth 2))))
                                           (line-euclid (if (or (> loop-depth 0)
                                                                (and soft-p (/= line-euclid-n euclid-n)))
                                                            (euclidean-rhythm eff-reg-k line-euclid-n)
                                                            euclid))
                                           (chord-vel (+ (case orch-tier
                                                           (:chamber    48)
                                                           (:concertino 54)
                                                           (:tutti      60))
                                                         (if is-ritornello 10 0)
                                                         (if (and is-entry (zerop l-idx)) 4 0))))
                                      (incf (gethash (cons ts-num (ash 1 ts-den)) ts-counts 0))
                                      (ensure-time-sig ts-num ts-den)
                                      (when (> loop-depth 0) (incf total-ostinato-bars))
                                      (when prev-voiced
                                        (incf total-vl-move
                                              (loop for a in prev-voiced for b in voiced sum (abs (- a b))))
                                        (incf vl-transitions))
                                      ;; Track 2: Parsimonious Tonnetz String Ensemble (textured by call-graph & role)
                                      (dolist (p voiced)
                                        (add-note t2-chords bar-start (max 15 (- line-bar 15)) 1 p chord-vel))
                                      ;; Track 3: Stepwise Walking Continuo Cello / Ostinato (intensified by loop-depth)
                                      (let ((walk-p bar-bass)
                                            (sub-eighth (truncate eighth 2)))
                                        (loop for slot in line-euclid
                                              for e-idx from 0
                                              when (= slot 1)
                                                do (when (> e-idx 0)
                                                     (let ((dir (signum (- next-bass walk-p))))
                                                       (setf walk-p
                                                             (if (zerop dir)
                                                                 (nearest-midi-pitch (+ walk-p (if (evenp e-idx) 2 -2))
                                                                                     local-scale :min-p 36 :max-p 52)
                                                                 (next-scale-neighbor walk-p local-scale
                                                                                      :dir dir :min-p 36 :max-p 52)))))
                                                   (let* ((slot-tick (+ bar-start (* e-idx eighth)))
                                                          (strong-p (or (zerop e-idx) (and has-6op (= e-idx 3))))
                                                          (base-bvel (+ (if strong-p
                                                                            (if is-ritornello 88 82)
                                                                            68)
                                                                        (if (> loop-depth 0) 4 0))))
                                                     (if (and (>= loop-depth 2) (>= sub-eighth 30))
                                                         ;; Nested hot loop (depth >= 2): Baroque rhythmic diminution ostinato
                                                         (let ((sub-dur (max 12 (- sub-eighth 6)))
                                                               (upper-p (nearest-midi-pitch (+ walk-p 7) chord-pcs
                                                                                            :min-p 40 :max-p 58)))
                                                           (add-note t3-bass slot-tick sub-dur 2 walk-p base-bvel)
                                                           (add-note t3-bass (+ slot-tick sub-eighth) sub-dur 2
                                                                     upper-p (max 52 (- base-bvel 10)))
                                                           (incf total-diminution-notes))
                                                         (add-note t3-bass slot-tick
                                                                   (if (> loop-depth 0) (- eighth 16) (- eighth 12))
                                                                   2 walk-p base-bvel))
                                                     ;; Tutti orchestration (calls >= 3): contrabass octave anchor on downbeat
                                                     (when (and (eq orch-tier :tutti) (zerop e-idx))
                                                       (add-note t3-bass slot-tick (max 20 (- eighth 14)) 2
                                                                 (max 28 (- walk-p 12)) 66)))))
                                      ;; Track 1: Cantus Firmus (Harpsichord / Positiv Organ / Baroque Lute by meter)
                                      (loop for op in ops
                                            for b-idx from 0
                                            for global-beat = (+ (* l-idx (if has-6op 6 4))
                                                                 (truncate (* b-idx (if has-6op 6 4)) n-ops))
                                            for mnem = (string-downcase (canto.stage1::pir-op-opcode op))
                                            for stress = (canto.stage1::opcode-stress mnem)
                                            for is-pad = (pir-op-is-pad-p op)
                                            for is-accent = (or (= global-beat climax-beat)
                                                                (and has-6op (or (= b-idx 2) (= b-idx 5)))
                                                                (and (eq meter-kind :choriambic-4-4) (= b-idx 0))
                                                                (member mnem '("call" "br") :test #'string=))
                                            for mstep = (motif-step-for-beat motif role b-idx)
                                            for raw-bias = (max -2 (min 2 (opcode-contour-bias mnem)))
                                            for target = (+ last-melody mstep (truncate raw-bias 2))
                                            for allowed = (if (= stress 1) chord-pcs local-scale)
                                            for raw-pitch = (nearest-midi-pitch target allowed :min-p 62 :max-p 81)
                                            for beat-prev-bass = (if (zerop b-idx) prev-bass bar-bass)
                                            do (incf total-mel-beats)
                                               ;; Breath rest on final unstressed padding beat of a phrase (strict only)
                                               (unless (and is-pad (= stress 0) (= b-idx (- n-ops 2)))
                                                 (multiple-value-bind (pitch fixed-p)
                                                     (fux-resolve-parallel last-melody raw-pitch beat-prev-bass bar-bass allowed)
                                                   (when fixed-p (incf fux-fixes))
                                                   ;; Real 4-voice vertical Euler Gradus Suavitatis on sounding voices
                                                   (let ((vg (vertical-gradus (cons bar-bass (cons pitch voiced)))))
                                                     (incf stanza-gradus-sum vg)
                                                     (incf stanza-gradus-cnt)
                                                     (setf stanza-gradus-max (max stanza-gradus-max vg))
                                                     (incf total-gradus vg)
                                                     (incf beat-samples)
                                                     (setf peak-gradus (max peak-gradus vg)))
                                                   (let* ((orn-p (and (= stress 0) (not is-pad) is-accent))
                                                          (dim-p (and (>= loop-depth 2) (= stress 1) (not is-pad)
                                                                      (not orn-p) (>= op-step 240)))
                                                          (base-v (if (= stress 1) 92 70))
                                                          (vel (phi-velocity base-v global-beat total-beats))
                                                          (note-tick (+ bar-start (* b-idx op-step)))
                                                          (dur (cond
                                                                 ((or orn-p dim-p) (max 15 (- half-step 10)))
                                                                 (is-pad (max 20 (- op-step 6)))
                                                                 (t (max 20 (- op-step 18))))))
                                                     (add-note t1-melody note-tick dur 0 pitch vel)
                                                     ;; Nested hot loop (depth >= 2): consonant harmonic diminution in 2nd half-beat
                                                     (when dim-p
                                                       (let ((dim-pitch (nearest-midi-pitch (+ pitch (if (>= mel-trend 0) 3 -3))
                                                                                            chord-pcs :min-p 62 :max-p 83)))
                                                         (incf total-diminution-notes)
                                                         (add-note t1-melody (+ note-tick half-step)
                                                                   (max 15 (- half-step 12)) 0 dim-pitch
                                                                   (max 46 (- vel 12)))))
                                                     ;; Ritornello Baroque tutti refrain gesture: emphatic octave/unison doubling on stressed non-pad beats
                                                     (when (and is-ritornello (not is-pad) (= stress 1))
                                                       (let ((tutti-p (if (>= (- pitch 12) 55) (- pitch 12) pitch)))
                                                         (incf total-ritornello-tutti)
                                                         (add-note t1-melody note-tick dur 0 tutti-p (max 54 (- vel 8)))))
                                                     ;; Intra-core SIMD Chord: voice 2-wide packed ops as Baroque double stops
                                                     (when (and (not is-pad) (pir-op-is-chord-p mnem))
                                                       (let ((ds-pitch (nearest-midi-pitch (- pitch 4) chord-pcs
                                                                                           :min-p 55 :max-p (max 55 (- pitch 3)))))
                                                         (when (/= ds-pitch pitch)
                                                           (incf total-chords)
                                                           (add-note t1-melody note-tick dur 0 ds-pitch (max 42 (- vel 12))))))
                                                     ;; Multi-core Polyphony: staggered contrapuntal Answer on Track 4 (Ch 3)
                                                     (when (and poly-kind (not is-pad))
                                                       (case poly-kind
                                                         (:canon
                                                          (setf (gethash fn-group poly-canon-groups) t)
                                                          (let ((ans-pitch (nearest-midi-pitch (+ pitch 7) local-scale
                                                                                               :min-p 60 :max-p 86)))
                                                            (incf total-poly-notes)
                                                            (add-note t4-poly (+ note-tick line-bar) dur 3 ans-pitch
                                                                      (max 46 (- vel 10)))))
                                                         (:fugue
                                                          (setf (gethash fn-group poly-fugue-groups) t)
                                                          (let ((ans-pitch (nearest-midi-pitch (+ pitch (fugue-voice-shift fn-group)) local-scale
                                                                                               :min-p 60 :max-p 86)))
                                                            (incf total-poly-notes)
                                                            (add-note t4-poly (+ note-tick (truncate line-bar 2)) dur 3 ans-pitch
                                                                      (max 46 (- vel 10)))))
                                                         (:dswp-prod
                                                          ;; Producer cantus firmus: subtle batch-push cue on beat 0 of each bar
                                                          (when (zerop b-idx)
                                                            (let ((cue-pitch (nearest-midi-pitch (+ 60 (triad-root chord)) chord-pcs
                                                                                                 :min-p 55 :max-p 72)))
                                                              (incf total-poly-notes)
                                                              (add-note t4-poly note-tick (max 20 (- half-step 8)) 3 cue-pitch 56))))
                                                         (:dswp-2stage-cons
                                                          ;; 2-stage FIFO DSWP: 1-bar staggered canon duet in contrary/5th imitation
                                                          (setf (gethash fn-group poly-dswp-2s-groups) t)
                                                          (let* ((shift (if (> mel-trend 0) -5 7))
                                                                 (ans-pitch (nearest-midi-pitch (+ pitch shift) local-scale
                                                                                                :min-p 60 :max-p 86)))
                                                            (incf total-poly-notes)
                                                            (add-note t4-poly (+ note-tick line-bar) dur 3 ans-pitch
                                                                      (max 48 (- vel 8)))))
                                                         (:ps-dswp-cons
                                                          ;; PS-DSWP multi-core consumer: 2-voice parallel stretto / tutti choir
                                                          (setf (gethash fn-group poly-ps-dswp-groups) t)
                                                          (let ((v1-pitch (nearest-midi-pitch (+ pitch 7) local-scale
                                                                                              :min-p 60 :max-p 86))
                                                                (v2-pitch (nearest-midi-pitch (+ pitch 12) chord-pcs
                                                                                              :min-p 64 :max-p 88)))
                                                            (incf total-poly-notes 2)
                                                            (add-note t4-poly (+ note-tick (truncate beat 2)) dur 3 v1-pitch
                                                                      (max 50 (- vel 8)))
                                                            (add-note t4-poly (+ note-tick beat) dur 3 v2-pitch
                                                                      (max 46 (- vel 12)))))))
                                                     (when orn-p
                                                       (incf total-ornaments)
                                                       (emit-nonoverlapping-ornament
                                                        t1-melody note-tick half-step pitch local-scale mnem vel))
                                                     (setf last-melody pitch)))))
                                      (setf prev-voiced voiced
                                            prev-bass bar-bass)
                                      (incf cur-tick line-bar))))
                       ;; Structural Half-Cadence (Dominant V) when exiting a loop into outer code
                       (when (and closed-p is-loop-exit)
                         (ensure-time-sig (if has-6op 6 4) (if has-6op 3 2))
                         (multiple-value-bind (new-tick new-voiced new-bass new-mel cadence-vg)
                             (emit-half-cadence t1-melody t2-chords t3-bass cur-tick stanza-bar
                                                tonic prev-voiced prev-bass last-melody)
                           (incf total-half-cadences)
                           (incf stanza-gradus-sum cadence-vg)
                           (incf stanza-gradus-cnt)
                           (setf stanza-gradus-max (max stanza-gradus-max cadence-vg))
                           (incf total-gradus cadence-vg)
                           (incf beat-samples)
                           (setf peak-gradus (max peak-gradus cadence-vg))
                           (setf cur-tick new-tick
                                 prev-voiced new-voiced
                                 prev-bass new-bass
                                 last-melody new-mel)))
                       ;; Authentic Baroque Cadence (V7 with 4-3 suspension -> I) at function boundaries
                       ;; (or whenever tampering breaks dc != 0, so the clash is always audible!)
                       (when (or is-last-in-fn (not closed-p))
                         (ensure-time-sig (if has-6op 6 4) (if has-6op 3 2))
                         (multiple-value-bind (new-tick new-voiced new-bass new-mel cadence-vg)
                             (emit-authentic-cadence t1-melody t2-chords t3-bass cur-tick stanza-bar
                                                     tonic final-triad prev-voiced prev-bass last-melody closed-p)
                           (incf stanza-gradus-sum cadence-vg)
                           (incf stanza-gradus-cnt)
                           (setf stanza-gradus-max (max stanza-gradus-max cadence-vg))
                           (incf total-gradus cadence-vg)
                           (incf beat-samples)
                           (setf peak-gradus (max peak-gradus cadence-vg))
                           (when poly-kind
                             (let ((cad-pitch (nearest-midi-pitch (+ 72 (triad-root tonic))
                                                                  (triad-pitch-classes tonic)
                                                                  :min-p 64 :max-p 84)))
                               (add-note t4-poly (+ cur-tick (truncate stanza-bar 2))
                                         (max 30 (- (truncate stanza-bar 2) 15))
                                         3 cad-pitch 74)
                               ;; PS-DSWP associative reduction convergence: double closing tonic at the octave
                               (when (eq poly-kind :ps-dswp-cons)
                                 (add-note t4-poly (+ cur-tick (truncate stanza-bar 2))
                                           (max 30 (- (truncate stanza-bar 2) 15))
                                           3 (max 60 (- cad-pitch 12)) 70))))
                           (setf cur-tick new-tick
                                 prev-voiced new-voiced
                                 prev-bass new-bass
                                 last-melody new-mel)))
                       ;; Print Mathematical Certificate for this stanza
                       (unless quiet
                         (let ((drift (tymoczko-l1-distance final-triad tonic)))
                           (format t "Stanza ~D (~A):~%" (1+ s-idx) (canto.stage1::pir-stanza-name stanza))
                           (format t "  Tonnetz Path : ~A -> ~{~A~^ -> ~} -> ~A  [~A]~%"
                                   (format-triad tonic) (mapcar #'format-triad chords)
                                   (format-triad final-triad) plr-word)
                           (format t "  Scale Space  : Clough-Douthett ME(~D, 12) ~A (branch/div density = ~D)~%"
                                   me-d (me-scale-label me-d) trap-cnt)
                           (format t "  Continuo     : Bjorklund E(~D, ~D) = ~A [~A]~%"
                                   reg-k euclid-n euclid (meter-kind-label meter-kind))
                           (format t "  Counterpoint : Fuxian Species II (~D parallel 5th/8ve collisions resolved)~%" fux-fixes)
                           (format t "  Euler Gradus : ~,2F mean / ~D peak (4-voice JI vertical)~%"
                                   (if (> stanza-gradus-cnt 0) (/ stanza-gradus-sum stanza-gradus-cnt) 0.0)
                                   stanza-gradus-max)
                           (if closed-p
                               (format t "  Attestation  : VERIFIED (dc = 0, seal = ~A, Orbifold L1 = ~D)~%"
                                       seal-str stanza-l1)
                               (format t "  Attestation  : BROKEN (dc != 0: landed on ~A instead of ~A, L1 drift = ~D)~%"
                                       (format-triad final-triad) (format-triad tonic) drift)))))))))
        (unless cur-ts-num
          (push (make-midi-ev :tick 0 :order 1 :bytes (meta-time-sig-4-4)) (car t0-meta)))
        (setf all-seals (nreverse all-seals))
        (unless quiet
          (format t "  Overall Gradus : ~,2F mean / ~D peak (pure triad = 9.00) | Avg VL L1: ~,2F st | Ornaments: ~,1F%~A~%"
                  (if (> beat-samples 0) (/ total-gradus beat-samples) 0.0)
                  peak-gradus
                  (if (> vl-transitions 0) (/ total-vl-move vl-transitions) 0.0)
                  (if (> total-mel-beats 0) (* 100.0 (/ total-ornaments total-mel-beats)) 0.0)
                  (if (> total-chords 0)
                      (format nil " | Chords: ~D (SSE2 double stops)" total-chords)
                      ""))
          (when (> total-ritornellos 0)
            (format t "  Ritornello     : ~D refrain stanza(s) in home key (~D tutti accents)~%"
                    total-ritornellos total-ritornello-tutti))
          (when (> total-poly-notes 0)
            (format t "  Polyphony      : ~D canon, ~D fugue, ~D 2-stage DSWP, ~D PS-DSWP voice(s) (~D contrapuntal Track-4 notes)~%"
                    (hash-table-count poly-canon-groups)
                    (hash-table-count poly-fugue-groups)
                    (hash-table-count poly-dswp-2s-groups)
                    (hash-table-count poly-ps-dswp-groups)
                    total-poly-notes))
          (when has-cfg-meta-p
            (format t "  CFG Form       : ~D ostinato bar(s) (~D diminution notes), ~D half-cadence(s) | Texture: ~D chamber, ~D concertino, ~D tutti~%"
                    total-ostinato-bars total-diminution-notes total-half-cadences
                    cnt-chamber cnt-concertino cnt-tutti))
          (format t "  Meter Mode     : ~A~%"
                  (if soft-p
                      (format nil "soft (honest spliced/odd-meter, ~D pads elided, ~D empty bars skipped)"
                              elided-pads elided-bars)
                      "strict (4/4 & 6/8 prosodic)"))
          (when soft-p
            (format t "  Spliced Bars   : ~A~%" (format-ts-counts ts-counts)))
          (format t "  Meter Profile  : ~D Iambic (4/4), ~D Choriambic (4/4), ~D Anapestic Gigue (6/8)~%"
                  cnt-iambic cnt-choriamb cnt-anapestic)
          (format t "  D12 Seal Vector: ~{~A~^,~}~%" all-seals)
          (format t "  Status         : ~A (MIDI Proof written to ~A)~%~%"
                  (if all-closed-p "Q.E.D. (VERIFIED)" "TAMPER DETECTED (dc != 0)")
                  output-path))
        (write-smf output-path
                   (append (list (build-track-chunk (car t0-meta))
                                 (build-track-chunk (car t1-melody))
                                 (build-track-chunk (car t2-chords))
                                 (build-track-chunk (car t3-bass)))
                           (when (> total-poly-notes 0)
                             (list (build-track-chunk (car t4-poly)))))
                   :ppq ppq)
        (values (if all-closed-p output-path nil) diags all-seals)))))

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun run-stage5-tests ()
  "Verify real vertical Gradus variation, D_12 attestation closure, and tamper detection."
  (let* ((clean-pir canto.stage1::*spec-burst-limit-pir*)
         (tampered-pir (let ((pos (search "429" clean-pir)))
                         (if pos
                             (concatenate 'string
                                          (subseq clean-pir 0 pos)
                                          "200"
                                          (subseq clean-pir (+ pos 3)))
                             clean-pir))))
    ;; 1. Verify octave-aware vertical-gradus (unison=1, octave=2, 2-oct=3, triad=9, clashes>9)
    (let ((g-uni (vertical-gradus '(60 60)))
          (g-oct (vertical-gradus '(60 72)))
          (g-2oct (vertical-gradus '(60 84)))
          (g-triad (vertical-gradus '(60 64 67)))
          (g-tritone (vertical-gradus '(60 64 66 67)))
          (g-m2 (vertical-gradus '(60 61 64 67))))
      (assert (= g-uni 1) () "Expected unison Gradus = 1, got ~D" g-uni)
      (assert (= g-oct 2) () "Expected octave Gradus = 2, got ~D" g-oct)
      (assert (= g-2oct 3) () "Expected 2-octave Gradus = 3, got ~D" g-2oct)
      (assert (= g-triad 9) () "Expected pure triad Gradus = 9, got ~D" g-triad)
      (assert (> g-tritone g-triad) () "Expected tritone clash Gradus > 9, got ~D" g-tritone)
      (assert (> g-m2 g-triad) () "Expected minor 2nd clash Gradus > 9, got ~D" g-m2)
      (format t "PASS: octave-aware vertical-gradus (uni=~D, oct=~D, triad=~D, tritone=~D, m2=~D)~%"
              g-uni g-oct g-triad g-tritone g-m2))
    ;; 2. Sign clean P-IR and obtain D_12 seal vector
    (multiple-value-bind (clean-ok diags seals)
        (compile-pir-to-midi clean-pir "/tmp/canto-stage5-clean.mid")
      (declare (ignore diags))
      (assert (and clean-ok seals) () "Clean signing failed")
      (format t "PASS: Clean stanza signed with D12 seal ~A~%" seals)
      ;; 3. Re-verify clean P-IR against seal -> must close (dc = 0)
      (multiple-value-bind (verify-ok _d _s)
          (compile-pir-to-midi clean-pir "/tmp/canto-stage5-verified.mid" :expected-seals seals)
        (declare (ignore _d _s))
        (assert verify-ok () "Clean re-verification failed against its own seal")
        (format t "PASS: Clean re-verification closed (dc = 0)~%"))
      ;; 4. Verify single-constant tampered P-IR (429 -> 200) against clean seal -> must break (dc != 0)
      (multiple-value-bind (tamper-ok _d _s)
          (compile-pir-to-midi tampered-pir "/tmp/canto-stage5-tampered.mid" :expected-seals seals)
        (declare (ignore _d _s))
        (assert (null tamper-ok) () "Expected tampered P-IR to break D12 attestation")
        (format t "PASS: Single-constant tamper (429 -> 200) broke D12 attestation (dc != 0)~%")))
    ;; 5. Verify Clough-Douthett ME(d, 12) phases always contain the full tonic triad
    (dolist (d '(5 7 8))
      (dolist (mode '(:major :minor))
        (let* ((tr (make-triad :root 0 :mode mode))
               (pcs (triad-pitch-classes tr))
               (scale (maximally-even-scale 0 d :phase (me-scale-phase d mode))))
          (assert (every (lambda (pc) (member pc scale)) pcs) ()
                  "ME(~D, 12) ~A scale ~A missing tonic triad ~A" d mode scale pcs))))
    (format t "PASS: Clough-Douthett ME(5/7/8, 12) phases contain tonic triad in Major & Minor~%")
    ;; 6. Verify Fuxian parallel 5th veto distinguishes true parallels from non-parallel approaches
    (let ((c-maj '(0 2 4 5 7 9 11)))
      (multiple-value-bind (res1 fixed1) (fux-resolve-parallel 67 69 48 50 c-maj)
        (assert (and fixed1 (/= (mod (- res1 50) 12) 7) (/= (mod (- res1 50) 12) 0)) ()
                "Expected parallel 5th G4->A4 over C3->D3 to be resolved, got ~D (fixed=~A)" res1 fixed1))
      (multiple-value-bind (res2 fixed2) (fux-resolve-parallel 64 69 48 50 c-maj)
        (assert (and (not fixed2) (= res2 69)) ()
                "Expected non-parallel E4->A4 over C3->D3 not to trigger parallel veto, got ~D" res2)))
    (format t "PASS: Fuxian parallel 5th/8ve veto checks previous interval & resolves safely~%")
    ;; 7. Verify parsimonious string voice leading (C major -> A minor moves only 1 voice by 2 semitones)
    (let* ((c-maj (make-triad :root 0 :mode :major))
           (a-min (make-triad :root 9 :mode :minor))
           (v1 '(48 52 55)) ; C3 E3 G3
           (v2 (voice-triad-parsimonious a-min v1))
           (move (loop for a in v1 for b in v2 sum (abs (- a b)))))
      (assert (and (= (length v2) 3) (< (first v2) (second v2) (third v2)) (<= move 2)) ()
              "Expected parsimonious C->Am L1 <= 2, got ~A -> ~A (L1=~D)" v1 v2 move)
      (format t "PASS: Parsimonious string voice leading (C ~A -> Am ~A, total L1=~D st)~%" v1 v2 move))
    ;; 8. Verify chord-local scale contains full triad even after hexatonic pole (H) jump
    (let* ((c-maj (make-triad :root 0 :mode :major))
           (h-tr  (plr-transform c-maj :H))
           (lscale (chord-local-scale h-tr 7)))
      (assert (every (lambda (pc) (member pc lscale)) (triad-pitch-classes h-tr)) ()
              "Chord-local scale ~A missing H-triad ~A" lscale (triad-pitch-classes h-tr))
      (format t "PASS: Chord-local ME scale stays consonant across hexatonic pole (~A)~%" (format-triad h-tr)))
    ;; 9. Verify function-level tonal grouping strips block suffixes cleanly
    (assert (and (string= (stanza-function-group "test_control_flow_sw_case_a") "test_control_flow")
                 (string= (stanza-function-group "sum8_entry_s1") "sum8")) ()
            "stanza-function-group failed")
    (format t "PASS: Function-level tonal grouping & closely-related modulation verified~%")
    ;; 10. Verify honest --meter=soft spliced/odd-meter realization elides %pad ops and emits odd time signatures
    (let* ((padded-pir (format nil "; Stanza 1: pad_demo (Iambic Dimeter | ABAB Cross-Rhyme | .p2align 6)~%~
xor %z, %z, %z | mul %pad, %pad, 1 | add %one, %z, 1 | load %lim, [%rate]~%~
add %nxt, %z, %one | mul %pad, %pad, 1 | add %pad, %pad, 0 | store %nxt, [%cap]~%~
add %code, %z, 429 | mul %pen, %code, %one | and %flg, %nxt, 1 | store %pen, [%gate]~%~
add %pad, %pad, 0 | mul %pad, %pad, 1 | add %pad, %pad, 0 | store %flg, [%trap]~%"))
           (strict-path "/tmp/canto-stage5-pad-strict.mid")
           (soft-path   "/tmp/canto-stage5-pad-soft.mid"))
      (multiple-value-bind (s-ok _d1 s-seals)
          (compile-pir-to-midi padded-pir strict-path :meter-mode :strict :quiet t)
        (declare (ignore _d1))
        (multiple-value-bind (f-ok _d2 f-seals)
            (compile-pir-to-midi padded-pir soft-path :meter-mode :soft :quiet t)
          (declare (ignore _d2))
          (assert (and s-ok f-ok (equal s-seals f-seals)) ()
                  "Expected strict and honest soft realizations to share identical D12 seal")
          (let ((bytes (with-open-file (in soft-path :element-type '(unsigned-byte 8))
                         (loop for b = (read-byte in nil nil) while b collect b)))
                (found-ts '()))
            (loop for tail on bytes
                  when (and (>= (length tail) 5)
                            (= (first tail) #xFF) (= (second tail) #x58) (= (third tail) #x04))
                    do (push (cons (fourth tail) (ash 1 (fifth tail))) found-ts))
            (assert (and (member '(3 . 4) found-ts :test #'equal)
                         (member '(2 . 4) found-ts :test #'equal)
                         (member '(1 . 4) found-ts :test #'equal))
                    () "Expected honest soft MIDI to contain 3/4, 2/4, 1/4 time signatures, got ~A"
                    (nreverse found-ts))
            (format t "PASS: Honest soft spliced/odd-meter realization verified (~A, D12 seal preserved)~%"
                    (nreverse found-ts))))))
    ;; 11. Verify semantic tamper sensitivity on cmp predicate, cmov false-arm, and load/store offsets
    (let* ((base-pir (format nil "; Stanza 1: sem_canary (Iambic Dimeter | AABB | .p2align 6)~%~
cmp %c, lt, %a, %b | load %x, [%ptr], 8, 8 | cmov %r, %c, %x, %y | mul %pad, %pad, %rate~%~
add %r, %r, 1 | fadd %f, %g, %h | sub %r, %r, 1 | ret %gate~%"))
           (stz-base (first (canto.stage1::parse-pir base-pir))))
      (multiple-value-bind (vok diags-base) (canto.stage1::verify-pir base-pir)
        (assert vok () "Semantic canary P-IR failed Stage 1: ~A" diags-base)
        (multiple-value-bind (_c _w _t _f clean-seal clean-ok)
            (build-stanza-chords stz-base diags-base)
          (declare (ignore _c _w _t _f))
          (assert clean-ok () "Semantic canary failed to close cleanly")
          (dolist (mut `(("cmp-pred"  ,(canto.stage1::parse-pir
                                        (format nil "; Stanza 1: sem_canary~%~
cmp %c, le, %a, %b | load %x, [%ptr], 8, 8 | cmov %r, %c, %x, %y | mul %pad, %pad, %rate~%~
add %r, %r, 1 | fadd %f, %g, %h | sub %r, %r, 1 | ret %gate~%")))
                         ("cmov-farm" ,(canto.stage1::parse-pir
                                        (format nil "; Stanza 1: sem_canary~%~
cmp %c, lt, %a, %b | load %x, [%ptr], 8, 8 | cmov %r, %c, %x, %z | mul %pad, %pad, %rate~%~
add %r, %r, 1 | fadd %f, %g, %h | sub %r, %r, 1 | ret %gate~%")))
                         ("load-off"  ,(canto.stage1::parse-pir
                                        (format nil "; Stanza 1: sem_canary~%~
cmp %c, lt, %a, %b | load %x, [%ptr], 16, 8 | cmov %r, %c, %x, %y | mul %pad, %pad, %rate~%~
add %r, %r, 1 | fadd %f, %g, %h | sub %r, %r, 1 | ret %gate~%")))))
            (multiple-value-bind (_c2 _w2 _t2 _f2 _s2 ok2)
                (build-stanza-chords (first (second mut)) nil :expected-seal clean-seal)
              (declare (ignore _c2 _w2 _t2 _f2 _s2))
              (assert (not ok2) () "Expected ~A tamper to break D12 seal" (first mut))))
          (format t "PASS: Semantic tamper canary (cmp pred, cmov false-arm, load offset) broke D12 seal (dc != 0)~%")))
    ;; Test 11: @meta P-IR parsing & differentiated DSWP (2-stage duet vs PS-DSWP choir)
    (let* ((meta-pir (format nil "; Stanza __canto_dswp_ps_work_1_v0_L0:~%~
; @meta fn=__canto_dswp_ps_work_1_v0 depth=1 role=loop calls=0 poly=dswp-prod~%~
add %a, %b, 1 | load %x, [%ptr], 0, 8 | xor %a, %a, 1 | br %x, label %rate~%~
sub %a, %a, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | jmp label %gate~%~%~
; Stanza __canto_dswp_ps_work_1_v1_L1:~%~
; @meta fn=__canto_dswp_ps_work_1_v1 depth=2 role=loop calls=0 poly=ps-dswp-cons~%~
add %r, %r, 1 | load %y, [%ptr], 8, 8 | xor %r, %r, %y | br %y, label %cap~%~
sub %r, %r, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | ret %trap~%~%~
; Stanza __canto_dswp_2s_seq_2_v1_L2:~%~
; @meta fn=__canto_dswp_2s_seq_2_v1 depth=1 role=loop calls=0 poly=dswp-2stage-cons~%~
add %k, %k, 1 | load %z, [%ptr], 8, 8 | xor %k, %k, %z | br %z, label %flow~%~
sub %k, %k, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | ret %go~%"))
           (parsed (canto.stage1:parse-pir meta-pir)))
      (assert (= (length parsed) 3))
      (assert (= (stanza-resolved-loop-depth (second parsed)) 2))
      (assert (eq (stanza-resolved-poly-kind (first parsed) (stanza-resolved-fn-group (first parsed))) :dswp-prod))
      (assert (eq (stanza-resolved-poly-kind (second parsed) (stanza-resolved-fn-group (second parsed))) :ps-dswp-cons))
      (assert (eq (stanza-resolved-poly-kind (third parsed) (stanza-resolved-fn-group (third parsed))) :dswp-2stage-cons))
      (multiple-value-bind (path _diags seals)
          (compile-pir-to-midi meta-pir "/tmp/canto_stage5_meta_test.mid" :quiet t)
        (declare (ignore _diags))
        (assert (and path (= (length seals) 3)) () "Failed to compile @meta DSWP P-IR to MIDI")
        (format t "PASS: @meta P-IR parsing & differentiated DSWP/PS-DSWP Track-4 counterpoint verified~%")))
    ;; Test 12: CFG-guided large-scale form (ostinato/diminution by depth, orchestration by calls, loop-exit half-cadence)
    (let* ((form-pir (format nil "; Stanza main_entry:~%~
; @meta fn=main depth=0 role=entry calls=4~%~
add %a, %b, 1 | load %x, [%ptr], 0, 8 | xor %a, %a, 1 | br %x, label %rate~%~
sub %a, %a, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | jmp label %gate~%~%~
; Stanza main_inner_loop:~%~
; @meta fn=main depth=2 role=loop calls=4~%~
add %r, %r, 1 | load %y, [%ptr], 8, 8 | xor %r, %r, %y | br %y, label %cap~%~
sub %r, %r, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | jmp label %trap~%~%~
; Stanza main_exit:~%~
; @meta fn=main depth=0 role=epilogue calls=4~%~
add %k, %k, 1 | load %z, [%ptr], 8, 8 | xor %k, %k, %z | br %z, label %flow~%~
sub %k, %k, 1 | mul %pad, %pad, %pad | xor %pad, %pad, %pad | ret %go~%"))
           (out-str (with-output-to-string (*standard-output*)
                      (multiple-value-bind (path _diags seals)
                          (compile-pir-to-midi form-pir "/tmp/canto_stage5_form_test.mid")
                        (declare (ignore _diags))
                        (assert (and path (= (length seals) 3)) () "Failed to compile CFG-form P-IR")))))
      (assert (search "CFG Form       : 2 ostinato bar(s)" out-str) () "Missing ostinato bars in CFG Form: ~A" out-str)
      (assert (search "1 half-cadence(s)" out-str) () "Missing loop-exit half-cadence in CFG Form: ~A" out-str)
      (assert (search "0 chamber, 0 concertino, 3 tutti" out-str) () "Missing tutti orchestration in CFG Form: ~A" out-str)
      (assert (search "Q.E.D. (VERIFIED)" out-str) () "CFG Form test broke D12 Q.E.D. attestation")
      (format t "PASS: CFG-guided form (depth ostinato/diminution, calls orchestration, loop-exit half-cadence) verified~%")))))

(defun maybe-render-wav (midi-path wav-opt)
  "Lazily load canto-synth.lisp and render MIDI-PATH to WAV when WAV-OPT is non-nil."
  (when wav-opt
    (let* ((base (or *load-truename* *default-pathname-defaults*))
           (synth-path (merge-pathnames "canto-synth.lisp" base))
           (wav-path (if (stringp wav-opt)
                         wav-opt
                         (if (and (>= (length midi-path) 4)
                                  (string-equal (subseq midi-path (- (length midi-path) 4)) ".mid"))
                             (concatenate 'string (subseq midi-path 0 (- (length midi-path) 4)) ".wav")
                             (concatenate 'string midi-path ".wav")))))
      (unless (find-package :canto.synth)
        (let ((sym (intern "*CANTO-SYNTH-NO-MAIN*" :cl-user)))
          (setf (symbol-value sym) t))
        (load synth-path :verbose nil :print nil))
      (funcall (find-symbol "RENDER-MIDI-FILE-TO-WAV" :canto.synth) midi-path wav-path))))

(defun main ()
  (let ((input-file nil) (output-file "canto-proof.mid") (pir-mode nil)
        (allow-slant nil) (verify-seals nil) (test-mode nil)
        (wav-opt nil)
        (stamp-args nil) (inspect-midi nil)
        (meter-mode :strict) (isa :fixed32) (bpm 108) (args (cli-args)))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "-o")            (setf output-file (pop args)))
               ((string= a "--bpm")         (setf bpm (parse-integer (pop args))))
               ((string= a "--isa")         (setf isa (canto.stage1::parse-isa (pop args))))
               ((string= a "--meter=strict") (setf meter-mode :strict))
               ((string= a "--meter=soft")   (setf meter-mode :soft))
               ((string= a "--meter")
                (let ((m (pop args)))
                  (setf meter-mode (if (string-equal m "soft") :soft :strict))))
               ((string= a "--wav")         (setf wav-opt t))
               ((and (>= (length a) 6) (string= (subseq a 0 6) "--wav="))
                (setf wav-opt (subseq a 6)))
               ((string= a "--pir")         (setf pir-mode t))
               ((string= a "--test")        (setf test-mode t))
               ((string= a "--stamp-elf-binding")
                (let ((mp (pop args)) (sha (pop args)) (sz (parse-integer (pop args))))
                  (setf stamp-args (list mp sha sz))))
               ((string= a "--inspect-elf-binding")
                (setf inspect-midi (pop args)))
               ((string= a "--verify-seal")
                (setf verify-seals (canto.stage1::split-char (pop args) #\,)))
               ((string= a "--allow-slant-coercion") (setf allow-slant t))
               (t (setf input-file a))))
    (cond
      (stamp-args
       (stamp-midi-elf-binding (first stamp-args) (second stamp-args) (third stamp-args)))
      (inspect-midi
       (multiple-value-bind (sha sz raw) (extract-midi-elf-binding inspect-midi)
         (if (and sha sz)
             (format t "~A ~D~%" sha sz)
             (progn
               (format *error-output* "CANTO ELF binding inspection failed (~A): ~A~%"
                       (or raw "missing") inspect-midi)
               #+sbcl (sb-ext:exit :code 2)
               #+clisp (ext:exit 2)
               #+ecl (ext:quit 2)))))
      (test-mode
       (run-stage5-tests))
      ((null input-file)
       (when (compile-pir-to-midi canto.stage1::*spec-burst-limit-pir* output-file
                                  :bpm bpm :allow-slant-coercion allow-slant :isa isa :meter-mode meter-mode)
         (maybe-render-wav output-file wav-opt)))
      (t
       (when pir-mode nil)
       (multiple-value-bind (res _d _s)
           (compile-pir-to-midi (canto.stage1::read-file-string input-file) output-file
                                :bpm bpm
                                :allow-slant-coercion allow-slant
                                :expected-seals verify-seals
                                :isa isa
                                :meter-mode meter-mode)
         (declare (ignore _d _s))
         (when res
           (maybe-render-wav output-file wav-opt))
         (when (and verify-seals (null res))
           #+sbcl (sb-ext:exit :code 2)
           #+clisp (ext:exit 2)
           #+ecl (ext:quit 2)))))))

(main)