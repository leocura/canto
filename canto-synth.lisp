;;;; canto-synth.lisp — CANTO Stage 5 Zero-Dependency Baroque WAV Synthesizer
;;;; Pure ANSI Common Lisp SMF Format 1 -> Stereo 16-bit PCM WAV Renderer
;;;;
;;;; Instruments (mapped from General MIDI Program Changes emitted by Stage 5):
;;;;   - Harpsichord (GM 6) / Baroque Lute (GM 24) : Karplus-Strong physical plucked string
;;;;   - Positiv / Church Organ (GM 19)            : Additive pipes (8' + 4' + 2-2/3' + 2')
;;;;   - String Ensemble / Slow Strings / Violin   : Warm bowed-string additive + gentle vibrato
;;;;   - Cello / Contrabass (GM 42 / 43)           : Deep bowed continuo bass
;;;;
;;;; Usage:
;;;;   sbcl --script canto-synth.lisp input.mid [-o output.wav] [--rate 22050]
;;;;   sbcl --script canto-synth.lisp --test

(defpackage #:canto.synth
  (:use #:cl)
  (:export #:render-midi-file-to-wav
           #:parse-smf-file
           #:run-synth-tests))

(in-package #:canto.synth)

;;; ---------------------------------------------------------------------------
;;; 1. Binary I/O Helpers & SMF Format 1 Parser
;;; ---------------------------------------------------------------------------

(defun read-file-bytes (pathname)
  (with-open-file (in pathname :direction :input :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun u16-be-at (buf pos)
  (logior (ash (aref buf pos) 8) (aref buf (1+ pos))))

(defun u32-be-at (buf pos)
  (logior (ash (aref buf pos) 24)
          (ash (aref buf (+ pos 1)) 16)
          (ash (aref buf (+ pos 2)) 8)
          (aref buf (+ pos 3))))

(defun read-vlq (buf pos)
  "Read MIDI variable-length quantity at POS. Returns (values value new-pos)."
  (let ((val 0) (p pos))
    (loop
      (let ((b (aref buf p)))
        (incf p)
        (setf val (logior (ash val 7) (logand b #x7F)))
        (when (zerop (logand b #x80))
          (return (values val p)))))))

(defstruct synth-note
  (start-sec 0.0d0 :type double-float)
  (dur-sec   0.25d0 :type double-float)
  (channel   0 :type fixnum)
  (program   6 :type fixnum)
  (pitch     60 :type fixnum)
  (velocity  80 :type fixnum))

(defun parse-smf-file (pathname)
  "Parse a Standard MIDI File (Format 0 or 1) into a list of SYNTH-NOTE structs and total duration (sec)."
  (let* ((buf (read-file-bytes pathname))
         (len (length buf)))
    (when (or (< len 14)
              (not (and (= (aref buf 0) (char-code #\M))
                        (= (aref buf 1) (char-code #\T))
                        (= (aref buf 2) (char-code #\h))
                        (= (aref buf 3) (char-code #\d)))))
      (error "Not a valid Standard MIDI File: ~A" pathname))
    (let* ((hdr-len (u32-be-at buf 4))
           (ntracks (u16-be-at buf 10))
           (ppq     (max 1 (u16-be-at buf 12)))
           (pos     (+ 8 hdr-len))
           (tempo-map (list (cons 0 500000))) ; (tick . us-per-beat), default 120 BPM
           (raw-notes '()))                   ; (start-tick dur-tick ch prog pitch vel)
      (dotimes (_trk ntracks)
        (declare (ignore _trk))
        (when (>= (+ pos 8) len) (return))
        (let* ((trk-len (u32-be-at buf (+ pos 4)))
               (trk-end (min len (+ pos 8 trk-len)))
               (p (+ pos 8))
               (tick 0)
               (running-status 0)
               (chan-prog (make-array 16 :initial-element 6))
               ;; Active notes: key = (cons ch pitch) -> (start-tick prog vel)
               (active (make-hash-table :test #'equal)))
          ;; Default GM instruments matching Stage 5 channels
          (setf (aref chan-prog 0) 6   ; Harpsichord
                (aref chan-prog 1) 48  ; Strings
                (aref chan-prog 2) 42  ; Cello
                (aref chan-prog 3) 40) ; Violin
          (loop while (< p trk-end)
                do (multiple-value-bind (delta np) (read-vlq buf p)
                     (incf tick delta)
                     (setf p np))
                   (when (>= p trk-end) (return))
                   (let ((b (aref buf p)))
                     (cond
                       ;; Meta event
                       ((= b #xFF)
                        (incf p)
                        (when (>= p trk-end) (return))
                        (let ((mtype (aref buf p)))
                          (incf p)
                          (multiple-value-bind (mlen np) (read-vlq buf p)
                            (setf p np)
                            (when (and (= mtype #x51) (= mlen 3) (<= (+ p 3) trk-end))
                              (let ((us (logior (ash (aref buf p) 16)
                                                (ash (aref buf (+ p 1)) 8)
                                                (aref buf (+ p 2)))))
                                (push (cons tick (max 100000 us)) tempo-map)))
                            (incf p mlen))))
                       ;; SysEx
                       ((or (= b #xF0) (= b #xF7))
                        (incf p)
                        (multiple-value-bind (slen np) (read-vlq buf p)
                          (setf p (+ np slen))))
                       ;; Channel voice message
                       (t
                        (let ((status (if (>= b #x80)
                                          (progn (incf p) (setf running-status b) b)
                                          running-status)))
                          (let ((hi (logand status #xF0))
                                (ch (logand status #x0F)))
                            (case hi
                              (#x90 ; Note On
                               (when (<= (+ p 2) trk-end)
                                 (let* ((pitch (aref buf p))
                                        (vel   (aref buf (1+ p)))
                                        (key   (cons ch pitch)))
                                   (incf p 2)
                                   (if (> vel 0)
                                       (progn
                                         ;; Close any overlapping active note on same ch/pitch
                                         (let ((prev (gethash key active)))
                                           (when prev
                                             (let ((dur (max 1 (- tick (first prev)))))
                                               (push (list (first prev) dur ch (second prev) pitch (third prev))
                                                     raw-notes))))
                                         (setf (gethash key active) (list tick (aref chan-prog ch) vel)))
                                       (let ((prev (gethash key active)))
                                         (when prev
                                           (remhash key active)
                                           (let ((dur (max 1 (- tick (first prev)))))
                                             (push (list (first prev) dur ch (second prev) pitch (third prev))
                                                   raw-notes))))))))
                              (#x80 ; Note Off
                               (when (<= (+ p 2) trk-end)
                                 (let* ((pitch (aref buf p))
                                        (key   (cons ch pitch))
                                        (prev  (gethash key active)))
                                   (incf p 2)
                                   (when prev
                                     (remhash key active)
                                     (let ((dur (max 1 (- tick (first prev)))))
                                       (push (list (first prev) dur ch (second prev) pitch (third prev))
                                             raw-notes))))))
                              (#xC0 ; Program Change
                               (when (< p trk-end)
                                 (setf (aref chan-prog ch) (aref buf p))
                                 (incf p)))
                              ((#xA0 #xB0 #xE0)
                               (incf p 2))
                              (#xD0
                               (incf p 1))
                              (otherwise
                               (incf p)))))))))
          ;; Flush any unclosed notes at track end
          (maphash (lambda (key val)
                     (let ((dur (max 1 (- tick (first val)))))
                       (push (list (first val) dur (car key) (second val) (cdr key) (third val))
                             raw-notes)))
                   active)
          (setf pos trk-end)))
      ;; Sort tempo map ascending by tick and deduplicate same tick (keep latest)
      (let* ((sorted-tempos (sort (copy-list tempo-map) #'< :key #'car))
             (clean-tempos '()))
        (dolist (tm sorted-tempos)
          (if (and clean-tempos (= (caar clean-tempos) (car tm)))
              (setf (cdar clean-tempos) (cdr tm))
              (push tm clean-tempos)))
        (setf clean-tempos (nreverse clean-tempos))
        (labels ((tick-to-sec (target-tick)
                   (let ((sec 0.0d0)
                         (prev-t 0)
                         (cur-us (cdar clean-tempos)))
                     (dolist (tm (cdr clean-tempos))
                       (let ((tt (car tm)))
                         (when (>= tt target-tick) (return))
                         (incf sec (* (coerce (- tt prev-t) 'double-float)
                                      (/ (coerce cur-us 'double-float)
                                         (* 1000000.0d0 (coerce ppq 'double-float)))))
                         (setf prev-t tt cur-us (cdr tm))))
                     (+ sec (* (coerce (- target-tick prev-t) 'double-float)
                               (/ (coerce cur-us 'double-float)
                                  (* 1000000.0d0 (coerce ppq 'double-float))))))))
          (let ((notes '())
                (max-end 0.0d0))
            (dolist (rn raw-notes)
              (let* ((st (tick-to-sec (first rn)))
                     (en (tick-to-sec (+ (first rn) (second rn))))
                     (dur (max 0.015d0 (- en st))))
                (when (> en max-end) (setf max-end en))
                (push (make-synth-note :start-sec st :dur-sec dur
                                       :channel (third rn) :program (fourth rn)
                                       :pitch (fifth rn) :velocity (sixth rn))
                      notes)))
            (values (sort notes #'< :key #'synth-note-start-sec)
                    (+ max-end 0.65d0))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Baroque Physical-Modeling & Additive Instrument Synthesizers
;;; ---------------------------------------------------------------------------

(declaim (inline midi-to-hz))
(defun midi-to-hz (pitch)
  (declare (type fixnum pitch))
  (* 440.0d0 (expt 2.0d0 (/ (coerce (- pitch 69) 'double-float) 12.0d0))))

(defun voice-pan (ch prog)
  "Stereo pan position in [-1.0 .. +1.0] for Baroque chamber ensemble imaging."
  (declare (type fixnum ch prog))
  (cond
    ((= ch 0) -0.18d0)                  ; Lead (Harpsichord / Organ / Lute) slightly left
    ((= ch 1) (if (= prog 49) -0.35d0 0.0d0)) ; Chamber strings left-center, tutti wide
    ((= ch 2)  0.14d0)                  ; Continuo Cello / Contrabass right-center
    ((= ch 3)  0.34d0)                  ; Polyphonic Answer Violin right
    (t         0.0d0)))

(defun mix-plucked-note (buf-l buf-r sr start-idx dur-samples freq amp pan lute-p)
  "Karplus-Strong plucked string (Harpsichord: bright plectrum; Baroque Lute: warm finger)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array double-float (*)) buf-l buf-r)
           (type fixnum sr start-idx dur-samples)
           (type double-float freq amp pan))
  (let* ((total-len (length buf-l))
         (release-s (truncate sr (if lute-p 5 7)))
         (n-samps (min (- total-len start-idx) (+ dur-samples release-s)))
         (period (max 2 (round (/ (coerce sr 'double-float) freq))))
         (ring (make-array period :element-type 'double-float :initial-element 0.0d0))
         (gain-l (* amp (sqrt (* 0.5d0 (- 1.0d0 pan)))))
         (gain-r (* amp (sqrt (* 0.5d0 (+ 1.0d0 pan)))))
         (damp (if lute-p 0.9925d0 0.9955d0))
         (seed 123456789)
         (two-pi (* 2.0d0 pi))
         (phase-inc (/ (* two-pi freq) (coerce sr 'double-float))))
    (declare (type fixnum total-len release-s n-samps period seed)
             (type double-float gain-l gain-r damp two-pi phase-inc))
    (when (<= n-samps 0) (return-from mix-plucked-note nil))
    ;; Deterministic plectrum/finger excitation burst (blended noise + harmonic impulse)
    (let ((prev-n 0.0d0))
      (declare (type double-float prev-n))
      (dotimes (k period)
        (setf seed (logand #x7FFFFFFF (+ (* seed 1103515245) 12345)))
        (let* ((raw (- (* 2.0d0 (/ (coerce (logand seed #xFFFF) 'double-float) 65535.0d0)) 1.0d0))
               (shaped (if lute-p
                           (+ (* 0.45d0 raw) (* 0.55d0 prev-n))
                           (+ (* 0.78d0 raw) (* 0.22d0 (sin (* (coerce k 'double-float) phase-inc 2.0d0)))))))
          (setf prev-n shaped
                (aref ring k) shaped))))
    ;; Karplus-Strong delay loop with key-release damper
    (let ((idx 0))
      (declare (type fixnum idx))
      (dotimes (i n-samps)
        (let* ((next-idx (if (= (1+ idx) period) 0 (1+ idx)))
               (cur (aref ring idx))
               (nxt (aref ring next-idx))
               (env (if (< i dur-samples)
                        1.0d0
                        (let ((r (- 1.0d0 (/ (coerce (- i dur-samples) 'double-float)
                                             (coerce (max 1 release-s) 'double-float)))))
                          (* r r))))
               (out (* cur env)))
          (declare (type fixnum next-idx) (type double-float cur nxt env out))
          (incf (aref buf-l (+ start-idx i)) (* out gain-l))
          (incf (aref buf-r (+ start-idx i)) (* out gain-r))
          ;; Low-pass averaging filter (harpsichord brighter, lute warmer)
          (setf (aref ring idx)
                (* damp (if lute-p
                            (+ (* 0.50d0 cur) (* 0.50d0 nxt))
                            (+ (* 0.62d0 cur) (* 0.38d0 nxt)))))
          (setf idx next-idx))))))

(defun mix-organ-note (buf-l buf-r sr start-idx dur-samples freq amp pan)
  "Baroque Positiv/Church Organ additive pipes (8' + 4' + 2-2/3' + 2')."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array double-float (*)) buf-l buf-r)
           (type fixnum sr start-idx dur-samples)
           (type double-float freq amp pan))
  (let* ((total-len (length buf-l))
         (atk (max 1 (truncate sr 55)))
         (rel (max 1 (truncate sr 22)))
         (n-samps (min (- total-len start-idx) (+ dur-samples rel)))
         (gain-l (* amp 0.52d0 (sqrt (* 0.5d0 (- 1.0d0 pan)))))
         (gain-r (* amp 0.52d0 (sqrt (* 0.5d0 (+ 1.0d0 pan)))))
         (w (/ (* 2.0d0 pi freq) (coerce sr 'double-float)))
         (nyq (* 0.45d0 (coerce sr 'double-float)))
         (a2 (if (< (* 2.0d0 freq) nyq) 0.46d0 0.0d0))
         (a3 (if (< (* 3.0d0 freq) nyq) 0.24d0 0.0d0))
         (a4 (if (< (* 4.0d0 freq) nyq) 0.14d0 0.0d0))
         (ph 0.0d0))
    (declare (type fixnum total-len atk rel n-samps)
             (type double-float gain-l gain-r w nyq a2 a3 a4 ph))
    (when (<= n-samps 0) (return-from mix-organ-note nil))
    (dotimes (i n-samps)
      (let* ((env (cond
                    ((< i atk) (/ (coerce i 'double-float) (coerce atk 'double-float)))
                    ((< i dur-samples) 1.0d0)
                    (t (max 0.0d0 (- 1.0d0 (/ (coerce (- i dur-samples) 'double-float)
                                              (coerce rel 'double-float)))))))
             (s (+ (sin ph)
                   (* a2 (sin (* 2.0d0 ph)))
                   (* a3 (sin (* 3.0d0 ph)))
                   (* a4 (sin (* 4.0d0 ph)))))
             (out (* s env)))
        (declare (type double-float env s out))
        (incf (aref buf-l (+ start-idx i)) (* out gain-l))
        (incf (aref buf-r (+ start-idx i)) (* out gain-r))
        (incf ph w)))))

(defun mix-bowed-note (buf-l buf-r sr start-idx dur-samples freq amp pan bass-p)
  "Bowed Baroque Strings / Violin / Cello / Contrabass with harmonic overtones & gentle vibrato."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array double-float (*)) buf-l buf-r)
           (type fixnum sr start-idx dur-samples)
           (type double-float freq amp pan))
  (let* ((total-len (length buf-l))
         (atk (max 1 (truncate sr (if bass-p 36 18))))
         (rel (max 1 (truncate sr (if bass-p 16 11))))
         (n-samps (min (- total-len start-idx) (+ dur-samples rel)))
         (scale (if bass-p 0.62d0 0.44d0))
         (gain-l (* amp scale (sqrt (* 0.5d0 (- 1.0d0 pan)))))
         (gain-r (* amp scale (sqrt (* 0.5d0 (+ 1.0d0 pan)))))
         (base-w (/ (* 2.0d0 pi freq) (coerce sr 'double-float)))
         (vib-w (/ (* 2.0d0 pi 5.1d0) (coerce sr 'double-float)))
         (vib-depth (if bass-p 0.0022d0 0.0045d0))
         (vib-delay (truncate sr 8))
         (nyq (* 0.45d0 (coerce sr 'double-float)))
         (a2 (if (< (* 2.0d0 freq) nyq) (if bass-p 0.52d0 0.42d0) 0.0d0))
         (a3 (if (< (* 3.0d0 freq) nyq) (if bass-p 0.28d0 0.26d0) 0.0d0))
         (a4 (if (< (* 4.0d0 freq) nyq) (if bass-p 0.14d0 0.16d0) 0.0d0))
         (a5 (if (< (* 5.0d0 freq) nyq) (if bass-p 0.06d0 0.09d0) 0.0d0))
         (ph 0.0d0)
         (vph 0.0d0))
    (declare (type fixnum total-len atk rel n-samps vib-delay)
             (type double-float scale gain-l gain-r base-w vib-w vib-depth nyq a2 a3 a4 a5 ph vph))
    (when (<= n-samps 0) (return-from mix-bowed-note nil))
    (dotimes (i n-samps)
      (let* ((env (cond
                    ((< i atk) (/ (coerce i 'double-float) (coerce atk 'double-float)))
                    ((< i dur-samples) 1.0d0)
                    (t (max 0.0d0 (- 1.0d0 (/ (coerce (- i dur-samples) 'double-float)
                                              (coerce rel 'double-float)))))))
             (vib-amt (if (> i vib-delay)
                          (min 1.0d0 (/ (coerce (- i vib-delay) 'double-float) (coerce vib-delay 'double-float)))
                          0.0d0))
             (s (+ (sin ph)
                   (* a2 (sin (* 2.0d0 ph)))
                   (* a3 (sin (* 3.0d0 ph)))
                   (* a4 (sin (* 4.0d0 ph)))
                   (* a5 (sin (* 5.0d0 ph)))))
             (out (* s env)))
        (declare (type double-float env vib-amt s out))
        (incf (aref buf-l (+ start-idx i)) (* out gain-l))
        (incf (aref buf-r (+ start-idx i)) (* out gain-r))
        (incf ph (* base-w (+ 1.0d0 (* vib-depth vib-amt (sin vph)))))
        (incf vph vib-w)))))

(defun apply-chamber-ambience (buf-l buf-r sr)
  "Add subtle baroque chamber-hall early reflections (cross-channel 23ms & 37ms taps)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array double-float (*)) buf-l buf-r)
           (type fixnum sr))
  (let* ((n (length buf-l))
         (d1 (max 1 (round (* 0.023d0 sr))))
         (d2 (max 1 (round (* 0.037d0 sr)))))
    (declare (type fixnum n d1 d2))
    (loop for i from d2 below n
          do (let ((l1 (aref buf-l (- i d1)))
                   (r1 (aref buf-r (- i d1)))
                   (l2 (aref buf-l (- i d2)))
                   (r2 (aref buf-r (- i d2))))
               (declare (type double-float l1 r1 l2 r2))
               (incf (aref buf-l i) (+ (* 0.14d0 r1) (* 0.08d0 l2)))
               (incf (aref buf-r i) (+ (* 0.14d0 l1) (* 0.08d0 r2)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Stereo 16-bit PCM WAV Encoder
;;; ---------------------------------------------------------------------------

(defun write-u16-le (out n)
  (write-byte (logand n #xFF) out)
  (write-byte (logand (ash n -8) #xFF) out))

(defun write-u32-le (out n)
  (write-byte (logand n #xFF) out)
  (write-byte (logand (ash n -8) #xFF) out)
  (write-byte (logand (ash n -16) #xFF) out)
  (write-byte (logand (ash n -24) #xFF) out))

(defun write-ascii (out str)
  (loop for ch across str do (write-byte (char-code ch) out)))

(defun write-stereo-wav (pathname buf-l buf-r sr)
  "Soft-limit, normalize to -1 dBFS, and write a standard 16-bit stereo PCM WAV file."
  (declare (type (simple-array double-float (*)) buf-l buf-r)
           (type fixnum sr))
  (let* ((n (length buf-l))
         (peak 0.0d0))
    (declare (type fixnum n) (type double-float peak))
    ;; Measure peak amplitude
    (dotimes (i n)
      (let ((al (abs (aref buf-l i)))
            (ar (abs (aref buf-r i))))
        (when (> al peak) (setf peak al))
        (when (> ar peak) (setf peak ar))))
    (let* ((drive (if (> peak 1.0d-6) (/ 1.15d0 peak) 1.0d0))
           (data-bytes (* n 4))
           (pcm (make-array data-bytes :element-type '(unsigned-byte 8))))
      (declare (type double-float drive) (type fixnum data-bytes))
      (dotimes (i n)
        (let* ((sl (tanh (* (aref buf-l i) drive)))
               (sr-s (tanh (* (aref buf-r i) drive)))
               (il (max -32767 (min 32767 (round (* 29490.0d0 sl)))))
               (ir (max -32767 (min 32767 (round (* 29490.0d0 sr-s)))))
               (ul (logand il #xFFFF))
               (ur (logand ir #xFFFF))
               (off (* i 4)))
          (setf (aref pcm off)       (logand ul #xFF)
                (aref pcm (+ off 1)) (logand (ash ul -8) #xFF)
                (aref pcm (+ off 2)) (logand ur #xFF)
                (aref pcm (+ off 3)) (logand (ash ur -8) #xFF))))
      (with-open-file (out pathname :direction :output
                                    :element-type '(unsigned-byte 8)
                                    :if-exists :supersede)
        (write-ascii out "RIFF")
        (write-u32-le out (+ 36 data-bytes))
        (write-ascii out "WAVE")
        (write-ascii out "fmt ")
        (write-u32-le out 16)          ; PCM fmt chunk size
        (write-u16-le out 1)           ; Format 1 = PCM
        (write-u16-le out 2)           ; 2 channels (stereo)
        (write-u32-le out sr)          ; Sample rate
        (write-u32-le out (* sr 4))    ; Byte rate = sr * 2ch * 2B
        (write-u16-le out 4)           ; Block align
        (write-u16-le out 16)          ; Bits per sample
        (write-ascii out "data")
        (write-u32-le out data-bytes)
        (write-sequence pcm out))
      (values pathname (/ (coerce n 'double-float) (coerce sr 'double-float)) peak))))

(defun render-midi-file-to-wav (midi-path wav-path &key (sample-rate 22050) (quiet nil))
  "Synthesize MIDI-PATH into a stereo 16-bit PCM WAV file at WAV-PATH with zero external dependencies."
  (multiple-value-bind (notes total-sec) (parse-smf-file midi-path)
    (let* ((sr sample-rate)
           (n-samples (max sr (ceiling (* total-sec (coerce sr 'double-float)))))
           (buf-l (make-array n-samples :element-type 'double-float :initial-element 0.0d0))
           (buf-r (make-array n-samples :element-type 'double-float :initial-element 0.0d0)))
      (dolist (note notes)
        (let* ((s-idx (min (1- n-samples) (max 0 (round (* (synth-note-start-sec note) (coerce sr 'double-float))))))
               (d-samps (max 1 (round (* (synth-note-dur-sec note) (coerce sr 'double-float)))))
               (freq (midi-to-hz (synth-note-pitch note)))
               (amp (/ (coerce (synth-note-velocity note) 'double-float) 127.0d0))
               (ch (synth-note-channel note))
               (prog (synth-note-program note))
               (pan (voice-pan ch prog)))
          (cond
            ((or (= prog 6) (= prog 24))
             (mix-plucked-note buf-l buf-r sr s-idx d-samps freq (* amp 0.42d0) pan (= prog 24)))
            ((= prog 19)
             (mix-organ-note buf-l buf-r sr s-idx d-samps freq (* amp 0.36d0) pan))
            ((or (= prog 42) (= prog 43) (= ch 2))
             (mix-bowed-note buf-l buf-r sr s-idx d-samps freq (* amp 0.38d0) pan t))
            (t
             (mix-bowed-note buf-l buf-r sr s-idx d-samps freq (* amp 0.30d0) pan nil)))))
      (apply-chamber-ambience buf-l buf-r sr)
      (multiple-value-bind (path dur peak) (write-stereo-wav wav-path buf-l buf-r sr)
        (unless quiet
          (format t "  Audio Proof    : ~A (~,2Fs, ~DHz stereo 16-bit PCM, ~D notes)~%"
                  path dur sr (length notes)))
        (values path dur (length notes) peak)))))

;;; ---------------------------------------------------------------------------
;;; 4. Self-Test Suite & Standalone CLI
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+ecl  (cdr (ext:command-args))
  #+clisp ext:*args*
  #-(or sbcl ecl clisp) nil)

(defun run-synth-tests ()
  ;; Synthesize a minimal 4-channel Baroque test MIDI in /tmp and verify WAV output
  (let* ((stamp (get-universal-time))
         (mid-path (format nil "/tmp/canto_synth_self_test_~D.mid" stamp))
         (wav-path (format nil "/tmp/canto_synth_self_test_~D.wav" stamp))
         (encode-u32 (lambda (n) (list (ldb (byte 8 24) n) (ldb (byte 8 16) n)
                                       (ldb (byte 8 8) n) (ldb (byte 8 0) n))))
         (trk-body '(;; Tempo 120 BPM (500000 us)
                     #x00 #xFF #x51 #x03 #x07 #xA1 #x20
                     ;; Ch 0 Harpsichord (GM 6) + Ch 1 Strings (48) + Ch 2 Cello (42) + Ch 3 Organ (19)
                     #x00 #xC0 #x06  #x00 #xC1 #x30  #x00 #xC2 #x2A  #x00 #xC3 #x13
                     ;; Chord onset (D minor: D4, A3, D2, F4)
                     #x00 #x90 #x3E #x5A  #x00 #x91 #x39 #x3C  #x00 #x92 #x26 #x54  #x00 #x93 #x41 #x48
                     ;; Release after 480 ticks (0x83 0x60)
                     #x83 #x60 #x80 #x3E #x00  #x00 #x81 #x39 #x00  #x00 #x82 #x26 #x00  #x00 #x83 #x41 #x00
                     ;; End of track
                     #x00 #xFF #x2F #x00))
         (smf (append (map 'list #'char-code "MThd")
                      '(0 0 0 6 0 1 0 1 #x01 #xE0) ; Format 1, 1 track, PPQ=480
                      (map 'list #'char-code "MTrk")
                      (funcall encode-u32 (length trk-body))
                      trk-body)))
    (unwind-protect
        (progn
          (with-open-file (out mid-path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
            (dolist (b smf) (write-byte b out)))
          (multiple-value-bind (path dur nnotes peak)
              (render-midi-file-to-wav mid-path wav-path :sample-rate 22050 :quiet t)
            (declare (ignore path))
            (assert (= nnotes 4) () "Expected 4 parsed notes, got ~D" nnotes)
            (assert (> dur 0.9d0) () "Expected WAV duration > 0.9s, got ~F" dur)
            (assert (> peak 0.05d0) () "Expected non-silent audio peak, got ~F" peak)
            (let ((raw (read-file-bytes wav-path)))
              (assert (and (> (length raw) 44)
                           (= (aref raw 0) (char-code #\R))
                           (= (aref raw 1) (char-code #\I))
                           (= (aref raw 2) (char-code #\F))
                           (= (aref raw 3) (char-code #\F))
                           (= (aref raw 8) (char-code #\W))
                           (= (aref raw 9) (char-code #\A))
                           (= (aref raw 10) (char-code #\V))
                           (= (aref raw 11) (char-code #\E)))
                      () "Invalid RIFF/WAVE header in ~A" wav-path)
              (format t "PASS: Zero-dependency Baroque WAV synth verified (~D bytes, ~,2Fs, 4 voices, peak=~,3F)~%"
                      (length raw) dur peak))))
      (when (probe-file mid-path) (delete-file mid-path))
      (when (probe-file wav-path) (delete-file wav-path)))))

(defun default-wav-path (midi-path)
  (if (and (>= (length midi-path) 4)
           (string-equal (subseq midi-path (- (length midi-path) 4)) ".mid"))
      (concatenate 'string (subseq midi-path 0 (- (length midi-path) 4)) ".wav")
      (concatenate 'string midi-path ".wav")))

(defun main ()
  (let ((in-file nil) (out-file nil) (sr 22050) (test-mode nil) (args (cli-args)))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "-o")     (setf out-file (pop args)))
               ((string= a "--rate") (setf sr (parse-integer (pop args))))
               ((string= a "--test") (setf test-mode t))
               (t (setf in-file a))))
    (cond
      (test-mode (run-synth-tests))
      ((null in-file)
       (format *error-output* "Usage: sbcl --script canto-synth.lisp <input.mid> [-o output.wav] [--rate 22050]~%")
       #+sbcl (sb-ext:exit :code 1))
      (t
       (render-midi-file-to-wav in-file (or out-file (default-wav-path in-file))
                                :sample-rate sr)))))

(unless (and (boundp 'cl-user::*canto-synth-no-main*)
             (symbol-value 'cl-user::*canto-synth-no-main*))
  (main))
