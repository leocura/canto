;;;; canto-stage1.lisp — CANTO Stage 1: Scansion & Rhyme Verifier (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage1.lisp                 ; run built-in verification suite
;;;;   sbcl --script canto-stage1.lisp input.pir       ; verify a P-IR file
;;;;   sbcl --script canto-stage1.lisp --allow-slant-coercion input.pir

(defpackage #:canto.stage1
  (:use #:cl)
  (:export #:verify-pir
           #:verify-stanza
           #:parse-pir
           #:pir-stanza-meta
           #:pir-stanza-meta-get
           #:load-rhyme-dict-json
           #:*rhyme-dict*
           #:*valid-meters*
           #:op-byte-width
           #:stanza-byte-size
           #:isa-cache-line-bytes
           #:run-tests))

(in-package #:canto.stage1)

;;; ---------------------------------------------------------------------------
;;; 1. Embedded Stripped CMU Pronouncing Dictionary (JSON: word -> IPA rhyme tail)
;;; ---------------------------------------------------------------------------

(defparameter *embedded-cmu-json*
  "{
  \"rate\": \"/eɪt/\",   \"gate\": \"/eɪt/\",   \"state\": \"/eɪt/\",  \"wait\": \"/eɪt/\",
  \"late\": \"/eɪt/\",   \"date\": \"/eɪt/\",   \"weight\": \"/eɪt/\", \"fate\": \"/eɪt/\",
  \"cap\": \"/æp/\",     \"trap\": \"/æp/\",    \"map\": \"/æp/\",     \"gap\": \"/æp/\",
  \"snap\": \"/æp/\",    \"wrap\": \"/æp/\",    \"tap\": \"/æp/\",     \"lap\": \"/æp/\",
  \"count\": \"/aʊnt/\", \"mount\": \"/aʊnt/\", \"fount\": \"/aʊnt/\",
  \"bound\": \"/aʊnd/\", \"round\": \"/aʊnd/\", \"found\": \"/aʊnd/\", \"sound\": \"/aʊnd/\",
  \"sum\": \"/ʌm/\",     \"num\": \"/ʌm/\",     \"done\": \"/ʌn/\",    \"one\": \"/ʌn/\",
  \"run\": \"/ʌn/\",     \"none\": \"/ʌn/\",
  \"lim\": \"/ɪm/\",     \"trim\": \"/ɪm/\",    \"dim\": \"/ɪm/\",
  \"node\": \"/oʊd/\",   \"code\": \"/oʊd/\",   \"load\": \"/oʊd/\",   \"mode\": \"/oʊd/\",
  \"go\": \"/oʊ/\",      \"flow\": \"/oʊ/\",    \"low\": \"/oʊ/\",     \"row\": \"/oʊ/\",
  \"zero\": \"/ɪroʊ/\",  \"hero\": \"/ɪroʊ/\",
  \"check\": \"/ɛk/\",   \"chk\": \"/ɛk/\",     \"req\": \"/ɛk/\",     \"deck\": \"/ɛk/\",
  \"pen\": \"/ɛn/\",     \"len\": \"/ɛn/\",     \"ten\": \"/ɛn/\",     \"when\": \"/ɛn/\",
  \"cur\": \"/ɜr/\",     \"ptr\": \"/ɜr/\",     \"err\": \"/ɜr/\",
  \"nxt\": \"/ɛkst/\",   \"next\": \"/ɛkst/\",  \"text\": \"/ɛkst/\",
  \"flag\": \"/æɡ/\",    \"flg\": \"/æɡ/\",     \"tag\": \"/æɡ/\",     \"lag\": \"/æɡ/\",
  \"slot\": \"/ɑt/\",    \"hot\": \"/ɑt/\",     \"not\": \"/ɑt/\",     \"got\": \"/ɑt/\",
  \"line\": \"/aɪn/\",   \"sign\": \"/aɪn/\",   \"fine\": \"/aɪn/\",   \"align\": \"/aɪn/\",
  \"byte\": \"/aɪt/\",   \"write\": \"/aɪt/\",  \"right\": \"/aɪt/\",  \"site\": \"/aɪt/\",
  \"bit\": \"/ɪt/\",     \"hit\": \"/ɪt/\",     \"split\": \"/ɪt/\",   \"fit\": \"/ɪt/\",
  \"end\": \"/ɛnd/\",    \"send\": \"/ɛnd/\",   \"bend\": \"/ɛnd/\",   \"mend\": \"/ɛnd/\",
  \"loop\": \"/up/\",    \"group\": \"/up/\",   \"dupe\": \"/up/\",
  \"lock\": \"/ɑk/\",    \"block\": \"/ɑk/\",   \"clock\": \"/ɑk/\",   \"sock\": \"/ɑk/\",
  \"jump\": \"/ʌmp/\",   \"dump\": \"/ʌmp/\",   \"bump\": \"/ʌmp/\",
  \"over\": \"/oʊvər/\", \"cover\": \"/ʌvər/\"
}")

(defun read-file-string (pathname)
  "Read a UTF-8 text file into a string without multibyte length truncation."
  (with-open-file (in pathname :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf in)
              while (> n 0)
              do (write-string buf out :end n))))))

(defun parse-json-string-map (json-text)
  "Parse a flat JSON object {\"word\": \"/rhyme/\"} into an EQUAL hash table."
  (let ((table (make-hash-table :test #'equal))
        (len (length json-text))
        (i 0))
    (labels ((skip-ws ()
               (loop while (and (< i len)
                                (member (char json-text i)
                                        '(#\Space #\Tab #\Newline #\Return #\, #\: #\{ #\})))
                     do (incf i)))
             (read-jstring ()
               (skip-ws)
               (when (and (< i len) (char= (char json-text i) #\"))
                 (incf i)
                 (with-output-to-string (out)
                   (loop while (< i len)
                         for ch = (char json-text i)
                         do (incf i)
                         if (char= ch #\\)
                           do (when (< i len)
                                (write-char (char json-text i) out)
                                (incf i))
                         else if (char= ch #\")
                           return nil
                         else
                           do (write-char ch out))))))
      (loop for key = (read-jstring)
            while key
            for val = (read-jstring)
            when val
              do (setf (gethash (string-downcase key) table) val)))
    table))

(defparameter *rhyme-dict* (parse-json-string-map *embedded-cmu-json*))

(defun load-rhyme-dict-json (pathname)
  "Replace *RHYME-DICT* from an external stripped CMU JSON map (word -> rhyme_tail)."
  (setf *rhyme-dict* (parse-json-string-map (read-file-string pathname))))

;;; ---------------------------------------------------------------------------
;;; 2. Metrical Stress Table & Diagnostics
;;; ---------------------------------------------------------------------------

(defparameter *unstressed-ops*
  '("add" "sub" "xor" "and" "or" "shl" "shr" "rol" "cmp" "test" "mov" "cmov"
    "neg" "fneg" "not" "bswap" "cast" "fcvt" "lea"
    "vadd" "vsub" "vmov"))
(defparameter *stressed-ops*
  '("load" "store" "alloca" "mul" "div" "mod" "fadd" "fsub" "fmul" "fdiv"
    "memcpy" "memzero" "f80load" "f80store" "f80mov" "f80op" "f80neg" "f80cvt"
    "vastart" "vaarg" "stacksave" "stackrestore"
    "br" "jmp" "call" "ret" "vload" "vstore" "vmul"))

(defun opcode-stress (opcode)
  "Map opcode to 0 (da / Integer ALU), 1 (DUM / Mem-Mul-Branch), or NIL."
  (let ((op (string-downcase opcode)))
    (cond
      ((member op *unstressed-ops* :test #'string=) 0)
      ((member op *stressed-ops*   :test #'string=) 1)
      (t nil))))

(defstruct diagnostic
  severity   ; :error or :warning
  code       ; "E0401" | "E0402" | "E0403" | "E0404" | "W0104"
  name
  stanza
  line
  message)

(defun format-diagnostic (d)
  (format nil "[~A] ~A (~A) in ~A at L~D: ~A"
          (if (eq (diagnostic-severity d) :error) "ERROR" "WARN")
          (diagnostic-code d)
          (diagnostic-name d)
          (diagnostic-stanza d)
          (diagnostic-line d)
          (diagnostic-message d)))

;;; ---------------------------------------------------------------------------
;;; 3. P-IR Stanza Parser
;;; ---------------------------------------------------------------------------

(defun trim-ws (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun split-char (str delim)
  (loop with start = 0
        with len = (length str)
        for pos = (position delim str :start start)
        collect (subseq str start (or pos len))
        while pos
        do (setf start (1+ pos))))

(defun strip-comment (line)
  (let ((pos (position #\; line)))
    (trim-ws (if pos (subseq line 0 pos) line))))

(defun extract-stanza-name (raw-line)
  "Extract stanza name from '; Stanza N: Name (...)' or 'Name:' headers."
  (let ((trimmed (trim-ws raw-line)))
    (cond
      ((and (> (length trimmed) 0) (char= (char trimmed 0) #\;))
       (let ((pos (search "Stanza" trimmed :test #'char-equal)))
         (when pos
           (let ((colon (position #\: trimmed :start pos)))
             (when colon
               (let* ((rest (trim-ws (subseq trimmed (1+ colon))))
                      (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\( #\[))) rest)
                               (length rest))))
                 (if (> end 0)
                     (subseq rest 0 end)
                     ;; Also support '; Stanza <name>:' format emitted by canto-mini
                     (let* ((after-kw (trim-ws (subseq trimmed (+ pos 6) colon)))
                            (aend (or (position-if (lambda (c) (member c '(#\Space #\Tab #\( #\[))) after-kw)
                                      (length after-kw))))
                       (when (> aend 0) (subseq after-kw 0 aend))))))))))
      ((and (> (length trimmed) 1)
            (char= (char trimmed (1- (length trimmed))) #\:)
            (not (find #\| trimmed)))
       (trim-ws (subseq trimmed 0 (1- (length trimmed)))))
      (t nil))))

(defstruct pir-op     opcode raw tokens)
(defstruct pir-line   line-no ops terminal-token)
(defstruct pir-stanza name start-line lines (meta nil))

(defun parse-pir-meta-line (raw-line)
  "Parse a '; @meta k1=v1 k2=v2 ...' comment line into an alist of (key . val) strings, or NIL."
  (let ((trimmed (trim-ws raw-line)))
    (when (and (>= (length trimmed) 7)
               (char= (char trimmed 0) #\;))
      (let ((rest (trim-ws (subseq trimmed 1))))
        (when (and (>= (length rest) 6)
                   (string-equal (subseq rest 0 5) "@meta")
                   (member (char rest 5) '(#\Space #\Tab)))
          (let ((pairs '()))
            (dolist (tok (remove-if (lambda (s) (zerop (length s)))
                                    (mapcar #'trim-ws (split-char (subseq rest 6) #\Space))))
              (let ((eqpos (position #\= tok)))
                (when (and eqpos (> eqpos 0) (< (1+ eqpos) (length tok)))
                  (push (cons (string-downcase (subseq tok 0 eqpos))
                              (subseq tok (1+ eqpos)))
                        pairs))))
            (nreverse pairs)))))))

(defun pir-stanza-meta-get (stanza key &optional default)
  "Look up KEY (case-insensitive string) in STANZA's @meta alist, returning DEFAULT if absent."
  (let ((pair (assoc (string-downcase key) (pir-stanza-meta stanza) :test #'string=)))
    (if pair (cdr pair) default)))

(defun tokenize-op (op-str)
  "Split an instruction into whitespace/comma-separated tokens."
  (let ((tokens '())
        (len (length op-str))
        (i 0))
    (loop while (< i len)
          do (loop while (and (< i len)
                              (member (char op-str i) '(#\Space #\Tab #\,)))
                   do (incf i))
             (when (< i len)
               (let ((start i))
                 (loop while (and (< i len)
                                  (not (member (char op-str i) '(#\Space #\Tab #\,))))
                       do (incf i))
                 (push (subseq op-str start i) tokens))))
    (nreverse tokens)))

(defun clean-identifier (token)
  "Normalize P-IR operands ([%rate] -> \"rate\", %trap -> \"trap\")."
  (string-downcase (string-trim '(#\[ #\] #\% #\, #\; #\Space #\Tab) token)))

(defun numeric-register-p (token)
  "True if TOKEN is a banned numeric SSA register such as %0 or [%12]."
  (let ((stripped (string-trim '(#\[ #\] #\, #\Space #\Tab) token)))
    (and (> (length stripped) 1)
         (char= (char stripped 0) #\%)
         (every #'digit-char-p (subseq stripped 1)))))

(defun parse-pir-line (clean-line line-no)
  (let* ((parts (remove-if (lambda (s) (zerop (length s)))
                           (mapcar #'trim-ws (split-char clean-line #\|))))
         (ops (mapcar (lambda (part)
                        (let ((toks (tokenize-op part)))
                          (make-pir-op :opcode (first toks)
                                       :raw part
                                       :tokens toks)))
                      parts))
         (last-op (car (last ops)))
         (term (when last-op
                 (clean-identifier (car (last (pir-op-tokens last-op)))))))
    (make-pir-line :line-no line-no :ops ops :terminal-token term)))

(defun parse-pir (text)
  "Parse P-IR source text into a list of PIR-STANZA structs.
Explicit '; Stanza ...:' / 'Label:' headers group lines across blank lines;
headerless blocks split on blank lines."
  (let ((stanzas '())
        (cur-name nil)
        (cur-start nil)
        (cur-lines '())
        (cur-meta '())
        (stanza-idx 0))
    (labels ((flush-stanza ()
               (when cur-lines
                 (incf stanza-idx)
                 (push (make-pir-stanza
                        :name (or cur-name (format nil "Stanza_~D" stanza-idx))
                        :start-line cur-start
                        :lines (nreverse cur-lines)
                        :meta (nreverse cur-meta))
                       stanzas)
                 (setf cur-name nil cur-start nil cur-lines '() cur-meta '()))))
      (loop for raw-line in (split-char text #\Newline)
            for line-no from 1
            for maybe-name = (extract-stanza-name raw-line)
            for maybe-meta = (unless maybe-name (parse-pir-meta-line raw-line))
            for code = (strip-comment raw-line)
            do (cond
                 (maybe-name
                  (flush-stanza)
                  (setf cur-name maybe-name cur-start line-no))
                 (maybe-meta
                  (dolist (kv maybe-meta) (push kv cur-meta)))
                 ((zerop (length code))
                  (when (and (null cur-name) (zerop (length (trim-ws raw-line))))
                    (flush-stanza)))
                 (t
                  (unless cur-start (setf cur-start line-no))
                  (push (parse-pir-line code line-no) cur-lines))))
      (flush-stanza))
    (nreverse stanzas)))

;;; ---------------------------------------------------------------------------
;;; 4. Phonetics & Slant Rhyme Matcher
;;; ---------------------------------------------------------------------------

(defun strip-slashes (ipa)
  (string-trim '(#\/) ipa))

(defun ipa-vowel-p (ch)
  (find ch "aeiouæɑɔəɛɪʊʌɜ"))

(defun split-nucleus-coda (ipa)
  "Split IPA rhyme tail '/aʊnt/' into (values \"aʊ\" \"nt\")."
  (let* ((s (strip-slashes ipa))
         (pos (position-if-not #'ipa-vowel-p s)))
    (if pos
        (values (subseq s 0 pos) (subseq s pos))
        (values s ""))))

(defun edit-distance-le-1-p (a b)
  "Return T if strings A and B have Levenshtein distance <= 1."
  (let ((la (length a))
        (lb (length b)))
    (cond
      ((> (abs (- la lb)) 1) nil)
      ((= la lb)
       (<= (loop for i below la count (char/= (char a i) (char b i))) 1))
      (t
       (let ((short (if (< la lb) a b))
             (long  (if (< la lb) b a)))
         (loop with i = 0 with j = 0 with diffs = 0
               while (and (< i (length short)) (< j (length long)))
               if (char= (char short i) (char long j))
                 do (incf i) (incf j)
               else
                 do (incf diffs) (incf j)
                    (when (> diffs 1) (return nil))
               finally (return t)))))))

(defun lookup-rhyme-tail (word)
  (gethash (string-downcase word) *rhyme-dict*))

(defun rhyme-relation (tail-a tail-b)
  "Return :exact, :slant, or NIL for two IPA rhyme tails."
  (cond
    ((or (null tail-a) (null tail-b)) nil)
    ((string= tail-a tail-b) :exact)
    (t
     (multiple-value-bind (nuc-a coda-a) (split-nucleus-coda tail-a)
       (multiple-value-bind (nuc-b coda-b) (split-nucleus-coda tail-b)
         (when (and (string= nuc-a nuc-b)
                    (> (length nuc-a) 0)
                    (edit-distance-le-1-p coda-a coda-b))
           :slant))))))

;;; ---------------------------------------------------------------------------
;;; 5. Scansion & Rhyme Verifier
;;; ---------------------------------------------------------------------------

(defparameter *valid-meters*
  '((0 1 0 1)       ; Iambic Dimeter (4/4)
    (1 0 1 0)       ; Trochaic Dimeter (4/4)
    (1 0 0 1)       ; Choriamb (4/4)
    (0 0 1 0 0 1)   ; Anapestic Dimeter (6/8)
    (1 0 0 1 0 0))) ; Dactylic Dimeter (6/8)

(defun verify-line-meter (stanza-name line line-index)
  "Enforce one of *VALID-METERS* (4-op or 6-op spondee-free meters)
and reject adjacent DUM-DUM spondees (E0401) and numeric registers."
  (declare (ignore line-index))
  (let* ((diags '())
         (ops (pir-line-ops line))
         (line-no (pir-line-line-no line))
         (stresses '())
         (op-stresses '()))
    (dolist (op ops)
      (dolist (tok (pir-op-tokens op))
        (when (numeric-register-p tok)
          (push (make-diagnostic
                 :severity :error :code "E0402" :name "NumericRegisterBanned"
                 :stanza stanza-name :line line-no
                 :message (format nil "Numeric SSA register '~A' is banned in P-IR." tok))
                diags)))
      (let ((s (opcode-stress (pir-op-opcode op))))
        (push (cons op s) op-stresses)
        (if (null s)
            (push (make-diagnostic
                   :severity :error :code "E0401" :name "UnknownOpcode"
                   :stanza stanza-name :line line-no
                   :message (format nil "Unknown opcode '~A' has no metrical stress class."
                                    (pir-op-opcode op)))
                  diags)
            (push s stresses))))
    (setf stresses (nreverse stresses)
          op-stresses (nreverse op-stresses))
    ;; Illegal Spondee (adjacent DUM-DUM)
    (loop for ((op1 . s1) (op2 . s2)) on op-stresses
          while op2
          when (and (eql s1 1) (eql s2 1))
            do (push (make-diagnostic
                      :severity :error :code "E0401" :name "IllegalSpondee"
                      :stanza stanza-name :line line-no
                      :message (format nil "Spondee (~A + ~A) breaks dual-issue port balance. Insert an unstressed ALU op."
                                       (pir-op-opcode op1) (pir-op-opcode op2)))
                     diags))
    ;; Match any valid spondee-free meter in *VALID-METERS*
    (let ((valid-meter (member stresses *valid-meters* :test #'equal)))
      (unless (or valid-meter
                  (find "E0401" diags :key #'diagnostic-code :test #'string=))
        (push (make-diagnostic
               :severity :error :code "E0401" :name "MetricalMismatch"
               :stanza stanza-name :line line-no
               :message (format nil "Expected one of ~A, got ~A (~D ops)."
                                *valid-meters* stresses (length ops)))
              diags)))
    (nreverse diags)))

(defun check-rhyme-pair (stanza-name line-a line-b allow-slant)
  "Check whether LINE-A and LINE-B rhyme. Returns (values ok-p diagnostics)."
  (let* ((tok-a (pir-line-terminal-token line-a))
         (tok-b (pir-line-terminal-token line-b))
         (tail-a (lookup-rhyme-tail tok-a))
         (tail-b (lookup-rhyme-tail tok-b))
         (rel (rhyme-relation tail-a tail-b)))
    (cond
      ((eq rel :exact) (values t nil))
      ((and (eq rel :slant) allow-slant)
       (values t (list (make-diagnostic
                        :severity :warning :code "W0104" :name "SlantRhymeCast"
                        :stanza stanza-name :line (pir-line-line-no line-b)
                        :message (format nil "Slant rhyme between %~A (~A) and %~A (~A). Implicit cast performed."
                                         tok-a tail-a tok-b tail-b)))))
      ((eq rel :slant)
       (values nil (list (make-diagnostic
                          :severity :error :code "E0402" :name "UnrhymedOrphan"
                          :stanza stanza-name :line (pir-line-line-no line-b)
                          :message (format nil "Slant rhyme between %~A (~A) and %~A (~A) rejected (use --allow-slant-coercion)."
                                           tok-a tail-a tok-b tail-b)))))
      (t
       (values nil (list (make-diagnostic
                          :severity :error :code "E0402" :name "UnrhymedOrphan"
                          :stanza stanza-name :line (pir-line-line-no line-a)
                          :message (format nil "Broken couplet: %~A (~A) does not rhyme with %~A (~A)."
                                           tok-a (or tail-a "UNKNOWN") tok-b (or tail-b "UNKNOWN")))))))))

(defun verify-stanza-rhymes (stanza allow-slant)
  "Verify AABB or ABAB rhyme pairs, linear consumption (E0403), and no orphans (E0402)."
  (let* ((name (pir-stanza-name stanza))
         (lines (pir-stanza-lines stanza))
         (n (length lines))
         (diags '()))
    ;; Linear liveness: >2 occurrences of the same rhyme tail in a stanza -> E0403
    (let ((tail-counts (make-hash-table :test #'equal)))
      (dolist (ln lines)
        (let ((tail (lookup-rhyme-tail (pir-line-terminal-token ln))))
          (when tail
            (when (= (incf (gethash tail tail-counts 0)) 3)
              (push (make-diagnostic
                     :severity :error :code "E0403" :name "OverrhymedRegister"
                     :stanza name :line (pir-line-line-no ln)
                     :message (format nil "Linearity violation: %~A (~A) rhymed twice without a clone stanza."
                                      (pir-line-terminal-token ln) tail))
                    diags))))))
    (cond
      ((= n 2)
       (multiple-value-bind (ok pair-diags)
           (check-rhyme-pair name (first lines) (second lines) allow-slant)
         (declare (ignore ok))
         (setf diags (append diags pair-diags))))
      ((= n 4)
       (destructuring-bind (l1 l2 l3 l4) lines
         (multiple-value-bind (aabb-1 d-aabb-1) (check-rhyme-pair name l1 l2 allow-slant)
           (multiple-value-bind (aabb-2 d-aabb-2) (check-rhyme-pair name l3 l4 allow-slant)
             (multiple-value-bind (abab-1 d-abab-1) (check-rhyme-pair name l1 l3 allow-slant)
               (multiple-value-bind (abab-2 d-abab-2) (check-rhyme-pair name l2 l4 allow-slant)
                 (cond
                   ((and aabb-1 aabb-2)
                    (setf diags (append diags d-aabb-1 d-aabb-2)))
                   ((and abab-1 abab-2)
                    (setf diags (append diags d-abab-1 d-abab-2)))
                   (t
                    (let ((aabb-fails (+ (if aabb-1 0 1) (if aabb-2 0 1)))
                          (abab-fails (+ (if abab-1 0 1) (if abab-2 0 1))))
                      (setf diags (append diags (if (<= abab-fails aabb-fails)
                                                    (append d-abab-1 d-abab-2)
                                                    (append d-aabb-1 d-aabb-2)))))))))))))
      ((oddp n)
       (let ((last-ln (car (last lines))))
         (push (make-diagnostic
                :severity :error :code "E0402" :name "UnrhymedOrphan"
                :stanza name :line (pir-line-line-no last-ln)
                :message (format nil "Odd line count (~D) leaves %~A without a rhyming consumer."
                                 n (pir-line-terminal-token last-ln)))
               diags))))
    diags))

(defun isa-cache-line-bytes (isa)
  "Default L1i cache-line byte budget for ISA profile (:fixed32, :rvc, :sh4, :vr4300)."
  (ecase isa
    (:fixed32 64)
    (:rvc     64)
    (:sh4     32)
    (:vr4300  32)))

(defun op-byte-width (opcode &key (isa :fixed32))
  "Instruction byte width for OPCODE under ISA.
Under :RVC (quantitative meter), unstressed ALU ops (da=0) are 16-bit (2B, 1 mora)
and stressed Mem/Mul/Branch ops (DUM=1) are 32-bit (4B, 2 morae), so 6-op anapestic
and dactylic lines are 16B exact (4 lines = 64B). Under :SH4, all ops are 16-bit (2B)."
  (ecase isa
    (:fixed32 4)
    (:vr4300  4)
    (:sh4     2)
    (:rvc     (if (eql (opcode-stress opcode) 0) 2 4))))

(defun stanza-byte-size (stanza &key (isa :fixed32))
  "Compute total encoded byte size and op count of STANZA under ISA."
  (let ((bytes 0) (ops 0))
    (dolist (ln (pir-stanza-lines stanza))
      (dolist (op (pir-line-ops ln))
        (incf ops)
        (incf bytes (op-byte-width (pir-op-opcode op) :isa isa))))
    (values bytes ops)))

(defun verify-stanza (stanza &key (allow-slant-coercion nil) (isa :fixed32) (cache-line-bytes nil))
  "Verify L1i byte-budget cap (E0404), metrical scansion (E0401), and rhyme scheme (E0402/E0403/W0104)."
  (let* ((name (pir-stanza-name stanza))
         (lines (pir-stanza-lines stanza))
         (budget (or cache-line-bytes (isa-cache-line-bytes isa)))
         (diags '()))
    (multiple-value-bind (total-bytes total-ops) (stanza-byte-size stanza :isa isa)
      (when (or (> (length lines) 4) (> total-bytes budget))
        (let ((err-line (pir-line-line-no (if (> (length lines) 4)
                                              (fifth lines)
                                              (car (last lines))))))
          (push (make-diagnostic
                 :severity :error :code "E0404" :name "StanzaCacheSpill"
                 :stanza name :line err-line
                 :message (format nil "Block has ~D lines (~D ops, ~DB), exceeding ~DB L1i cache-line budget (~A)."
                                  (length lines) total-ops total-bytes budget isa))
                diags))))
    (loop for ln in lines
          for idx from 0
          do (setf diags (append diags (verify-line-meter name ln idx))))
    (when (<= (length lines) 4)
      (setf diags (append diags (verify-stanza-rhymes stanza allow-slant-coercion))))
    diags))

(defun verify-pir (text &key (allow-slant-coercion nil) (isa :fixed32) (cache-line-bytes nil))
  "Parse and verify all stanzas in TEXT. Returns (values ok-p diagnostics)."
  (let* ((stanzas (parse-pir text))
         (diags (loop for s in stanzas
                      append (verify-stanza s
                                            :allow-slant-coercion allow-slant-coercion
                                            :isa isa
                                            :cache-line-bytes cache-line-bytes)))
         (has-errors (some (lambda (d) (eq (diagnostic-severity d) :error)) diags)))
    (values (not has-errors) diags)))

;;; ---------------------------------------------------------------------------
;;; 6. Built-in Verification Suite (SPEC-0001 Part III & Part IV)
;;; ---------------------------------------------------------------------------

(defparameter *spec-burst-limit-pir*
"; Stanza 1: BurstLimit_Check (Iambic Dimeter | ABAB Cross-Rhyme | .p2align 6)
; Line 1: da | DUM | da | DUM [Rhyme A: /eɪt/]
xor %z, %z, %z       | load %cur, [%ptr_req]  | add %one, %z, 1      | load %lim, [%rate]

; Line 2: da | DUM | da | DUM [Rhyme B: /æp/]
add %nxt, %cur, %one | store %nxt, [%ptr_req] | cmp %over, %nxt, %lim| store %over, [%cap]

; Line 3: da | DUM | da | DUM [Rhyme A: /eɪt/]
add %code, %z, 429   | mul %pen, %code, %one  | and %flg, %over, 1   | store %pen, [%gate]

; Line 4: da | DUM | da | DUM [Rhyme B: /æp/]
xor %zero, %z, %z    | load %chk, [%cap]      | cmp %go, %chk, %zero | br %go, label %trap
")

(defparameter *trochaic-aabb-pir*
"; Stanza 2: HotEntry_AABB (Trochaic Inversion on Line 1 | AABB Couplets)
load %cur, [%ptr]    | add %one, %z, 1        | sub %rem, %cur, %one | store %rem, [%rate]
xor %z, %z, %z       | load %lim, [%ptr]      | cmp %ok, %rem, %lim  | store %ok, [%gate]
add %a, %z, 1        | mul %b, %a, %lim       | and %c, %b, 1        | store %c, [%cap]
xor %d, %d, %d       | load %e, [%cap]        | cmp %f, %e, %d       | br %f, label %trap
")

(defparameter *spondee-pir*
"; Stanza 3: BadSpondee
load %a, [%ptr]      | mul %b, %a, %c         | add %d, %b, 1        | store %d, [%rate]
xor %z, %z, %z       | load %e, [%ptr]        | add %f, %z, 1        | store %f, [%gate]
")

(defparameter *orphan-pir*
"; Stanza 4: BadOrphan
xor %z, %z, %z       | load %cur, [%ptr]      | add %one, %z, 1      | load %lim, [%rate]
add %nxt, %cur, %one | store %nxt, [%ptr]     | cmp %over, %nxt, %lim| store %over, [%slot]
")

(defparameter *overrhyme-pir*
"; Stanza 5: BadOverrhyme
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%rate]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%gate]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%state]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%cap]
")

(defparameter *spill-pir*
"; Stanza 6: BadPentastich
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%rate]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%gate]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%cap]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%trap]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%slot]
")

(defparameter *slant-pir*
"; Stanza 7: SlantCoercion
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%count]
xor %z, %z, %z       | load %a, [%ptr]        | add %b, %z, 1        | store %b, [%bound]
")

(defparameter *anapestic-quatrain-pir*
"; Stanza 8: AnapesticQuatrain (4x6 ops = 96B on fixed32 -> E0404; 64B exact on RVC quantitative meter)
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%rate]
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%gate]
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%cap]
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%trap]
")

(defparameter *anapestic-couplet-pir*
"; Stanza 9: AnapesticCouplet (2x6 ops = 48B <= 64B on fixed32)
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%rate]
xor %z, %z, %z | add %a, %z, 1 | load %b, [%ptr] | add %c, %a, 1 | sub %d, %c, 1 | store %d, [%gate]
")

(defun parse-isa (str)
  (let ((s (string-downcase str)))
    (cond
      ((member s '("fixed32" "aarch64" "riscv64" "mips") :test #'string=) :fixed32)
      ((member s '("rvc" "thumb2" "quantitative") :test #'string=) :rvc)
      ((member s '("sh4" "sh2" "dreamcast") :test #'string=) :sh4)
      ((member s '("vr4300" "n64") :test #'string=) :vr4300)
      (t (error "Unknown ISA profile: ~A (expected fixed32, rvc, sh4, or vr4300)" str)))))

(defun run-tests ()
  (let ((cases
          (list
           (list "Spec BurstLimit_Check (ABAB)"       *spec-burst-limit-pir*  nil :fixed32 t   nil)
           (list "Trochaic Inversion + AABB"          *trochaic-aabb-pir*     nil :fixed32 t   nil)
           (list "E0401 IllegalSpondee"               *spondee-pir*           nil :fixed32 nil "E0401")
           (list "E0402 UnrhymedOrphan"               *orphan-pir*            nil :fixed32 nil "E0402")
           (list "E0403 OverrhymedRegister"           *overrhyme-pir*         nil :fixed32 nil "E0403")
           (list "E0404 StanzaCacheSpill"             *spill-pir*             nil :fixed32 nil "E0404")
           (list "Slant rejected by default"          *slant-pir*             nil :fixed32 nil "E0402")
           (list "W0104 SlantRhymeCast allowed"       *slant-pir*             t   :fixed32 t   "W0104")
           (list "E0404 6-op quatrain spills fixed32" *anapestic-quatrain-pir* nil :fixed32 nil "E0404")
           (list "6-op quatrain fits RVC (64B exact)" *anapestic-quatrain-pir* nil :rvc     t   nil)
           (list "6-op couplet fits fixed32 (48B)"    *anapestic-couplet-pir* nil :fixed32 t   nil)))
        (passed 0))
    (dolist (c cases)
      (destructuring-bind (label pir allow-slant isa expect-ok expect-code) c
        (multiple-value-bind (ok diags)
            (verify-pir pir :allow-slant-coercion allow-slant :isa isa)
          (let ((code-ok (or (null expect-code)
                             (find expect-code diags :key #'diagnostic-code :test #'string=))))
            (if (and (eq (not (null ok)) expect-ok) code-ok)
                (progn (incf passed)
                       (format t "PASS: ~A~%" label))
                (format t "FAIL: ~A (ok=~A, diags=~A)~%"
                        label ok (mapcar #'format-diagnostic diags)))
            (dolist (d diags)
              (format t "      ~A~%" (format-diagnostic d)))))))
    (format t "~%~D/~D tests passed.~%" passed (length cases))
    (= passed (length cases))))

;;; ---------------------------------------------------------------------------
;;; 7. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun exit-code (code)
  #+sbcl  (sb-ext:exit :code code)
  #+clisp (ext:exit code)
  #+ecl   (ext:quit code)
  #-(or sbcl clisp ecl) code)

(defun main ()
  (let ((args (cli-args))
        (allow-slant nil)
        (isa :fixed32)
        (files '()))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "--allow-slant-coercion") (setf allow-slant t))
               ((string= a "--isa") (setf isa (parse-isa (pop args))))
               (t (push a files))))
    (setf files (nreverse files))
    (if (null files)
        (unless (run-tests)
          (exit-code 1))
        (let ((all-ok t))
          (dolist (path files)
            (multiple-value-bind (ok diags)
                (verify-pir (read-file-string path) :allow-slant-coercion allow-slant :isa isa)
              (dolist (d diags)
                (format t "~A~%" (format-diagnostic d)))
              (format t "~A: ~A~%" path (if ok "OK" "FAILED"))
              (unless ok (setf all-ok nil))))
          (unless all-ok
            (exit-code 1))))))

(defvar cl-user::*canto-no-main* nil)
(unless cl-user::*canto-no-main*
  (main))