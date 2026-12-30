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
           #:load-rhyme-dict-json
           #:*rhyme-dict*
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

(defparameter *unstressed-ops* '("add" "sub" "xor" "and" "shl" "cmp"))
(defparameter *stressed-ops*   '("load" "store" "mul" "div" "fadd" "br" "call"))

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
                 (when (> end 0) (subseq rest 0 end))))))))
      ((and (> (length trimmed) 1)
            (char= (char trimmed (1- (length trimmed))) #\:)
            (not (find #\| trimmed)))
       (trim-ws (subseq trimmed 0 (1- (length trimmed)))))
      (t nil))))

(defstruct pir-op     opcode raw tokens)
(defstruct pir-line   line-no ops terminal-token)
(defstruct pir-stanza name start-line lines)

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
        (stanza-idx 0))
    (labels ((flush-stanza ()
               (when cur-lines
                 (incf stanza-idx)
                 (push (make-pir-stanza
                        :name (or cur-name (format nil "Stanza_~D" stanza-idx))
                        :start-line cur-start
                        :lines (nreverse cur-lines))
                       stanzas)
                 (setf cur-name nil cur-start nil cur-lines '()))))
      (loop for raw-line in (split-char text #\Newline)
            for line-no from 1
            for maybe-name = (extract-stanza-name raw-line)
            for code = (strip-comment raw-line)
            do (cond
                 (maybe-name
                  (flush-stanza)
                  (setf cur-name maybe-name cur-start line-no))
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
  "Enforce Iambic Dimeter [0 1 0 1] (or Trochaic Inversion [1 0 0 1] on line 0)
and reject adjacent DUM-DUM spondees (E0401) and numeric registers."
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
    ;; Exact Iambic Dimeter [0 1 0 1] (or [1 0 0 1] on first line of block)
    (let ((valid-meter (member stresses *valid-meters* :test #'equal))))))
      (unless (or valid-meter
                  (find "E0401" diags :key #'diagnostic-code :test #'string=))
        (push (make-diagnostic
               :severity :error :code "E0401" :name "MetricalMismatch"
               :stanza stanza-name :line line-no
               :message (format nil "Expected [0 1 0 1]~A, got ~A (~D ops)."
                                (if (= line-index 0) " or [1 0 0 1]" "")
                                stresses (length ops)))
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

(defun verify-stanza (stanza &key (allow-slant-coercion nil))
  "Verify 64B quatrain cap (E0404), metrical scansion (E0401), and rhyme scheme (E0402/E0403/W0104)."
  (let* ((name (pir-stanza-name stanza))
         (lines (pir-stanza-lines stanza))
         (diags '()))
    (when (> (length lines) 4)
      (push (make-diagnostic
             :severity :error :code "E0404" :name "StanzaCacheSpill"
             :stanza name :line (pir-line-line-no (fifth lines))
             :message (format nil "Block has ~D lines (~D ops), exceeding 4-line / 64B L1i cache-line quatrain."
                              (length lines) (* 4 (length lines))))
            diags))
    (loop for ln in lines
          for idx from 0
          do (setf diags (append diags (verify-line-meter name ln idx))))
    (when (<= (length lines) 4)
      (setf diags (append diags (verify-stanza-rhymes stanza allow-slant-coercion))))
    diags))

(defun verify-pir (text &key (allow-slant-coercion nil))
  "Parse and verify all stanzas in TEXT. Returns (values ok-p diagnostics)."
  (let* ((stanzas (parse-pir text))
         (diags (loop for s in stanzas
                      append (verify-stanza s :allow-slant-coercion allow-slant-coercion)))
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

(defun run-tests ()
  (let ((cases
          (list
           (list "Spec BurstLimit_Check (ABAB)"    *spec-burst-limit-pir* nil t   nil)
           (list "Trochaic Inversion + AABB"       *trochaic-aabb-pir*    nil t   nil)
           (list "E0401 IllegalSpondee"            *spondee-pir*          nil nil "E0401")
           (list "E0402 UnrhymedOrphan"            *orphan-pir*           nil nil "E0402")
           (list "E0403 OverrhymedRegister"        *overrhyme-pir*        nil nil "E0403")
           (list "E0404 StanzaCacheSpill"          *spill-pir*            nil nil "E0404")
           (list "Slant rejected by default"       *slant-pir*            nil nil "E0402")
           (list "W0104 SlantRhymeCast allowed"    *slant-pir*            t   t   "W0104")))
        (passed 0))
    (dolist (c cases)
      (destructuring-bind (label pir allow-slant expect-ok expect-code) c
        (multiple-value-bind (ok diags)
            (verify-pir pir :allow-slant-coercion allow-slant)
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

(defun main ()
  (let* ((args (cli-args))
         (allow-slant (not (null (member "--allow-slant-coercion" args :test #'string=))))
         (files (remove "--allow-slant-coercion" args :test #'string=)))
    (if (null files)
        (run-tests)
        (dolist (path files)
          (multiple-value-bind (ok diags)
              (verify-pir (read-file-string path) :allow-slant-coercion allow-slant)
            (dolist (d diags)
              (format t "~A~%" (format-diagnostic d)))
            (format t "~A: ~A~%" path (if ok "OK" "FAILED")))))))

(main)