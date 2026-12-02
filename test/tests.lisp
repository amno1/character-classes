;;;; tests.lisp -- Regression test suite for CHARACTER-CLASSES

(defpackage #:character-classes-tests
  (:use #:cl #:character-classes #+sbcl #:sb-rt #-sbcl #:rt)
  (:export #:run-tests))

(in-package #:character-classes-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers & Shared Fixtures
;;; ---------------------------------------------------------------------------

(defmacro deftest-bool (name form expected)
  "Define an RT test normalizing generalized booleans to T or NIL."
  `(deftest ,name (not (null ,form)) ,expected))

(defparameter *repertoire-predicates*
  (list #'alphabetic-char-p
        #'alphanumeric-char-p
        #'blank-char-p
        #'control-char-p
        #'decimal-digit-char-p
        #'lowercase-char-p
        #'newline-char-p
        #'printing-char-p
        #'punctuation-char-p
        #'uppercase-char-p
        #'visible-char-p
        #'whitespace-char-p
        #'word-char-p))

;;; ---------------------------------------------------------------------------
;;; 1. Metadata, Arity & Opt-In Inlining
;;; ---------------------------------------------------------------------------

(deftest-bool metadata.unicode-version
  (and (stringp +unicode-version+)
       (plusp (length +unicode-version+)))
  t)

(deftest-bool api.repertoire-and-one-arg-dispatch
  (let ((one-arg-preds (list #'ascii-char-p
                             #'hex-digit-char-p
                             #'octal-digit-char-p)))
    (and (= (+ (length *repertoire-predicates*) (length one-arg-preds)) 16)
         (every (lambda (fn)
                  (progn
                    (funcall fn #\A :ascii)
                    (funcall fn #\A :unicode)
                    (funcall fn #\A :base-char)
                    (funcall fn #\A "A")
                    t))
                *repertoire-predicates*)
         (every (lambda (fn)
                  (progn
                    (funcall fn #\A)
                    t))
                one-arg-preds)))
  t)

(deftest-bool api.external-inline-expansion
  (flet ((scan-ascii (ch)
           (declare (type character ch)
                    (inline whitespace-char-p word-char-p printing-char-p)
                    (optimize (speed 3) (safety 0)))
           (list (whitespace-char-p ch :ascii)
                 (word-char-p ch :ascii)
                 (printing-char-p ch :ascii)))
         (scan-unicode (ch)
           (declare (type character ch)
                    (inline whitespace-char-p word-char-p printing-char-p)
                    (optimize (speed 3) (safety 0)))
           (list (whitespace-char-p ch :unicode)
                 (word-char-p ch :unicode)
                 (printing-char-p ch :unicode))))
    (and (equal (scan-ascii #\Space) '(t nil t))
         (equal (scan-ascii #\A) '(nil t t))
         (equal (scan-ascii #\Newline) '(t nil nil))
         (equal (scan-unicode (code-char #x00A0)) '(t nil t))
         (equal (scan-unicode (code-char #x00E9)) '(nil t t))
         (equal (scan-unicode (code-char #x0085)) '(t nil nil))))
  t)

;;; ---------------------------------------------------------------------------
;;; 2. ASCII-CHAR-P
;;; ---------------------------------------------------------------------------

(deftest-bool ascii.null
  (ascii-char-p (code-char 0))
  t)

(deftest-bool ascii.space
  (ascii-char-p #\Space)
  t)

(deftest-bool ascii.del
  (ascii-char-p (code-char 127))
  t)

(deftest-bool ascii.non-ascii-128
  (ascii-char-p (code-char 128))
  nil)

(deftest-bool ascii.latin1-e-acute
  (ascii-char-p (code-char #x00E9))
  nil)

;;; ---------------------------------------------------------------------------
;;; 3. ALPHABETIC, ALPHANUMERIC, LOWERCASE, UPPERCASE
;;; ---------------------------------------------------------------------------

(deftest-bool alpha.ascii-boundaries
  (and (alphabetic-char-p #\A :ascii)
       (alphabetic-char-p #\z :ascii)
       (not (alphabetic-char-p #\0 :ascii))
       (not (alphabetic-char-p #\_ :ascii))
       (not (alphabetic-char-p (code-char #x00E9) :ascii)))
  t)

(deftest-bool alpha.unicode-other-alphabetic-and-lowercase
  (and (alphabetic-char-p (code-char #x00E9) :unicode)
       (lowercase-char-p (code-char #x00AA) :unicode) ; FEMININE ORDINAL INDICATOR
       (alphabetic-char-p (code-char #x00AA) :unicode)
       (not (uppercase-char-p (code-char #x00AA) :unicode)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x0345) '(and) '(or))
(deftest-bool alpha.unicode-ypogegrammeni
  (and (alphabetic-char-p (code-char #x0345) :unicode) ; Other_Alphabetic
       (word-char-p (code-char #x0345) :unicode))
  t)

(deftest-bool case.ascii-and-unicode
  (and (lowercase-char-p #\a :ascii)
       (not (lowercase-char-p #\A :ascii))
       (uppercase-char-p #\A :ascii)
       (not (uppercase-char-p #\a :ascii))
       (lowercase-char-p (code-char #x00E9) :unicode)
       (uppercase-char-p (code-char #x00C9) :unicode)
       (not (lowercase-char-p (code-char #x00E9) :ascii))
       (not (uppercase-char-p (code-char #x00C9) :ascii)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x0660) '(and) '(or))
(deftest-bool alnum.unicode-includes-non-ascii-digits
  (let ((arabic-zero (code-char #x0660)))
    (and (decimal-digit-char-p arabic-zero :unicode)
         (alphanumeric-char-p arabic-zero :unicode)
         (not (alphanumeric-char-p arabic-zero :ascii))))
  t)

;;; ---------------------------------------------------------------------------
;;; 4. BLANK-CHAR-P ([:blank:])
;;; ---------------------------------------------------------------------------

(deftest-bool blank.ascii-space
  (blank-char-p #\Space :ascii)
  t)

(deftest-bool blank.ascii-tab
  (blank-char-p #\Tab :ascii)
  t)

(deftest-bool blank.ascii-newline-is-false
  (blank-char-p #\Newline :ascii)
  nil)

(deftest-bool blank.unicode-nbsp-in-ascii-mode
  (blank-char-p (code-char #x00A0) :ascii)
  nil)

(deftest-bool blank.unicode-nbsp-in-unicode-mode
  (blank-char-p (code-char #x00A0) :unicode)
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x3000) '(and) '(or))
(deftest-bool blank.unicode-ideographic-space
  (blank-char-p (code-char #x3000) :unicode)
  t)

(deftest-bool blank.custom-list-bag
  (blank-char-p #\_ '(#\Space #\_))
  t)

(deftest-bool blank.custom-string-bag
  (and (blank-char-p #\_ "_ ")
       (not (blank-char-p #\Tab "_ ")))
  t)

(deftest-bool blank.custom-vector-bag
  (and (blank-char-p #\a #(#\a #\b))
       (not (blank-char-p #\c #(#\a #\b))))
  t)

(deftest-bool bags.empty-and-non-simple-sequences
  (let ((adj-str (make-array 2 :element-type 'character
                               :adjustable t
                               :initial-contents '(#\a #\_)))
        (adj-vec (make-array 2 :adjustable t
                               :fill-pointer 2
                               :initial-contents '(#\x #\y)))
        (ucs-str (make-array 2 :element-type 'character
                               :initial-contents (list (code-char #x00E9) #\z))))
    (and (not (blank-char-p #\Space ""))
         (not (blank-char-p #\Space '()))
         (not (blank-char-p #\Space #()))
         (word-char-p #\_ adj-str)
         (not (word-char-p #\b adj-str))
         (punctuation-char-p #\x adj-vec)
         (not (punctuation-char-p #\z adj-vec))
         (alphabetic-char-p (code-char #x00E9) ucs-str)
         (not (alphabetic-char-p #\a ucs-str))))
  t)

(deftest-bool blank.base-char-repertoire
  (let ((nbsp (code-char #x00A0)))
    (and (blank-char-p #\Space :base-char)
         (if (typep nbsp 'base-char)
             (blank-char-p nbsp :base-char)
             (not (blank-char-p nbsp :base-char)))))
  t)

;;; ---------------------------------------------------------------------------
;;; 5. NEWLINE-CHAR-P (UTS #18 RL1.6)
;;; ---------------------------------------------------------------------------

(deftest-bool newline.ascii-vertical-whitespace
  (every (lambda (code) (newline-char-p (code-char code) :ascii))
         '(#x0A #x0B #x0C #x0D))
  t)

(deftest-bool newline.ascii-excludes-space-and-tab
  (or (newline-char-p #\Space :ascii)
      (newline-char-p #\Tab :ascii))
  nil)

(deftest-bool newline.ascii-excludes-nel
  (newline-char-p (code-char #x0085) :ascii)
  nil)

(deftest-bool newline.unicode-nel
  (newline-char-p (code-char #x0085) :unicode)
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x2029) '(and) '(or))
(deftest-bool newline.ascii-excludes-unicode-separators
  (or (newline-char-p (code-char #x2028) :ascii)
      (newline-char-p (code-char #x2029) :ascii))
  nil)

#+#.(cl:if (cl:> cl:char-code-limit #x2029) '(and) '(or))
(deftest-bool newline.unicode-separators
  (every (lambda (code) (newline-char-p (code-char code) :unicode))
         '(#x0A #x0B #x0C #x0D #x0085 #x2028 #x2029))
  t)

(deftest-bool newline.unicode-excludes-nbsp
  (newline-char-p (code-char #x00A0) :unicode)
  nil)

;;; ---------------------------------------------------------------------------
;;; 6. WHITESPACE-CHAR-P ([:space:]) & Partition Invariant
;;; ---------------------------------------------------------------------------

(deftest-bool whitespace.ascii-set
  (every (lambda (code) (whitespace-char-p (code-char code) :ascii))
         '(9 10 11 12 13 32))
  t)

(deftest-bool whitespace.ascii-excludes-nbsp
  (whitespace-char-p (code-char #x00A0) :ascii)
  nil)

#+#.(cl:if (cl:> cl:char-code-limit #x2029) '(and) '(or))
(deftest-bool whitespace.unicode-separators
  (and (whitespace-char-p (code-char #x2028) :unicode)
       (whitespace-char-p (code-char #x2029) :unicode))
  t)

(deftest-bool whitespace.unicode-nel
  (whitespace-char-p (code-char #x0085) :unicode)
  t)

(deftest-bool whitespace.dynamic-default
  (let ((*default-char-repertoire* :ascii))
    (whitespace-char-p (code-char #x00A0)))
  nil)

(deftest-bool whitespace.partition-ascii-and-base-char
  (loop for code from 0 below (min char-code-limit 256)
        for ch = (code-char code)
        always (or (null ch)
                   (and (eq (not (null (whitespace-char-p ch :ascii)))
                            (or (not (null (blank-char-p ch :ascii)))
                                (not (null (newline-char-p ch :ascii)))))
                        (eq (not (null (whitespace-char-p ch :base-char)))
                            (or (not (null (blank-char-p ch :base-char)))
                                (not (null (newline-char-p ch :base-char)))))
                        (not (and (blank-char-p ch :ascii)
                                  (newline-char-p ch :ascii))))))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x3000) '(and) '(or))
(deftest-bool whitespace.partition-unicode-bmp
  (loop for code from 0 to #x3000
        for ch = (code-char code)
        always (or (null ch)
                   (and (eq (not (null (whitespace-char-p ch :unicode)))
                            (or (not (null (blank-char-p ch :unicode)))
                                (not (null (newline-char-p ch :unicode)))))
                        (not (and (blank-char-p ch :unicode)
                                  (newline-char-p ch :unicode))))))
  t)

;;; ---------------------------------------------------------------------------
;;; 7. CONTROL, PUNCTUATION, WORD
;;; ---------------------------------------------------------------------------

(deftest-bool control.ascii-c0-and-del
  (and (loop for i from 0 to 31
             always (control-char-p (code-char i) :ascii))
       (control-char-p (code-char 127) :ascii)
       (not (control-char-p (code-char #x0085) :ascii))
       (control-char-p (code-char #x0085) :unicode)
       (not (control-char-p #\Space :unicode)))
  t)

(deftest-bool punct.ascii-and-latin1
  (and (punctuation-char-p #\! :ascii)
       (punctuation-char-p #\_ :ascii)
       (not (punctuation-char-p #\Space :ascii))
       (not (punctuation-char-p #\a :ascii))
       (not (punctuation-char-p #\5 :ascii)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x20AC) '(and) '(or))
(deftest-bool punct.unicode-dash-quotes-currency
  (and (punctuation-char-p (code-char #x2014) :unicode) ; EM DASH
       (punctuation-char-p (code-char #x201C) :unicode) ; LEFT DOUBLE QUOTATION MARK
       (punctuation-char-p (code-char #x20AC) :unicode) ; EURO SIGN
       (not (punctuation-char-p (code-char #x2014) :ascii)))
  t)

(deftest-bool word.ascii-and-latin1
  (and (word-char-p #\a :ascii)
       (word-char-p #\Z :ascii)
       (word-char-p #\7 :ascii)
       (word-char-p #\_ :ascii)
       (not (word-char-p #\- :ascii))
       (word-char-p (code-char #x00E9) :unicode)
       (not (word-char-p (code-char #x00E9) :ascii)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x0301) '(and) '(or))
(deftest-bool word.unicode-combining-mark
  (word-char-p (code-char #x0301) :unicode)
  t)

;;; ---------------------------------------------------------------------------
;;; 8. PRINTING-CHAR-P & VISIBLE-CHAR-P
;;; ---------------------------------------------------------------------------

(deftest-bool print-and-visible.ascii-and-latin1
  (and (printing-char-p #\Space :ascii)
       (not (visible-char-p #\Space :ascii))
       (not (printing-char-p #\Tab :ascii))
       (not (printing-char-p #\Tab :unicode))
       (visible-char-p #\A :ascii)
       (not (printing-char-p #\Newline :ascii))
       (printing-char-p (code-char #x00A0) :unicode)
       (not (visible-char-p (code-char #x00A0) :unicode)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #xE000) '(and) '(or))
(deftest-bool print-and-visible.bmp-pua-and-format-retained
  (let ((pua-bmp (code-char #xE000))
        (zwsp    (code-char #x200B)))
    (and (visible-char-p pua-bmp :unicode)
         (printing-char-p pua-bmp :unicode)
         (visible-char-p zwsp :unicode)
         (printing-char-p zwsp :unicode)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #xF0000) '(and) '(or))
(deftest-bool print-and-visible.supplementary-pua-retained
  (let ((pua-sup (code-char #xF0000)))
    (and (visible-char-p pua-sup :unicode)
         (printing-char-p pua-sup :unicode)))
  t)

;;; ---------------------------------------------------------------------------
;;; 9. DECIMAL-DIGIT-CHAR-P, OCTAL-DIGIT-CHAR-P & HEX-DIGIT-CHAR-P
;;; ---------------------------------------------------------------------------

(deftest-bool decimal-digit.ascii
  (and (every (lambda (ch) (decimal-digit-char-p ch :ascii)) "0123456789")
       (not (decimal-digit-char-p #\a :ascii)))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #x0660) '(and) '(or))
(deftest-bool decimal-digit.unicode-arabic-indic
  (and (decimal-digit-char-p (code-char #x0660) :unicode)
       (not (decimal-digit-char-p (code-char #x0660) :ascii)))
  t)

(deftest hex.ascii-weights
  (mapcar #'hex-digit-char-p '(#\0 #\9 #\a #\f #\A #\F #\g #\Space))
  (0 9 10 15 10 15 nil nil))

(deftest-bool hex.non-ascii-and-generalized-boolean
  (and (eql 0 (hex-digit-char-p #\0))
       (null (hex-digit-char-p (code-char #x00E9)))
       (string= "0fA" (remove-if-not #'hex-digit-char-p "0fzA!"))
       (= 2 (position-if-not #'hex-digit-char-p "0f!a")))
  t)

(deftest octal.ascii-weights
  (mapcar #'octal-digit-char-p '(#\0 #\7 #\8 #\9 #\a #\Space))
  (0 7 nil nil nil nil))

(deftest-bool octal.non-ascii-and-generalized-boolean
  (and (eql 0 (octal-digit-char-p #\0))
       (eql 7 (octal-digit-char-p #\7))
       (null (octal-digit-char-p #\8))
       (null (octal-digit-char-p (code-char #x00E9)))
       (not (null (find-if #'octal-digit-char-p "9807")))
       (string= "07" (remove-if-not #'octal-digit-char-p "9807a"))
       (= 2 (position-if-not #'octal-digit-char-p "078")))
  t)

#+#.(cl:if (cl:> cl:char-code-limit #xFF46) '(and) '(or))
(deftest-bool hex.excludes-fullwidth-and-non-ascii-digits
  (and (null (hex-digit-char-p (code-char #xFF10)))
       (null (hex-digit-char-p (code-char #xFF21)))
       (null (hex-digit-char-p (code-char #x0660)))
       (null (octal-digit-char-p (code-char #xFF10))))
  t)

;;; ---------------------------------------------------------------------------
;;; 10. Error Signaling
;;; ---------------------------------------------------------------------------

(deftest error.non-character-signals-type-error
  (and (handler-case (progn (ascii-char-p 32) nil)
         (type-error () t))
       (handler-case (progn (blank-char-p 32) nil)
         (type-error () t))
       (handler-case (progn (hex-digit-char-p 32) nil)
         (type-error () t))
       (handler-case (progn (octal-digit-char-p 7) nil)
         (type-error () t)))
  t)

(deftest error.invalid-repertoire-signals-type-error
  (and (handler-case (progn (blank-char-p #\Space :ebcdic) nil)
         (type-error () t))
       (handler-case (progn (whitespace-char-p #\Space 42) nil)
         (type-error () t)))
  t)

;;; ---------------------------------------------------------------------------
;;; 11. Independent Invariants & SB-UNICODE Oracle Checks
;;; ---------------------------------------------------------------------------

(deftest-bool invariants.ascii-vs-unicode-and-algebra
  (loop for code from 0 below (min char-code-limit 512)
        for ch = (code-char code)
        always
        (or (null ch)
            (and
             ;; :base-char must match (and (typep ch 'base-char) (pred ch :unicode))
             (every (lambda (fn)
                      (eq (not (null (funcall fn ch :base-char)))
                          (and (typep ch 'base-char)
                               (not (null (funcall fn ch :unicode))))))
                    *repertoire-predicates*)
             ;; 0..127 must agree identically between :ascii and :unicode
             (if (< code 128)
                 (and (every (lambda (fn)
                               (eq (not (null (funcall fn ch :ascii)))
                                   (not (null (funcall fn ch :unicode)))))
                             *repertoire-predicates*)
                      (ascii-char-p ch)
                      (eql (hex-digit-char-p ch) (cl:digit-char-p ch 16))
                      (eql (octal-digit-char-p ch) (cl:digit-char-p ch 8))
                      (not (and (alphanumeric-char-p ch :ascii)
                                (punctuation-char-p ch :ascii))))
                 ;; >= 128 must all be NIL under :ascii and for 1-arg ASCII predicates
                 (and (every (lambda (fn) (null (funcall fn ch :ascii)))
                             *repertoire-predicates*)
                      (null (ascii-char-p ch))
                      (null (hex-digit-char-p ch))
                      (null (octal-digit-char-p ch)))))))
  t)

#+(and sbcl sb-unicode)
(deftest-bool sbcl.independent-invariants-full-unicode
  (loop for code from 0 below char-code-limit
        for ch = (code-char code)
        always
        (or (null ch)
            (let* ((alnum (not (null (alphanumeric-char-p ch :unicode))))
                   (alpha (not (null (alphabetic-char-p ch :unicode))))
                   (digit (not (null (decimal-digit-char-p ch :unicode))))
                   (lower (not (null (lowercase-char-p ch :unicode))))
                   (upper (not (null (uppercase-char-p ch :unicode))))
                   (blank (not (null (blank-char-p ch :unicode))))
                   (nl    (not (null (newline-char-p ch :unicode))))
                   (ws    (not (null (whitespace-char-p ch :unicode))))
                   (ctrl  (not (null (control-char-p ch :unicode))))
                   (punct (not (null (punctuation-char-p ch :unicode))))
                   (word  (not (null (word-char-p ch :unicode))))
                   (vis   (not (null (visible-char-p ch :unicode))))
                   (prt   (not (null (printing-char-p ch :unicode))))
                   (oct   (octal-digit-char-p ch))
                   (hex   (hex-digit-char-p ch)))
              (and
               ;; Algebraic set invariants
               (eq alnum (or alpha digit))
               (eq ws (or blank nl))
               (not (and blank nl))
               (eq vis (and prt (not ws)))
               (if (or lower upper) alpha t)
               (if alnum word t)
               (if oct (and digit hex (< oct 8)) t)
               (if hex (and (ascii-char-p ch) (< hex 16)) t)
               (not (and ctrl punct))
               (not (and ws punct))
               (not (and digit punct))
               (if (and alnum punct)
                   (eq (sb-unicode:general-category ch) :so)
                   t)
               ;; Independent SB-UNICODE property oracles
               (eq ws (not (null (sb-unicode:proplist-p ch :white-space))))
               (eq alpha (not (null (sb-unicode:alphabetic-p ch))))
               (eq lower (not (null (sb-unicode:lowercase-p ch))))
               (eq upper (not (null (sb-unicode:uppercase-p ch))))
               (eq digit (not (null (sb-unicode:decimal-value ch))))
               (eq (not (null hex))
                   (and (< code 128)
                        (not (null (sb-unicode:proplist-p ch :hex-digit)))))
               (if (sb-unicode:proplist-p ch :quotation-mark) punct t)
               (if (and (sb-unicode:proplist-p ch :dash)
                        (not (eq (sb-unicode:general-category ch) :cf)))
                   punct
                   t)))))
  t)

(deftest unboxed.code-point-helpers-and-utf8-lead-mask
  (let ((mask (guaranteed-visible-utf8-lead-mask)))
    (and (typep mask '(unsigned-byte 64))
         (eql mask #x00005BF00F0F9FFC)
         (not (logbitp (- #xC0 #xC0) mask))
         (not (logbitp (- #xC1 #xC0) mask))
         (logbitp (- #xC2 #xC0) mask)
         (logbitp (- #xE4 #xC0) mask)
         (not (logbitp (- #xF0 #xC0) mask))
         (loop for cp from 0 below 256
               for ch = (code-char cp)
               always (and (eq (unicode-visible-code-p cp)
                               (not (null (visible-char-p ch :unicode))))
                           (eq (unicode-whitespace-code-p cp)
                               (not (null (whitespace-char-p ch :unicode))))))
         ;; Spot-check non-BMP & boundary Unicode points
         (unicode-visible-code-p #x4E00)
         (unicode-visible-code-p #x1F600)
         (not (unicode-visible-code-p #x0378))
         (unicode-whitespace-code-p #x00A0)
         (unicode-whitespace-code-p #x3000)
         (not (unicode-whitespace-code-p #x200B))
         (unicode-visible-code-p #x200B)))
  t)

;;; ---------------------------------------------------------------------------
;;; Runner
;;; ---------------------------------------------------------------------------

(defun run-tests ()
  (let ((ok (do-tests)))
    (unless ok
      (error "CHARACTER-CLASSES regression test suite failed."))
    t))
