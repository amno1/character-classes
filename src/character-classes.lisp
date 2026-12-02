;;;; character-classes.lisp -- POSIX and Unicode character classification predicates

(in-package #:character-classes)

(defvar *default-char-repertoire* :unicode
  "Default repertoire designator used when no explicit REPERTOIRE argument is
supplied to classification predicates. Valid values are :UNICODE (Unicode UCD /
UTS #18 Annex C definitions), :ASCII (7-bit ASCII code points 0..127),
:BASE-CHAR (characters of type BASE-CHAR evaluated against Unicode rules), or a
SEQUENCE of characters tested by membership under CHAR=.")

;;; ---------------------------------------------------------------------------
;;; Internal Dispatch Macro & Helpers
;;; ---------------------------------------------------------------------------

(declaim (ftype (function (t) nil) %character-type-error))
(defun %character-type-error (datum)
  "Signal a non-correctable TYPE-ERROR for non-character DATUM."
  (declare (optimize (speed 1)))
  (error 'type-error :datum datum :expected-type 'character))

(declaim (inline %ensure-character ascii-code-p ascii-bitmask-p))

(defun %ensure-character (x)
  "Return X if it is a CHARACTER; otherwise signal a non-correctable TYPE-ERROR."
  (if (characterp x)
      x
      (%character-type-error x)))

(defun ascii-code-p (code)
  "Return T if integer CODE is within 7-bit ASCII (0..127)."
  (declare (type (integer 0 (#.char-code-limit)) code)
           (optimize (speed 3) (safety 0)))
  (< code 128))

(defun ascii-bitmask-p (code low64 high64)
  "Test membership of 7-bit ASCII CODE in a 128-bit bitmask (LOW64, HIGH64)."
  (declare (type (integer 0 127) code)
           (type (unsigned-byte 64) low64 high64)
           (optimize (speed 3) (safety 0)))
  (if (< code 64)
      (logbitp code low64)
      (logbitp (- code 64) high64)))

(defun %match-repertoire-bag (char repertoire)
  "Check membership of CHAR in custom REPERTOIRE sequence, or signal TYPE-ERROR."
  (declare (type character char)
           (optimize (speed 3) (safety 1)))
  (macrolet ((bag-find (seq)
               `(not (null (find char ,seq :test #'char=)))))
    (typecase repertoire
      (list
       (not (null (member char repertoire :test #'char=))))
      (simple-base-string
       (bag-find repertoire))
      ((simple-array character (*))
       (bag-find repertoire))
      (string
       (bag-find repertoire))
      (simple-vector
       (bag-find repertoire))
      (t
       (locally (declare (optimize (speed 1)))
         (if (typep repertoire 'sequence)
             (bag-find repertoire)
             (error 'type-error
                    :datum repertoire
                    :expected-type '(or (member :ascii :unicode :base-char)
                                        sequence))))))))

(defmacro with-repertoire-dispatch ((char code-var repertoire)
                                    (&body ascii-body)
                                    (&body unicode-body))
  "Dispatch character classification on CHAR according to REPERTOIRE.
Supports :UNICODE (with an ASCII fast-path when CODE < 128), :ASCII, :BASE-CHAR,
and arbitrary character sequences. Signals TYPE-ERROR if CHAR is not a
CHARACTER or REPERTOIRE is invalid."
  (let ((ch-var (gensym "CHAR"))
        (rep-var (gensym "REPERTOIRE")))
    `(let ((,ch-var (%ensure-character ,char))
           (,rep-var ,repertoire))
       (let ((,code-var (char-code ,ch-var)))
         (declare (type (integer 0 (#.char-code-limit)) ,code-var))
         (cond
           ((or (eq ,rep-var :unicode)
                (and (eq ,rep-var :base-char)
                     (typep ,ch-var 'base-char)))
            (if (ascii-code-p ,code-var)
                (progn ,@ascii-body)
                (progn ,@unicode-body)))
           ((eq ,rep-var :ascii)
            (and (ascii-code-p ,code-var)
                 (progn ,@ascii-body)))
           ((eq ,rep-var :base-char)
            nil)
           (t
            (%match-repertoire-bag ,ch-var ,rep-var)))))))

;;; ---------------------------------------------------------------------------
;;; Public POSIX / Unicode Character Class Predicates
;;; ---------------------------------------------------------------------------

#+sbcl
(declaim (sb-ext:maybe-inline
          alphabetic-char-p
          alphanumeric-char-p
          ascii-char-p
          blank-char-p
          control-char-p
          decimal-digit-char-p
          hex-digit-char-p
          lowercase-char-p
          newline-char-p
          octal-digit-char-p
          printing-char-p
          punctuation-char-p
          uppercase-char-p
          visible-char-p
          whitespace-char-p
          word-char-p))

(defun ascii-char-p (character)
  "Return T if CHARACTER is a 7-bit ASCII character (CHAR-CODE < 128), or NIL
otherwise (non-POSIX extension [:ascii:]). Unlike STANDARD-CHAR-P, includes
ASCII control characters (codes 0..31 and 127). Signals TYPE-ERROR if CHARACTER
is not a CHARACTER."
  (declare (optimize (speed 3) (safety 1)))
  (ascii-code-p (char-code (%ensure-character character))))

(defun alphabetic-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is an alphabetic character according to REPERTOIRE
(POSIX [:alpha:]).
Under :ASCII, matches ASCII letters A-Z and a-z.
Under :UNICODE, matches characters with the Unicode Alphabetic property."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 97 (logior code 32) 122))
    ((%unicode-alpha-code-p code))))

(defun lowercase-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a lowercase alphabetic character according to
REPERTOIRE (POSIX [:lower:]).
Under :ASCII, matches a-z (codes 97..122).
Under :UNICODE, matches characters with the Unicode Lowercase property."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 97 code 122))
    ((%unicode-lower-code-p code))))

(defun uppercase-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is an uppercase alphabetic character according to
REPERTOIRE (POSIX [:upper:]).
Under :ASCII, matches A-Z (codes 65..90).
Under :UNICODE, matches characters with the Unicode Uppercase property."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 65 code 90))
    ((%unicode-upper-code-p code))))

(defun decimal-digit-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a decimal digit character according to REPERTOIRE
(POSIX [:digit:]).
Under :ASCII, matches ASCII digits #\0 through #\9 (codes 48..57).
Under :UNICODE, matches characters with Unicode General Category Nd."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 48 code 57))
    ((%unicode-digit-code-p code))))

(defun octal-digit-char-p (character)
  "Return the numeric weight 0..7 if CHARACTER is an octal digit (#\0-#\7),
or NIL otherwise (non-POSIX extension [:odigit:]). Signals TYPE-ERROR if
CHARACTER is not a CHARACTER."
  (declare (optimize (speed 3) (safety 1)))
  (let ((d (- (char-code (%ensure-character character)) 48)))
    (when (<= 0 d 7)
      d)))

(defun alphanumeric-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is an alphanumeric character according to REPERTOIRE
(POSIX [:alnum:]).
Under :ASCII, matches 0-9, A-Z, and a-z.
Under :UNICODE, matches characters satisfying ALPHABETIC-CHAR-P or
DECIMAL-DIGIT-CHAR-P."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((ascii-bitmask-p code #x03FF000000000000 #x07FFFFFE07FFFFFE))
    ((or (%unicode-alpha-code-p code)
         (%unicode-digit-code-p code)))))

(defun blank-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a horizontal whitespace character according to
REPERTOIRE (POSIX [:blank:], UTS #18 Annex C).
Under :ASCII, matches #\Space (32) and #\Tab (9).
Under :UNICODE, matches #\Tab (9) and Unicode General Category Zs."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((or (= code 32) (= code 9)))
    ((%unicode-blank-code-p code))))

(defun newline-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a vertical line-terminating character according to
REPERTOIRE (UTS #18 Requirement RL1.6 line boundaries).
Under :ASCII, matches #\Newline (U+000A), #\Vt (U+000B), #\Page (U+000C), and
#\Return (U+000D).
Under :UNICODE, also matches U+0085 (Next Line), U+2028 (Line Separator), and
U+2029 (Paragraph Separator).

Note on CRLF: This predicate classifies individual characters for vertical
spacing. Callers counting lines in a stream or buffer should treat an adjacent
#\Return followed immediately by #\Newline (U+000D U+000A) as a single line
boundary per UTS #18 RL1.6."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= #x0A code #x0D))
    ((%unicode-newline-code-p code))))

(defun whitespace-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is any horizontal or vertical whitespace character
according to REPERTOIRE (POSIX [:space:]).
Under :ASCII, matches codes 9..13 and 32.
Under :UNICODE, matches all characters with the Unicode White_Space property.
For :ASCII, :UNICODE, and :BASE-CHAR, BLANK-CHAR-P and NEWLINE-CHAR-P form a
disjoint partition of WHITESPACE-CHAR-P."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((or (= code 32) (<= 9 code 13)))
    ((%unicode-whitespace-code-p code))))

(defun control-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a control character according to REPERTOIRE
(POSIX [:cntrl:]).
Under :ASCII, matches codes 0..31 and 127 (#\Rubout).
Under :UNICODE, matches Unicode General Category Cc (0..31 and 127..159)."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((or (< code 32) (= code 127)))
    ((%unicode-control-code-p code))))

(defun hex-digit-char-p (character)
  "Return the numeric weight 0..15 if CHARACTER is a hexadecimal digit
(#\0-#\9, #\A-#\F, or #\a-#\f), or NIL otherwise (POSIX [:xdigit:]).
Signals TYPE-ERROR if CHARACTER is not a CHARACTER."
  (declare (optimize (speed 3) (safety 1)))
  (let ((code (char-code (%ensure-character character))))
    (cond
      ((<= 48 code 57) (- code 48))
      (t (let ((lower (logior code 32)))
           (when (<= 97 lower 102)
             (- lower 87)))))))

(defun punctuation-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a punctuation or symbol character according to
REPERTOIRE (POSIX [:punct:] / UTS #18 Annex C).
Under :ASCII, matches printable ASCII non-alphanumeric characters excluding
#\Space (codes 33..47, 58..64, 91..96, 123..126).
Under :UNICODE, matches General Categories P* (Punctuation) and S* (Symbol)."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((ascii-bitmask-p code #xFC00FFFE00000000 #x78000001F8000001))
    ((%unicode-punct-code-p code))))

(defun word-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a word-constituent character according to REPERTOIRE
(POSIX/PCRE [:word:]).
Under :ASCII, matches ASCII alphanumerics and #\_ (code 95).
Under :UNICODE, matches Alphabetic characters plus General Categories Nd, Mn, Mc,
Me, and Pc."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((ascii-bitmask-p code #x03FF000000000000 #x07FFFFFE87FFFFFE))
    ((%unicode-word-code-p code))))

(defun printing-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a printing character according to REPERTOIRE
(POSIX [:print:], UTS #18 Annex C).
Under :ASCII, matches codes 32..126.
Under :UNICODE, matches VISIBLE-CHAR-P union BLANK-CHAR-P minus CONTROL-CHAR-P
(excluding Cc, Cs, Cn, Zl, and Zp, while retaining Co private-use and Cf format
characters)."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 32 code 126))
    ((%unicode-printing-code-p code))))

(defun visible-char-p (character &optional (repertoire *default-char-repertoire*))
  "Return T if CHARACTER is a visible graphic character according to REPERTOIRE
(POSIX [:graph:], UTS #18 Annex C).
Under :ASCII, matches codes 33..126 (excludes #\Space, unlike CL:GRAPHIC-CHAR-P).
Under :UNICODE, excludes Cc, Cs, Cn, and White_Space (including Zs, Zl, Zp),
while retaining Co private-use and Cf format characters."
  (declare (optimize (speed 3) (safety 1)))
  (with-repertoire-dispatch (character code repertoire)
    ((<= 33 code 126))
    ((%unicode-visible-code-p code))))

(declaim (inline unicode-visible-code-p unicode-whitespace-code-p)
         (ftype (function ((mod 1114112)) (values boolean &optional))
                unicode-visible-code-p unicode-whitespace-code-p)
         (ftype (function () (values (unsigned-byte 64) &optional))
                guaranteed-visible-utf8-lead-mask))

(defun unicode-visible-code-p (code)
  "Return T if Unicode code point CODE is printable and non-whitespace."
  (declare (optimize (speed 3) (safety 1)))
  (%unicode-visible-code-p code))

(defun unicode-whitespace-code-p (code)
  "Return T if Unicode code point CODE has the White_Space property."
  (declare (optimize (speed 3) (safety 1)))
  (%unicode-whitespace-code-p code))

(defun guaranteed-visible-utf8-lead-mask ()
  "Return an (unsigned-byte 64) bitmask for UTF-8 lead bytes #xC0..#xFF.
Bit (- lead #xC0) is 1 iff every valid RFC 3629 code point encoded with LEAD
is assigned/visible in `*unicode-visible-index*' / `*unicode-visible-data*',
excluding C1 controls (#x80..#x9F) and Unicode White_Space code points."
  (declare (optimize (speed 3) (safety 1)))
  (flet ((lead-visible-complete-p (lead)
           (declare (type (unsigned-byte 8) lead))
           (multiple-value-bind (lo hi)
               (cond
                 ((<= #xC2 lead #xDF)
                  (let ((base (ash (logand lead #x1F) 6)))
                    (values base (+ base #x3F))))
                 ((<= #xE0 lead #xEF)
                  (let ((base (ash (logand lead #x0F) 12)))
                    (values (max base #x0800)
                            (min (+ base #xFFF)
                                 (if (= lead #xED) #xD7FF #xFFFF)))))
                 ((<= #xF0 lead #xF4)
                  (let ((base (ash (logand lead #x07) 18)))
                    (values (max base #x10000)
                            (min (+ base #x3FFFF) #x10FFFF))))
                 (t
                  (values 1 0)))
             (and (<= lo hi)
                  (loop for cp of-type (mod 1114112) from lo to hi
                        always (or (<= #x80 cp #x9F)
                                   (%unicode-whitespace-code-p cp)
                                   (%unicode-visible-code-p cp)))))))
    (let ((mask 0))
      (declare (type (unsigned-byte 64) mask))
      (loop for lead of-type (integer 0 256) from #xC0 to #xFF
            for bit of-type (integer 0 64) from 0
            when (lead-visible-complete-p (logand lead #xFF))
              do (setf mask (logior mask (the (unsigned-byte 64) (ash 1 (logand bit 63))))))
      mask)))
