;;;; package.lisp -- Package definition for CHARACTER-CLASSES

(defpackage #:character-classes
  (:nicknames #:posix-char-classes)
  (:use #:cl)
  (:export
   ;; Configuration and Metadata
   #:*default-char-repertoire*
   #:+unicode-version+
   ;; POSIX / Unicode Character Class Predicates
   #:alphabetic-char-p
   #:alphanumeric-char-p
   #:ascii-char-p
   #:blank-char-p
   #:control-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:lowercase-char-p
   #:newline-char-p
   #:octal-digit-char-p
   #:printing-char-p
   #:punctuation-char-p
   #:uppercase-char-p
   #:visible-char-p
   #:whitespace-char-p
   #:word-char-p
   #:unicode-visible-code-p
   #:unicode-whitespace-code-p
   #:guaranteed-visible-utf8-lead-mask))
