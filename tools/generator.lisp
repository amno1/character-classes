;;;; generator.lisp -- Offline Unicode table generator for CHARACTER-CLASSES

(defpackage #:character-classes-gen
  (:use #:cl)
  (:export #:generate-file #:detect-unicode-version))

(in-package #:character-classes-gen)

#-(and sbcl sb-unicode)
(error "CHARACTER-CLASSES-GEN requires SBCL with :SB-UNICODE to generate tables.")

(defconstant +unicode-limit+ #x110000)
(defconstant +page-bits+ 8)
(defconstant +page-size+ (ash 1 +page-bits+))
(defconstant +sparse-range-threshold+ 32)

;;; ---------------------------------------------------------------------------
;;; 1. Unicode Version Detection & Bit-Vector Extraction via SB-UNICODE
;;; ---------------------------------------------------------------------------

(defun detect-unicode-version ()
  "Derive the baked-in Unicode version string from SB-UNICODE:AGE across
0..#x10FFFF."
  (let ((max-major 0)
        (max-minor 0))
    (loop for code from 0 below +unicode-limit+
          for ch = (code-char code)
          when ch do
            (multiple-value-bind (maj min) (sb-unicode:age ch)
              (when (and maj
                         (or (> maj max-major)
                             (and (= maj max-major) (> min max-minor))))
                (setf max-major maj
                      max-minor min))))
    (when (zerop max-major)
      (error "Unable to determine Unicode version from SB-UNICODE:AGE."))
    (format nil "~D.~D.0" max-major max-minor)))

(defun make-empty-bv ()
  (make-array +unicode-limit+ :element-type 'bit :initial-element 0))

(defun newline-code-p (code)
  "True for code points treated as line terminators."
  (or (<= #x0A code #x0D)
      (= code #x0085)
      (= code #x2028)
      (= code #x2029)))

(defparameter +punct-categories+
  '(:pc :pd :pe :pf :pi :po :ps :sc :sk :sm :so)
  "General categories treated as punctuation.")

(defparameter +word-extra-categories+
  '(:nd :mn :mc :me :pc)
  "General categories that belong to [:word:] beyond alphabetic.")

(defparameter +non-graph-categories+
  '(:cc :cs :cn :zs :zl :zp)
  "Categories and White_Space classes excluded from UTS #18 [:graph:].")

(defparameter +non-print-categories+
  '(:cc :cs :cn :zl :zp)
  "Categories excluded from UTS #18 [:print:].")

(defparameter +unicode-set-names+
  '(blank newline whitespace control alpha lower upper digit
    punct word visible printing)
  "Names of the property sets, in the order emitted.")

(defun set-code-bits (code ch buckets)
  "Set the appropriate bits in BUCKETS for character CH at CODE.  BUCKETS
is an alist of (name . simple-bit-vector)."
  (let* ((gc (sb-unicode:general-category ch))
         (ws (sb-unicode:whitespace-p ch))
         (al (sb-unicode:alphabetic-p ch))
         (nl (newline-code-p code)))
    (flet ((mark (name)
             (setf (sbit (cdr (assoc name buckets)) code) 1)))
      (when ws                (mark 'whitespace))
      (when nl                (mark 'newline))
      (when (and ws (not nl)) (mark 'blank))
      (when (eq gc :cc)       (mark 'control))
      (when al                (mark 'alpha))
      (when (sb-unicode:lowercase-p ch) (mark 'lower))
      (when (sb-unicode:uppercase-p ch) (mark 'upper))
      (when (eq gc :nd)       (mark 'digit))
      (when (member gc +punct-categories+ :test #'eq)
        (mark 'punct))
      (when (or al (member gc +word-extra-categories+ :test #'eq))
        (mark 'word))
      (when (and (not ws)
                 (not (member gc +non-graph-categories+ :test #'eq)))
        (mark 'visible))
      (unless (member gc +non-print-categories+ :test #'eq)
        (mark 'printing)))))

(defun extract-unicode-sets ()
  "Query SB-UNICODE across all 0..#x10FFFF code points and return
\(VALUES EMIT-SETS PRINTING-BV) where EMIT-SETS is an alist of
\(BASE-NAME . SIMPLE-BIT-VECTOR)."
  (let ((buckets (loop for name in +unicode-set-names+
                       collect (cons name (make-empty-bv)))))
    (loop for code from 0 below +unicode-limit+
          for ch = (code-char code)
          when ch do (set-code-bits code ch buckets))
    (values (loop for (name . bv) in buckets
                  unless (eq name 'printing)
                    collect (cons (string-upcase (symbol-name name)) bv))
            (cdr (assoc 'printing buckets)))))

;;; ---------------------------------------------------------------------------
;;; 2. Range Extraction & Two-Stage Bit-Packed Table Compression
;;; ---------------------------------------------------------------------------

(defun bv-to-ranges (bv)
  "Extract contiguous (START . END) intervals from simple-bit-vector BV."
  (let ((ranges '())
        (start nil))
    (dotimes (i +unicode-limit+)
      (if (= 1 (sbit bv i))
          (unless start (setf start i))
          (when start
            (push (cons start (1- i)) ranges)
            (setf start nil))))
    (when start
      (push (cons start (1- +unicode-limit+)) ranges))
    (nreverse ranges)))

(defun highest-set-bit (bv)
  "Return the largest index in BV equal to 1, or -1 if BV is all zeros."
  (loop for i from (1- (length bv)) downto 0
        when (= 1 (sbit bv i))
          return i
        finally (return -1)))

(defun page-key (bv offset)
  "Pack +PAGE-SIZE+ bits starting at OFFSET in BV into a list of 64-bit
integers for portable EQUAL hashing."
  (assert (>= +page-bits+ 6))
  (assert (zerop (mod +page-size+ 64)))
  (let ((words (/ +page-size+ 64)))
    (loop for word-idx from 0 below words
          for base = (+ offset (* word-idx 64))
          collect (loop for bit-idx from 0 below 64
                        for bit = (sbit bv (+ base bit-idx))
                        sum (if (= bit 1) (ash 1 bit-idx) 0)))))

(defun page-start (p)
  "Element index at which page P begins."
  (* p +page-size+))

(defun dedupe-pages (bv num-pages)
  "Return (VALUES RAW-IDS UNIQUE-PAGES) for the first NUM-PAGES pages of BV.
RAW-IDS[P] is the ID of the unique page equal to BV's page P; UNIQUE-PAGES
is the list of unique page bit-vectors in ID order."
  (let ((page-map (make-hash-table :test #'equal))
        (unique '()))
    (dotimes (p num-pages)
      (let ((key (page-key bv (page-start p))))
        (unless (gethash key page-map)
          (setf (gethash key page-map) (length unique))
          (push (subseq bv (page-start p) (page-start (1+ p))) unique))))
    (let ((raw-ids (make-array num-pages)))
      (dotimes (p num-pages)
        (setf (aref raw-ids p)
              (gethash (page-key bv (page-start p)) page-map)))
      (values raw-ids (nreverse unique)))))

(defun flatten-pages (unique-pages)
  "Concatenate UNIQUE-PAGES into one bit-vector."
  (let* ((n (length unique-pages))
         (flat (make-array (* n +page-size+) :element-type 'bit)))
    (loop for slice in unique-pages
          for p from 0
          do (replace flat slice :start1 (* p +page-size+)))
    flat))

(defun active-page-count (max-code)
  "Number of +PAGE-SIZE+ pages needed to cover code points up to MAX-CODE."
  (if (minusp max-code) 0 (1+ (ash max-code (- +page-bits+)))))

(defun index-element-type (unique-count)
  "Element type for the page index, chosen from UNIQUE-COUNT."
  (if (<= unique-count 256)
      '(unsigned-byte 8)
      '(unsigned-byte 16)))

(defun typed-index (raw-ids element-type)
  "Copy the IDs in RAW-IDS into a specialized vector of ELEMENT-TYPE."
  (let ((result (make-array (length raw-ids) :element-type element-type)))
    (loop for id across raw-ids
          for i from 0
          do (setf (aref result i) id))
    result))

(defun pack-two-stage-table (bv)
  "Compress BV into (VALUES PAGE-INDEX PACKED-DATA INDEX-ELEMENT-TYPE
MAX-ACTIVE-CODE).  Trailing all-zero pages are trimmed so PAGE-INDEX only
covers 0..MAX-ACTIVE-CODE."
  (let* ((max-code  (highest-set-bit bv))
         (num-pages (active-page-count max-code)))
    (multiple-value-bind (raw-ids unique-pages)
        (dedupe-pages bv num-pages)
      (let ((idx-type (index-element-type (length unique-pages))))
        (values (typed-index raw-ids idx-type)
                (flatten-pages unique-pages)
                idx-type
                max-code)))))

;;; ---------------------------------------------------------------------------
;;; 3. Code Emitters
;;; ---------------------------------------------------------------------------

(defun target-package ()
  (or (find-package '#:character-classes)
      (error "Package CHARACTER-CLASSES must exist before generating tables.")))

(defun target-symbol (format-string &rest args)
  "Intern a symbol in the target package; FORMAT-STRING and ARGS are
passed to FORMAT."
  (intern (apply #'format nil format-string args) (target-package)))

(defun write-index-contents (index stream)
  "Write INDEX integers wrapped at 16 elements per line to STREAM."
  (write-string "(" stream)
  (loop for i from 0 below (length index) do
    (cond
      ((zerop i))
      ((zerop (mod i 16))
       (format stream "~%                         "))
      (t (write-char #\Space stream)))
    (format stream "~D" (aref index i)))
  (write-string ")" stream))

(defun emit-range-predicate (base-name ranges stream)
  "Emit a zero-table inline range predicate for sparse RANGES."
  (let* ((fn-name  (target-symbol "%UNICODE-~A-CODE-P" base-name))
         (code-sym (target-symbol "CODE"))
         (clauses  (mapcar (lambda (r)
                             (if (= (car r) (cdr r))
                                 `(= ,code-sym ,(car r))
                                 `(<= ,(car r) ,code-sym ,(cdr r))))
                           ranges)))
    (format stream "~%;; ~A: ~D sparse range~:P (inline)~%"
            base-name (length ranges))
    (format stream "(declaim (inline ~(~A~)))~%" fn-name)
    (format stream "(defun ~(~A~) (~(~A~))~%" fn-name code-sym)
    (format stream "  (declare (type (integer 0 (#.char-code-limit)) ~(~A~))~%"
            code-sym)
    (format stream "           (optimize (speed 3) (safety 0)))~%")
    (let ((*print-right-margin* 78))
      (format stream "  ~S)~%~%" `(or ,@clauses)))
    fn-name))

(defun emit-table-header (stream name unique-count page-bits
                          active-count max-code total-bytes)
  "Write the comment header describing a table's shape and size."
  (format stream "~%;; ~A: ~D unique ~D-bit pages, ~D active~%"
          name unique-count page-bits active-count)
  (format stream ";;   (max #x~X, ~D bytes total)~%" max-code total-bytes))

(defun emit-page-index (stream var-name idx-type index)
  "Emit the definition of VAR-NAME as a typed vector of INDEX values."
  (format stream "(declaim (type (simple-array ~(~S~) (*)) ~(~A~)))~%"
          idx-type var-name)
  (format stream "(#+sbcl sb-ext:defglobal #-sbcl defvar ~(~A~)~%" var-name)
  (format stream "  #.(make-array 0 :element-type '~(~S~)))~%" idx-type)
  (format stream "(setf ~(~A~)~%" var-name)
  (format stream "      #.(make-array ~D :element-type '~(~S~)~%"
          (length index) idx-type)
  (format stream "                    :initial-contents '")
  (write-index-contents index stream)
  (format stream "))~%~%"))

(defun emit-page-data (stream var-name flat)
  "Emit the definition of VAR-NAME as a bit-vector shaped like FLAT."
  (format stream "(declaim (type simple-bit-vector ~(~A~)))~%" var-name)
  (format stream "(#+sbcl sb-ext:defglobal #-sbcl defvar ~(~A~) #*)~%"
          var-name)
  (format stream "(setf ~(~A~)~%" var-name)
  (format stream "      ~S)~%~%" flat))

(defun emit-table-accessor (stream fn-name idx-var data-var code-sym max-code)
  "Emit the inline two-stage accessor function FN-NAME."
  (format stream "(declaim (inline ~(~A~)))~%" fn-name)
  (format stream "(defun ~(~A~) (~(~A~))~%" fn-name code-sym)
  (format stream "  (declare (type (integer 0 (#.char-code-limit)) ~(~A~))~%"
          code-sym)
  (format stream "           (optimize (speed 3) (safety 0)))~%")
  (format stream "  ~S)~%~%"
          `(and (<= ,code-sym ,max-code)
                (= 1 (sbit ,data-var
                           (+ (ash (aref ,idx-var
                                         (ash ,code-sym ,(- +page-bits+)))
                                   ,+page-bits+)
                              (logand ,code-sym
                                      ,(1- +page-size+))))))))

(defun emit-table-predicate (base-name bv stream)
  "Emit a trimmed 2-stage bit-packed lookup table and inline accessor for BV."
  (multiple-value-bind (index flat idx-type max-code)
      (pack-two-stage-table bv)
    (let* ((fn-name  (target-symbol "%UNICODE-~A-CODE-P" base-name))
           (idx-var  (target-symbol "*UNICODE-~A-INDEX*" base-name))
           (data-var (target-symbol "*UNICODE-~A-DATA*" base-name))
           (code-sym (target-symbol "CODE"))
           (idx-bytes (* (length index)
                         (if (equal idx-type '(unsigned-byte 8)) 1 2)))
           (data-bytes (/ (length flat) 8)))
      (emit-table-header stream base-name
                         (length flat) +page-size+
                         (length index) max-code
                         (+ idx-bytes data-bytes))
      (emit-page-index stream idx-var idx-type index)
      (emit-page-data stream data-var flat)
      (emit-table-accessor stream fn-name idx-var data-var code-sym max-code)
      fn-name)))

(defun emit-printing-predicate (stream)
  "Emit %UNICODE-PRINTING-CODE-P in terms of VISIBLE and BLANK, with no
extra table."
  (let* ((fn-name  (target-symbol "%UNICODE-PRINTING-CODE-P"))
         (vis-fn   (target-symbol "%UNICODE-VISIBLE-CODE-P"))
         (blank-fn (target-symbol "%UNICODE-BLANK-CODE-P"))
         (code-sym (target-symbol "CODE")))
    (format stream "~%;; PRINTING: derived from VISIBLE and BLANK~%")
    (format stream ";;   (0 extra bytes)~%")
    (format stream "(declaim (inline ~(~A~)))~%" fn-name)
    (format stream "(defun ~(~A~) (~(~A~))~%" fn-name code-sym)
    (format stream "  (declare (type (integer 0 (#.char-code-limit)) ~(~A~))~%"
            code-sym)
    (format stream "           (optimize (speed 3) (safety 0)))~%")
    (format stream "  ~S)~%~%"
            `(or (,vis-fn ,code-sym)
                 (and (/= ,code-sym 9) (,blank-fn ,code-sym))))
    fn-name))

;;; ---------------------------------------------------------------------------
;;; 4. Self-Verification & Main Entry Point
;;; ---------------------------------------------------------------------------

(defun verify-predicate (fn-name source-bv)
  "Verify FN-NAME's behavior against SOURCE-BV over 0..#x10FFFF."
  (compile fn-name)
  (let ((fn (symbol-function fn-name)))
    (dotimes (code +unicode-limit+)
      (let ((expected (= 1 (sbit source-bv code)))
            (actual   (not (null (funcall fn code)))))
        (unless (eq expected actual)
          (error "Verification mismatch for ~S at code #x~X: ~
                  expected ~S, got ~S"
                 fn-name code expected actual))))))

(defun verify-generated-file (output-path emitted)
  "Load OUTPUT-PATH, compile emitted predicates, and verify every code
point 0..#x10FFFF matches its source bit-vector."
  (load output-path)
  (dolist (pair emitted)
    (verify-predicate (car pair) (cdr pair)))
  t)

(defun emit-file-header (stream version)
  (format stream ";;;; generated-tables.lisp -- DO NOT EDIT BY HAND~%")
  (format stream ";;;; Generated from SB-UNICODE (Unicode ~A)~%~%" version)
  (format stream "(in-package #:character-classes)~%~%"))

(defun emit-version-constant (stream version)
  "Emit the +UNICODE-VERSION+ constant that guards against downgrades on
reload."
  (let ((ver-sym (target-symbol "+UNICODE-VERSION+")))
    (pprint `(defconstant ,ver-sym
               (if (and (boundp ',ver-sym)
                        (equal (symbol-value ',ver-sym) ,version))
                   (symbol-value ',ver-sym)
                   ,version)
               "Unicode Standard version used to generate the property tables.")
            stream)))

(defun emit-unicode-set (base-name bv stream)
  "Emit the predicate for one Unicode set, choosing between a sparse
range check and a bit-packed table based on the range count."
  (let ((ranges (bv-to-ranges bv)))
    (if (< (length ranges) +sparse-range-threshold+)
        (emit-range-predicate base-name ranges stream)
        (emit-table-predicate base-name bv stream))))

(defun emit-tables (sets printing-bv stream)
  "Emit all Unicode predicate definitions to STREAM.  Return an alist of
\(FN-NAME . SOURCE-BV) suitable for VERIFY-GENERATED-FILE."
  (let ((emitted
          (loop for (name . bv) in sets
                collect (cons (emit-unicode-set name bv stream) bv))))
    (append emitted
            (list (cons (emit-printing-predicate stream) printing-bv)))))

(defun write-tables (path version sets printing-bv)
  "Write all table definitions to PATH and return the emitted alist."
  (with-standard-io-syntax
    (let ((*package* (target-package))
          (*print-case* :downcase)
          (*print-pretty* t)
          (*print-readably* nil)
          (*print-right-margin* 80))
      (with-open-file (out path
                           :direction :output
                           :if-exists :supersede
                           :external-format :utf-8)
        (emit-file-header out version)
        (emit-version-constant out version)
        (terpri out)
        (emit-tables sets printing-bv out)))))

(defun generate-file (output-path
                      &key (unicode-version (detect-unicode-version)))
  "Generate standalone Unicode predicate tables into OUTPUT-PATH using
SB-UNICODE and immediately verify all 0..#x10FFFF code points against the
source sets."
  (multiple-value-bind (sets printing-bv) (extract-unicode-sets)
    (let ((emitted
            (write-tables output-path unicode-version sets printing-bv)))
      (verify-generated-file output-path emitted)
      output-path)))
