(in-package #:sexp-config/tests)

(defun tests--next-source ()
  "Exercise bounded framing without consuming the following form."
  (let ((grammar (make-source-grammar :label                        "frames"
                                      :block-comments-permitted-p   t
                                      :octet-vectors-permitted-p    t
                                      :readable-strings-permitted-p t
                                      :maximum-nodes                2)))
    (with-input-from-string (stream (format nil "#(#|c|#1)#A((1) CHARACTER . \"x\")~%#(256)"))
      (test-assert (equalp (sexp-config:read-next-source stream grammar) #(1))
                   "a vector ends before the following string descriptor")
      (test-assert (string= (sexp-config:read-next-source stream grammar) "x")
                   "a complete descriptor is captured as one form")
      (test-assert
       (handler-case
           (progn (sexp-config:read-next-source stream grammar) nil)
         (sexp-config-error (condition)
           (and (eq (sexp-config-error-kind condition) :invalid-value)
                (string= (sexp-config:sexp-config-error-label condition) "frames")
                (= (sexp-config-error-line condition) 2)
                (= (sexp-config-error-offset condition) 1))))
       "dispatch diagnostics are relative to the current frame"))
    (with-input-from-string (stream "#(1 2)")
      (test-assert (eq (rejection-kind (lambda () (sexp-config:read-next-source stream grammar)))
                       :data-too-large)
                   "the first adjacent octet counts in a framed read")))
  (let ((grammar (make-source-grammar)))
    (dolist (case (list (list "()()" nil nil)
                       (list "nil t" nil t)
                       (list "\"a\\\"b\"42" "a\"b" 42)
                       (list (format nil "; before~%(:x \"multi~%line\")(:y)")
                             (list :x (format nil "multi~%line")) '(:y))))
      (with-input-from-string (stream (first case))
        (multiple-value-bind (form eof-p) (sexp-config:read-next-source stream grammar)
          (test-assert (and (not eof-p) (equal form (second case))) "first framed value"))
        (multiple-value-bind (form eof-p) (sexp-config:read-next-source stream grammar)
          (test-assert (and (not eof-p) (equal form (third case))) "following value is intact"))
        (multiple-value-bind (form eof-p) (sexp-config:read-next-source stream grammar)
          (test-assert (and (null form) eof-p) "EOF is distinct from NIL data"))))
    (dolist (source '("(" "(1" "\"unfinished" "(\"unfinished\\"))
      (with-input-from-string (stream source)
        (test-assert (eq (rejection-kind (lambda () (sexp-config:read-next-source stream grammar)))
                         :invalid-syntax)
                     "incomplete input is not clean EOF")))
    (dolist (limit '(3 4))
      (with-input-from-string (stream "(\"é\")()")
        (test-assert (eq (rejection-kind
                          (lambda () (sexp-config:read-next-source stream grammar :maximum-octets limit)))
                         :data-too-large)
                     "stream capture counts UTF-8 octets")))
    (with-input-from-string (stream "(\"é\")()")
      (test-assert (equal (sexp-config:read-next-source stream grammar :maximum-octets 6) '("é"))
                   "exact UTF-8 capture bound is accepted")
      (test-assert (char= (peek-char nil stream) #\() "the next form has not been consumed"))
    (test-assert (eq (rejection-kind (lambda () (read-source "\"é\"" grammar :maximum-octets 3)))
                     :data-too-large)
                 "captured strings have the same UTF-8 bound")
    (test-assert (string= (read-source "\"é\"" grammar :maximum-octets 4) "é")
                 "captured strings accept the exact octet bound"))
  (let ((grammar (make-source-grammar
                  :top-level-list-required-p t :line-comments-permitted-p nil
                  :whitespace-characters '(#\Space #\Tab #\Newline #\Return)
                  :maximum-depth 2 :maximum-nodes 6 :maximum-string-characters 3)))
    (dolist (source (list "nil" "; comment" "(1 ; comment)" "(#x1)" "(((1)))"
                          "(1 2 3 4 5 6 7)" "(\"long\")" (string #\Page)))
      (with-input-from-string (stream source)
        (test-assert (rejection-kind (lambda () (sexp-config:read-next-source stream grammar)))
                     "stream profile applies syntax and preflight bounds")))
    (with-input-from-string (stream " (\";#\")()")
      (test-assert (equal (sexp-config:read-next-source stream grammar) '(";#"))
                   "syntax restrictions do not affect quoted contents"))))

(defun tests--grammar (&rest arguments)
  "Return a test grammar accepting a small keyword vocabulary."
  (apply #'make-source-grammar
         :label    "TEST.sexp"
         :keywords '(:config :version :name :values :enabled)
         arguments))

(defparameter *rejected-sources*
  '((:invalid-syntax  "(:config :version #xFF)")
    (:invalid-syntax  "(:config :version '1)")
    (:invalid-syntax  "(:config :version `1)")
    (:invalid-syntax  "(:config :name |odd|)")
    (:invalid-syntax  "(:config :name a\\b)")
    (:invalid-syntax  "(:config :na\\me 1)")
    (:invalid-syntax  "(:config |escaped| 1)")
    (:invalid-syntax  "(:config :name cl:car)")
    (:invalid-syntax  "(:config :name \"unterminated)")
    (:invalid-syntax  "(:config :name \"x\"))")
    (:invalid-syntax  "(:config :name \"x\"")
    (:unknown-field   "(:config :unexpected 1)")
    (:no-form         "   ; only a comment")
    (:multiple-forms  "(:config) (:config)"))
  "Sources every grammar in these tests must refuse, with the expected kind.")

(defun tests--scanning ()
  "Exercise the pre-reader scan across unsupported syntax and vocabulary."
  (let* ((calls   nil)
         (grammar (make-source-grammar :keywords '(:version :name)
                                       :keyword-predicate
                                       (lambda (name)
                                         (push name calls)
                                         (string= name "extra")))))
    (test-assert (and (equal (read-source "(:NaMe :extra)" grammar) '(:name :extra))
                      (equal calls '("extra")))
                 "only names outside the case-insensitive vocabulary reach the predicate"))
  (let ((grammar (tests--grammar)))
    (dolist (case *rejected-sources*)
      (let ((kind (rejection-kind
                   (lambda () (read-source (second case) grammar)))))
        (test-assert (eq kind (first case))
                     (format nil "~S is refused as ~S, got ~S"
                             (second case) (first case) kind))))
    (test-assert (equal (read-source "(:config :version 1)" grammar)
                        '(:config :version 1))
                 "an accepted source reads as data")
    (test-assert (equal (read-source "; leading comment
                                      (:config :name \"a#b'c\")"
                                     grammar)
                        '(:config :name "a#b'c"))
                 "comments are skipped and strings may hold refused characters")
    (test-assert (equal (read-source "(:config :values (1 2 3))" grammar)
                        '(:config :values (1 2 3)))
                 "nested lists read as data")
    (test-assert (equal (read-source "(:config :name\"x\")" grammar)
                        '(:config :name "x"))
                 "a string may follow a keyword with no space")
    (test-assert
     (handler-case
         (progn (read-source "(:config :name#x)" grammar) nil)
       (sexp-config-error (condition)
         (and (eq (sexp-config-error-kind condition) :invalid-syntax)
              (string= (sexp-config-error-token condition) ":name#x"))))
     "refused reader syntax remains inside the keyword token")
    (test-assert (equal (read-source "(:config :name \"x\":version 1)" grammar)
                        '(:config :name "x" :version 1))
                 "a keyword may follow a closing quote with no space"))
  (test-assert (equal (read-source "(:anything 1)"
                                   (make-source-grammar :label "ANY.sexp"))
                      '(:anything 1))
               "a grammar without a keyword whitelist accepts any keyword")
  (let ((grammar (make-source-grammar
                  :label             "PREDICATE.sexp"
                  :keywords          '(:config)
                  :keyword-predicate (lambda (name)
                                       (string-equal name "computed")))))
    (test-assert (equal (read-source "(:config :computed 1)" grammar)
                        '(:config :computed 1))
                 "a keyword predicate accepts a computed vocabulary")
    (test-assert (eq (rejection-kind
                      (lambda () (read-source "(:config :other 1)" grammar)))
                     :unknown-field)
                 "a keyword predicate still refuses what it does not accept"))
  (test-assert (eq (rejection-kind
                    (lambda () (scan-source "((((:config))))"
                                            (tests--grammar :maximum-depth 3))))
                   :data-too-deep)
               "the scan rejects parentheses deeper than the grammar")
  nil)

(defun tests--structure ()
  "Exercise depth, node, dotted-list, and atom validation."
  (let ((grammar (tests--grammar :maximum-nodes 6)))
    (test-assert (eq (rejection-kind
                      (lambda () (validate-tree '(1 2 3 4 5 6 7) grammar)))
                     :data-too-large)
                 "the node limit rejects an oversized form"))
  (let ((grammar (tests--grammar)))
    (test-assert (eq (rejection-kind
                      (lambda () (validate-tree '(:config . :values) grammar)))
                     :invalid-structure)
                 "a dotted list is refused by default")
    (let ((shared (list 1 2)))
      (test-assert (eq (rejection-kind
                        (lambda () (validate-tree (list shared shared) grammar)))
                       :invalid-structure)
                   "shared list structure is always refused"))
    (let ((circular (list 1 2)))
      (setf (rest (last circular)) circular)
      (test-assert (eq (rejection-kind
                        (lambda () (validate-tree circular grammar)))
                       :invalid-structure)
                   "circular list structure is always refused")))
  (test-assert (equal (validate-tree '(:config . :values)
                                     (tests--grammar
                                      :improper-lists-permitted-p t))
                      '(:config . :values))
               "a grammar may permit dotted lists")
  (let ((grammar (tests--grammar :maximum-depth 4)))
    (test-assert (null (rejection-kind
                        (lambda () (validate-tree '(1 2 3 4 5 6) grammar))))
                 "list length does not count toward depth by default"))
  (let ((grammar (tests--grammar :maximum-depth               4
                                 :list-tails-increase-depth-p t)))
    (test-assert (eq (rejection-kind
                      (lambda () (validate-tree '(1 2 3 4 5 6) grammar)))
                     :data-too-deep)
                 "a grammar may charge list length to the depth budget"))
  (let ((grammar (tests--grammar
                  :allowed-atom-predicate
                  (lambda (value)
                    (or (null value) (keywordp value) (stringp value))))))
    (test-assert (eq (rejection-kind
                      (lambda () (validate-tree '(:config 1) grammar)))
                     :invalid-value)
                 "an atom predicate refuses values outside the grammar")
    (test-assert (null (rejection-kind
                        (lambda () (validate-tree '(:config "1" nil) grammar))))
                 "an atom predicate accepts values inside the grammar"))
  nil)

(defun tests--reader-isolation ()
  "Exercise reader safety and the throwaway reader package."
  (let ((grammar (tests--grammar)))
    (test-assert (eq (rejection-kind
                      (lambda () (read-source "(:config #.(error \"no\"))"
                                              grammar)))
                     :invalid-syntax)
                 "read-time evaluation is refused before the reader sees it")
    (let ((before (length (list-all-packages))))
      (read-source "(:config :version 1)" grammar)
      (read-source "(:config :version 1)" grammar)
      (test-assert (= (length (list-all-packages)) before)
                   "the throwaway reader package is deleted after each read"))
    (test-assert (eq (rejection-kind
                      (lambda () (read-source "(:config :name \"x\" . 1)"
                                              grammar)))
                     :invalid-structure)
                 "a dotted form read from source is refused structurally"))
  (let ((strict     (tests--grammar :common-lisp-symbols-permitted-p nil))
        (permissive (tests--grammar)))
    (test-assert (null (second (read-source "(:config nil)" permissive)))
                 "an inherited COMMON-LISP package reads NIL as the empty list")
    (let ((value (second (read-source "(:config nil)" strict))))
      (test-assert (and (symbolp value) (not (null value)))
                   "a grammar without COMMON-LISP reads NIL as a fresh symbol")))
  nil)

(defun tests--block-comments ()
  "Exercise nested block comments and their absence."
  (let ((grammar (tests--grammar :block-comments-permitted-p t)))
    (test-assert (equal (read-source "#| skipped |# (:config :version 1)" grammar)
                        '(:config :version 1))
                 "a block comment is skipped when the grammar permits it")
    (test-assert (equal (read-source "(:config #| a #| nested |# b |# :version 1)"
                                     grammar)
                        '(:config :version 1))
                 "nested block comments are skipped to the matching close")
    (test-assert (equal (read-source "(:config :name #|c|#\"x\")" grammar)
                        '(:config :name "x"))
                 "a keyword may follow a closed block comment")
    (test-assert (eq (rejection-kind
                      (lambda () (read-source "(:config #| unterminated" grammar)))
                     :invalid-syntax)
                 "an unterminated block comment is refused")
    (test-assert (equal (read-source "(:config :name \"#| not a comment |#\")"
                                     grammar)
                        '(:config :name "#| not a comment |#"))
                 "a block comment inside a string is text")
    (test-assert (equal (read-source "(:config :name \"a\") ; #| unclosed"
                                     grammar)
                        '(:config :name "a"))
                 "a block comment opened inside a line comment is text"))
  (test-assert (eq (rejection-kind
                    (lambda () (read-source "#| skipped |# (:config)"
                                            (tests--grammar))))
                   :invalid-syntax)
               "a block comment is refused by default")
  nil)

(defun tests--positions ()
  "Exercise the offset and line a rejection reports."
  (let ((grammar (make-source-grammar :block-comments-permitted-p t)))
    (dolist (case (list (list (format nil "1~%2~%") 2 2)
                        (list (format nil "1 ; comment~%#|#|x|#|#~% (2~%3)~%") 3 23)))
      (destructuring-bind (source line offset) case
        (test-assert
         (handler-case
             (progn (read-source source grammar) nil)
           (sexp-config-error (condition)
             (and (eq (sexp-config-error-kind condition) :multiple-forms)
                  (= (sexp-config-error-line condition) line)
                  (= (sexp-config-error-offset condition) offset))))
         "multiple forms point to the second form's first character"))))
  (let ((grammar (tests--grammar)))
    (flet ((line-of (source)
             (handler-case
                 (progn (read-source source grammar) nil)
               (sexp-config-error (condition)
                 (sexp-config-error-line condition)))))
      (test-assert (= (line-of "(:config
                                :version 1
                                :unexpected 2)")
                      3)
                   "an unknown keyword reports the line it appears on")
      (test-assert (= (line-of "(:config
                                :version '1)")
                      2)
                   "unsupported syntax reports the line it appears on")
      (test-assert (= (line-of "(:config)
(:config)")
                      2)
                   "a second top-level form reports its own line")
      (test-assert (= (line-of "(:config :unexpected 1)") 1)
                   "a first-line rejection reports line one")))
  (let ((grammar (tests--grammar)))
    (test-assert
     (handler-case
         (progn (read-source "(:config
                              :unexpected 1)"
                             grammar)
                nil)
       (sexp-config-error (condition)
         (and (string= (sexp-config-error-token condition) ":unexpected")
              (integerp (sexp-config-error-offset condition)))))
     "a rejected token is reported with its offset"))
  nil)

(defun tests--string-bounds ()
  "Exercise the string length bound and shared string refusal."
  (let ((grammar (tests--grammar :maximum-string-characters 3)))
    (test-assert (equal (read-source "(:config :name \"abc\")" grammar)
                        '(:config :name "abc"))
                 "a string at the bound is accepted")
    (test-assert (eq (rejection-kind
                      (lambda () (read-source "(:config :name \"abcd\")" grammar)))
                     :data-too-large)
                 "a string past the bound is refused"))
  (let ((shared  (copy-seq "same"))
        (grammar (tests--grammar :shared-strings-permitted-p nil)))
    (test-assert (eq (rejection-kind
                      (lambda () (validate-tree (list shared shared) grammar)))
                     :invalid-structure)
                 "a shared string is refused when the grammar forbids it")
    (test-assert (null (rejection-kind
                        (lambda () (validate-tree (list shared shared)
                                                  (tests--grammar)))))
                 "a shared string is accepted by default"))
  nil)

(defun tests--grammar-validation ()
  "Exercise rejection of malformed grammars."
  (test-assert (eq (rejection-kind (lambda () (make-source-grammar :label 42)))
                   :invalid-grammar)
               "a non-string label is refused")
  (test-assert (eq (rejection-kind
                    (lambda () (make-source-grammar :maximum-depth -1)))
                   :invalid-grammar)
               "a negative bound is refused")
  (test-assert (eq (rejection-kind
                    (lambda () (scan-source "(:config)"
                                            (tests--grammar :maximum-depth 0))))
                   :data-too-deep)
               "a zero depth bound refuses every parenthesized source")
  (test-assert (eq (rejection-kind
                    (lambda () (make-source-grammar :keywords '("name"))))
                   :invalid-grammar)
               "non-symbol keywords are refused")
  (test-assert (eq (rejection-kind
                    (lambda ()
                      (make-source-grammar :maximum-string-characters -1)))
                   :invalid-grammar)
               "a negative string bound is refused")
  nil)

(defun tests--preflight-bounds ()
  "Exercise pre-reader allocation bounds and iterative flat-list validation."
  (test-assert
   (eq (rejection-kind
        (lambda () (scan-source "(nil nil nil nil nil)"
                                (make-source-grammar :maximum-nodes 4))))
       :data-too-large)
   "the scan bounds list allocation before invoking the Lisp reader")
  (dolist (case '(("#(1)" 2) ("#( 1)" 2) ("#(#|note|#1)" 2)
                  ("#(1 2)" 3) ("#(1 #|note|#2)" 3)))
    (destructuring-bind (source nodes) case
      (flet ((read-vector (limit)
               (read-source source (make-source-grammar :maximum-nodes              limit
                                                        :octet-vectors-permitted-p  t
                                                        :block-comments-permitted-p t))))
        (test-assert (eq (rejection-kind (lambda () (read-vector (1- nodes))))
                         :data-too-large)
                     "each octet costs one source node, even next to dispatch syntax")
        (test-assert (= (length (read-vector nodes)) (1- nodes))
                     "the exact source budget accepts the vector"))))
  (test-assert
   (eq (rejection-kind
        (lambda () (scan-source "\"a\\\"bc\""
                                (make-source-grammar :maximum-string-characters 3))))
       :data-too-large)
   "the scan bounds decoded string characters, including escapes")
  (let ((form (make-list 100000 :initial-element 1)))
    (test-assert (eq (validate-tree form (make-source-grammar :maximum-depth 1
                                                            :maximum-nodes   200001))
                     form)
                 "flat lists do not consume the control stack")
    (test-assert
     (eq (rejection-kind
          (lambda () (validate-tree form (make-source-grammar :maximum-nodes 200000))))
         :data-too-large)
     "iterative validation retains exact cons and atom accounting"))
  nil)

(defun tests--readable-strings ()
  "Exercise restricted compatibility with character strings printed readably."
  (let ((grammar (make-source-grammar
                  :readable-strings-permitted-p              t
                  :qualified-common-lisp-symbols-permitted-p t
                  :maximum-string-characters                 3
                  :allowed-atom-predicate                    #'stringp)))
    (dolist (source '("#A((3) BASE-CHAR . \"abc\")"
                      "#a((3) COMMON-LISP:CHARACTER . \"abc\")"))
      (test-assert (string= (read-source source grammar) "abc")
                   "a readable character array returns a plain string"))
    (dolist (source '("#A((999999999) BASE-CHAR . \"abc\")"
                      "#A((1 3) CHARACTER . \"abc\")"
                      "#A((3) INTEGER . \"abc\")"
                      "#A((3) :BASE-CHAR . \"abc\")"
                      "#A((3) :CHARACTER . \"abc\")"
                      "#A((3) CHARACTER abc)"))
      (test-assert (eq (rejection-kind (lambda () (read-source source grammar)))
                       :invalid-value)
                   "array syntax cannot allocate arbitrary arrays"))
    (test-assert
     (eq (rejection-kind (lambda () (read-source "#A((4) CHARACTER . \"abcd\")" grammar)))
         :data-too-large)
     "readable array strings obey the same pre-reader string bound"))
  (test-assert
   (eq (rejection-kind (lambda () (read-source "#A((1) BASE-CHAR . \"x\")"
                                             (make-source-grammar))))
       :invalid-syntax)
   "readable array strings require explicit permission")
  nil)

(defun tests--reader-package-collision ()
  "Read safely when the next private package name already exists."
  (let* ((sexp-config::*reader-package-counter* 0)
         (name                                  "SEXP-CONFIG-READER-1")
         (existing                              (find-package name))
         (package                               (or existing (make-package name :use nil))))
    (unwind-protect
         (test-assert (equal (read-source "(:config :version 1)" (tests--grammar))
                             '(:config :version 1))
                      "restricted readers skip existing private package names")
      (unless existing (delete-package package)))))

#+sb-thread
(defun tests--concurrent-reader-packages ()
  "Exercise restricted reads whose throwaway packages are created concurrently."
  (let* ((count   24)
         (grammar (tests--grammar))
         (start   (sb-thread:make-semaphore :count 0))
         (results (make-array count :initial-element nil)))
    (let ((threads
            (loop for index below count
                  collect
                  (sb-thread:make-thread
                   (lambda (slot)
                     (sb-thread:wait-on-semaphore start)
                     (setf (aref results slot)
                           (handler-case
                               (equal (read-source "(:config :version 1)" grammar)
                                      '(:config :version 1))
                             (error () nil))))
                   :arguments (list index)))))
      (sb-thread:signal-semaphore start count)
      (dolist (thread threads)
        (sb-thread:join-thread thread)))
    (test-assert (every #'identity results)
                 "concurrent restricted reads create independent reader packages")))

(defun run-tests ()
  "Run every sexp-config regression test."
  (setf *test-count* 0)
  (tests--reader-package-collision)
  #+sb-thread
  (tests--concurrent-reader-packages)
  (tests--scanning)
  (tests--structure)
  (tests--reader-isolation)
  (tests--block-comments)
  (tests--positions)
  (tests--string-bounds)
  (tests--preflight-bounds)
  (tests--readable-strings)
  (tests--grammar-validation)
  (tests--archive-syntax)
  (tests--next-source)
  (tests--source-files)
  (format t "~&~:D sexp-config tests passed.~%" *test-count*)
  nil)

(defun tests--archive-grammar (&rest arguments)
  "Return a grammar accepting the data a portable archive printer writes."
  (apply #'make-source-grammar
         :label                                     "ARCHIVE.sexp"
         :octet-vectors-permitted-p                 t
         :qualified-common-lisp-symbols-permitted-p t
         :read-default-float-format                 'single-float
         :allowed-atom-predicate
         (lambda (atom)
           (or (null atom) (eq atom t) (keywordp atom) (stringp atom) (numberp atom)
               (typep atom '(vector (unsigned-byte 8)))))
         arguments))

(defun tests--archive-syntax ()
  "Exercise octet vectors, qualified standard symbols, and the float format."
  (let ((form (read-source
               "(:archive COMMON-LISP:NIL cl:t #(0 7 255) 2.5 1.5d0 \"x\")"
               (tests--archive-grammar))))
    (test-assert (equal (subseq form 0 3) '(:archive nil t))
                 "qualified standard symbols read as the symbols they name")
    (test-assert (equalp (fourth form)
                         (coerce #(0 7 255) '(vector (unsigned-byte 8))))
                 "an octet vector reads as octets")
    (test-assert (and (typep (fifth form) 'single-float)
                      (typep (sixth form) 'double-float))
                 "unmarked floats follow the grammar's float format"))
  (dolist (case '((:invalid-value "(:archive #(1 256))")
                  (:invalid-value "(:archive #(1 :x))")
                  (:invalid-syntax "(:archive #2(1 2))")
                  (:invalid-syntax "(:archive cl::car)")
                  (:invalid-syntax "(:archive other:car)")
                  (:invalid-value "(:archive cl:car)")))
    (destructuring-bind (kind source) case
      (test-assert (eq (rejection-kind
                        (lambda () (read-source source (tests--archive-grammar))))
                       kind)
                   (format nil "~A is refused as ~(~A~)" source kind))))
  (test-assert (eq (rejection-kind
                    (lambda () (read-source "(:config :values #(1 2))" (tests--grammar))))
                   :invalid-syntax)
               "octet vectors are refused by default")
  (test-assert (eq (rejection-kind
                    (lambda () (read-source "(:config :name #(1 2 (3)))"
                                            (tests--grammar :octet-vectors-permitted-p t
                                                            :maximum-depth             2))))
                   :data-too-deep)
               "an octet vector counts toward the depth bound")
  (test-assert (eq (rejection-kind
                    (lambda () (make-source-grammar :read-default-float-format 'integer)))
                   :invalid-grammar)
               "a float format must name a float type")
  nil)

(defun tests--source-files ()
  "Exercise reading a source straight from a file."
  (let ((pathname (merge-pathnames
                   (format nil "sexp-config-test-~36R.sexp" (random (expt 36 8)))
                   (uiop:temporary-directory))))
    (flet ((write-source (text)
             (with-open-file (stream pathname :direction :output :if-exists :supersede
                                              :external-format :utf-8)
               (write-string text stream))))
      (unwind-protect
           (progn
             (write-source (format nil "(:archive \"héllo\"~% #(1 2))"))
             (test-assert (equalp (read-source-file pathname (tests--archive-grammar))
                                  (list :archive "héllo"
                                        (coerce #(1 2) '(vector (unsigned-byte 8)))))
                          "a file source reads like a string source")
             (test-assert (eq (rejection-kind
                               (lambda () (read-source-file pathname (tests--archive-grammar)
                                                            :maximum-octets 4)))
                              :data-too-large)
                          "a file over its octet bound is refused before reading")
             (dolist (bad '("#(256)" "#A((2) CHARACTER . \"x\")"))
               (let ((text    (format nil ";é~% ~A" bad))
                     (grammar (make-source-grammar :label                        "EXAMPLE"
                                                   :octet-vectors-permitted-p    t
                                                   :readable-strings-permitted-p t)))
                 (write-source text)
                 (dolist (file-p '(nil t))
                   (test-assert
                    (handler-case
                        (progn (if file-p
                                   (read-source-file pathname grammar)
                                   (read-source text grammar))
                               nil)
                      (sexp-config-error (condition)
                        (and (eq (sexp-config-error-kind condition) :invalid-value)
                             (string= (sexp-config:sexp-config-error-label condition) "EXAMPLE")
                             (= (sexp-config-error-line condition) 2)
                             (= (sexp-config-error-offset condition) (if file-p 5 4)))))
                    "invalid data reports the labeled dispatch start in source units"))))
             (write-source (format nil "(:archive \"é\"~%  'x)"))
             (test-assert
              (handler-case
                  (progn (read-source-file pathname (tests--archive-grammar)) nil)
                (sexp-config-error (condition)
                  (and (eq (sexp-config-error-kind condition) :invalid-syntax)
                       (= (sexp-config-error-line condition) 2)
                       (= (sexp-config-error-offset condition) 17))))
              "file rejections report the line and the octet offset")
             (write-source (format nil "(:archive)~%(:archive)"))
             (test-assert
              (handler-case
                  (progn (read-source-file pathname (tests--archive-grammar)) nil)
                (sexp-config-error (condition)
                  (and (eq (sexp-config-error-kind condition) :multiple-forms)
                       (= (sexp-config-error-line condition) 2))))
              "a second form in a file reports its own line")
             (write-source "(:archive 1)")
             (let ((grammar
                     (make-source-grammar
                      :keyword-predicate
                      (lambda (name)
                        (declare (ignore name))
                        (write-source "#.(error \"changed after scan\")")
                        t))))
               (test-assert (equal (read-source-file pathname grammar :maximum-octets 1024)
                                   '(:archive 1))
                            "scan and read use one captured file source"))
             (with-open-file (stream pathname :direction :output :if-exists :supersede
                                              :external-format :latin-1)
               (write-string "\"é\"" stream))
             (test-assert (string= (read-source-file pathname (make-source-grammar)
                                                    :external-format :latin-1
                                                    :maximum-octets  3)
                                   "é")
                          "the octet bound counts physical bytes in the selected encoding")
             (let ((text (format nil "\"~A\""
                                 (make-string 100000 :initial-element #\é))))
               (write-source text)
               (test-assert (string= (read-source-file pathname (make-source-grammar)
                                                       :maximum-octets 200002)
                                     (subseq text 1 (1- (length text))))
                            "a bounded capture longer than one read chunk keeps every character"))
             (with-open-file (stream pathname :direction :output :if-exists :supersede
                                              :element-type '(unsigned-byte 8))
               (write-byte 255 stream))
             (test-assert
              (eq (rejection-kind (lambda () (read-source-file pathname (tests--grammar))))
                  :read-error)
              "file decoding failures use the reader diagnostic condition"))
        (ignore-errors (delete-file pathname)))))
  nil)
