(in-package :cscrape)

(defvar +whitespace+ '(#\space #\return #\newline #\tab))

(defun whitespace-char-p (char)
  (and (member char +whitespace+) t))

(defun string-trim-whitespace (string)
  (string-trim +whitespace+ string))

(defun maybe-remove-one-prefix-from-start (instr prefixes)
  (let ((str (string-trim-whitespace instr)))
    (block done
      (dolist (prefix prefixes)
        (let ((pos (search prefix str)))
          (when pos
              (when (= pos 0)
                  (return-from done (string-trim-whitespace (subseq str (length prefix))))))))
      str)))

(defun backwards-space (str pos)
  (let ((pos (position-if (lambda (c) (or (char= c #\space) (char= c #\tab) (char= c #\newline))) str :from-end t :end pos)))
    (or pos -1)))

(defun backwards-not-space (str pos)
  (let ((pos (position-if (lambda (c) (not (or (char= c #\space) (char= c #\tab) (char= c #\newline)))) str :from-end t :end pos)))
    (or pos -1)))

(defun type-and-name-from-signature (sig)
  "* Arguments
- sig :: A string.
* Description
Split a signature like 'a b c d(...' and return (values c d)"
  (let* ((close-paren (position #\( sig))
	 (cur (backwards-not-space sig close-paren))
	 (name-end (1+ cur))
	 (cur (backwards-space sig cur))
	 (name-start (1+ cur))
	 (type-end (1+ (backwards-not-space sig cur)))
	 (type-start (1+ (backwards-space sig cur))))
    (values (subseq sig type-start type-end) (subseq sig name-start name-end))))

(defun extract-function-name-from-signature (raw-sig tag)
  "* Arguments
- sig :: Function signature as string.
- tag :: the tag that provided the signature.
* Return
values function-name full-function-name simple-function
* Description
Extract the function name from the signature.  If the function name does not contain '::' then
return the (values function-name function-name T).
If the name has the form: class::name then it's a static class method
and not a simple-function so return (values name class::name nil)"
  (declare (optimize (speed 3)) (ignore tag))
  (let* ((sig (maybe-remove-one-prefix-from-start raw-sig '("inline" "static")))
	 (tsig (string-trim-whitespace sig))
         (first-space (position-if
                       (lambda (c) (or (char= c #\newline)
                                       (char= c #\space)
                                       (char= c #\tab)))
                       tsig))
         (open-paren (position #\( tsig :test #'char=)))
    (when (> first-space open-paren)
      (error "The function signature \"~a\"has a problem - it may be missing a return type~%" tsig))
    (let* ((full-function-name (string-left-trim '(#\newline #\space #\tab #\*)
                                                 (string-right-trim '(#\newline #\space #\tab) (subseq tsig first-space open-paren))))
           (colon-colon-pos (search "::" full-function-name)))
      (if colon-colon-pos
          (values (subseq full-function-name (+ 2 colon-colon-pos)) full-function-name nil)
          (values full-function-name full-function-name t)))))

(defparameter *no-qualification-needed*
  '("void" "bool" "char" "short" "int" "long" "float" "double"
    "signed" "unsigned" "size_t" "ssize_t" "auto" "string"
    "uint8_t" "uint16_t" "uint32_t" "uint64_t"
    "int8_t" "int16_t" "int32_t" "int64_t"
    "Fixnum" "uint" "Vector3" "num_real" "vecreal" "Matrix" "uintptr_t"
    "const" "volatile" "class" "struct" "typename")
  "Type names that resolve in a generated wrapper without a namespace qualifier.

Expect this to grow: it is discovered a build at a time, since the check cannot tell a
globally-visible type from a namespace-scoped one.  If it keeps growing, that is the signal the
heuristic is not paying for itself and GENERATE-MAYBE-NAMESPACE-TYPE is the better place to
solve this.")

(defun needs-qualification-p (token)
  "True when TOKEN looks like a bare type name that will not resolve outside its namespace."
  (let ((clean (string-trim "*& " token)))
    (and (plusp (length clean))
         (alpha-char-p (char clean 0))          ; identifiers only
         (not (search "::" clean))               ; already qualified
         ;; GENERATE-MAYBE-NAMESPACE-TYPE (csubst.lisp:3-15) already prepends the namespace to
         ;; bare _sp / _mv types, so those reach the wrapper qualified and are not a problem.
         ;; Everything else passes through as written - which is why BondMask broke and T_sp
         ;; did not.
         (not (search "_sp" clean))
         (not (search "_mv" clean))
         (not (member clean *no-qualification-needed* :test #'string=)))))

(defun warn-unqualified-signature-types (raw-sig namespace tag)
  "Warn when a scraped signature names its RETURN type without a namespace qualifier.

The wrapper generated into c-wrappers.h is emitted OUTSIDE the declaring namespace, so a type
that resolves fine in the source may not resolve there - the failure shows up as a clang error
against a line thousands deep in generated code, with no pointer back to the declaration that
caused it.  This reports it at scrape time against the source line instead.

Only the return type is checked.  EXTRACT-FUNCTION-NAME-FROM-SIGNATURE takes everything before
the first whitespace as the return type and errors if that lands after the open paren, so a
return type is a single token by construction and needs no parsing.  Parameter types would need
splitting on top-level commas and dropping trailing identifiers; not done yet.

Heuristic, hence a WARNING: a type declared at global scope is fine unqualified and will be
flagged anyway."
  (when namespace
    (let* ((sig (string-trim-whitespace
                 (maybe-remove-one-prefix-from-start raw-sig '("inline" "static"))))
           (first-space (position-if (lambda (c) (member c +whitespace+)) sig))
           (open-paren (position #\( sig :test #'char=)))
      (when (and first-space open-paren (< first-space open-paren))
        (let ((return-type (subseq sig 0 first-space)))
          (when (needs-qualification-p return-type)
            (warn 'unqualified-signature-type
                  :tag tag :kind :return
                  :type-name return-type :namespace namespace)))))))

(defun maybe-remove-cast (str)
  (let* ((tstr (string-trim-whitespace str))
         (close-paren (position #\( tstr :from-end t)))
    (if close-paren
        (string-trim-whitespace (subseq tstr (1+ close-paren)))
        tstr)))

(defun extract-class-method-name-from-signature (sig)
  (multiple-value-bind (return-type class-method-name)
      (type-and-name-from-signature sig)
    (declare (ignore return-type))
    (let ((colon-colon-pos (search "::" class-method-name)))
      (if colon-colon-pos
          (values (subseq class-method-name 0 colon-colon-pos)
                  (subseq class-method-name (+ 2 colon-colon-pos)))
          (values nil class-method-name)))))

(defun extract-method-name-from-signature (sig)
  (declare (optimize (debug 3)))
  (let* ((tsig (maybe-remove-one-prefix-from-start sig '("virtual" "inline")))
         (first-sep (or (position-if
                         (lambda (c) (or (char= c #\newline)
                                         (char= c #\space)
                                         (char= c #\tab)))
                         tsig)
                        (error "Bad signature: ~a" sig)))
         (first-name-char (or
                           (position-if
                            (lambda (c) (not (or (char= c #\newline)
                                                 (char= c #\space)
                                                 (char= c #\tab)
                                                 (char= c #\*)))) ;; skip *
                            tsig
                            :start first-sep)
                           (error "Bad signature: ~a" sig)))
         (open-paren (position #\( tsig :test #'char= :start first-name-char))
         (class-method (string-left-trim '(#\newline #\space #\tab #\*) (string-right-trim '(#\newline #\space #\tab) (subseq tsig first-name-char open-paren))))
         (colon-colon-pos (search "::" class-method)))
    (if colon-colon-pos
        (values (subseq class-method 0 colon-colon-pos)
                (subseq class-method (+ 2 colon-colon-pos)))
        (values nil class-method))))

(defun extract-function-name-from-pointer (typed-pointer tag)
  (declare (optimize debug))
  (let ((pointer-pos (position #\& typed-pointer)))
    (unless pointer-pos
      (error 'bad-pointer :pointer-text typed-pointer :tag tag))
    (let* ((just-pointer (subseq typed-pointer pointer-pos))
           (trimmed-pointer (string-trim '(#\& #\newline #\space #\tab) just-pointer))
           (str1 (maybe-remove-cast trimmed-pointer))
           (colon-colon-pos (search "::" str1 :test #'string= :from-end t)))
      (if colon-colon-pos
          (subseq trimmed-pointer (+ 2 colon-colon-pos) nil)
          trimmed-pointer))))

(defun extract-method-name-from-pointer (pointer tag)
  (extract-function-name-from-pointer pointer tag))

(defun split-by-one-char (string split-char)
  "* Arguments
- string :: A string.
- split-char :: A character to split at.
* Description
Returns a list of substrings of string
divided by ONE split-char each.
Note: Two consecutive split-char will be seen as
if there were an empty string between them."
  (loop for i = 0 then (1+ j)
     as j = (position split-char string :start i)
     collect (string-trim '(#\space #\return #\tab) (subseq string i j))
     while j))

(defun split-type-name (type-name)
  "* Arguments
- type-name :: A string.
* Description
Split a C++ parameter specification string like \"const string &b\" into (values \"const string &\" \"b\") pair.
Trim whitespace from each member of the pair.
Rudimentarily detects and skips initializers."
  (declare (optimize (speed 3)) (type string type-name))
  (let ((name-end (position-if-not #'whitespace-char-p type-name
                                   :end (or (position #\= type-name :from-end t)
                                            (length type-name))
                                   :from-end t)))
    (let ((name-start (position-if #'(lambda (c)
                                  (not (or (alphanumericp c) (char= c #\_))))
                              type-name
                              :end name-end
                              :from-end t)))
      (unless name-start
        (error "Bad type-name ~s for ~a. Should be a C++ type followed by a space followed by a parameter name.
This may indicate a C++ arglist with type names but without the parameter names the scraper requires."
               type-name 'split-type-name))
      (values (string-trim-whitespace (subseq type-name 0 (1+ name-start)))
              (string-trim-whitespace (subseq type-name name-start (1+ name-end)))))))

(defun extract-lambda-list-from-c++-arguments (typed-arguments)
  "* Arguments
- typed-arguments :: A string
* Description
Split the typed arguments (int a, int b, string c)
into two lists (int int string) and (a b c) and return as two values"
  (declare (optimize (speed 3)))
  (if (or (string= typed-arguments "")
          (string= typed-arguments "void"))
      ""
      (let* ((split-args (split-by-one-char typed-arguments #\,))
             (lambda-list (with-output-to-string (sout)
                            (dolist (type-arg split-args)
                              (multiple-value-bind (type argname)
                                  (split-type-name type-arg)
                                (declare (ignore type))
                                (when (string= argname "t")
                                  (error "An argument list ~a had the name T - Common Lisp won't like that - change it to something else" typed-arguments))
                                (format sout "~a " argname))))))
        (string-trim-whitespace lambda-list))))

(defun prepend-dispatch-variable (lambda-list class)
  (with-output-to-string (sout)
    (format sout "(this !) ")
    (format sout "~a" lambda-list)))

(defun parse-lambda-list-from-signature (signature &key class)
  "* Arguments
- signature :: A string.
* Description
- Extract from the C++ function arguments a lambda list."
  (let* ((open-paren (position #\( signature))
         (close-paren (position #\) signature))
         (arguments (string-trim-whitespace (subseq signature (1+ open-paren) close-paren)))
         (lambda-list (extract-lambda-list-from-c++-arguments arguments)))
    (if class
        (prepend-dispatch-variable lambda-list class)
        lambda-list)))

(defun strip-non-type-keywords (maybe-type)
  (flet ((strip-keyword (keyword line)
           (let ((pos (search keyword line)))
             (if pos
                 (string-trim-whitespace
                  (concatenate 'string
                               (subseq line 0 pos)
                               (subseq line (+ pos (length keyword)) nil)))
                 line))))
    (strip-keyword "inline" (strip-keyword "static" maybe-type))))

(defun parse-types-from-signature (rsignature)
  (declare (optimize debug))
  (let* ((trimmed (string-trim-whitespace rsignature))
         (open-paren (position #\( trimmed))
         (close-paren (position #\) trimmed))
         (front (subseq trimmed 0 open-paren))
         (args (string-trim-whitespace (subseq trimmed (1+ open-paren) close-paren)))
         (split-args (if (not (or (string= args "void") (string= args "")))
                         (mapcar (lambda (x) (string-trim-whitespace x))
                                 (split-by-one-char args #\,))
                         nil))
         (arg-types (if split-args
                        (mapcar #'split-type-name split-args)))
         (return-pos (position-if
                      (lambda (c)
                        (member c (list* #\& #\* +whitespace+)))
                      front :from-end t))
         (maybe-return-type (string-trim-whitespace
                             (subseq front 0 return-pos)))
         (return-type (strip-non-type-keywords maybe-return-type)))
    (values return-type arg-types)))

(defun maybe-fix-magic-name (maybe-magic-name)
  "* Arguments
:: maybe-magic-name - A string
* Description
If the string contains core::magic_name then transform it into a
CL call to (core:magic-intern ...)"
  (format nil "(core:magic-disassemble-and-intern ~s #|maybe-fix-magic-name3|#)" (function-method-name-key maybe-magic-name))
  #+(or)(let ((magic-pos (search "core::magic_name" maybe-magic-name)))
    (if magic-pos
        (let* ((open-paren (position #\( maybe-magic-name))
               (close-paren (position #\) maybe-magic-name))
               (args (subseq maybe-magic-name (1+ open-paren) close-paren))
               (comma-pos (position #\, args)))
          (if comma-pos
              (format nil "(core:magic-disassemble-and-intern ~a ~a #|maybe-fix-magic-name1|#)" (subseq args 0 comma-pos) (subseq args (1+ comma-pos) nil))
              (format nil "(core:magic-disassemble-and-intern ~a #|maybe-fix-magic-name2|#)" args)))
        (format nil "(core:magic-disassemble-and-intern ~a #|maybe-fix-magic-name3|#)" maybe-magic-name))))

(defstruct ptr-name-struct ptr-name)
(defstruct argument-struct type name)
(defstruct namespace-name namespaces name)
(defstruct template-args-struct args)
(defstruct type-struct const type pointer-ref-template)
(defstruct function-type-struct return name arguments)
(defstruct function-ptr type name namespace nameonly)

(defun type-as-string (type)
  (with-output-to-string (sout)
    (if (type-struct-const type)
        (progn
          (princ (type-struct-const type) sout)
          (princ #\space sout)))
    (princ (type-struct-type type) sout)
    (when (type-struct-pointer-ref-template type)
      (let ((tsp (type-struct-pointer-ref-template type)))
        (typecase tsp
          (template-args-struct
           (let ((args (template-args-struct-args tsp)))
             (princ (with-output-to-string (stemp)
                      (princ #\< stemp)
                      (princ (type-as-string (first args)) stemp)
                      (mapc (lambda (a)
                              (princ #\, stemp)
                              (princ (type-as-string a) stemp))
                            (cdr args))
                      (princ #\> stemp))
                    sout)))
          (otherwise (princ (type-struct-pointer-ref-template type) sout)))))))

(defun convert-function-ptr-to-lambda-list (func-ptr)
  (let ((index 1)
        (type (function-ptr-type func-ptr)))
    (if type
        (let ((args (function-type-struct-arguments (function-ptr-type func-ptr))))
          (values (with-output-to-string (sout)
                    (loop for arg in args
                          do (if (argument-struct-name arg)
                                 (progn
                                   (princ #\space sout)
                                   (princ (argument-struct-name arg) sout))
                                 (progn
                                   (princ #\space sout)
                                   (princ " arg" sout)
                                   (princ index sout)))
                          do (incf index)))
                  t))
        (values nil nil))))

(defun convert-function-ptr-to-c++-types (func-ptr)
  (declare (optimize (debug 3)))
  (let* ((type (function-ptr-type func-ptr))
         (return (function-type-struct-return type))
         (args (function-type-struct-arguments type)))
    (values (type-as-string return)
            (mapcar (lambda (a) (type-as-string (argument-struct-type a))) args))))

(defun separate-type-pointer (str)
  (let* ((ptr-pos (position #\& str :from-end t))
         (pointer (subseq str (1+ ptr-pos) (length str)))
         (type (subseq str 0 ptr-pos)))
    (values (string-trim " " type) (string-trim " " pointer))))

(defun not-integer (string)
  (when (find-if-not #'digit-char-p string)
    t))

(esrap:defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

(esrap:defrule alphanumeric (or ":" "_" (alphanumericp character)))

(esrap:defrule cidentifier (not-integer (+ alphanumeric))
  (:lambda (s)
    (esrap:text s)))

(esrap:defrule ctype-exp (and (esrap:? whitespace) ctype)
  (:lambda (list)
    (second list)))

(esrap:defrule template-list (and #\< (and ctype-exp (* (and #\, ctype-exp))) (esrap:? whitespace) #\>)
  (:lambda (list)
    (let ((head (first (second list)))
          (tail (first (cdr (second list)))))
      (make-template-args-struct :args (list* head
                                              (loop for cur = tail then (cdr cur)
                                                    while cur
                                                    collect (second (first cur))))))))

(esrap:defrule ctype (and (or (and "const" whitespace) (esrap:? whitespace)) cidentifier (esrap:? whitespace) (or template-list "**" #\* #\& (esrap:? whitespace)))
  (:lambda (list)
    (make-type-struct :const (first (first list))
                      :type (car (cdr list))
                      :pointer-ref-template (third (cdr list)))))

(esrap:defrule ptr-function-name-part (and #\( (esrap:? whitespace) #\* (esrap:? whitespace) (esrap:? cidentifier) (esrap:? whitespace) #\))
  (:lambda (list)
    (make-ptr-name-struct :ptr-name (fifth list))))

(esrap:defrule cargument (and ctype (esrap:? whitespace) (esrap:? cidentifier))
  (:lambda (list)
    (make-argument-struct :type (first list)
                          :name (cond
                                  ((string= "" (third list))
                                    nil)
                                  ((string-equal "t" (third list))
                                   "tt")
                                  (t (third list))))))

(esrap:defrule cargument-exp (and (esrap:? whitespace) cargument)
  (:destructure (w s)
                (declare (ignore w))
                s))

(esrap:defrule comma-cargument-exp (and #\, cargument-exp)
  (:lambda (list)
    (second list)))

(esrap:defrule cargument-list (and #\( (or (and cargument-exp (* comma-cargument-exp)) (esrap:? whitespace)) (esrap:? whitespace) #\))
  (:lambda (all)
    (let ((list (second all)))
      (if list
          (list* (first list)
                 (second list))
          nil))))

#|:destructure
   (open-paren list-or-nil ws close-paren)
   (declare (ignore open-paren ws close-paren))
   (if list-or-nil
       (destructuring-bind (head tail)
           list-or-nil
         (list head
               (loop for arg on tail
                     collect (second arg))))
       nil)))
|#

(esrap:defrule function-type-in-paren (and #\( (esrap:? whitespace) function-type-naked (esrap:? whitespace) #\))
  (:lambda (list)
    (third list)))

(esrap:defrule function-type-naked (and ctype (esrap:? whitespace) ptr-function-name-part (esrap:? whitespace) cargument-list)
  (:lambda (list)
    (make-function-type-struct :return (first list)
                              :name (third list)
                              :arguments (fifth list))))

(esrap:defrule function-type (or function-type-naked function-type-in-paren))

(esrap:defrule function-ptr (and (or (esrap:? function-type) (esrap:? whitespace)) (esrap:? whitespace) #\& (esrap:? whitespace) cidentifier)
  (:lambda (list)
    (let* ((type (first list))
           (name (fifth list))
           (colon (position #\: name :from-end t))
           (namespace (subseq name 0 (- colon 1)))
           (nameonly (subseq name (1+ colon) (length name))))
    (make-function-ptr :type type :name name
                       :namespace namespace
                       :nameonly nameonly))))

#|
(esrap:parse 'ptr-function-name-part "( * foo )")
(esrap:parse 'ctype "foo**")
(argument-struct-name (esrap:parse 'cargument "int"))
(esrap:parse 'cargument "int x")
(esrap:parse 'cargument-list "( int x, int y, int z )")
(esrap:parse 'cargument-list "( )")
(esrap:parse 'function-type-naked "void (*)(int x, int y, int z)")
(esrap:parse 'function-type-in-paren "(void (*)(int x, int y, int z))")

(esrap:parse 'function-type "(void (*)(int x, int y, int z))")

(esrap:parse 'function-ptr "int (*) (int w, int x) &foo")


(defparameter *p* (esrap:parse 'function-ptr "int (*) (int w, int x) &foo"))
(defparameter *p* (esrap:parse 'function-ptr "int (*) (int w, int x, double) &foo"))
(print *p*)
(convert-function-ptr-to-lambda-list *p*)
(convert-function-ptr-to-lambda-list (esrap:parse 'function-ptr "int (*) (int int) &foo"))

(esrap:parse 'function-ptr "(llvm::ConstantFP *(*)(llvm::LLVMContext &, const llvm::APFloat &)) &llvm::ConstantFP::get")

(esrap:parse 'function-ptr "&foo")

(convert-function-ptr-to-c++-types (esrap:parse 'function-ptr "(llvm::ConstantFP *(*)(llvm::LLVMContext &, const llvm::APFloat &)) &llvm::ConstantFP::get"))

-->"llvm::ConstantFP*"
   ("llvm::LLVMContext&" "const llvm::APFloat&")


(esrap:parse 'function-ptr "(llvm::Constant *(*)(llvm::Type* type, llvm::StringRef label)) &foo")


(convert-function-ptr-to-c++-types (esrap:parse 'function-ptr "(llvm::Constant *(*)(llvm::StructType *T, llvm::ArrayRef<llvm::Constant *,int,int>)) &ll"))
(convert-function-ptr-to-c++-types (esrap:parse 'function-ptr "(llvm::Constant *(*)(int, int )) &ll"))
|#
