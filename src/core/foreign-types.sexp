;;; Canonical description of Clasp's built-in FLI foreign types.
;;;
;;; This file is read by Koga to generate:
;;;  - fli-types.h, #include'd by src/core/fli.cc to register these types in
;;;    *foreign-type-spec-table* (sizes and alignments are computed there via
;;;    sizeof/alignof against :cxx-type, not hardcoded here)
;;;  - fli-specs.lisp's *foreign-type-specs*, an alist of (keyword . index)
;;;    where the index is this list's row order, used by
;;;    src/lisp/kernel/lsp/fli.lisp
;;;
;;; :name becomes both the exported keyword (upcased, "_" -> "-") and the
;;; C++ identifier suffix of its kw::_sym_<name> symbol. :cxx-type is the
;;; literal C++ type. :description defaults to :cxx-type when omitted.

((:name char)
 (:name unsigned_char :cxx-type "unsigned char")
 (:name short)
 (:name unsigned_short :cxx-type "unsigned short")
 (:name int)
 (:name unsigned_int :cxx-type "unsigned int")
 (:name long)
 (:name unsigned_long :cxx-type "unsigned long")
 (:name long_long :cxx-type "long long")
 (:name unsigned_long_long :cxx-type "unsigned long long")
 (:name int8 :cxx-type "int8_t")
 (:name uint8 :cxx-type "uint8_t")
 (:name int16 :cxx-type "int16_t")
 (:name uint16 :cxx-type "uint16_t")
 (:name int32 :cxx-type "int32_t")
 (:name uint32 :cxx-type "uint32_t")
 (:name int64 :cxx-type "int64_t")
 (:name uint64 :cxx-type "uint64_t")
 (:name double)
 (:name float)
 (:name long_double :cxx-type "long double")
 (:name time :cxx-type "time_t")
 (:name pointer :cxx-type "void*")
 (:name size :cxx-type "size_t")
 (:name ssize :cxx-type "ssize_t")
 (:name ptrdiff :cxx-type "ptrdiff_t")
 (:name void :cxx-type "void*"))
