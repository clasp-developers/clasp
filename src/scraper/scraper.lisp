(in-package :cscrape)

;;; ---------------------------------------------------------------------------
;;; GENERATE-SIF and GENERATE-HEADERS are the entry points used by Koga.

(defun generate-sif (out in)
  "Phase 1: scrape preprocessed file IN into a FILE-UNIT (INTERPRET-FILE-TAGS,
pending.lisp) -- locally resolved except for the cross-file bits (see
pending.lisp) -- and write it to OUT (WRITE-UNIT-FILE).
The name is a legacy misnomer, as it writes a FILE-UNIT rather than a SIF."
  (let* ((bufs (read-entire-file in))
         (tags (process-all-recognition-elements bufs)))
    (let ((source-info (gather-source-files tags)))
      (calculate-character-offsets source-info))
    (write-unit-file (interpret-file-tags tags (truename (pathname in))) out)))

(defun unit-file-p (path)
  "T if PATH's first top-level form is a FILE-UNIT, as GENERATE-SIF now writes
for every ordinary scraped source file; NIL if it's an ordinary flat .sif tag
dump instead.  In practice that second case only ever means the static
analyzer's own committed src/analysis/clasp_gc.sif -- GENERATE-HEADERS reads
that the old way (READ-SIF-FILE + the analyzer-tag merge in MERGE-UNITS)
alongside every file's FILE-UNIT, with no separate argument for it: koga's
:generate-headers rule passes every input file through the same &REST list,
so which is which has to be told apart by content, not by position."
  (let* ((*package* (find-package :cscrape))
         (form (with-open-file (s path :direction :input :external-format :utf-8)
                 (read s nil nil))))
    (and (consp form) (eq (car form) (find-symbol "FILE-UNIT" :cscrape)))))

(defun generate-headers (use-precise config clasp-code-path clasp-sys-path &rest sif-files)
  "Phase 2: read every per-file FILE-UNIT in SIF-FILES (as written by
GENERATE-SIF), plus the static analyzer's flat .sif if also present among
them, merge them (MERGE-UNITS, phase2.lisp), and generate the same headers
(including clasp_gc.cc, when USE-PRECISE) this always has."
  (format t "clasp-code-path             -> ~a~%" clasp-code-path)
  (format t "clasp-sys-path             -> ~a~%" clasp-sys-path)
  (format t "*default-pathname-defaults* -> ~a~%" *default-pathname-defaults*)
  (assert (every 'uiop:directory-pathname-p (list clasp-code-path clasp-sys-path)))
  (assert sif-files)
  (let ((*clasp-code* clasp-code-path)
        (*clasp-sys* clasp-sys-path)
        units
        analyzer-tags)
    (dolist (f sif-files)
      (if (probe-file f)
          (progn
            (format t "Processing sif file: ~s~%" f)
            (if (unit-file-p f)
                (push (read-unit-file f) units)
                (setf analyzer-tags (nconc analyzer-tags (read-sif-file f)))))
          (format t "There was no file: ~s~%" f)))
    (format t "Merging units and generating code~%")
    (multiple-value-bind (packages-to-create functions setf-functions symbols classes
                           gc-managed-types enums pregcstartups initializers exposes
                           terminators forwards defconstant-ints defparameters)
        (merge-units (nreverse units) analyzer-tags)
      (generate-code packages-to-create functions setf-functions symbols classes gc-managed-types
                     enums pregcstartups initializers exposes terminators config forwards
                     defconstant-ints defparameters
                     :use-precise use-precise)))
  (format t "Done scraping code~%"))
