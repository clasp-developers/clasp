(in-package :cscrape)

;;; ---------------------------------------------------------------------------
;;; These two names -- GENERATE-SIF and GENERATE-HEADERS -- are what koga's
;;; generated ninja rules actually call, by name, via
;;; (uiop:symbol-call "CSCRAPE" "GENERATE-SIF"/"GENERATE-HEADERS" ...)
;;; (see src/koga/scripts.lisp's :generate-sif/:generate-headers methods).
;;; Rather than touch koga, the new per-file/merge pipeline (phase1.lisp,
;;; phase2.lisp, pending.lisp, all in the SCRAPER2 package) is wired in under
;;; these same two names, with the same argument conventions koga already
;;; passes.  GENERATE-SIF keeps its name despite no longer writing a raw tag
;;; dump -- koga's :generate-sif rule only ever passes it $out and $in, with
;;; no clasp-code-path/clasp-sys-path, so its signature has to stay 2 args.

(defun generate-sif (out in)
  "Phase 1: scrape preprocessed file IN into a FILE-UNIT (SCRAPER2:INTERPRET-FILE-TAGS)
-- locally resolved except for the cross-file bits (see pending.lisp) -- and
write it to OUT (SCRAPER2:WRITE-UNIT-FILE)."
  (let* ((bufs (read-entire-file in))
         (tags (process-all-recognition-elements bufs)))
    (let ((source-info (gather-source-files tags)))
      (calculate-character-offsets source-info))
    (scraper2:write-unit-file (scraper2:interpret-file-tags tags (truename (pathname in))) out)))

(defun unit-file-p (path)
  "T if PATH's first top-level form is a FILE-UNIT, as GENERATE-SIF now writes
for every ordinary scraped source file; NIL if it's an ordinary flat .sif tag
dump instead.  In practice that second case only ever means the static
analyzer's own committed src/analysis/clasp_gc.sif -- GENERATE-HEADERS reads
that the old way (READ-SIF-FILE + the analyzer-tag merge in MERGE-UNITS)
alongside every file's FILE-UNIT, with no separate argument for it: koga's
:generate-headers rule passes every input file through the same &REST list,
so which is which has to be told apart by content, not by position."
  (let* ((*package* (find-package :scraper2))
         (form (with-open-file (s path :direction :input :external-format :utf-8)
                 (read s nil nil))))
    (and (consp form) (eq (car form) (find-symbol "FILE-UNIT" :scraper2)))))

(defun generate-headers (use-precise config clasp-code-path clasp-sys-path &rest sif-files)
  "Phase 2: read every per-file FILE-UNIT in SIF-FILES (as written by
GENERATE-SIF), plus the static analyzer's flat .sif if also present among
them, merge them (SCRAPER2:MERGE-UNITS), and generate the same headers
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
                (push (scraper2:read-unit-file f) units)
                (setf analyzer-tags (nconc analyzer-tags (read-sif-file f)))))
          (format t "There was no file: ~s~%" f)))
    (format t "Merging units and generating code~%")
    (multiple-value-bind (packages-to-create functions setf-functions symbols classes
                           gc-managed-types enums pregcstartups initializers exposes
                           terminators forwards)
        (scraper2:merge-units (nreverse units) analyzer-tags)
      (generate-code packages-to-create functions setf-functions symbols classes gc-managed-types
                     enums pregcstartups initializers exposes terminators config forwards
                     :use-precise use-precise)))
  (format t "Done scraping code~%"))
