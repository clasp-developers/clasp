(in-package :scraper2)

;;; ---------------------------------------------------------------------------
;;; Standalone driver.  Mirrors CSCRAPE:GENERATE-SIF / CSCRAPE:GENERATE-HEADERS
;;; in spirit, but is NOT wired into koga/ninja -- this is a prototype meant to
;;; be run directly (see the validation harness) to compare against the real
;;; pipeline's output.  Wiring this in for real would mean changing koga's
;;; hardcoded (uiop:symbol-call "CSCRAPE" "GENERATE-SIF"/"GENERATE-HEADERS" ...)
;;; call sites, which is out of scope for now.

(defun generate-unit (out in clasp-code-path clasp-sys-path)
  "Phase 1 entry point: scrape one preprocessed file IN and write its
interpreted-but-not-yet-globally-resolved FILE-UNIT to OUT."
  (let ((cscrape::*clasp-code* clasp-code-path)
        (cscrape::*clasp-sys* clasp-sys-path))
    (let* ((bufs (cscrape::read-entire-file in))
           (tags (cscrape::process-all-recognition-elements bufs)))
      (let ((source-info (cscrape::gather-source-files tags)))
        (cscrape::calculate-character-offsets source-info))
      (write-unit-file (interpret-file-tags tags (truename (pathname in))) out))))

(defun generate-headers2 (use-precise config clasp-code-path clasp-sys-path
                           analyzer-sif &rest unit-files)
  "Phase 2 entry point: read every per-file UNIT-FILES (as written by
GENERATE-UNIT) plus, optionally, ANALYZER-SIF (the static analyzer's raw
combined .sif, e.g. src/analysis/clasp_gc.sif -- pass NIL to skip it), merge
them, and generate the same headers (including clasp_gc.cc, when USE-PRECISE)
CSCRAPE:GENERATE-HEADERS does."
  (let ((cscrape::*clasp-code* clasp-code-path)
        (cscrape::*clasp-sys* clasp-sys-path))
    (let ((units (mapcar #'read-unit-file unit-files))
          (analyzer-tags (and analyzer-sif (probe-file analyzer-sif)
                               (tags:read-sif-file analyzer-sif))))
      (multiple-value-bind (packages-to-create functions setf-functions symbols classes
                             gc-managed-types enums pregcstartups initializers exposes
                             terminators forwards)
          (merge-units units analyzer-tags)
        (cscrape::generate-code packages-to-create functions setf-functions symbols classes
                                gc-managed-types enums pregcstartups initializers exposes
                                terminators config forwards :use-precise use-precise)))))

(defun generate-raw-sif (out in)
  "Debug-only: dump the flat, uninterpreted tag list for one file, exactly as
the original CSCRAPE:GENERATE-SIF always did.  Not part of scraper2's normal
build output -- only for comparing/debugging the scanner itself."
  (cscrape:generate-sif out in))
