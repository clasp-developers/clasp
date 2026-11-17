(in-package :cscrape)

;;; TAG->SEXP/WRITE-SIF-FILE/SEXP->TAG/READ-SIF-FILE (the generic .sif
;;; serialization machinery) are defined by clasp-layout-tags (see
;;; src/layout-tags/sif-file.lisp), which this system depends on.  The one
;;; thing that stays here is GENERATE-SIF-FILE, since it needs
;;; PROCESS-ALL-RECOGNITION-ELEMENTS/READ-ENTIRE-FILE from extract-tags.lisp,
;;; which clasp-analyzer has no use for.

(defun generate-sif-file (input output)
  "* Arguments
- input :: A pathname.
- output :: A pathname.
* Description
Read the input .i file and extract the tags from it and write out a .sif file"
  (write-sif-file (process-all-recognition-elements (read-entire-file input))
                  output))
