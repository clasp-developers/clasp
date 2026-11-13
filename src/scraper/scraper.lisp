(in-package :cscrape)

(defun process-all-sif-files (app-config clasp-home-path sif-files &key use-precise)
  (declare (optimize debug))
  (format t "process-all-sif-files: ~s~%" sif-files)
  (format t "Interpreting tags~%")
  (multiple-value-bind (packages-to-create functions setf-functions symbols classes
                        gc-managed-types enums pregcstartups initializers exposes terminators
                        forwards)
      (interpret-tags (loop for sif-file in sif-files
                            if (probe-file sif-file)
                              do (format t "Processing sif file: ~s~%" sif-file) and
                              nconc (read-sif-file sif-file)
                             else
                               do (format t "There was no file: ~s~%" sif-file)))
    (generate-code packages-to-create functions setf-functions symbols classes gc-managed-types
                   enums pregcstartups initializers exposes terminators app-config forwards
                   :use-precise use-precise))
  (format t "Done scraping code~%"))

(defun generate-sif (out in)
  (let* ((input (alexandria:read-file-into-string in))
         (buffer-stream (make-instance 'buffer-stream
                                       :buffer input
                                       :buffer-pathname out
                                       :buffer-stream (make-string-input-stream input))))
    (write-sif-file (process-all-recognition-elements buffer-stream)
                    out)))

(defun generate-headers (use-precise config clasp-code-path clasp-sys-path &rest sif-files)
  (format t "clasp-code-path             -> ~a~%" clasp-code-path)
  (format t "clasp-sys-path             -> ~a~%" clasp-sys-path)
  (format t "*default-pathname-defaults* -> ~a~%" *default-pathname-defaults*)
  (assert (every 'uiop:directory-pathname-p (list clasp-code-path clasp-sys-path)))
  (assert sif-files)
  (let ((*clasp-code* clasp-code-path)
        (*clasp-sys* clasp-sys-path))
    (process-all-sif-files config clasp-code-path sif-files :use-precise use-precise)))
