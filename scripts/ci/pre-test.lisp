;;; CI pre-test hook (egao1980 fork): upstream's CLI tests start child
;;; processes with a bare `sbcl`. The ci-base container has Roswell's SBCL
;;; only, off PATH. Put the running SBCL's runtime directory on PATH.

(asdf:load-system "process-protocol")

#+(and sbcl unix)
(let* ((runtime (and sb-ext:*runtime-pathname*
                     (probe-file sb-ext:*runtime-pathname*)))
       (path (or (process-protocol:environment-variable "PATH") "")))
  (when runtime
    (let ((dir (string-right-trim "/" (namestring (uiop:pathname-directory-pathname runtime)))))
      (unless (search dir path)
        (setf (process-protocol:environment-variable "PATH")
              (format nil "~A:~A" dir path))
        (format t "~&; pre-test: ~A on PATH~%" dir)))))
