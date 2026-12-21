;;;; -- AUI Image Build --

(handler-bind
    ((error (lambda (condition)
              (let* ((report (format nil "AUI build failed (~A): ~A" (type-of condition) condition))
                     (path   (uiop:getenv "AUI_BUILD_ERROR")))
                (when path
                  (with-open-file (stream path :direction ':output :if-exists ':supersede)
                    (write-line (subseq report 0 (min 2000 (length report))) stream)))
                (write-line report *error-output*)
                (sb-debug:print-backtrace :stream *error-output* :count 50)
                (finish-output *error-output*)
                (uiop:quit 1)))))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system ':aui))
  (when (uiop:getenvp "AUI_BUILD_IMAGE")
    (uiop:symbol-call '#:aui '#:save-image
                      (uiop:native-namestring
                       (merge-pathnames "build/aui.new" (asdf:system-source-directory ':aui))))))
