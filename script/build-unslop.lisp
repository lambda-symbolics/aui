;;;; -- Unslop Image Build --

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system ':aui/unslop))

(uiop:symbol-call '#:aui '#:unslop-save-image
                  (uiop:native-namestring
                   (merge-pathnames "build/unslop.new" (asdf:system-source-directory ':aui/unslop))))
