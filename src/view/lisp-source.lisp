(in-package #:aui)

;;;; -- Lisp Source --

(defclass lisp-source-block (text-block)
  ((sources
    :initarg       :sources
    :reader        lisp-source-block-sources
    :type          list
    :documentation "The original source strings, one per tool argument array member.")
   (columns
    :initform      nil
    :accessor      lisp-source-block-columns
    :type          (or null integer)
    :documentation "The column budget used for the last source layout."))
  (:documentation "Lisp tool input laid out with the terminal client formatter."))

(-> lisp-source--layout (list integer) string)
(defun lisp-source--layout (sources columns)
  "Lay out SOURCES within COLUMNS with the terminal source formatter and width cap."
  (format nil "~{~A~^~%~}"
          (mapcar (lambda (source)
                    (clinedi:lisp-source-layout source (min autolith::*application-lisp-input-columns* (max 1 columns))))
                  sources)))

(-> make-lisp-source-block (list) lisp-source-block)
(defun make-lisp-source-block (sources)
  "Return a highlighted block of original SOURCES that is reformatted at layout time."
  (make-instance 'lisp-source-block
                 :sources       sources
                 :paragraph     (make-paragraph (code-spans (format nil "~{~A~^~%~}" sources) "lisp")
                                                :style (text-style ':code) :wrap ':anywhere)
                 :margin-bottom 6))

(defmethod block-layout ((block lisp-source-block) width)
  "Lay BLOCK out with the terminal formatter within the usable monospace column budget."
  (let* ((paragraph (text-block-paragraph block))
         (cell      (max 1 (text-width "M" (paragraph-style paragraph))))
         (columns   (min autolith::*application-lisp-input-columns*
                         (max 1 (floor (- width (text-block-indent block)) cell)))))
    (unless (eql columns (lisp-source-block-columns block))
      (setf (paragraph-spans paragraph) (code-spans (lisp-source--layout (lisp-source-block-sources block) columns) "lisp")
            (paragraph-width paragraph) -1
            (lisp-source-block-columns block) columns))
    (call-next-method)))
