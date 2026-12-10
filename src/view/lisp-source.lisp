(in-package #:aui)

;;;; -- Lisp Source --

(defclass lisp-source-block (text-block)
  ((sources
    :initarg       :sources
    :reader        lisp-source-block-sources
    :type          list
    :documentation "The original source strings, one per tool argument array member.")
   (align-values-p
    :initarg       :align-values-p
    :reader        lisp-source-block-align-values-p
    :type          boolean
    :documentation "Whether this input uses the terminal alignment for lisp.eval.")
   (columns
    :initform      nil
    :accessor      lisp-source-block-columns
    :type          (or null integer)
    :documentation "The column budget used for the last source layout."))
  (:documentation "Lisp tool input laid out with the terminal client formatter."))

(-> lisp-source--layout (list integer &key (:align-values-p boolean)) string)
(defun lisp-source--layout (sources columns &key align-values-p)
  "Lay out SOURCES within COLUMNS with the terminal source formatter and width cap."
  (let ((width     (min autolith::*application-lisp-input-columns* (max 1 columns)))
        (formatter (find-symbol "APPLICATION--EXPANDED-LISP-SOURCE" :autolith)))
    (format nil "~{~A~^~%~}"
            (loop for source in sources
                  collect (cond ((and formatter (fboundp formatter))
                                 (funcall formatter source width align-values-p))
                                ((find-if (lambda (character) (find character '(#\Newline #\Return))) source)
                                 source)
                                (t
                                 (clinedi:lisp-source-layout source width)))))))

(-> make-lisp-source-block (list &key (:align-values-p boolean)) lisp-source-block)
(defun make-lisp-source-block (sources &key align-values-p)
  "Return a highlighted block of original SOURCES that is reformatted at layout time."
  (make-instance 'lisp-source-block
                 :sources        sources
                 :align-values-p align-values-p
                 :paragraph      (make-paragraph (code-spans (format nil "~{~A~^~%~}" sources) "lisp")
                                                 :style (text-style ':code) :wrap ':anywhere)
                 :margin-bottom  6))

(defmethod block-layout ((block lisp-source-block) width)
  "Lay BLOCK out with the terminal formatter within the usable monospace column budget."
  (let* ((paragraph (text-block-paragraph block))
         (cell      (max 1 (text-width "M" (paragraph-style paragraph))))
         (columns   (min autolith::*application-lisp-input-columns*
                         (max 1 (floor (- width (text-block-indent block)) cell)))))
    (unless (eql columns (lisp-source-block-columns block))
      (setf (paragraph-spans paragraph) (code-spans (lisp-source--layout (lisp-source-block-sources block) columns
                                                                         :align-values-p (lisp-source-block-align-values-p block))
                                                    "lisp")
            (paragraph-width paragraph) -1
            (lisp-source-block-columns block) columns))
    (call-next-method)))
