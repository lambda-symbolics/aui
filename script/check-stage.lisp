;;;; -- Staged resource probe --

(in-package #:aui)

(-> stage-check-main () null)
(defun stage-check-main ()
  "Check the staged launcher, assets and native highlighting, then exit."
  (let ((root (bundle-root)))
    (assert root)
    (assert (null colorlisp::*native-library*))
    (assert (equal (installation-program)
                   (uiop:native-namestring (merge-pathnames "bin/autolith" root))))
    (lightfast:load-library)
    (assert (theme--register-bundled-fonts))
    (assert (lightfast:load-image (uiop:native-namestring (bundle-asset-path "mascot.png"))))
    (assert (lightfast:load-image (uiop:native-namestring (bundle-asset-path "mascot-dark.png"))))
    (dolist (example '(("c" . "int main(void) { return 7; }")
                       ("rust" . "fn main() { let answer = 7; }")
                       ("json" . "{\"answer\": 7}")))
      (let* ((source (rest example))
             (spans  (source-highlight source :language (first example))))
        (assert spans)
        (assert (equal source (format nil "~{~A~}" (mapcar #'rest spans))))
        (format t "~&~A native highlighting passed (~D spans)~%" (first example) (length spans))))
    (format t "~&Staged launcher, fonts and mascot passed.~%"))
  (finish-output)
  (sb-ext:exit :code 0 :abort t))

;; Save text queries, then start native libraries afresh in the moved release.
(highlight-prepare-image)
(sb-ext:save-lisp-and-die (uiop:getenv "AUI_STAGE_PROBE")
                        :toplevel   #'stage-check-main
                        :executable t)
