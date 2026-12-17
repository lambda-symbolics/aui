(in-package #:aui)

;;;; -- Release paths --

(-> bundle-root () (or null pathname))
(defun bundle-root ()
  "Return the installed release directory from AUI_RELEASE_ROOT, or NIL for a checkout."
  (let ((directory (uiop:getenvp "AUI_RELEASE_ROOT")))
    (and directory (uiop:ensure-directory-pathname directory))))

(-> bundle-asset-path (string) pathname)
(defun bundle-asset-path (name)
  "Return the path of the bundled asset NAME."
  (let ((root (bundle-root)))
    (if root
        (merge-pathnames name (merge-pathnames "share/aui/assets/" root))
        (asdf:system-relative-pathname ':aui (concatenate 'string "assets/" name)))))
