(in-package #:aui)

(-> installation--release-root (pathname) (or null pathname))
(defun installation--release-root (source)
  "Return the release directory that contains the Autolith source directory SOURCE.
Return NIL if SOURCE is a checkout."
  (let ((root (uiop:pathname-parent-directory-pathname
               (uiop:pathname-parent-directory-pathname source))))
    (and (equal (last (pathname-directory source) 2) '("libexec" "autolith"))
         (probe-file (merge-pathnames "RELEASE" root))
         (probe-file (merge-pathnames "bin/autolith" root))
         root)))

(-> installation--program (pathname) string)
(defun installation--program (source)
  "Return the namestring of the autolith command for the Autolith source directory SOURCE.
The command is the launcher of the release or of the checkout."
  (uiop:native-namestring
   (merge-pathnames "bin/autolith" (or (installation--release-root source) source))))

(-> installation-program () string)
(defun installation-program ()
  "Return the installed sibling launcher, the checkout launcher or autolith from PATH."
  (let* ((root     (bundle-root))
         (checkout (installation--program (asdf:system-source-directory ':autolith))))
    (or (when root
          (uiop:native-namestring (merge-pathnames "bin/autolith" root)))
        (when (probe-file checkout)
          checkout)
        (handler-case
            (uiop:run-program '("sh" "-c" "command -v autolith") :output '(:string :stripped t))
          (uiop:subprocess-error ()
            nil))
        (error 'client-error :message "Autolith was not found. Add autolith to PATH."))))

(-> installation-update-notice (autolith::configuration) (or null string))
(defun installation-update-notice (configuration)
  "Return a notice for a newer cached Autolith release, without checking the network.

For a packaged release, pass the location of the bundled source to Autolith's
provenance validator. An unpacked archive outside the active installation does
not qualify. Otherwise use any provenance provided by the launcher."
  (when (and (fboundp 'autolith::installation-provenance-detect)
             (fboundp 'autolith::update-availability-current))
    (let* ((source     (autolith::config :source-root configuration))
           (root       (installation--release-root source))
           (provenance (if root
                           (funcall 'autolith::installation-provenance-detect configuration
                                    :kind "release" :release-root (uiop:native-namestring root))
                           (funcall 'autolith::installation-provenance-detect configuration)))
           (available  (funcall 'autolith::update-availability-current configuration provenance)))
      (when available
        (cond
          ((fboundp 'autolith::update-availability-notice)
           (funcall 'autolith::update-availability-notice available))
          ((fboundp 'autolith::update-availability-tag)
           (format nil "Autolith ~A is available"
                   (funcall 'autolith::update-availability-tag available))))))))

(-> installation-adopt () null)
(defun installation-adopt ()
  "Set COLORLISP_NATIVE_LIBRARY to the native highlighter library of the release.
Do nothing if the variable is already set or if Autolith is a checkout.

Checkouts build that library on first use. Releases contain the library
prebuilt, because the machine may not have a compiler for it."
  (let ((root (or (bundle-root)
                  (installation--release-root (asdf:system-source-directory ':autolith)))))
    (when (and root (not (uiop:getenvp "COLORLISP_NATIVE_LIBRARY")))
      (let ((library (find-if #'probe-file
                              (loop for directory in '("lib/aui/" "lib/")
                                    append (loop for name in '("libcolorlisp-tree-sitter.dylib"
                                                               "libcolorlisp-tree-sitter.so")
                                                 collect (merge-pathnames
                                                          (concatenate 'string directory name) root))))))
        (when (and (bundle-root) (null library))
          (error 'client-error :message "The release has no native Colorlisp library."))
        (when library
          (setf (uiop:getenv "COLORLISP_NATIVE_LIBRARY") (uiop:native-namestring library))))))
  nil)
