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

(defstruct installation-update
  "A newer Autolith release. ROOT is the running release directory, or NIL for a Nix notice."
  (notice "" :type string :read-only t)
  (root nil :type (or null pathname) :read-only t))

(-> installation-available-update (autolith::configuration &key (:refresh-p boolean)) (or null installation-update))
(defun installation-available-update (configuration &key refresh-p)
  "Return a newer release for the active installation, if known.
With REFRESH-P, wait for a due release check on the calling worker."
  (let* ((source     (autolith::config :source-root configuration))
         (root       (unless (equal (uiop:getenv "AUTOLITH_INSTALLATION_KIND") "nix")
                       (installation--release-root source)))
         (provenance (if root
                         (autolith::installation-provenance-detect
                          configuration :kind "release" :release-root (uiop:native-namestring root))
                         (autolith::installation-provenance-detect configuration)))
         (release    (autolith::installation-provenance-release-root provenance)))
    (when (and release refresh-p)
      (let ((check (autolith::update-check-start configuration provenance)))
        (when check
          (bordeaux-threads:join-thread check))))
    (let ((available (autolith::update-availability-current configuration provenance)))
      (when available
        (ecase (autolith::update-availability-method available)
          (:release
           (make-installation-update
            :root   release
            :notice (format nil "Autolith ~A is available" (subseq (autolith::update-availability-tag available) 1))))
          (:nix
           (make-installation-update :notice (autolith::update-availability-notice available))))))))

(-> installation--run (pathname string string) null)
(defun installation--run (root argument failure)
  "Run the release launcher in ROOT with ARGUMENT. Report FAILURE on a nonzero exit."
  (handler-case
      (uiop:run-program (list (uiop:native-namestring (merge-pathnames "bin/autolith" root)) argument)
                        :output ':interactive :error-output ':interactive)
    (uiop:subprocess-error ()
      (error 'client-error :message failure)))
  nil)

(-> installation-prepare-update (installation-update) string)
(defun installation-prepare-update (update)
  "Install UPDATE and return the new AUI launcher once both Autolith images are ready."
  (let* ((root     (or (installation-update-root update)
                       (error 'client-error :message "This installation cannot update itself.")))
         (releases (uiop:pathname-parent-directory-pathname root))
         (current  (merge-pathnames "current/" (uiop:pathname-parent-directory-pathname releases))))
    ;; On a retry after an image build failure the installer already switched current.
    (when (equal root (truename current))
      (installation--run root "update" "Could not install the Autolith update."))
    (let* ((new    (truename current))
           (fields (autolith::installation/release-fields (merge-pathnames "RELEASE" new)))
           (tag    (rest (assoc "tag" fields :test #'equal)))
           (aui    (merge-pathnames "bin/aui" new)))
      (unless (and tag (equal (uiop:pathname-parent-directory-pathname new) releases)
                   (autolith::release-tag< (format nil "v~A" autolith::*autolith-version*) tag))
        (error 'client-error :message "No newer Autolith release was installed."))
      (unless (autolith::platform-executable-file-p autolith::*platform* aui)
        (error 'client-error :message "The new release has no AUI launcher."))
      ;; Normal startup checks or builds the recovery and active images before dispatch.
      (installation--run new "--version" "Could not build the new Autolith images.")
      (unless (equal new (truename current))
        (error 'client-error :message "The selected release changed while building images."))
      (uiop:native-namestring aui))))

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
