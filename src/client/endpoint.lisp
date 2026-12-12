(in-package #:aui)

;;;; -- Launcher Endpoint --

(-> endpoint-read (stream) list)
(defun endpoint-read (stream)
  "Read the private protocol endpoint from STREAM without printing the frame."
  (handler-case
      (let* ((frame    (autolith::world-frame-read stream))
             (endpoint (rest frame)))
        (unless (and (eq (first frame) ':endpoint)
                     (equal (getf endpoint :host) "127.0.0.1")
                     (typep (getf endpoint :port) '(integer 1 65535))
                     (eql (getf endpoint :version) 1)
                     (stringp (getf endpoint :server-id))
                     (stringp (getf endpoint :token))
                     (not (read-byte stream nil nil)))
          (error 'client-error :message "Invalid endpoint from the Autolith launcher."))
        endpoint)
    (error ()
      (error 'client-error :message "Could not read the endpoint from the Autolith launcher."))))

(-> endpoint-inherited () list)
(defun endpoint-inherited ()
  "Read the launcher frame from standard input in explicit client mode."
  (with-open-stream (stream (sb-sys:make-fd-stream (sb-posix:dup 0) :input t :element-type '(unsigned-byte 8)))
    (endpoint-read stream)))

(-> endpoint-from-launcher (autolith::configuration &key (:immutable-p boolean)) list)
(defun endpoint-from-launcher (configuration &key immutable-p)
  "Start or locate the server with the installed launcher and read its endpoint."
  (let* ((site    (autolith::config :site-config-root configuration))
         (command (append (when site
                            (list "env" (format nil "AUTOLITH_SITE_CONFIG_ROOT=~A" (uiop:native-namestring site))))
                         (list (installation-program) "client")
                         (when immutable-p (list "--immutable"))
                         (list "--" "cat")))
         (process (uiop:launch-program command :input nil :output ':stream :error-output ':interactive
                                              :element-type '(unsigned-byte 8))))
    (unwind-protect
         (with-open-stream (stream (uiop:process-info-output process))
           (endpoint-read stream))
      (unless (eql (uiop:wait-process process) 0)
        (error 'client-error :message "The Autolith launcher could not start a client.")))))
