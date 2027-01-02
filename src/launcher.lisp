(in-package #:aui)

;;;; -- Linux Desktop Badges --

(-> launcher-call-with-badge (function) null)
(defun launcher-call-with-badge (function)
  "Call FUNCTION with a publisher for unread counts or NIL if the desktop is unavailable."
  (let ((address (uiop:getenvp "DBUS_SESSION_BUS_ADDRESS")))
    (if (and address (handler-case (cffi:load-foreign-library "libgio-2.0.so.0")
                       (cffi:load-foreign-library-error () nil)))
        (let* ((mailbox (sb-concurrency:make-mailbox))
               (worker  (sb-thread:make-thread
                         (lambda () (launcher--serve mailbox address))
                         :name "AUI desktop badge")))
          (unwind-protect
               (funcall function
                        (lambda (count)
                          (when (sb-thread:thread-alive-p worker)
                            (sb-concurrency:send-message mailbox count))))
            (sb-concurrency:send-message mailbox ':close)
            (sb-thread:join-thread worker)))
        (funcall function nil)))
  nil)

(-> launcher--serve (sb-concurrency:mailbox string) null)
(defun launcher--serve (mailbox address)
  "Send the latest unread count from MAILBOX over a private connection to ADDRESS."
  ;; Docks discard the count when the sender disconnects. Use the same bus name
  ;; for all updates from this window. GIO flags: authentication client and message bus.
  (let* ((null         (cffi:null-pointer))
         (bus          (cffi:foreign-funcall "g_dbus_connection_new_for_address_sync"
                                             :string address :int 9 :pointer null :pointer null :pointer null :pointer))
         (gnome        (launcher--gnome-p))
         (notification 0))
    (unless (cffi:null-pointer-p bus)
      (unwind-protect
           (loop for update = (launcher--next-update mailbox)
                 for count = (if (eq update ':close) 0 update)
                 do (launcher--badge bus count)
                    (when gnome
                      (setf notification
                            (launcher--update-notification
                             :count count :identifier notification
                             :dock-p (and (plusp count) (launcher--dock-p bus))
                             :send   (lambda (number identifier)
                                       (launcher--notify bus number identifier)))))
                 until (eq update ':close))
        (cffi:foreign-funcall "g_dbus_connection_flush_sync" :pointer bus :pointer null :pointer null :int)
        (cffi:foreign-funcall "g_dbus_connection_close_sync" :pointer bus :pointer null :pointer null :int)
        (cffi:foreign-funcall "g_object_unref" :pointer bus :void))))
  nil)

(-> launcher--next-update (sb-concurrency:mailbox) (or (integer 0 *) (eql :close)))
(defun launcher--next-update (mailbox)
  "Wait for an update and discard counts superseded by newer updates."
  (let ((first (sb-concurrency:receive-message mailbox)))
    (or (first (last (sb-concurrency:receive-pending-messages mailbox))) first)))

(-> launcher--gnome-p () boolean)
(defun launcher--gnome-p ()
  "Return true if GNOME is one of the desktops in the current session."
  (not (null (member "GNOME" (uiop:split-string (or (uiop:getenv "XDG_CURRENT_DESKTOP") "")
                                             :separator '(#\:))
                     :test #'string-equal))))

(-> launcher--update-notification
    (&key (:count (integer 0 *)) (:identifier integer) (:dock-p boolean) (:send function))
    integer)
(defun launcher--update-notification (&key count identifier dock-p send)
  "Update the GNOME notification through SEND and return the identifier for the next update."
  (cond
    ((and (plusp count) (not dock-p))
     (or (funcall send count identifier) identifier))
    ((plusp identifier)
     (funcall send 0 identifier)
     0)
    (t
     0)))

;;; GIO session bus operations

(-> launcher--badge (cffi:foreign-pointer (integer 0 *)) null)
(defun launcher--badge (bus count)
  "Publish COUNT to launchers that implement the Unity badge protocol."
  (let ((body (format nil "('application://aui.desktop', {'count': <int64 ~D>, 'count-visible': <~A>})"
                      count (if (plusp count) "true" "false"))))
    (launcher--with-parameters
     body
     (lambda (parameters)
       (cffi:foreign-funcall "g_dbus_connection_emit_signal"
                             :pointer bus :pointer (cffi:null-pointer) :string "/com/lambda_symbolics/aui"
                             :string "com.canonical.Unity.LauncherEntry" :string "Update"
                             :pointer parameters :pointer (cffi:null-pointer) :int))))
  nil)

(-> launcher--dock-p (cffi:foreign-pointer) boolean)
(defun launcher--dock-p (bus)
  "Return true if a dock owns the Unity service name on BUS."
  (eql 1 (launcher--call :bus bus :service "org.freedesktop.DBus" :path "/org/freedesktop/DBus"
                         :method "NameHasOwner" :body "('com.canonical.Unity',)" :reply "(b)")))

(-> launcher--notify (cffi:foreign-pointer (integer 0 *) integer) (or null integer))
(defun launcher--notify (bus count identifier)
  "Replace the quiet notification for COUNT or close it at zero. Return the new identifier or NIL."
  (let ((body (if (zerop count)
                  (format nil "(uint32 ~D,)" identifier)
                  (format nil "('Autolith', uint32 ~D, '', '~D unread message~:P', '', @as [], ~
                               {'desktop-entry': <'aui'>, 'urgency': <byte 0>, 'suppress-sound': <true>}, 0)"
                          identifier count))))
    (launcher--call :bus bus :service "org.freedesktop.Notifications" :path "/org/freedesktop/Notifications"
                    :method (if (zerop count) "CloseNotification" "Notify")
                    :body body :reply (if (zerop count) "()" "(u)"))))

(-> launcher--call
    (&key (:bus cffi:foreign-pointer) (:service string) (:path string) (:method string) (:body string) (:reply string))
    (or null integer))
(defun launcher--call (&key bus service path method body reply)
  "Call METHOD on SERVICE and return the boolean or unsigned integer in the reply, if any."
  (launcher--with-parameters
   body
   (lambda (parameters)
     (let* ((null   (cffi:null-pointer))
            (result (cffi:foreign-funcall "g_dbus_connection_call_sync"
                                          :pointer bus :string service :string path :string service :string method
                                          :pointer parameters :string reply :int 0 :int -1 :pointer null :pointer null
                                          :pointer)))
       (unless (cffi:null-pointer-p result)
         (unwind-protect
              (unless (equal reply "()")
                (let ((value (cffi:foreign-funcall "g_variant_get_child_value" :pointer result :size 0 :pointer)))
                  (unwind-protect
                       (if (equal reply "(b)")
                           (cffi:foreign-funcall "g_variant_get_boolean" :pointer value :int)
                           (cffi:foreign-funcall "g_variant_get_uint32" :pointer value :uint32))
                    (cffi:foreign-funcall "g_variant_unref" :pointer value :void))))
           (cffi:foreign-funcall "g_variant_unref" :pointer result :void)))))))

(-> launcher--with-parameters (string function) (or null integer))
(defun launcher--with-parameters (body function)
  "Parse BODY as a GVariant tuple and return the result of FUNCTION on the tuple."
  (let* ((null  (cffi:null-pointer))
         (tuple (cffi:foreign-funcall "g_variant_parse" :pointer null :string body :pointer null
                                                       :pointer null :pointer null :pointer)))
    (unless (cffi:null-pointer-p tuple)
      (unwind-protect (funcall function tuple)
        (cffi:foreign-funcall "g_variant_unref" :pointer tuple :void)))))
