;;;; -- Older Server Check --

;;; Load AUI from the source build. Read a private endpoint supplied by the
;;; launcher of an older packaged Autolith.

(in-package #:aui)

(-> check-older-server--refusal (session autolith-protocol:world-mux-route keyword &key (:fields list)) keyword)
(defun check-older-server--refusal (session route method &key fields)
  "Return the error code from an unsupported request on the attached ROUTE."
  (handler-case
      (let ((ticket (session--begin-deletion-call session route method :fields fields)))
        (autolith-protocol:world-mux-await-call (autolith-protocol:world-mux-route-connection route) ticket)
        ':unexpected-success)
    (autolith-protocol:world-mux-request-error (condition)
      (autolith-protocol:world-mux-request-error-code condition))))

(-> check-older-server () null)
(defun check-older-server ()
  "Check that an older server refuses native Delete and still serves the attached channel."
  (let* ((configuration (autolith::configuration-create :defer-provider-validation-p t))
         (world         (make-instance 'world :configuration configuration :endpoint (endpoint-inherited)))
         (session       (make-instance 'session :world world :queue (make-ui-queue) :generation 0)))
    (unwind-protect
         (progn
           (session--open session :directory (world-working-directory world) :new-p t)
           (let* ((route (session-deletion-route session))
                  (id    (and route (autolith-protocol:world-mux-route-channel-id route))))
             (assert id)
             (assert (eq ':unsupported (check-older-server--refusal session route ':resolve-channel-deletion)))
             (assert (eq ':unsupported (check-older-server--refusal session route ':delete-channel
                                                                    :fields (list :source id :target id :channels (list id)))))
             (assert (eq route (session-deletion-route session)))
             (assert (equal id (getf (world-request world ':resolve :designator id) :channel-id)))
             (format t "~&The older packaged server refused Delete and kept the channel attached.~%")))
      (session-close session)))
  nil)

(check-older-server)
