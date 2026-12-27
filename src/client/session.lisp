(in-package #:aui)

;;;; -- Channel Session --

;;; One writable channel subscription on the world connection. Requests run on
;;; workers. Only the interface thread applies the events they post.

(defclass session-subscription (autolith::channel-subscription)
  ((session
    :initarg       :session
    :reader        session-subscription-session
    :documentation "The session of this subscription."))
  (:documentation "The native client attachment of AUI to a channel."))

(defclass session ()
  ((world
    :initarg       :world
    :reader        session-world
    :type          world
    :documentation "The world that contains the channel.")
   (queue
    :initarg       :queue
    :reader        session-queue
    :type          ui-queue
    :documentation "The queue to which the events of the session are posted.")
   (generation
    :initarg       :generation
    :reader        session-generation
    :type          integer
    :documentation "The generation number stamped on all events of the session.
Events of sessions that were already left are dropped.")
   (identifier
    :initarg       :identifier
    :initform      nil
    :accessor      session--identifier
    :type          (or null string)
    :documentation "The identifier of the channel, or NIL before the server sent it.
It is read and written under the lock.")
   (subscription
    :initform      nil
    :accessor      session--subscription
    :documentation "The channel subscription, or NIL before the attachment.")
   (deletion
    :initform      nil
    :accessor      session--deletion
    :documentation "The in-flight deletion metadata, protected by the session lock, or NIL.")
   (lock
    :initform      (bordeaux-threads:make-lock "AUI session")
    :reader        session--lock
    :documentation "The lock that protects the request queue, the identifier, the subscription and the closed flag.")
   (condition
    :initform      (bordeaux-threads:make-condition-variable :name "AUI session")
    :reader        session--condition
    :documentation "The condition variable used to wake the ordered worker.")
   (requests
    :initform      nil
    :accessor      session--requests
    :type          list
    :documentation "A list of the requests that wait for the worker, oldest first.")
   (worker
    :initform      nil
    :accessor      session--worker
    :documentation "The thread that opens the channel and then runs the ordered requests.")
   (closed-p
    :initform      nil
    :accessor      session--closed-p
    :type          boolean
    :documentation "True if the session was closed or if the channel was lost.
It is read and written under the lock.")
   (transcript-lock
    :initform      (bordeaux-threads:make-lock "AUI native transcript")
    :reader        session--transcript-lock
    :documentation "The lock used to apply history pages and subscription updates one at a time.")
   (records
    :initform      nil
    :accessor      session--records
    :type          list
    :documentation "The immutable wire records delivered to the interface.")
   (cut
    :initform      nil
    :accessor      session--cut
    :documentation "The last applied native epoch and event cursor.")
   (identity
    :initform      nil
    :accessor      session--identity
    :documentation "The server, channel and incarnation of the retained cut.")
   (history-cursor
    :initform      nil
    :accessor      session--history-cursor
    :documentation "The exclusive cursor for the next earlier page, or NIL if there is none.")
   (history-reset
    :initform      0
    :accessor      session--history-reset
    :type          integer
    :documentation "The number of times the transcript was replaced by a snapshot.")
   (refreshing-p
    :initform      nil
    :accessor      session--refreshing-p
    :type          boolean
    :documentation "True while withdrawing a transcript route that missed a range."))
  (:documentation "The attachment of this client to one channel."))

(-> session-identifier (session) (or null string))
(defun session-identifier (session)
  "Return the identifier of the channel of SESSION, or NIL before the server sent it."
  (bordeaux-threads:with-lock-held ((session--lock session))
    (session--identifier session)))

(-> session-closed-p (session) boolean)
(defun session-closed-p (session)
  "Return T if SESSION was closed or if the channel was lost."
  (bordeaux-threads:with-lock-held ((session--lock session))
    (session--closed-p session)))

(-> session--mark-closed (session) boolean)
(defun session--mark-closed (session)
  "Close SESSION to further work and wake the worker. Return T if SESSION was open before this call."
  (bordeaux-threads:with-lock-held ((session--lock session))
    (unless (session--closed-p session)
      (setf (session--closed-p session) t
            (session--requests session) nil)
      (bordeaux-threads:condition-notify (session--condition session))
      t)))

(-> session--post (session symbol &rest t) ui-event)
(defun session--post (session class &rest initargs)
  "Post an event of CLASS for the channel of SESSION to the interface queue."
  (ui-queue-push (session-queue session)
                 (apply #'make-instance class
                        :channel    (session-identifier session)
                        :generation (session-generation session)
                        initargs)))

(-> session--complete-interaction (session-subscription list) list)
(defun session--complete-interaction (subscription descriptor)
  "Read complete approval text and fields. Discard a superseded revision."
  (if (and (eq (getf descriptor :kind) ':approval) (getf descriptor :detail-available-p))
      (handler-case
          (let ((copy    (copy-list descriptor))
                (content (copy-list (getf descriptor :content))))
            (when (stringp (getf content :entry))
              (setf (getf content :entry)
                    (autolith-protocol:channel-subscription-interaction-detail subscription descriptor :entry-only-p t)))
            (when (getf content :fields-cut-p)
              (setf (getf content :fields)
                    (loop for index below (getf content :field-count)
                          collect (autolith-protocol:channel-subscription-interaction-detail
                                   subscription descriptor :field-index index))
                    (getf content :fields-cut-p) nil))
            (setf (getf copy :content) content)
            copy)
        (autolith-protocol:world-mux-request-error (condition)
          (unless (eq (autolith-protocol:world-mux-request-error-code condition) ':conflict)
            (error condition))))
      descriptor))

(defmethod autolith::channel-subscription-present-event ((subscription session-subscription) event)
  "Apply native transcript deltas before forwarding events to the interface."
  (let* ((session (session-subscription-session subscription))
         (fields  (rest event)))
    (bordeaux-threads:with-lock-held ((session--transcript-lock session))
      (case (getf fields :topic)
        (:transcript
         (unless (session--refreshing-p session)
           (handler-case
               (progn
                 (setf (session--records session)
                       (native-transcript-update (session--records session) (getf fields :data)))
                 (session--post-transcript session))
             (native-transcript-gap ()
               (setf (session--refreshing-p session) t)
               (session--enqueue session
                                 (lambda () (session--refresh-transcript session subscription)))))))
        ((:interaction-opened :interaction-updated)
         (let ((descriptor (session--complete-interaction subscription (getf fields :data))))
           (when descriptor
             (let ((copy (copy-list fields)))
               (setf (getf copy :data) descriptor)
               (session--post session 'channel-event :payload (cons ':event copy))))))
        (otherwise
         (session--post session 'channel-event :payload event)))
      (unless (session--refreshing-p session)
        (setf (session--cut session) (list (getf fields :epoch) (getf fields :cursor)))))))

(-> session--deletion-close-detail (session session-subscription t) (values (or null string) t))
(defun session--deletion-close-detail (session subscription reason)
  "Return the close detail and exact deletion request when correlation is valid."
  (let* ((kind              (if (consp reason) (getf reason :reason) reason))
         (wire-data         (and (consp reason) (getf reason :data)))
         (deletion          (bordeaux-threads:with-lock-held ((session--lock session))
                              (and (eq subscription (session--subscription session))
                                   (copy-list (session--deletion session)))))
         (wire-operation-id (and (consp wire-data)
                                 (getf wire-data :operation-id))))
    (if (and (eq kind ':deletion-pending)
             deletion
             (eq (getf deletion :availability) ':exact)
             (equal wire-operation-id (getf deletion :operation-id))
             (getf deletion :request))
        (values nil (getf deletion :request))
        (let ((message (and (consp wire-data) (getf wire-data :message))))
          (values (or message
                      (case kind
                        (:channel-exit
                         "the channel stopped")
                        (:slow-consumer
                         "the channel sent updates too quickly")
                        (otherwise
                         "the connection to the channel closed")))
                  nil)))))

(defmethod autolith::channel-subscription-forget ((subscription session-subscription) &key wire-p reason)
  "Report a lost attachment after the native route has closed."
  (declare (ignore wire-p))
  (let ((session (session-subscription-session subscription)))
    (when (session--mark-closed session)
      (multiple-value-bind (detail deletion-request)
          (session--deletion-close-detail session subscription reason)
        (session--post session 'attachment-event
                       :state            ':closed
                       :detail           detail
                       :deletion-request deletion-request))))
  nil)

(defmethod autolith::channel-subscription-prepare-attachment
    ((subscription session-subscription) cut &key replay-p)
  "Apply the snapshot before later events, or publish the retained records before replay."
  (declare (ignore replay-p))
  (let ((session  (session-subscription-session subscription))
        (snapshot (getf cut :snapshot)))
    (bordeaux-threads:with-lock-held ((session--transcript-lock session))
      (setf (session--cut session) (list (getf cut :epoch) (getf cut :cursor)))
      (when snapshot
        (incf (session--history-reset session))
        (let ((history (getf snapshot :history)))
          (setf (session--records session) (native-transcript--merge
                                            (native-transcript--merge nil (getf history :records))
                                            (getf snapshot :streams))
                (session--history-cursor session) (and (getf history :more-p) (getf history :next-cursor))
                (session--refreshing-p session) nil)))
      (session--post-transcript session))
    (when snapshot
      (session--post session 'channel-event :payload (list ':event :topic ':state :data (getf snapshot :state)))))
  nil)

(defmethod autolith::channel-subscription-attachment-ready
    ((subscription session-subscription) cut connection-id)
  "Apply the current state and interactions at the ready cut."
  (declare (ignore connection-id))
  (let* ((session   (session-subscription-session subscription))
         (resumed-p (eq (getf cut :status) ':resumed))
         (current   (if resumed-p cut (getf (getf cut :snapshot) :state))))
    ;; The in-memory tail can be empty when a saved channel has just opened.
    (let ((history (getf (getf cut :snapshot) :history)))
      (when (and (getf history :more-p) (< (length (getf history :records)) 16))
        (session-load-earlier session)))
    (when (and resumed-p (get-properties cut '(:state)))
      (session--post session 'channel-event :payload (list ':event :topic ':state :data (getf cut :state))))
    (session--post session 'channel-event
                   :payload (list ':event :topic ':interactions
                                  :data          (loop for descriptor in (getf current :interactions)
                                                       for full = (session--complete-interaction subscription descriptor)
                                                       when full collect full))))
  nil)


;;;; -- Opening and History --

(-> session--post-transcript (session) null)
(defun session--post-transcript (session)
  "Post the immutable native records and paging flag. Hold the transcript lock."
  (session--post session 'channel-event
                 :payload (list ':native-transcript :records (session--records session)
                                                    :more-p  (not (null (session--history-cursor session)))))
  nil)

(-> session--refresh-transcript (session session-subscription) null)
(defun session--refresh-transcript (session subscription)
  "Request a fresh cut if a transcript update cannot be applied."
  (handler-case (autolith::channel-subscription-refresh subscription)
    (error (condition)
      (when (session--mark-closed session)
        (session--post session 'attachment-event :state ':closed :detail (condition-report condition)))))
  nil)

(-> session--deliver-history (session) null)
(defun session--deliver-history (session)
  "Read and publish the next older page on the same connection."
  (multiple-value-bind (before reset)
      (bordeaux-threads:with-lock-held ((session--transcript-lock session))
        (values (session--history-cursor session) (session--history-reset session)))
    (when before
      (let ((page (world-request (session-world session) ':history :channel-id (session-identifier session)
                                                                  :before before :limit 128)))
        (bordeaux-threads:with-lock-held ((session--transcript-lock session))
          (when (and (= reset (session--history-reset session))
                     (equal before (session--history-cursor session)))
            (setf (session--records session) (native-transcript--merge
                                              (session--records session) (getf page :records))
                  (session--history-cursor session) (and (getf page :more-p) (getf page :next-cursor)))
            (session--post-transcript session))))))
  nil)

(-> session--release (session-subscription) null)
(defun session--release (subscription)
  "Unsubscribe without shutting down the shared connection."
  (handler-case (autolith::channel-subscription-close subscription)
    (autolith::world-mux-interrupted () nil))
  nil)

(-> session--attach (session string string &key (:connection autolith::world-mux-connection) (:resume (or null session))) null)
(defun session--attach (session identifier incarnation &key connection resume)
  "Attach to IDENTIFIER. Reuse the cut from RESUME if the server and incarnation match."
  (let ((subscription (make-instance 'session-subscription
                                     :session session :identifier identifier :connection connection
                                     :fields   (list :incarnation incarnation :approves-p t)
                                       :topics '(:state :transcript :activities :work-finished
                                                 :interaction-opened :interaction-updated :interaction-settled)))
        (attached-p   nil))
    (bordeaux-threads:with-lock-held ((session--lock session))
      (setf (session--identifier session) identifier
            (session--subscription session) subscription))
    (unwind-protect
         (unless (session-closed-p session)
            (setf (session--identity session)
                  (list (getf (autolith::world-mux-connection-hello connection) :server-id) identifier incarnation))
            (when resume
              (bordeaux-threads:with-lock-held ((session--transcript-lock resume))
                (when (and (equal (session--identity resume) (session--identity session))
                           (not (session--refreshing-p resume)))
                  (setf (session--cut session)            (session--cut resume)
                        (session--records session)        (session--records resume)
                        (session--history-cursor session) (session--history-cursor resume)))))
            (destructuring-bind (&optional epoch cursor) (session--cut session)
              (autolith::channel-subscription-attach subscription :epoch epoch :cursor cursor))
           (setf attached-p (not (session-closed-p session)))
           (when attached-p
             (session--post session 'attachment-event :state ':attached)))
      (unless attached-p
        (session--release subscription))))
  nil)

(-> session--open (session &key (:channel (or null string)) (:directory (or null string))
                                 (:new-p boolean) (:launch list) (:resume (or null session))) null)
(defun session--open (session &key channel directory new-p launch resume)
  "Open a channel over the shared connection and subscribe to it."
  (let ((world (session-world session)))
    (handler-case
        (progn
          (unless (world-served-p world)
            (session--post session 'attachment-event :state ':opening :detail (list 0 "connecting to the world")))
          (let ((connection (world-connect world)))
            (when (and channel new-p)
              (handler-case (world-request world ':resolve :designator channel)
                (autolith::world-mux-request-error (condition)
                  (if (eq (autolith::world-mux-request-error-code condition) ':not-found)
                      (setf channel nil)
                      (error condition)))))
            (flet ((open-channel ()
                     (multiple-value-bind (identifier started-p incarnation)
                         (autolith::world-client-open connection
                                                      :channel channel :directory directory
                                                      :latest-p        (not (or channel new-p))
                                                      :new-p           (and new-p (not channel))
                                                      :permission-mode (world-permission-mode world)
                                                      :launch launch :switch-p t
                                                      :progress-function
                                                      (lambda (step description)
                                                        (session--post session 'attachment-event
                                                                       :state ':opening :detail (list step description))))
                       (declare (ignore started-p))
                       (list :channel-id identifier :incarnation incarnation))))
              (let ((result (world--call world connection #'open-channel)))
                (session--attach session (getf result :channel-id) (getf result :incarnation)
                                 :connection (world--connection world) :resume resume)))))
      (error (condition)
        (session--mark-closed session)
        (session--post session 'attachment-event :state ':failed :detail (condition-report condition)))))
  nil)

(-> session--work (session) null)
(defun session--work (session)
  "Run the ordered requests of SESSION until SESSION is closed."
  (loop
    (let ((request (bordeaux-threads:with-lock-held ((session--lock session))
                     (loop while (and (null (session--requests session))
                                      (not (session--closed-p session)))
                           do (bordeaux-threads:condition-wait (session--condition session)
                                                               (session--lock session)))
                     (pop (session--requests session)))))
      (if request
          (funcall request)
          (return))))
  nil)

(-> session--enqueue (session function) null)
(defun session--enqueue (session function)
  "Add FUNCTION to the ordered requests of SESSION."
  (bordeaux-threads:with-lock-held ((session--lock session))
    (when (session--closed-p session)
      (error 'client-error :message "The channel is not attached."))
    (setf (session--requests session) (append (session--requests session) (list function)))
    (bordeaux-threads:condition-notify (session--condition session)))
  nil)

(-> session-open
    (world ui-queue &key (:generation integer) (:channel (or null string)) (:directory (or null string))
                         (:new-p boolean) (:resume (or null session)))
    (values session &rest t))
(defun session-open (world queue &key (generation 0) channel directory new-p resume)
  "Start opening CHANNEL and return the session immediately. With RESUME, try the old cut.

If CHANNEL is NIL, select the latest channel in DIRECTORY, or create one with NEW-P.
Post the transcript and state before reporting a successful attachment."
  (let ((session (make-instance 'session :world world :queue queue :generation generation :identifier channel))
        ;; The launch options from the command line only apply to the first channel
        ;; that is opened.
        (launch  (shiftf (world-launch world) nil)))
    (session--enqueue session
                      (lambda ()
                        (session--open session
                                       :channel   channel
                                       :directory directory
                                       :new-p     new-p
                                       :launch    launch
                                       :resume    resume)))
    (setf (session--worker session)
          (bordeaux-threads:make-thread (lambda () (session--work session)) :name "AUI session"))
    session))

(-> session-close (session) null)
(defun session-close (session)
  "Leave the channel and release the subscription without stopping the world connection."
  (session--mark-closed session)
  (let ((subscription (bordeaux-threads:with-lock-held ((session--lock session))
                        (session--subscription session))))
    (when subscription
      ;; The close waits for the reader thread. This can take long if the
      ;; server is slow, so the close runs on a separate thread.
      (bordeaux-threads:make-thread (lambda () (session--release subscription))
                                    :name "AUI session close")))
  nil)


;;;; -- Requests --

(-> session--call (session keyword list) list)
(defun session--call (session command arguments)
  "Send COMMAND with ARGUMENTS on the connection of SESSION. Return the fields of the reply.
Signal a CLIENT-ERROR if the channel is not attached."
  (let ((subscription (bordeaux-threads:with-lock-held ((session--lock session))
                        (and (not (session--closed-p session))
                             (session--subscription session)))))
    (unless subscription
      (error 'client-error :message "The channel is not attached."))
    (world--call (session-world session) (autolith::channel-subscription-connection subscription)
                 (lambda () (apply #'autolith::channel-subscription-call subscription command arguments)))))

(-> session--report (session t function) null)
(defun session--report (session request function)
  "Call FUNCTION and post a result event for REQUEST.
The event contains the values of FUNCTION or the report of the failure."
  (handler-case
      (multiple-value-bind (outcome value report) (funcall function)
        (session--post session 'result-event
                       :request request :outcome outcome :value value :report report))
    (error (condition)
      (session--post session 'result-event
                     :request request
                     :outcome (if (world--uncertain-p condition) ':unknown ':condition)
                     :report  (condition-report condition))))
  nil)

(-> session--spawn (session t function) null)
(defun session--spawn (session request function)
  "Run FUNCTION for REQUEST on a new thread and post the outcome.
Requests that wait do not delay other requests."
  (bordeaux-threads:make-thread (lambda () (session--report session request function))
                                :name "AUI request")
  nil)

(-> session--attachment-kind (string) keyword)
(defun session--attachment-kind (pathname)
  "Return :IMAGE for supported image extensions and :FILE for other attachments."
  (if (member (pathname-type pathname) '("png" "jpg" "jpeg" "gif" "webp") :test #'equalp)
      ':image
      ':file))

(-> session--upload-chunk (session list &key (:new-file-p boolean)) list)
(defun session--upload-chunk (session fields &key new-file-p)
  "Send an upload chunk. Explain unsupported general-file requests from older servers."
  (handler-case (session--call session ':upload fields)
    (autolith-protocol:world-mux-request-error (condition)
      (if (and new-file-p
               (eq (autolith-protocol:world-mux-request-error-code condition) ':invalid-arguments)
               (equal (autolith-protocol:world-protocol-error-message condition) "Invalid world request fields.")
               (null (autolith-protocol:world-mux-request-error-details condition)))
          (error 'client-error :message (format nil "General file attachments require a newer Autolith server. ~A" condition))
          (error condition)))))

(-> session--upload-file (session string) string)
(defun session--upload-file (session pathname)
  "Upload a local attachment in native chunks and return its resource identifier."
  (let ((file-p (eq (session--attachment-kind pathname) ':file)))
    (with-open-file (stream pathname :element-type '(unsigned-byte 8))
      (let ((size (file-length stream)))
        (unless (<= (if file-p 0 1) size (* 1024 1024 1024))
          (error 'client-error :message "The attachment exceeds 1 GiB or is an empty image."))
        (loop with identifier = nil
              for offset from 0 below (max 1 size) by (* 2 1024 1024)
              for count = (min (- size offset) (* 2 1024 1024))
              for bytes = (make-array count :element-type '(unsigned-byte 8))
              for more-p = (< (+ offset count) size)
              do (unless (= count (read-sequence bytes stream))
                   (error 'client-error :message "The attachment changed while it was being read."))
                 (let ((result (session--upload-chunk
                                session
                                (append (list :content (cl-base64:usb8-array-to-base64-string bytes))
                                        (when more-p (list :more-p t))
                                        (if identifier
                                            (list :resource-id identifier :offset offset)
                                            (append (list :name (file-namestring pathname))
                                                    (when file-p (list :kind ':file)))))
                                :new-file-p (and file-p (null identifier)))))
                   (setf identifier (getf result :resource-id)))
              finally (return identifier))))))

(-> session--live-subscription (session) (or null session-subscription))
(defun session--live-subscription (session)
  "Return the subscription if SESSION accepts requests. Hold the session lock."
  (and (not (session--closed-p session)) (session--subscription session)))

(-> session-deletion-route (session) (or null autolith-protocol:world-mux-route))
(defun session-deletion-route (session)
  "Return the exact route of SESSION, or NIL if it has no live attachment."
    (bordeaux-threads:with-lock-held ((session--lock session))
      (let ((subscription (session--live-subscription session)))
        (when subscription
          (bordeaux-threads:with-lock-held ((autolith-protocol:channel-subscription-lock subscription))
            (unless (or (autolith-protocol:channel-subscription-closed-p subscription)
                        (autolith-protocol:channel-subscription-closing-p subscription))
              (autolith-protocol:channel-subscription-route subscription)))))))

(-> session--begin-deletion-call
    (session autolith-protocol:world-mux-route keyword &key (:fields list) (:request t))
    autolith-protocol:world-mux-ticket)
(defun session--begin-deletion-call (session route method &key fields request)
  "Queue METHOD on ROUTE only while SESSION owns that attachment."
  (bordeaux-threads:with-lock-held ((session--lock session))
    (let ((subscription (session--live-subscription session)))
      (when subscription
        (bordeaux-threads:with-lock-held ((autolith-protocol:channel-subscription-lock subscription))
          (when (and (eq route (autolith-protocol:channel-subscription-route subscription))
                     (not (autolith-protocol:channel-subscription-closed-p subscription))
                     (not (autolith-protocol:channel-subscription-closing-p subscription)))
            (let ((ticket (autolith-protocol:world-mux-begin-call
                           (autolith-protocol:world-mux-route-connection route) method
                           :route route :channel-id (autolith-protocol:world-mux-route-channel-id route)
                           :fields fields)))
              (when (eq method ':delete-channel)
                (setf (session--deletion session)
                      (list :availability ':exact
                            :request      request
                            :route        route
                            :operation-id (autolith-protocol:world-mux-ticket-operation-id ticket))))
              (return-from session--begin-deletion-call ticket))))))
    (error 'client-error :message "The channel attachment changed.")))

(-> session-resolve-deletion (session autolith-protocol:world-mux-route (or null string) &key (:request t)) null)
(defun session-resolve-deletion (session route target &key request)
  "Report the exact server deletion scope of TARGET on ROUTE."
  (session--spawn
   session request
   (lambda ()
     (let ((ticket (session--begin-deletion-call session route ':resolve-channel-deletion
                                                :fields (when target (list :target target)))))
       (values ':ok (autolith-protocol:world-mux-await-call
                     (autolith-protocol:world-mux-route-connection route) ticket)))))
  nil)

(-> session-delete (session autolith-protocol:world-mux-route list &key (:request t)) null)
(defun session-delete (session route scope &key request)
  "Submit SCOPE once on ROUTE and report only a matching native receipt."
  (session--spawn
   session request
   (lambda ()
     (let* ((connection (autolith-protocol:world-mux-route-connection route))
            (source     (getf scope :source))
            (target     (getf scope :target))
            (ticket     (session--begin-deletion-call
                         session route ':delete-channel
                         :fields  (list :source source :target target :channels (getf scope :channels))
                         :request request))
            (operation  (autolith-protocol:world-mux-ticket-operation-id ticket)))
       (handler-case
           (let* ((result      (world--call (session-world session) connection
                                           (lambda () (autolith-protocol:world-mux-await-call connection ticket))))
                  (destination (getf result :destination)))
             (if (and (eq (getf result :status) ':deleted)
                      (equal (getf result :source) source)
                      (equal (getf result :target) target)
                      (equal (getf result :operation-id) operation)
                      (if (member source (getf scope :channels) :test #'equal)
                          (and (autolith::identifier-p destination)
                               (not (member destination (getf scope :channels) :test #'equal)))
                          (not (get-properties result '(:destination)))))
                 (values ':ok result)
                 (values ':unknown nil "The server did not return a matching deletion receipt.")))
         (autolith-protocol:world-mux-request-error (condition)
           (let ((details (autolith-protocol:world-mux-request-error-details condition)))
             (values ':condition
                     (and (equal (getf details :operation-id) operation)
                          (equal (getf details :source) source)
                          (getf details :source-available-p)
                          source)
                     (condition-report condition))))))))
  nil)

(-> session--invoke (session list) list)
(defun session--invoke (session fields)
  "Invoke the command in FIELDS and return its matching completion. Signal failed commands."
  (let ((completed (autolith::channel-subscription-await-operation (session--subscription session)
                                                                  ':invoke :fields fields)))
    (unless (eq (getf completed :outcome) ':done)
      (error 'client-error :message (or (getf completed :message) "The command did not finish.")))
    completed))

(-> session--input-kind (string list) keyword)
(defun session--input-kind (text command-names)
  "Classify TEXT with the shared invocation reader and the current command names."
  (cond
    ((autolith::input-async-lisp-p text)
     ':lisp)
    ((autolith::input-lisp-p text)
     (let ((form (autolith::application-client--read-invocation text)))
       (if (and form (member (string-downcase (first form)) command-names :test #'string=))
           ':command
           ':lisp)))
    (t
     ':message)))

(-> session-submit (session string &key (:attachments list) (:steer-p boolean) (:source (or null keyword)) (:request t)) null)
(defun session-submit (session text &key attachments steer-p source (request ':submit))
  "Submit TEXT and local ATTACHMENTS in order. SOURCE is :QUEUE for explicit queued input."
  (session--enqueue
   session
   (lambda ()
     (session--report
      session request
      (lambda ()
         (let* ((subscription  (session--subscription session))
                (connection-id (autolith::channel-subscription-connection-id subscription))
                (lisp-p        (or (autolith::input-lisp-p text) (autolith::input-async-lisp-p text)))
                (kind          (session--input-kind text (when lisp-p
                                                          (getf (session--call session ':operations nil) :command-names)))))
           (when (and attachments (not (eq kind ':message)))
             (error 'client-error :message "Lisp input cannot include attachments."))
           (values ':ok
                   (case kind
                     (:command
                       (session--invoke session (list :input text)))
                     (:lisp
                      (session--call session ':evaluate (list :source text)))
                     (otherwise
                       (let ((uploads (mapcar (lambda (path) (session--upload-file session path)) attachments)))
                        (world--call (session-world session) (autolith::channel-subscription-connection subscription)
                                     (lambda ()
                                       (autolith::channel-subscription-submit subscription text
                                                                               :steer-p steer-p :source source
                                                                               :uploads uploads :connection-id connection-id))))))))))))
  nil)

(-> session-cancel (session (or null string)) null)
(defun session-cancel (session turn-token)
  "Interrupt the exact turn named by the last state displayed in the window."
  (when turn-token
    (session--spawn session ':cancel
                    (lambda ()
                      (values ':ok (session--call session ':interrupt-turn (list :turn-token turn-token))))))
  nil)

(-> session-answer (session list keyword &key (:value t)) null)
(defun session-answer (session interaction action &key (value ':null))
  "Send ACTION and its native VALUE for the displayed revision of INTERACTION."
  (session--spawn session ':answer
                  (lambda ()
                    (values ':ok (session--call session ':answer-interaction
                                                (list :interaction-id (getf interaction :id)
                                                      :revision       (getf interaction :revision)
                                                      :action         action
                                                      :value          value)))))
  nil)

(-> session--set-setting (session string t) list)
(defun session--set-setting (session name value)
  "Set NAME with the revision from the current native settings catalogue."
  (let ((setting (find name (getf (session--call session ':settings nil) :items)
                       :test #'equal :key (lambda (row) (getf row :name)))))
    (unless setting
      (error 'client-error :message (format nil "The native service does not offer the setting ~A." name)))
    (session--call session ':set-setting (list :name name :value (if (eq value ':false) nil value)
                                              :revision (getf setting :revision)))))

(-> session--portable-key (keyword) string)
(defun session--portable-key (key)
  "Name a native field for the existing AUI presentation records."
  (let* ((parts (uiop:split-string (string-downcase key) :separator '(#\-)))
         (words (if (equal (first (last parts)) "p") (butlast parts) parts)))
    (apply #'concatenate 'string (first words) (mapcar #'string-capitalize (rest words)))))

(-> session--portable-value (t) t)
(defun session--portable-value (value)
  "Convert a native result to the object and array forms used by the views."
  (cond
    ((stringp value)
     value)
    ((hash-table-p value)
     (cons ':object (loop for key being the hash-keys of value using (hash-value item)
                          collect key collect (session--portable-value (or item ':null)))))
    ((vectorp value)
     (cons ':array (loop for item across value collect (session--portable-value (or item ':null)))))
    ((autolith::json-false-p value)
     ':false)
    ((member value '(:false :null))
     value)
    ((and (consp value) (evenp (length value))
          (loop for (key) on value by (lambda (tail) (rest (rest tail))) always (keywordp key)))
     (cons ':object (loop for (key item) on value by (lambda (tail) (rest (rest tail)))
                         append (list (session--portable-key key) (session--portable-value item)))))
    ((consp value)
     (cons ':array (mapcar #'session--portable-value value)))
    ((keywordp value)
     (string-downcase value))
    (t
     value)))

(-> session-native-command (string) (or null keyword))
(defun session-native-command (method)
  "Return the native method for the request name used by a view."
  (second (assoc method '(("_autolith/state" :state) ("_autolith/operations" :operations)
                          ("_autolith/settings" :settings) ("_autolith/models" :models)
                          ("_autolith/jobs" :jobs) ("_autolith/invoke" :invoke)
                          ("_autolith/set-setting" :set-setting) ("_autolith/job-cancel" :job-cancel))
                 :test #'equal)))

(-> session--operation-result (session string list) t)
(defun session--operation-result (session method params)
  "Return the native result for one view request."
  (let ((command (session-native-command method)))
    (case command
      ((:state :operations :models :settings :jobs)
       (session--call session command nil))
      (:job-cancel
       (session--call session command (list :job-id (portable-get params "jobId"))))
      (:set-setting
       (session--set-setting session (portable-get params "name") (portable-get params "value")))
      (:invoke
       (getf (session--invoke session (list :operation (portable-get params "operation")
                                          :arguments   (portable-get params "arguments")))
             :result))
      (otherwise
       (error 'client-error :message (format nil "The native service does not support ~A." method))))))

(-> session-operation (session string &key (:params list) (:request t)) null)
(defun session-operation (session method &key (params (portable-object)) (request method))
  "Run METHOD using the shared native connection and post its result to the interface."
  (session--spawn session request
                  (lambda ()
                    (values ':ok (session--portable-value (session--operation-result session method params)))))
  nil)

(-> session-load-earlier (session) null)
(defun session-load-earlier (session)
  "Deliver the page of history before the earliest delivered page.

If the page cannot be read, deliver an empty page and mark more pages as
available. The person can then ask for the page again."
  (session--enqueue session
                    (lambda ()
                      (handler-case (session--deliver-history session)
                        (error ()
                          (session--post session 'history-event :records nil :more-p t)))))
  nil)
