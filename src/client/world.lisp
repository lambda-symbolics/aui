(in-package #:aui)

;;;; -- World Client --

;;; Use one authenticated connection for the catalogue and all channel routes.

(define-condition client-error (error)
  ((message
    :initarg       :message
    :reader        client-error-message
    :type          string
    :documentation "A description of the failure that can be shown to a person."))
  (:report (lambda (condition stream)
             (write-string (client-error-message condition) stream)))
  (:documentation "A failure in the communication with Autolith. The interface reports these failures instead of crashing."))

(-> world--uncertain-p (condition) boolean)
(defun world--uncertain-p (condition)
  "Return true if the server may have applied a change before the connection broke."
  (and (typep condition 'autolith::world-mux-interrupted)
       (autolith::world-mux-interrupted-operation-id condition)
       (autolith::world-mux-interrupted-possibly-executed-p condition)
       t))

(-> condition-report (condition) string)
(defun condition-report (condition)
  "Return the report of CONDITION, cut to at most 2000 characters."
  (when (world--uncertain-p condition)
    (return-from condition-report
      (format nil "the outcome of ~A is unknown. Check the channel before trying again"
              (string-downcase (symbol-name (autolith::world-mux-interrupted-method condition))))))
  (let ((report (handler-case (princ-to-string condition)
                  (error ()
                    (format nil "~A" (type-of condition))))))
    (subseq report 0 (min 2000 (length report)))))

(defclass world ()
  ((configuration
    :initarg       :configuration
    :reader        world-configuration
    :documentation "The Autolith configuration used to find the world server and the data of the world.")
   (permission-mode
    :initarg       :permission-mode
    :initform      ':ask
    :reader        world-permission-mode
    :type          keyword
    :documentation "The permission mode requested for channels opened by this client.")
   (immutable-p
    :initarg       :immutable-p
    :initform      nil
    :reader        world-immutable-p
    :type          boolean
    :documentation "True if an immutable server was requested for this launch.")
   (launch
    :initarg       :launch
    :initform      nil
    :accessor      world-launch
    :type          list
    :documentation "The launch options given on the command line. They only apply to the first channel that is opened.")
   (connection
    :initform      nil
    :accessor      world--connection
    :documentation "The shared connection to the native channel service.")
   (resumption
    :initform      (autolith::make-world-mux-resumption)
    :accessor      world--resumption
    :documentation "The private handle for reclaiming the operation scope on reconnect.")
   (connection-lock
    :initform      (bordeaux-threads:make-lock "AUI world connection")
    :reader        world--connection-lock
    :documentation "The lock used to serialize endpoint acquisition.")
   (endpoint
    :initarg       :endpoint
    :initform      nil
    :accessor      world--endpoint
    :documentation "The private endpoint received at launch, consumed on the first connection.")
   (sidebar
    :initform      nil
    :accessor      world--sidebar
    :documentation "The Autolith sidebar model of the channels in the world, or NIL before it is started.")
   (entries
    :initform      nil
    :accessor      world--entries
    :type          list
    :documentation "The entries of the sidebar model and the rows made from them, as (ENTRIES . ROWS), or NIL.")
   (rows
    :initform      nil
    :accessor      world--rows
    :type          list
    :documentation "The last inputs gathered by the sidebar model and the channel rows made from them, as (GATHERED . ROWS), or NIL."))
  (:documentation "The state of this client for one Autolith world."))

(-> world-working-directory (world) string)
(defun world-working-directory (world)
  "Return the working directory of WORLD."
  (namestring (autolith::config :working-directory (world-configuration world))))

(-> world-autolith-version () string)
(defun world-autolith-version ()
  "Return the version of the Autolith used to build this client."
  autolith::*autolith-version*)

(-> world-protected-folders-supported-p () boolean)
(defun world-protected-folders-supported-p ()
  "Return T if this Autolith installation supports the folder policy."
  (and (find-symbol "*TOOL-PATH-BLACKLIST*" '#:autolith) t))

(-> world--user-init-path (world) pathname)
(defun world--user-init-path (world)
  "Return the path to the user initialization file, following any link."
  (let ((path (autolith::configuration-user-init-path (world-configuration world))))
    (or (when (probe-file path)
          (autolith::platform-truename autolith::*platform* path))
        path)))

(-> world--protected-folders-file (world) pathname)
(defun world--protected-folders-file (world)
  "Return the path to the folder list managed by AUI."
  (merge-pathnames "aui-protected-folders.sexp" (world--user-init-path world)))

(-> world-protected-folders (world) list)
(defun world-protected-folders (world)
  "Read the folder list managed by AUI without evaluating it."
  (with-open-file (stream (world--protected-folders-file world) :if-does-not-exist nil :external-format ':utf-8)
    (when stream
      (with-standard-io-syntax
        (let* ((*read-eval* nil)
               (folders     (read stream nil nil)))
          (unless (and (alexandria:proper-list-p folders) (every #'stringp folders))
            (error 'client-error :message "could not read the protected folders list"))
          folders)))))

(defparameter *world-protected-folders-hook*
  (format nil "~%;; AUI protected folders~%~A~%"
          "(cl:with-standard-io-syntax
  (cl:let ((cl:*read-eval* cl:nil))
    (cl:with-open-file (folders (cl:merge-pathnames \"aui-protected-folders.sexp\" cl:*load-truename*)
                              :if-does-not-exist cl:nil :external-format :utf-8)
      (cl:multiple-value-bind (policy present-p) (cl:find-symbol \"*TOOL-PATH-BLACKLIST*\" :autolith)
        (cl:when (cl:and folders present-p (cl:boundp policy))
          (cl:dolist (folder (cl:read folders cl:nil cl:nil))
            (cl:when (cl:stringp folder)
              (cl:pushnew folder (cl:symbol-value policy) :test #'cl:equal))))))))")
  "The trusted user init form that merges the AUI list with existing rules.")

(-> world-change-protected-folder (world string &key (:remove-p boolean)) null)
(defun world-change-protected-folder (world directory &key remove-p)
  "Add DIRECTORY to the managed policy, or remove it when REMOVE-P is true."
  (let* ((init (world--user-init-path world))
         (data (world--protected-folders-file world))
         (lock (merge-pathnames "aui-protected-folders.lock" data)))
    (ensure-directories-exist data)
    (autolith::call-with-file-lock
     lock
     (lambda ()
       (let* ((source  (if (probe-file init) (uiop:read-file-string init :external-format ':utf-8) ""))
              (folders (world-protected-folders world))
              (updated (if remove-p
                           (remove directory folders :test #'equal)
                           (adjoin directory folders :test #'equal))))
         (unless (or remove-p (search *world-protected-folders-hook* source))
           (autolith::snapshot-write-text init (concatenate 'string source *world-protected-folders-hook*) :mode #o600))
         (with-standard-io-syntax
           (autolith::snapshot-write-text data (format nil "~S~%" updated) :mode #o600))))))
  nil)


;;;; -- Channel Tree --

(-> world-start-watching (world) null)
(defun world-start-watching (world)
  "Start gathering native catalogue pages on a worker."
  (unless (world--sidebar world)
    (let ((sidebar (autolith::world-sidebar-create
                    (lambda (method fields)
                      (let ((connection (world--connection world)))
                        (unless connection
                          (error 'client-error :message "The world is not connected."))
                        (autolith::world-mux-call connection method :fields fields))))))
      (setf (world--sidebar world) sidebar)
      (autolith::world-sidebar-start sidebar)))
  nil)

(-> world-stop-watching (world) null)
(defun world-stop-watching (world)
  "End the native connection and stop gathering catalogue pages."
  (let ((connection (world--connection world))
        (sidebar    (world--sidebar world)))
    (when connection
      (autolith::world-mux-begin-close connection))
    (when sidebar
      (setf (world--sidebar world) nil)
      (autolith::world-sidebar-stop sidebar)))
  nil)

(-> world-refresh (world) boolean)
(defun world-refresh (world)
  "Take the channels gathered since the last call. Return T if the channel tree changed.
This function does not block."
  (let ((sidebar (world--sidebar world)))
    (and sidebar
         (autolith::screen-panel-refresh sidebar)
         t)))

(defgeneric world--entry-row (entry)
  (:documentation "Return the entry ENTRY of the Autolith sidebar model as a property list.

The :KIND of the list is :INBOX, :WORKSPACE or :CHANNEL."))

(-> world--fold-row (t) list)
(defun world--fold-row (node)
  "Return a property list that describes the folding of the tree node NODE and the channels hidden beneath it."
  (let ((open-p (autolith::sidebar-fold-open-p node)))
    (list :children-p      (autolith::sidebar-fold-children-p node)
          :open-p          open-p
          :hidden          (and (autolith::sidebar-fold-children-p node)
                                (not open-p)
                                (autolith::sidebar-fold-nested node))
          :hidden-unread   (autolith::sidebar-fold-hidden-unread node)
          :hidden-mentions (autolith::sidebar-fold-hidden-mentions node))))

(defmethod world--entry-row ((entry autolith::sidebar-home))
  "Return the home entry ENTRY as an inbox row."
  (list :kind      ':inbox
        :id        (autolith::sidebar-entry-identifier entry)
        :current-p (autolith::sidebar-entry-current-p entry)
        :unread    (autolith::sidebar-entry-unread entry)))

(defmethod world--entry-row ((entry autolith::sidebar-workspace))
  "Return the workspace entry ENTRY as a workspace row."
  (list* :kind   ':workspace
         :key    (autolith::sidebar-workspace-key entry)
         :name   (autolith::sidebar-entry-name entry)
         :path   (autolith::sidebar-workspace-path entry)
         :indent 2
         (world--fold-row entry)))

(defmethod world--entry-row ((entry autolith::sidebar-channel))
  "Return the channel entry ENTRY as a channel row.
The row contains the name and the state of the agent and the unread counts."
  (list* :kind                 ':channel
         :id                   (autolith::sidebar-entry-identifier entry)
         :parent               (autolith::sidebar-channel-parent entry)
         :name                 (autolith::sidebar-entry-name entry)
         :title                (autolith::sidebar-channel-title entry)
         :path                 (autolith::sidebar-channel-path entry)
         :depth                (autolith::sidebar-channel-depth entry)
         :indent               2
         :state                (autolith::sidebar-channel-state entry)
         :waiting-for-jobs-p   (autolith::sidebar-channel-waiting-for-jobs-p entry)
         :waiting-for-agents-p (autolith::sidebar-channel-waiting-for-agents-p entry)
         :attached-p           (autolith::sidebar-channel-attached-p entry)
         :current-p            (autolith::sidebar-entry-current-p entry)
         :unread               (autolith::sidebar-entry-unread entry)
         :mentions             (autolith::sidebar-channel-mentions entry)
         :pending              (autolith::sidebar-channel-pending entry)
         (world--fold-row entry)))

(-> world-entries (world) list)
(defun world-entries (world)
  "Return the channel tree of WORLD as a list of rows.

Rows are property lists. The :KIND of a row is :INBOX, :WORKSPACE or :CHANNEL.
The rows are made once for each tree built by the sidebar model."
  (let* ((sidebar (world--sidebar world))
         (entries (and sidebar (autolith::world-sidebar-result sidebar)))
         (known   (world--entries world)))
    (if (and known (eq (first known) entries))
        (rest known)
        (let ((rows (map 'list (lambda (item) (world--entry-row (autolith::sidebar-item-entry item))) entries)))
          (setf (world--entries world) (cons entries rows))
          rows))))

(-> world-channel-title (world (or null string)) (or null string))
(defun world-channel-title (world identifier)
  "Return the title of the channel IDENTIFIER in the channel tree of WORLD.
Return NIL if the channel has no title there."
  (and identifier
       (let ((entry (find identifier (world-entries world)
                          :key  (lambda (entry)
                                  (getf entry :id))
                          :test #'equal)))
         (and entry (portable-string (getf entry :title))))))

(-> world-channel-rows (world) list)
(defun world-channel-rows (world)
  "Return the rows of all channels of WORLD other than home, in the order of the tree.
Channels in folded nodes are included.

The rows have the form returned by `world-entries'. The :PARENT of a row is
the channel from which the channel was started. The rows are made once for
each gathering of the tree."
  (let* ((sidebar (world--sidebar world))
         (index   (and sidebar (autolith::world-sidebar-index sidebar)))
         (known   (world--rows world)))
    (if (and known (eq (first known) index))
        (rest known)
        (let ((rows (when index
                      (labels ((visit (node)
                                 (let ((entry (autolith::sidebar-item-entry
                                               (autolith::make-sidebar-item :node node :open-p t))))
                                   (append (when (typep entry 'autolith::sidebar-channel)
                                             (list (world--entry-row entry)))
                                           (mapcan #'visit (autolith::sidebar-node-children node))))))
                        (mapcan #'visit (autolith::sidebar-index-roots index))))))
          (setf (world--rows world) (cons index rows))
          rows))))

(-> channel-row-waiting-p (list) boolean)
(defun channel-row-waiting-p (row)
  "Return T if the agent in ROW is waiting for jobs or other agents."
  (or (getf row :waiting-for-jobs-p) (getf row :waiting-for-agents-p)))

(-> channel-row-working-p (list) boolean)
(defun channel-row-working-p (row)
  "Return T if the agent in ROW is working."
  (and (member (getf row :state) '(:active :working :cancelling)) (not (channel-row-waiting-p row))))

(-> channel-row--rank (list) integer)
(defun channel-row--rank (row)
  "Return the rank of ROW among sibling channels. Sort working agents first,
then waiting agents, then other idle agents and finally absent channels."
  (cond
    ((channel-row-working-p row)
     0)
    ((channel-row-waiting-p row)
     1)
    ((eq (getf row :state) ':absent)
     3)
    (t
     2)))

(-> channel-descendants ((or null string) list) list)
(defun channel-descendants (identifier rows)
  "Return the rows of ROWS that are beneath the channel IDENTIFIER in the tree.
Each channel comes before the channels started from it. Each returned row
has a :DEPTH, which is 0 for channels started from IDENTIFIER itself.

Rows are property lists that contain an :ID and a :PARENT. The children of
one channel are sorted by `channel-row--rank'. Children of the same rank are
in the order of ROWS. Each channel is listed once, so the result is finite
even if rows are parents of each other."
  (let ((seen (list identifier)))
    (labels ((beneath (parent depth)
               (let ((children (stable-sort
                                (loop for row in rows
                                      for child = (getf row :id)
                                      when (and (stringp child)
                                                (equal (getf row :parent) parent)
                                                (not (member child seen :test #'equal)))
                                        collect (progn
                                                  (push child seen)
                                                  row))
                                #'<
                                :key #'channel-row--rank)))
                 (loop for row in children
                       append (cons (list* :depth depth row) (beneath (getf row :id) (1+ depth)))))))
      (and identifier (beneath identifier 0)))))

(-> (setf world-current-channel) ((or null string) world) (or null string))
(defun (setf world-current-channel) (identifier world)
  "Mark the channel IDENTIFIER as the current channel in the channel tree of WORLD.
Return IDENTIFIER."
  (let ((sidebar (world--sidebar world)))
    (when sidebar
      (setf (autolith::world-sidebar-current sidebar) identifier)
      (let ((inputs (autolith::world-sidebar-inputs sidebar)))
        (when inputs
          (autolith::world-sidebar--take sidebar inputs)))))
  identifier)

(-> world-toggle-node (world string) null)
(defun world-toggle-node (world key)
  "Open the workspace or channel node KEY in the tree of WORLD if the node is closed.
Otherwise, close the node."
  (let* ((sidebar (world--sidebar world))
         (item    (and sidebar
                       (find key (autolith::world-sidebar-result sidebar)
                             :key  (lambda (item)
                                     (second (autolith::sidebar-node-key (autolith::sidebar-item-node item))))
                             :test #'equal))))
    (when item
      (autolith::world-sidebar--toggle sidebar (autolith::sidebar-item-entry item))))
  nil)


;;;; -- World Requests --

(-> world-served-p (world) boolean)
(defun world-served-p (world)
  "Return true while WORLD has an open native connection."
  (let ((connection (world--connection world)))
    (and connection (not (autolith-protocol:world-mux-connection-reason connection)))))

(-> world--resubscribe (world autolith::world-mux-connection) null)
(defun world--resubscribe (world connection)
  "Replace a lost sidebar subscription outside the mux callback."
  (bordeaux-threads:make-thread
   (lambda ()
     (bordeaux-threads:with-lock-held ((world--connection-lock world))
       (let ((sidebar (world--sidebar world)))
         (when (and sidebar (eq connection (world--connection world)) (world-served-p world))
           (handler-case (world--watch-connection world connection)
             (error () (autolith::world-sidebar-disconnected sidebar)))))))
   :name "AUI sidebar resubscription")
  nil)

(-> world--watch-connection (world autolith::world-mux-connection) null)
(defun world--watch-connection (world connection)
  "Subscribe to catalogue changes if the sidebar is in use."
  (let ((sidebar (world--sidebar world)))
    (when sidebar
      (autolith::world-mux-subscribe
       connection :topics           '(:world-changed)
                  :prepare-function (lambda (cut)
                                      (unless (eq (getf cut :status) ':resumed)
                                        (autolith::world-sidebar-invalidate sidebar nil)))
                  :event-function   (lambda (event)
                                      (autolith::world-sidebar-invalidate
                                       sidebar (getf (getf (rest event) :data) :domains)))
                  :close-function   (lambda (reason)
                                      (when (eq connection (world--connection world))
                                        (autolith::world-sidebar-disconnected sidebar)
                                        (when (eq reason ':resync-required)
                                          (world--resubscribe world connection)))))))
  nil)

(-> world--handshake (world list) autolith::world-mux-connection)
(defun world--handshake (world endpoint)
  "Reclaim the operation scope. Allow time for the server to release the old connection."
  (let ((previous (world--connection world)))
    (when previous
      (autolith::world-mux-await-closed previous)
      (unless (equal (getf endpoint :server-id)
                     (getf (autolith::world-mux-connection-hello previous) :server-id))
        (setf (world--resumption world) (autolith::make-world-mux-resumption)))))
  (loop for attempt from 0
        do (handler-case
               (return (autolith::world-mux-connect endpoint :capabilities '(:approvals)
                                                             :resumption   (world--resumption world)))
             (autolith::world-mux-request-error (condition)
               (unless (and (< attempt 20) (eq (autolith::world-mux-request-error-code condition) ':busy))
                 (error condition))
               (sleep 0.1)))))

(-> world-connect (world) autolith::world-mux-connection)
(defun world-connect (world)
  "Return the shared connection. Get a fresh endpoint if the connection closed."
  (bordeaux-threads:with-lock-held ((world--connection-lock world))
    (unless (world-served-p world)
      (let* ((configuration (world-configuration world))
             (endpoint      (or (shiftf (world--endpoint world) nil)
                              (endpoint-from-launcher configuration :immutable-p (world-immutable-p world))))
             (connection    (world--handshake world endpoint)))
        (unwind-protect
             (let ((hello (autolith::world-mux-connection-hello connection)))
               (unless (equal (getf endpoint :server-id) (getf hello :server-id))
                 (error 'client-error :message "The launcher and server identities differ."))
               (unless (member ':approvals (getf hello :capabilities))
                 (error 'client-error :message "The server did not grant access to approval requests."))
               (world--watch-connection world connection)
               (setf (world--connection world) connection)
               (when (world--sidebar world)
                 (autolith::world-sidebar-invalidate (world--sidebar world) nil)))
          (unless (eq (world--connection world) connection)
            (autolith::world-mux-begin-close connection)))))
    (world--connection world)))

(-> world-start-server (world) null)
(defun world-start-server (world)
  "Connect to the world. Start the server through the Autolith launcher if needed."
  (world-connect world)
  nil)

(-> world--receipt (world string string &key (:operation string)) list)
(defun world--receipt (world server-id scope &key operation)
  "Look up OPERATION if the current server and operation scope match the original connection."
  (let* ((connection (world-connect world))
         (current    (autolith::world-mux-connection-hello connection))
         (fields     (list :operation-id operation)))
    (when (and (equal scope (getf current :operation-scope))
               (equal server-id (getf current :server-id)))
      (loop repeat 20
            do (let ((receipt (autolith::world-mux-call connection ':operation-status :fields fields)))
                 (case (getf receipt :status)
                   (:pending
                    (sleep 0.1))
                   (:settled
                    (return (getf receipt :outcome)))
                   (otherwise
                    (return nil))))))))

(-> world--call (world autolith::world-mux-connection function) t)
(defun world--call (world connection function)
  "Call FUNCTION once. Recover a lost mutation reply from the server ledger if possible."
  (let* ((hello     (autolith::world-mux-connection-hello connection))
         (server-id (getf hello :server-id))
         (scope     (getf hello :operation-scope)))
    (handler-case (funcall function)
      (autolith::world-mux-interrupted (condition)
        (unless (and (world--uncertain-p condition)
                     (not (eq (autolith::world-mux-interrupted-method condition) ':stop)))
          (error condition))
        (let ((outcome (handler-case
                           (progn
                             (autolith::world-mux-await-closed connection)
                             (when (and server-id scope)
                               (world--receipt world server-id scope
                                               :operation (autolith::world-mux-interrupted-operation-id condition))))
                         (error () nil))))
          (case (first outcome)
            (:result
             (second outcome))
            (:error
             (let ((failure (second outcome)))
               (autolith::world-mux-reject (getf failure :code) (getf failure :message) (getf failure :details))))
            (otherwise
             (error condition))))))))

(-> world-request (world keyword &rest t) t)
(defun world-request (world operation &rest arguments)
  "Send OPERATION on the current connection without retrying a failed request."
  (let ((connection (world--connection world)))
    (unless connection
      (error 'client-error :message "The world is not connected."))
    (world--call world connection (lambda () (autolith::world-mux-call connection operation :fields arguments)))))

(-> world-stop-server (world) null)
(defun world-stop-server (world)
  "Stop the native world and verify the server acknowledgement before EOF."
  (unless (eq (getf (world-request world ':stop) :status) ':stopped)
    (error 'client-error :message "The server did not acknowledge shutdown."))
  nil)

(-> world-tell (world string string) list)
(defun world-tell (world channel text)
  "Send TEXT to CHANNEL as a message from the person, in the same way as (tell)."
  (world-request world ':tell :channel channel :text text))

(-> world-close-channel (world string) list)
(defun world-close-channel (world channel)
  "Ask the server to close CHANNEL. The history of the channel is kept."
  (world-request world ':close :channel-id channel))

(-> world-participant-channel (world string) (or null string))
(defun world-participant-channel (world identifier)
  "Look up the channel where the participant with IDENTIFIER now resides."
  (getf (world-request world ':resolve :participant-id identifier) :channel-id))

(-> world-participants (world) list)
(defun world-participants (world)
  "Read participant names from a consistent native catalogue on the shared connection."
  (loop repeat 2
        do (loop with revision = nil
                 with participants = nil
                 for offset = 0 then next
                 for page = (world-request world ':catalogue :revision revision :offset offset)
                 for next = (getf page :next-offset)
                 until (getf page :stale-p)
                 do (setf revision (getf page :revision))
                    (dolist (row (getf page :records))
                      (when (eq (getf row :kind) ':participant)
                        (push (list :name       (getf row :name)
                                    :kind       (getf row :participant-kind)
                                    :identifier (getf row :participant-id)
                                    :residence  (getf row :channel-id))
                              participants)))
                 unless next
                   do (return-from world-participants (nreverse participants))))
  (error 'client-error :message "The catalogue changed while reading participants."))


;;;; -- Signing In --

;;; AUI signs in to providers with the code of the Autolith auth command, in
;;; this process. For a key, the key is saved to the key store of Autolith.
;;; For a subscription, the browser is opened, and AUI waits for the login.

(-> world--provider (world string) t)
(defun world--provider (world name)
  "Return the Autolith provider that is registered for sign-in as NAME."
  (autolith::provider-authentication-provider (world-configuration world) name))

(-> world-sign-in-kind (world string) (or null keyword))
(defun world-sign-in-kind (world name)
  "Return the kind of sign-in for the provider NAME.
The kind is :KEY for an API key or :BROWSER for a login in the browser.
Return NIL if the provider is unknown."
  (handler-case
      (let ((manager (autolith::provider-credential-manager (world--provider world name))))
        (if (typep manager 'autolith::api-key-credential-manager)
            ':key
            ':browser))
    (error ()
      nil)))

(-> world-sign-in (world string &key (:key (or null string))) string)
(defun world-sign-in (world name &key key)
  "Sign in to the provider NAME. Return the message from Autolith about the sign-in.

If KEY is given, the key is checked and saved. Otherwise, the browser is
opened, and this function waits until the login is done. Signal a
CLIENT-ERROR with the reason from Autolith if the sign-in fails."
  (handler-case
      (let ((provider (world--provider world name))
            (output   (make-string-output-stream)))
        (autolith::configuration-ensure-directories (world-configuration world))
        (with-input-from-string (input (format nil "~A~%" (or key "")))
          (let ((*standard-input*  input)
                (*standard-output* output))
            (autolith::provider-authenticate-with-method provider nil
                                                         :stream         output
                                                         :open-browser-p (null key)))))
    (autolith::autolith-error (condition)
      (error 'client-error :message (autolith::autolith-error-message condition)))
    (error (condition)
      (error 'client-error :message (condition-report condition)))))

(-> world-providers () list)
(defun world-providers ()
  "Return the names of the providers that this client can sign in to."
  (handler-case (mapcar #'autolith::provider-registration-name (autolith::provider-registrations))
    (error ()
      nil)))
