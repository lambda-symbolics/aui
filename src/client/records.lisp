(in-package #:aui)

(defclass projector ()
  ((transcript
    :initarg       :transcript
    :reader        projector-transcript
    :type          transcript
    :documentation "The transcript to which the entries are written.")
   (image-root
    :initarg       :image-root
    :initform      nil
    :accessor      projector-image-root
    :type          (or null pathname)
    :documentation "The directory that contains the image artifacts of the conversation, or NIL.")
   (unsettled
    :initform      nil
    :accessor      projector--unsettled
    :type          list
    :documentation "The tool results of the last history page for which the calls are on another page.")
   (channel
    :initform      nil
    :accessor      projector-channel
    :type          (or null string)
    :documentation "The identifier of the channel of the records, or NIL before it is known."))
  (:documentation "The state used to convert the stored records of one channel into transcript entries."))

(-> make-projector (transcript &key (:image-root (or null pathname))) (values projector &rest t))
(defun make-projector (transcript &key image-root)
  "Return a projector that writes to TRANSCRIPT. Image artifacts are looked up below IMAGE-ROOT."
  (make-instance 'projector :transcript transcript :image-root image-root))

;;;; -- JSON --

(-> json->data (t) t)
(defun json->data (value)
  "Return the decoded JSON VALUE as plain Lisp data.

Return an association list for an object and a list for an array.
Represent false as :FALSE and null as :NULL."
  (cond
    ((autolith::json-object-p value)
     (loop for key being the hash-keys of value using (hash-value member)
           collect (cons key (json->data member))))
    ((null value)
     ':null)
    ((autolith::json-false-p value)
     ':false)
    ((stringp value)
     value)
    ((vectorp value)
     (map 'list #'json->data value))
    (t
     value)))

(-> record--tool-entry (string t &key (:time (or null integer)) (:call-identifier (or null string)) (:status tool-status)) tool-entry)
(defun record--tool-entry (name source &key time call-identifier (status ':pending))
  "Decode the arguments SOURCE and return the tool call entry for NAME."
  (multiple-value-bind (arguments procedure-name)
      (handler-case
          (let ((decoded (if (stringp source)
                             (if (plusp (length source))
                                 (autolith::json-decode source)
                                 (autolith::json-object))
                             source)))
            (if (autolith::json-object-p decoded)
                (let ((id (and (equal name "procedure.run") (autolith::json-get decoded "id"))))
                  (multiple-value-bind (parameters present-p) (gethash "arguments" decoded)
                    (if (and id (autolith::rule-name-p id)
                             (= (hash-table-count decoded) (if present-p 2 1))
                             (or (not present-p) (autolith::json-object-p parameters)))
                        (values (when present-p (json->data parameters)) id)
                        (json->data decoded))))
                (list (cons "arguments" (princ-to-string source)))))
        (error () (list (cons "arguments" (princ-to-string source)))))
    (make-instance 'tool-entry :time time :call-identifier call-identifier :name name
                   :status status :arguments arguments :procedure-name procedure-name)))


;;;; -- Records --

(-> record-sequence (list) (or null integer))
(defun record-sequence (record)
  "Return the durable sequence number of RECORD, or NIL if RECORD has none."
  (let ((sequence (getf (rest record) :seq)))
    (and (integerp sequence) sequence)))

(-> record--time (list) (or null integer))
(defun record--time (record)
  "Return the universal time of RECORD, or NIL if RECORD has no time in that form."
  (let ((time (getf (rest record) :time)))
    (and (integerp time) time)))

(defparameter *compaction-label* "context compacted"
  "The label of the marker at the place where the context of the conversation was compacted.")

(defparameter *goal-statuses* '(:active :paused :complete :verified :blocked :exhausted :cancelled :failed)
  "A list of the statuses that the goal of a channel can have.")

(-> goal--create (t t &key (:kind t) (:created-at t)) list)
(defun goal--create (objective status &key kind created-at)
  "Return a goal as a property list of :OBJECTIVE, :STATUS, :KIND and :CREATED-AT.
Return NIL if OBJECTIVE and STATUS do not describe a goal.

STATUS is one of `*goal-statuses*', as a keyword or as a string. :KIND is
:MISSION if KIND is \"mission\" and :GOAL otherwise."
  (let ((status (and (or (stringp status) (symbolp status))
                     (find status *goal-statuses* :test #'string-equal))))
    (and status
         (stringp objective)
         (plusp (length objective))
         (list :objective  objective
               :status     status
               :kind       (if (and (or (stringp kind) (symbolp kind)) (string-equal kind "mission"))
                               ':mission
                               ':goal)
               :created-at (and (integerp created-at) created-at)))))

(-> record-goal (list) list)
(defun record-goal (record)
  "Return the goal stated in the durable goal RECORD.
Return NIL if RECORD is the record of a cleared goal."
  (let ((properties (rest record)))
    (goal--create (getf properties :objective) (getf properties :status)
                  :kind       (getf properties :kind)
                  :created-at (getf properties :created-at))))

(-> portable-goal (t) list)
(defun portable-goal (object)
  "Return the goal in the portable object OBJECT of the state of a channel.
Return NIL if OBJECT contains no goal."
  (goal--create (portable-get object "objective") (portable-get object "status")
                :kind       (portable-get object "kind")
                :created-at (portable-get object "createdAt")))

(-> records-newest-goal (list list) list)
(defun records-newest-goal (records known)
  "Return the goal record with the highest sequence number among RECORDS and KNOWN.
KNOWN is a goal record or NIL."
  (dolist (record records known)
    (when (and (eq (first record) ':goal)
               (or (null known)
                   (>= (or (record-sequence record) 0) (or (record-sequence known) 0))))
      (setf known record))))

(-> record--image-pathnames (projector list) list)
(defun record--image-pathnames (projector descriptors)
  "Return the namestrings of the image artifacts in DESCRIPTORS that exist below the image root of PROJECTOR."
  (let ((root (projector-image-root projector)))
    (when root
      (loop for descriptor in descriptors
            for artifact = (and (listp descriptor) (getf descriptor :artifact))
            for pathname = (and (stringp artifact) (merge-pathnames artifact root))
            when (and pathname (probe-file pathname))
              collect (namestring pathname)))))

(-> record--job-notice (list (or null integer)) notice-entry)
(defun record--job-notice (completion time)
  "Return the notice for the COMPLETION of a background job, recorded at TIME."
  (let ((outcome (getf completion :outcome))
        (summary (getf completion :summary))
        (shell   (getf (getf completion :transcript-shell) :details)))
    (make-instance 'notice-entry
                   :time          time
                   :tone          (if (eq outcome ':failure) ':failure ':quiet)
                   :text          (format nil "job ~A~@[ · ~A~]"
                                          (case outcome
                                            (:cancellation-pending
                                             "cancellation pending")
                                            (:success
                                             "completed")
                                            (:failure
                                             "failed")
                                            (:cancelled
                                             "cancelled")
                                            (otherwise
                                             "result received"))
                                          (getf completion :job-id))
                   :shell-details (and (listp shell) shell)
                   :detail        (and (not shell) (portable-string summary)))))

(-> record--request-entry (list (or null integer) (or null string)) entry)
(defun record--request-entry (request time channel)
  "Return the entry for the operation REQUEST that started a turn.
The entry is a message, a mention notice or a notice with the name of the operation.

Messages keep the channel from which the sender wrote, unless that channel is CHANNEL."
  (let ((message (getf request :message)))
    (cond
      ((and message (member (getf message :kind) '(:mention :subscription)))
       (make-instance 'notice-entry
                      :time    time
                      :channel (getf message :target)
                      :text    (format nil "@~A mentioned from ~A"
                                       (or (getf message :sender-name) "participant")
                                       (channel-display-name (getf message :target)))))
      (message
       (make-instance 'user-entry
                      :time   time
                      :text   (or (getf message :text) (getf request :summary) "")
                      :sender (or (getf message :sender-name) "participant")
                      :origin (let ((origin (or (getf message :source) (getf message :target))))
                                (and (stringp origin) (not (equal origin channel)) origin))))
      (t
       (make-instance 'notice-entry
                      :time   time
                      :text   (format nil "~A" (getf request :operation))
                      :detail (getf request :summary))))))

(-> record--continuation-text (string) string)
(defun record--continuation-text (content)
  "Return the notice text for the automatic continuation prompt CONTENT."
  (cond
    ((string= content autolith::*application-goal-continuation-prompt*)
     "goal continues")
    ((string= content autolith::*application-job-completion-continuation-prompt*)
     "continuing with job results")
    (t
     (format nil "mission wakeup: ~A" content))))

(-> record--message-entry (projector list) (or null entry))
(defun record--message-entry (projector record)
  "Return the entry for the user message RECORD. Return NIL if there is nothing to show."
  (let* ((properties (rest record))
         (content    (getf properties :content))
         (time       (record--time record)))
    (when (eq (getf properties :role) ':user)
      (cond
        ((getf properties :job-completion)
         (record--job-notice (getf properties :job-completion) time))
        ((getf properties :operation-request)
         (record--request-entry (getf properties :operation-request) time (projector-channel projector)))
        ((getf properties :automatic-p)
         (make-instance 'notice-entry
                        :time time
                        :text (record--continuation-text (if (stringp content) content ""))))
        (t
         (make-instance 'user-entry
                        :time   time
                        :text   (if (stringp content) content "")
                        :images (record--image-pathnames projector (getf properties :images))))))))

(-> record--item-entry (list) (or null entry))
(defun record--item-entry (record)
  "Return the entry for the provider item RECORD, or NIL.
The entry is an answer, reasoning or a tool call."
  (let ((wire-json (getf (rest record) :wire-json))
        (time      (record--time record)))
    (handler-case
        (let* ((item (and (stringp wire-json) (autolith::json-decode wire-json)))
               (type (and (autolith::json-object-p item) (autolith::json-get item "type"))))
          (cond
            ((and (equal type "message") (equal (autolith::json-get item "role") "assistant"))
             (let ((text (autolith::application--visible-assistant-text item)))
               (and text (make-instance 'assistant-entry :time time :text text))))
            ((equal type "reasoning")
             (let ((summary (autolith::response-item-reasoning-summary item)))
               (and summary (make-instance 'reasoning-entry :time time :text summary))))
            ((equal type "function_call")
             (record--tool-entry (or (autolith::function-call-canonical-name item) "tool")
                                 (autolith::json-get item "arguments")
                                 :time time :call-identifier (autolith::json-get item "call_id")))
            ((equal type "web_search_call")
             (make-instance 'tool-entry
                            :time      time
                            :name      "web.search"
                            :status    ':completed
                            :arguments (list (cons "query" (autolith::web-search-call-detail item)))))
            (t
             nil)))
      (error ()
        nil))))

(-> record--learn-namespace (entry) (or null string))
(defun record--learn-namespace (entry)
  "Return the namespace of a learn call or NIL for failed calls and missing names."
  (when (and (typep entry 'tool-entry)
             (equal (tool-entry-name entry) "learn")
             (not (eq (tool-entry-status entry) ':failed)))
    (let* ((value (rest (assoc "namespace" (tool-entry-arguments entry) :test #'equal)))
           (name  (and (stringp value) (autolith::sanitize-text value :single-line-p t))))
      (and (plusp (length name)) name))))

(-> record--join-schemas (list) list)
(defun record--join-schemas (entries)
  "Group consecutive learn calls in ENTRIES by namespace, in order of first use."
  (let ((rows nil))
    (dolist (entry entries (nreverse rows))
      (let ((name (record--learn-namespace entry))
            (last (first rows)))
        (cond
          ((null name)
           (push entry rows))
          ((typep last 'schemas-entry)
           (unless (member name (schemas-entry-names last) :test #'string=)
             (setf (schemas-entry-names last) (append (schemas-entry-names last) (list name)))))
          (t
           (push (make-instance 'schemas-entry :identifier (entry-identifier entry)
                                               :time       (entry-time entry)
                                               :names      (list name)) rows)))))))

(-> record--seconds (list) (or null real))
(defun record--seconds (properties)
  "Return the wall-clock seconds in the tool result PROPERTIES, or NIL."
  (let ((microseconds (getf properties :real-microseconds)))
    (and (realp microseconds) (/ microseconds 1000000))))

(-> tool-entry-settle (tool-entry &key (:success-p boolean) (:output t)
                                      (:details t) (:seconds (or null real))) null)
(defun tool-entry-settle (entry &key success-p output details seconds)
  "Set the status, output, structured details and duration of ENTRY."
  (setf (tool-entry-status entry)  (if success-p ':completed ':failed)
        (tool-entry-output entry)  (and output (princ-to-string output))
        (tool-entry-details entry) details
        (tool-entry-patch entry)   nil
        (tool-entry-seconds entry) seconds)
  nil)

(-> record--result (list) list)
(defun record--result (properties)
  "Return the outcome in tool result PROPERTIES as tool-entry-settle arguments."
  (list :success-p (and (member (getf properties :category (getf properties :status)) '(:ok :success :neutral)) t)
        :output    (getf properties :output)
        :details   (getf properties :details)
        :seconds   (record--seconds properties)))

(-> projector--settle-tool
    (projector (or null string) &rest t &key (:success-p boolean) (:output t)
                                      (:details t) (:seconds (or null real))) null)
(defun projector--settle-tool (projector call-identifier &rest result
                               &key success-p output details seconds)
  "Store RESULT of tool call CALL-IDENTIFIER in PROJECTOR's transcript."
  (declare (ignore success-p output details seconds))
  (let* ((transcript (projector-transcript projector))
         (entry      (and call-identifier (transcript-find-tool transcript call-identifier))))
    (when entry
      (apply #'tool-entry-settle entry result)
      (when (equal (tool-entry-name entry) "resource.edit")
        (let ((entries (transcript-entries transcript)))
          (edit-history--reconstruct entry entries (position entry entries :from-end t))))
      (transcript-touch transcript entry)))
  nil)

(-> record--side-status-text (list) string)
(defun record--side-status-text (record)
  "Return the text of the spans in the side status RECORD."
  (with-output-to-string (stream)
    (dolist (span (getf (rest record) :spans))
      (let ((text (if (consp span) (rest span) span)))
        (when (stringp text)
          (write-string text stream))))))

(-> record--cache-notice (string (or null integer)) (or null notice-entry))
(defun record--cache-notice (text time)
  "Return a cache notice for TEXT, or NIL if the wording is not recognized."
  (let ((prefix (find-if (lambda (prefix) (uiop:string-prefix-p prefix text))
                         '("cache miss " "cache stalled · "))))
    (when prefix
      (let ((clauses (loop with separator = " · "
                           for start = (length prefix) then (+ end (length separator))
                           for end = (search separator text :start2 start)
                           collect (subseq text start end)
                           while end)))
        (make-instance 'notice-entry
                       :time time
                       :tone ':warning
                       :text (if (string= prefix "cache miss ") "prompt cache miss" "prompt cache stalled")
                       :body (format nil "~{~A~^~%~}" clauses))))))

(-> record--side-status (list) (or null notice-entry))
(defun record--side-status (record)
  "Return the diagnostic described by the stored display spans of RECORD."
  (let* ((fields (rest record))
         (text   (string-trim '(#\Space #\Tab #\Newline) (record--side-status-text record)))
         (time   (record--time record))
         (style  (let ((span (first (getf fields :spans))))
                   (and (consp span) (first span))))
         (words  (if (and (> (length text) 2)
                          (char= (char text 1) #\Space)
                          (find (char text 0) "!·∙✓■"))
                     (subseq text 2)
                     text))
         (break  (position #\Newline words)))
    (when (plusp (length words))
      (or (and (equal (getf fields :source) "prompt-cache") (record--cache-notice words time))
          (make-instance 'notice-entry
                         :time time
                         :tone (case style
                                 (:failure
                                  ':failure)
                                 (:success
                                  ':success)
                                 (otherwise
                                  ':quiet))
                         :text (string-right-trim '(#\Space #\Tab) (subseq words 0 break))
                         :body (and break (string-trim '(#\Space #\Tab #\Newline) (subseq words (1+ break)))))))))

(-> record--yield-notice (t t t &key (:time (or null integer)) (:identifier (or null string))) (or null notice-entry))
(defun record--yield-notice (author agents jobs &key time identifier)
  "Return a notice for AUTHOR or NIL if neither AGENTS nor JOBS is a positive count."
  (let ((waiting (cond
                   ((typep agents '(integer 1))
                    (if (typep jobs '(integer 1))
                        (format nil "~D agent~:P and ~D job~:P" agents jobs)
                        (format nil "~D agent~:P" agents)))
                   ((typep jobs '(integer 1))
                    (format nil "~D job~:P" jobs)))))
    (when waiting
      (make-instance 'notice-entry :identifier identifier :time time
                     :text (format nil "~A is waiting for ~A" (or (portable-string author) "the agent") waiting)))))

(-> record->entry (projector list) (or null entry))
(defun record->entry (projector record)
  "Return the transcript entry for RECORD, or NIL if RECORD has no entry.

Tool results have no entry of their own. The result is stored in the entry
of the call in the transcript of PROJECTOR."
  (case (first record)
    (:message
     (record--message-entry projector record))
    (:provider-item
     (record--item-entry record))
    (:tool-result
     (apply #'projector--settle-tool projector (getf (rest record) :call-id) (record--result (rest record)))
     nil)
    (:side-status
     (record--side-status record))
    (:assistant-yield
     (let ((fields (rest record)))
       (record--yield-notice (getf fields :author) (getf fields :agent-count) (getf fields :job-count)
                             :time (record--time record))))
    ((:summary :native-compaction)
     (make-instance 'marker-entry :time (record--time record) :label *compaction-label*))
    (:turn-aborted
     ;; A turn stopped by a person gets a quiet notice without the condition.
     (if (eq (getf (rest record) :reason) ':cancelled)
         (make-instance 'notice-entry
                        :time (record--time record)
                        :text "stopped")
         (make-instance 'notice-entry
                        :time   (record--time record)
                        :tone   ':failure
                        :text   "the turn stopped"
                        :detail (let ((message (getf (rest record) :message)))
                                  (and (stringp message) message)))))
    (otherwise
     nil)))

(-> records->entries (projector list) list)
(defun records->entries (projector records)
  "Return the entries of the history page RECORDS, oldest first.

Tool results are stored in the call entries of the same page. Results for
which the call is not on the page are kept in PROJECTOR. Results kept from
the previous call are stored in the call entries of this page."
  (let ((entries   nil)
        (calls     (make-hash-table :test #'equal))
        (unsettled nil))
    (flet ((settle (properties)
             (let ((entry (gethash (getf properties :call-id) calls)))
               (when entry
                 (apply #'tool-entry-settle entry (record--result properties))
                 t))))
      (dolist (record records)
        (if (eq (first record) ':tool-result)
            (unless (settle (rest record))
              (push (rest record) unsettled))
            (let ((entry (record->entry projector record)))
              (when entry
                (when (and (typep entry 'tool-entry) (tool-entry-call-identifier entry))
                  (setf (gethash (tool-entry-call-identifier entry) calls) entry))
                (push entry entries)))))
      (mapc #'settle (shiftf (projector--unsettled projector) unsettled)))
    (let* ((page        (record--join-schemas (nreverse entries)))
           (page-length (length page))
           (transcript  (projector-transcript projector))
           (later       (transcript-entries transcript))
           (window      (concatenate (quote vector) page (subseq later 0 (min 128 (length later))))))
      (loop for entry across window for index from 0
            when (edit-history--reconstruct entry window index)
              do (when (>= index page-length) (transcript-touch transcript entry)))
      page)))

(-> channel-display-name (t) string)
(defun channel-display-name (identifier)
  "Return the display form of the channel IDENTIFIER. The display form contains the visual hyphen."
  (if (stringp identifier)
      (autolith::conversation-identifier-display identifier)
      "?"))
