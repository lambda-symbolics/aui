(in-package #:aui)

;;;; -- Native Transcript --

(define-condition native-transcript-gap (error)
  ()
  (:documentation "A transcript append did not match the record it was meant to extend."))

(-> native-transcript--order< (list list) boolean)
(defun native-transcript--order< (left right)
  "Return true if the wire order LEFT precedes RIGHT."
  (or (< (first left) (first right))
      (and (= (first left) (first right)) (< (second left) (second right)))))

(-> native-transcript--merge (list list &optional list) list)
(defun native-transcript--merge (previous records &optional removed)
  "Return a new list of records in wire order, after merging by opaque identifier."
  (let ((changed (make-hash-table :test #'equal)))
    (dolist (identifier removed)
      (setf (gethash identifier changed) t))
    (dolist (record records)
      (setf (gethash (getf record :id) changed) t))
    (merge 'list
           (remove-if (lambda (record) (gethash (getf record :id) changed)) (copy-list previous))
           (stable-sort (copy-list records) #'native-transcript--order<
                        :key (lambda (record) (getf record :order)))
           #'native-transcript--order< :key (lambda (record) (getf record :order)))))

(-> native-transcript--append (list list) list)
(defun native-transcript--append (records update)
  "Return a copy of RECORDS with the text range in UPDATE applied."
  (let* ((identifier (getf update :id))
         (record     (find identifier records :key (lambda (row) (getf row :id)) :test #'equal))
         (data       (copy-list (getf record :data)))
         (start      (getf data :start 0))
         (offset     (getf update :offset))
         (retain     (getf update :retain-from start)))
    (unless (and record (eql (getf data :end) offset))
      (error 'native-transcript-gap))
    (let* ((text (concatenate 'string (getf data :text) (getf update :text)))
           (end  (+ start (length text))))
      (unless (<= start retain end)
        (error 'native-transcript-gap))
      (setf (getf data :text) (subseq text (- retain start))
            (getf data :start) retain
            (getf data :end) end)
      (let ((replacement (copy-list record)))
        (setf (getf replacement :data) data)
        (substitute replacement record records :test #'eq)))))

(-> native-transcript-update (list list) list)
(defun native-transcript-update (records update)
  "Return the records after applying one native transcript event."
  (case (getf update :op)
    (:insert
     (native-transcript--merge records (getf update :records)))
    (:replace
     (native-transcript--merge records (getf update :records) (getf update :remove-ids)))
    (:append
     (native-transcript--append records update))
    (otherwise
     records)))

(-> native-transcript--identifier (t) string)
(defun native-transcript--identifier (identifier)
  "Encode an opaque record or call IDENTIFIER as a display key."
  (with-standard-io-syntax
    (prin1-to-string identifier)))

(-> native-transcript--text (list) string)
(defun native-transcript--text (record)
  "Return the text of RECORD. Mark partial records."
  (let* ((data (getf record :data))
         (text (if (eq (getf data :format) ':document)
                   (autolith::document-text data)
                   (or (getf data :text) ""))))
    (if (or (getf data :truncated-p) (plusp (getf data :start 0)))
        (concatenate 'string "[partial record]" (string #\Newline) text)
        text)))

(-> native-transcript--edit-diff (t) list)
(defun native-transcript--edit-diff (rows)
  "Return a copy of the styled file diff in ROWS, or NIL if any row is malformed."
  (flet ((part-p (part)
           (typep part '(cons (member :plain :dim :strong :add :remove :add-highlight :remove-highlight)
                              (cons string null)))))
    (when (and (alexandria:proper-list-p rows)
               (some #'consp rows)
               (every (lambda (row) (and (alexandria:proper-list-p row) (every #'part-p row))) rows))
      (copy-tree rows))))

(-> native-transcript--tool (list) tool-entry)
(defun native-transcript--tool (record)
  "Make a tool row from a call or result RECORD."
  (let* ((data  (getf record :data))
         (entry (record--tool-entry (or (getf data :name) "tool") (or (getf data :arguments) (autolith::json-object))
                                    :time            (getf record :time)
                                    :call-identifier (native-transcript--identifier (getf data :call-id))
                                    :status          ':running)))
    (setf (entry-identifier entry) (native-transcript--identifier (getf record :id))
          (tool-entry-edited-lines entry) (copy-tree (getf data :edited-lines))
          (tool-entry-edit-diff entry) (native-transcript--edit-diff (getf data :edit-diff)))
    entry))

(-> native-transcript--result (tool-entry list tool-status) null)
(defun native-transcript--result (entry record status)
  "Set the STATUS and output of ENTRY from a tool result or job completion RECORD."
  (setf (tool-entry-status entry) status
        (tool-entry-details entry) (getf (getf record :data) :details)
        (tool-entry-output entry) (native-transcript--text record))
  nil)

(-> native-transcript--completion (list hash-table) (or null notice-entry))
(defun native-transcript--completion (record jobs)
  "Update the matching tool in JOBS from RECORD. Return a notice if the tool is outside the page."
  (let* ((data    (getf record :data))
         (id      (getf data :job-id))
         (entry   (gethash id jobs))
         (outcome (find (getf data :status) '(:success :failure :cancelled :aborted :cancellation-pending)
                        :key #'string-downcase :test #'equal)))
    (if (and entry outcome)
        (native-transcript--result entry record (case outcome
                                                 (:success
                                                  ':completed)
                                                 (:cancellation-pending
                                                  ':running)
                                                 (otherwise
                                                  ':failed)))
        (let* ((details (getf data :details))
               (shell   (when (and (equal (getf data :label) "shell.run") (getf details :output-streams))
                          (list :details details)))
               (notice  (record--job-notice (list :job-id id :outcome outcome :summary (native-transcript--text record)
                                                  :transcript-shell shell)
                                            (getf record :time))))
          (setf (entry-identifier notice) (native-transcript--identifier (getf record :id)))
          notice))))

(-> native-transcript--notice-tone (list) notice-tone)
(defun native-transcript--notice-tone (data)
  "Return the local tone of the semantic notice DATA."
  (case (getf data :level)
    (:warning
     ':warning)
    (:error
     ':failure)
    (:success
     ':success)
    (otherwise
     ':quiet)))

(-> native-transcript--notice-ranges (list string keyword) list)
(defun native-transcript--notice-ranges (data text key)
  "Return ranges from DATA rebased to the displayed TEXT, including its partial marker."
  (let* ((start  (getf data :start 0))
         (length (length (getf data :text "")))
         (end    (+ start length))
         (prefix (- (length text) length)))
    (loop for range in (getf data key)
          for from = (getf range :start)
          for to = (getf range :end)
          when (and (integerp from) (integerp to) (< from to)
                    (< from end) (> to start)
                    (or (eq key ':ranges) (<= start from to end)))
            collect (let ((copy (copy-list range)))
                      (setf (getf copy :start) (+ prefix (- (max start from) start))
                            (getf copy :end) (+ prefix (- (min end to) start)))
                      copy))))

(-> native-transcript--notice-links (list string) list)
(defun native-transcript--notice-links (data text)
  "Return semantic links in DATA and the participant target of an idle notice."
  (let* ((author      (getf data :author))
         (participant (getf data :participant-id))
         (start       (when (and (equal (getf data :name) "idle-subscription")
                                 (stringp author) (plusp (length author)) (stringp participant))
                        (search author text))))
    (append (native-transcript--notice-ranges data text ':links)
            (when start
              (list (list :start start :end (+ start (length author)) :participant-id participant))))))

(-> native-transcript--message (list string list) (or null entry))
(defun native-transcript--message (data text properties)
  "Return a message or channel notification from DATA, TEXT and entry PROPERTIES."
  (setf (getf properties :mentions) (getf data :mentions))
  (case (getf data :role)
    (:assistant
     (apply #'make-instance 'assistant-entry :text text :author (getf data :author)
            :streaming-p (getf data :active-p) properties))
    (:user
     (let* ((delivery (getf data :delivery))
            (channel  (if (eq delivery ':notice) (getf data :source-channel-id) (getf data :channel-id)))
            (author   (or (getf data :author) (getf data :participant-id))))
       (if (member delivery '(:subscription :mention))
           (apply #'make-instance 'notice-entry :channel channel
                  :text                                  (format nil "~A~A in ~A"
                                                                 (if (eq delivery ':mention)
                                                                     (format nil "~{~A~^, ~} was mentioned by "
                                                                            (mapcar (lambda (item) (or (getf item :label) (getf item :participant-id)))
                                                                                    (getf data :mentioned)))
                                                                     "")
                                                                 (or author "participant") (or channel "channel"))
                  properties)
           (apply #'make-instance 'user-entry :text text :sender (and delivery author)
                  :image-attachments (copy-tree (getf data :images))
                  :recipient (and delivery (getf data :channel-id)) :origin (getf data :source-channel-id) properties))))))

(-> native-transcript--document (list string list) notice-entry)
(defun native-transcript--document (data text properties)
  "Return a compact permission receipt or the complete document in DATA."
  (let* ((blocks  (getf data :blocks))
         (heading (and (eq (first (first blocks)) ':heading)
                       (autolith::document-inline-parts (second (first blocks)))))
         (mode    (and (= 3 (length heading)) (third heading)))
         (name    (and (consp mode) (eq (getf mode :kind) ':code) (getf mode :text))))
    (if (and (equal (mapcar #'first blocks) '(:heading :paragraph))
             (member (getf data :level) '(:info :success))
             (equal (autolith::document-inline-text (first heading)) "permissions")
             (equal (second heading) " ")
             (member name '("ask" "auto" "sandboxed" "full-access") :test #'equal))
        (apply #'make-instance 'notice-entry :text (format nil "permissions: ~A" (substitute #\Space #\- name))
               :tone                               ':quiet properties)
        (apply #'make-instance 'notice-entry :text text :document data
               :tone (native-transcript--notice-tone data) properties))))

(-> native-transcript--entry (list) (or null entry))
(defun native-transcript--entry (record)
  "Make an entry from the message, thought, output or notice in RECORD."
  (let* ((data       (getf record :data))
         (text       (native-transcript--text record))
         (name       (getf data :name))
         (properties (list :identifier (native-transcript--identifier (getf record :id)) :time (getf record :time))))
    (case (getf record :kind)
      (:input
       (apply #'make-instance 'output-entry :invocation text :format ':lisp properties))
      (:output
       (cond
          ((eq (getf data :format) ':document)
           (native-transcript--document data text properties))
         ((member name '("handoff" "no-values" "aborted" "error") :test #'equal)
          (apply #'make-instance 'notice-entry :text text
                 :tone                               (cond
                                                       ((equal name "error")
                                                        ':failure)
                                                       ((member name '("aborted" "handoff") :test #'equal)
                                                        ':warning)
                                                       (t
                                                        ':quiet))
                 :body                               (when (equal name "aborted") "evaluation aborted")
                 properties))
         (t
          (apply #'make-instance 'output-entry :text text
                 :format                             (or (getf data :format) ':plain)
                 :invocation                         (cond
                                                       ((equal name "stdout")
                                                        "Output")
                                                       ((eq (getf data :format) ':lisp)
                                                        "Value")
                                                       (t
                                                        "Report"))
                 properties))))
      (:message
       (native-transcript--message data text properties))
      (:thought
       (apply #'make-instance 'reasoning-entry :text text :streaming-p (getf data :active-p) properties))
      ((:notice :compaction)
       (cond
         ((equal name "yield")
          (apply #'record--yield-notice (getf data :author) (getf data :live-agent-count) (getf data :live-job-count)
                 properties))
         ((eq (getf data :format) ':document)
          (native-transcript--document data text properties))
         (t
          (apply #'make-instance 'notice-entry :text text
                 :heading                            (when (equal name "operation") (getf data :label))
                 :ranges                             (native-transcript--notice-ranges data text ':ranges)
                 :links                              (native-transcript--notice-links data text)
                 :tone                               (native-transcript--notice-tone data)
                 properties)))))))

(-> native-transcript--permission-entry (list (or null list)) (or null entry))
(defun native-transcript--permission-entry (record call-record)
  "Return the permission notice RECORD with its exact invocation and scoped call identity."
  (let* ((data      (copy-list (getf record :data)))
         (call      (getf data :call-id))
         (tool      (when call-record (native-transcript--tool call-record)))
         (name      (when tool (tool-entry-name tool)))
         (arguments (when tool (tool-entry-arguments tool)))
         (argument  (or (assoc "command" arguments :test #'equal) (first arguments)))
         (summary   (when argument
                      (let* ((*print-length* 4)
                             (*print-level*  2)
                             (*print-circle* t)
                             (value          (rest argument))
                             (text           (if (stringp value) value (princ-to-string value)))
                             (preview        (subseq text 0 (min 240 (length text)))))
                        (setf preview (map 'string (lambda (character)
                                                     (if (find character '(#\Newline #\Return #\Tab)) #\Space character))
                                           preview))
                        (if (> (length text) 240) (concatenate 'string preview "...") preview))))
         (identity  (if call (format nil "call ~A" (native-transcript--identifier call)) "tool call unavailable"))
         (context   (list ':paragraph
                          (append (when name (list (list :kind ':tool :text name) " "))
                                  (when summary (list (list :kind ':snippet :text summary) " "))
                                  (list (list :kind ':identifier :text identity)))))
         (copy      (copy-list record)))
    (setf (getf data :format) ':document
          (getf data :blocks) (cons context (or (getf data :blocks)
                                               (list (list ':paragraph (native-transcript--text record)))))
          (getf copy :data) data)
    (native-transcript--entry copy)))

(-> native-transcript-entries (list) list)
(defun native-transcript-entries (records)
  "Make transcript entries in the order of RECORDS. Put each tool result under the matching call."
  (let ((calls        (make-hash-table :test #'equal))
        (jobs         (make-hash-table :test #'equal))
        (call-records (make-hash-table :test #'equal)))
    (dolist (record records)
      (let* ((data (getf record :data))
             (call (getf data :call-id)))
        (when (and call (member (getf record :kind) '(:tool-call :tool-result))
                   (or (eq (getf record :kind) ':tool-call) (null (gethash call call-records))))
          (setf (gethash call call-records) record))))
    (loop for record in records
          for data = (getf record :data)
          for call = (getf data :call-id)
          for entry = (case (getf record :kind)
                        (:tool-call
                         (setf (gethash call calls) (native-transcript--tool record)))
                        (:tool-result
                         (let* ((prior  (gethash call calls))
                                (tool   (or prior (native-transcript--tool record)))
                                (job    (getf data :job-id))
                                (status (cond (job
                                               ':running)
                                              ((eq (getf data :status) ':error)
                                               ':failed)
                                              (t
                                               ':completed))))
                           (when job
                             (setf (gethash job jobs) tool))
                           (native-transcript--result tool record status)
                           (unless prior tool)))
                        (:notice
                         (cond
                           ;; Show release updates above the composer, not as shell instructions in every channel.
                           ((eq (getf data :subject) ':update)
                            nil)
                           ((eq (getf data :subject) ':permission-decision)
                            (native-transcript--permission-entry record (gethash call call-records)))
                           ((equal (getf data :name) "job-completion")
                            (native-transcript--completion record jobs))
                           (t
                            (native-transcript--entry record))))
                        (otherwise
                         (native-transcript--entry record)))
          when entry collect entry into entries
          finally (let* ((entries (record--join-schemas entries))
                         (window  (coerce entries 'vector)))
                    (loop for item across window for index from 0
                          do (edit-history--reconstruct item window index))
                    (return entries)))))
