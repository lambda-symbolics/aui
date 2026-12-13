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
         (text (or (getf data :text) "")))
    (if (or (getf data :truncated-p) (plusp (getf data :start 0)))
        (concatenate 'string "[partial record]" (string #\Newline) text)
        text)))

(-> native-transcript--tool (list) tool-entry)
(defun native-transcript--tool (record)
  "Make a tool row from a call or result RECORD."
  (let* ((data  (getf record :data))
         (entry (record--tool-entry (or (getf data :name) "tool") (or (getf data :arguments) (autolith::json-object))
                                    :time            (getf record :time)
                                    :call-identifier (native-transcript--identifier (getf data :call-id))
                                    :status          ':running)))
    (setf (entry-identifier entry) (native-transcript--identifier (getf record :id)))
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

(-> native-transcript--entry (list) (or null entry))
(defun native-transcript--entry (record)
  "Make an entry from the message, thought or notice in RECORD."
  (let* ((data       (getf record :data))
         (text       (native-transcript--text record))
         (properties (list :identifier (native-transcript--identifier (getf record :id)) :time (getf record :time))))
    (when (and (eq (getf record :kind) ':notice) (equal (getf data :name) "yield"))
      (return-from native-transcript--entry
        (apply #'record--yield-notice (getf data :author) (getf data :live-agent-count) (getf data :live-job-count)
               properties)))
    (when (and (eq (getf record :kind) ':notice) (uiop:string-prefix-p "! " text))
      (let ((notice (record--cache-notice (subseq text 2) (getf record :time))))
        (when notice
          (setf (entry-identifier notice) (getf properties :identifier))
          (return-from native-transcript--entry notice))))
    (case (getf record :kind)
      (:input
       (apply #'make-instance 'output-entry :invocation text properties))
      (:message
       (setf (getf properties :mentions) (getf data :mentions))
       (case (getf data :role)
         (:user
          (apply #'make-instance 'user-entry :text text :sender (getf data :author) properties))
         (:assistant
          (apply #'make-instance 'assistant-entry :text text :streaming-p (getf data :active-p) properties))))
      (:thought
       (apply #'make-instance 'reasoning-entry :text text :streaming-p (getf data :active-p) properties))
      ((:notice :compaction)
       (apply #'make-instance 'notice-entry :text (or (projector--notice-line text) text)
              :tone                               (case (getf data :severity)
                                                    (:warning
                                                     ':warning)
                                                    (:error
                                                     ':failure)
                                                    (:success
                                                     ':success)
                                                    (otherwise
                                                     ':quiet))
              properties)))))

(-> native-transcript-entries (list) list)
(defun native-transcript-entries (records)
  "Make transcript entries in the order of RECORDS. Put each tool result under the matching call."
  (let ((calls (make-hash-table :test #'equal))
        (jobs  (make-hash-table :test #'equal)))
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
                         (if (equal (getf data :name) "job-completion")
                             (native-transcript--completion record jobs)
                             (native-transcript--entry record)))
                        (otherwise
                         (native-transcript--entry record)))
          when entry collect entry into entries
          finally (let ((window (coerce entries 'vector)))
                    (loop for item across window for index from 0
                          do (edit-history--reconstruct item window index))
                    (return entries)))))
