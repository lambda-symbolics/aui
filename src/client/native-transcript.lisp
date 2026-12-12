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

(-> native-transcript--field (string list) t)
(defun native-transcript--field (name fields)
  "Return the value paired with NAME in the public tool details."
  (second (assoc name fields :test #'equal)))

(-> native-transcript--stream (list) list)
(defun native-transcript--stream (fields)
  "Translate one retained output stream into the fields used for display."
  (let* ((name   (native-transcript--field "stream" fields))
         (stream (find name '(:combined :stdout :stderr) :test #'string-equal))
         (head   (native-transcript--field "head" fields))
         (tail   (native-transcript--field "tail" fields)))
    (when (and stream (or (portable-string head) (portable-string tail)))
      (list :stream stream :head head :tail tail :omitted-bytes (native-transcript--field "omitted-bytes" fields)))))

(-> native-transcript--details (list) list)
(defun native-transcript--details (fields)
  "Select the tool details that have a dedicated display in AUI."
  (let ((streams   (remove nil (mapcar #'native-transcript--stream (native-transcript--field "output-streams" fields))))
        (warning   (native-transcript--field "delimiter-warning-p" (native-transcript--field "resource-edit" fields)))
        (backtrace (native-transcript--field "backtrace" (native-transcript--field "evaluation" fields))))
    (cond (streams
           (list :output-streams streams))
          (warning
           (list :resource-edit (list :delimiter-warning-p t)))
          ((stringp backtrace)
           (list :evaluation (list :backtrace backtrace))))))

(-> native-transcript--tool (list list) tool-entry)
(defun native-transcript--tool (record result)
  "Make one tool row from RECORD and RESULT."
  (let* ((data      (getf record :data))
         (arguments (getf data :arguments))
         (source    (if (and (consp arguments) (eq (first arguments) ':object))
                        (autolith::application-client--structured-value arguments)
                        (autolith::json-object)))
         (entry     (record--tool-entry (or (getf data :name) "tool") source
                                        :time            (getf record :time)
                                        :call-identifier (native-transcript--identifier (getf data :call-id))
                                        :status          (cond
                                                           ((null result)
                                                            ':running)
                                                           ((eq (getf (getf result :data) :status) ':error)
                                                            ':failed)
                                                           (t
                                                            ':completed)))))
    (setf (entry-identifier entry) (native-transcript--identifier (getf record :id))
          (tool-entry-details entry) (native-transcript--details (getf (getf result :data) :details))
          (tool-entry-output entry) (when result (native-transcript--text result)))
    entry))

(-> native-transcript--entry (list) (or null entry))
(defun native-transcript--entry (record)
  "Make an entry from the message, thought or notice in RECORD."
  (let* ((data       (getf record :data))
         (text       (native-transcript--text record))
         (properties (list :identifier (native-transcript--identifier (getf record :id)) :time (getf record :time))))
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
  (let ((calls   (make-hash-table :test #'equal))
        (results (make-hash-table :test #'equal)))
    (dolist (record records)
      (let ((identifier (getf (getf record :data) :call-id)))
        (case (getf record :kind)
          (:tool-call
           (setf (gethash identifier calls) t))
          (:tool-result
           (setf (gethash identifier results) record)))))
    (loop for record in records
          for call = (getf (getf record :data) :call-id)
          for entry = (case (getf record :kind)
                        (:tool-call
                         (native-transcript--tool record (gethash call results)))
                        (:tool-result
                         (unless (gethash call calls) (native-transcript--tool record record)))
                        (otherwise
                         (native-transcript--entry record)))
          when entry collect entry into entries
          finally (let ((window (coerce entries 'vector)))
                    (loop for item across window for index from 0
                          do (edit-history--reconstruct item window index))
                    (return entries)))))
