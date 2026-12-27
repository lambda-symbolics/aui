(in-package #:aui)

;;;; -- Session Tests --

(fiveam:def-suite session
  :description "Tests for the order of the events posted by a session that attaches to a channel."
  :in          aui)

(fiveam:in-suite session)

(fiveam:test image-chunks-enforce-identity-and-progress
  (test-call-with-session
   (lambda (session subscription queue)
     (declare (ignore subscription queue))
     (let* ((original (symbol-function 'session--call))
            (image    '(:id "image" :mime "image/png"))
            (valid    '(:image-id "image" :mime "image/png" :size 3 :offset 0
                        :content "AQID" :next-offset 3 :eof-p t))
            (reply    valid))
       (unwind-protect
            (progn
              (setf (symbol-function 'session--call)
                    (lambda (session command arguments)
                      (declare (ignore session command arguments))
                      reply))
              (multiple-value-bind (bytes next eof-p size) (session--image-chunk session image 0)
                (fiveam:is (equalp #(1 2 3) bytes))
                (fiveam:is (equal '(3 t 3) (list next eof-p size))))
              (dolist (change '((:image-id "other") (:mime "image/jpeg") (:size 2)
                                (:offset 1) (:next-offset 0) (:eof-p nil) (:content "AQ!D")))
                (setf reply (copy-list valid)
                      (getf reply (first change)) (second change))
                (fiveam:signals client-error (session--image-chunk session image 0)))
              (setf reply valid)
              (fiveam:signals client-error (session--image-chunk session image 0 :size 4)))
         (setf (symbol-function 'session--call) original))))))

(-> test-call-with-session (function) t)
(defun test-call-with-session (function)
  "Call FUNCTION with a disconnected session, its subscription and its event queue."
  (let* ((queue   (make-ui-queue))
         (session (make-instance 'session :world (make-instance 'world) :queue queue
                                          :generation 1 :identifier "channel")))
    (funcall function session (make-instance 'session-subscription :session session :identifier "channel") queue)))

(fiveam:test deletion-route-waits-for-the-session-lock
  (test-call-with-session
   (lambda (session subscription queue)
     (declare (ignore queue))
     (let ((monitor   (bordeaux-threads:make-lock "AUI deletion test"))
           (condition (bordeaux-threads:make-condition-variable :name "AUI deletion test"))
           (started   nil)
           (result    ':pending)
           (thread    nil))
       (bordeaux-threads:with-lock-held ((session--lock session))
         (setf (session--subscription session) subscription
               thread (bordeaux-threads:make-thread
                       (lambda ()
                          (bordeaux-threads:with-lock-held (monitor)
                           (setf started t)
                           (bordeaux-threads:condition-notify condition))
                         (setf result (session-deletion-route session)))
                       :name "AUI deletion test"))
         (bordeaux-threads:with-lock-held (monitor)
          (loop until started
                do (bordeaux-threads:condition-wait condition monitor)))
         (fiveam:is (eq ':pending result)))
       (bordeaux-threads:join-thread thread)
       (fiveam:is (null result))))))

(fiveam:test deletion-admission-establishes-correlation-before-fast-close
  (test-call-with-session
   (lambda (session subscription queue)
     (let* ((route            (autolith-protocol:make-world-mux-route
                                :connection ':connection
                                :channel-id "channel"))
            (request          (list ':delete "request"))
            (ticket           (autolith-protocol::make-world-mux-ticket :operation-id "operation-1"))
            (monitor          (bordeaux-threads:make-lock "AUI immediate deletion test"))
            (condition        (bordeaux-threads:make-condition-variable :name "AUI immediate deletion test"))
            (callback-ready   nil)
            (release-callback nil)
            (callback-thread  nil)
            (original-begin   (symbol-function 'autolith-protocol:world-mux-begin-call)))
       (setf (session--subscription session) subscription
             (autolith-protocol:channel-subscription-route subscription) route)
       (unwind-protect
           (progn
             (setf (symbol-function 'autolith-protocol:world-mux-begin-call)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (bordeaux-threads:with-lock-held (monitor)
                      (setf release-callback t)
                      (bordeaux-threads:condition-notify condition))
                     ticket))
             (setf callback-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                       (bordeaux-threads:with-lock-held (monitor)
                        (setf callback-ready t)
                        (bordeaux-threads:condition-notify condition)
                        (loop until release-callback
                              do (bordeaux-threads:condition-wait condition monitor)))
                      (autolith::channel-subscription-forget
                       subscription
                       :reason '(:reason :deletion-pending
                                  :data (:operation-id "operation-1"))))))
             (bordeaux-threads:with-lock-held (monitor)
              (loop until callback-ready
                    do (bordeaux-threads:condition-wait condition monitor)))
             (fiveam:is (eq ticket
                            (session--begin-deletion-call session route ':delete-channel
                                                          :request request)))
             (bordeaux-threads:join-thread callback-thread)
             (let ((event (first (ui-queue-drain queue))))
               (fiveam:is (typep event 'attachment-event))
               (fiveam:is (null (attachment-event-detail event)))
               (fiveam:is (equal request (attachment-event-deletion-request event)))))
         (setf (symbol-function 'autolith-protocol:world-mux-begin-call) original-begin))))))

(fiveam:test snapshot-and-stream-arrive-in-order-before-the-ready-interactions
  (test-call-with-session
   (lambda (session subscription queue)
     (let ((cut '(:epoch "e" :cursor 4
                  :snapshot (:history (:more-p t :next-cursor 30 :records ((:id "a" :order (1 0))))
                             :streams ((:id "b" :order (2 0) :data (:text "hi" :start 0 :end 2)))
                             :state   (:interactions ((:id "i" :revision 1)))))))
       (autolith::channel-subscription-prepare-attachment subscription cut)
       (autolith::channel-subscription-attachment-ready subscription cut "connection")
       (autolith::channel-subscription-present-event
        subscription '(:event :epoch "e" :cursor 5 :topic :transcript
                        :data (:op :append :id "b" :offset 2 :text "!")))
       (let ((events (mapcar #'channel-event-payload (ui-queue-drain queue))))
         (flet ((text (payload)
                  (getf (getf (second (getf (rest payload) :records)) :data) :text)))
           (fiveam:is (equal "hi" (text (first events))))
           (fiveam:is (getf (rest (first events)) :more-p))
           (fiveam:is (eq ':state (getf (rest (second events)) :topic)))
           (fiveam:is (equal '((:id "i" :revision 1)) (getf (rest (third events)) :data)))
           (fiveam:is (equal "hi!" (text (fourth events))))
           (fiveam:is (equal '("e" 5) (session--cut session)))))))))

(fiveam:test a-channel-that-goes-away-closes-the-session-once
  (test-call-with-session
   (lambda (session subscription queue)
     (let (ran)
       (session--enqueue session (lambda () (push ':first ran)
                                  (autolith::channel-subscription-forget subscription)))
       (session--enqueue session (lambda () (push ':second ran)))
       (session--work session)
       (autolith::channel-subscription-forget subscription)
       (fiveam:is (equal '(:first) ran))
       (fiveam:signals client-error (session--enqueue session (lambda () nil)))
       (fiveam:is (session-closed-p session))
       (fiveam:is (equal '(:closed) (mapcar #'attachment-event-state (ui-queue-drain queue))))))))

(fiveam:test losing-a-mutation-reply-differs-from-failure-before-sending
  (test-call-with-session
   (lambda (session subscription queue)
     (declare (ignore subscription))
     (dolist (sent-p '(t nil))
       (session--report session ':answer
                        (lambda ()
                          (error 'autolith::world-mux-interrupted :method              ':answer-interaction
                                                                  :operation-id        "scope:1"
                                                                  :message             "connection lost"
                                                                  :possibly-executed-p sent-p))))
     (fiveam:is (equal '(:unknown :condition) (mapcar #'result-event-outcome (ui-queue-drain queue)))))))

(fiveam:test operation-results-distinguish-native-fields-from-json-members
  (let* ((items (vector nil (autolith::json-false) "value" #() (autolith::json-object)))
         (data  (list :input-schema (autolith::json-object "Mixed-Case" items) :active-p nil :result ':false))
         (view  (session--portable-value data)))
    (fiveam:is (equal '(:array :null :false "value" (:array) (:object))
                      (portable-get (portable-get view "inputSchema") "Mixed-Case")))
    (fiveam:is (null (portable-get view "active" t)))
    (fiveam:is (eq ':false (portable-get view "result")))
    (fiveam:is (eq ':null (session--portable-value ':null)))))

(fiveam:test classify-submissions-with-the-channel-command-names
  (dolist (row '(("hello" :message) ("status" :message) ("(status)" :command)
                 ("(private-command :value 3)" :command) ("(+ 1 2)" :lisp)
                 ("(unknown-command)" :lisp) ("? (status)" :lisp)))
    (fiveam:is (eq (second row) (session--input-kind (first row) '("status" "private-command"))))))

(defclass test-detail-subscription (session-subscription)
  ()
  (:documentation "A subscription that returns small windows of fixed approval detail."))

(defmethod autolith-protocol:channel-subscription-call ((subscription test-detail-subscription) method &rest fields)
  "Return fixed detail windows or a superseded revision conflict."
  (declare (ignore subscription method))
  (when (= (getf fields :revision) 3)
    (autolith-protocol:world-mux-reject ':conflict "The approval changed."))
  (let* ((field-p (get-properties fields '(:field-index)))
         (text    (if field-p "name=value" "complete request"))
         (start   (getf fields :offset))
         (end     (min (length text) (+ start 3))))
    (list :interaction-id (getf fields :interaction-id) :revision (getf fields :revision)
          :start start :end end :length (length text) :text (subseq text start end)
          :next (when (< end (length text)) end) :name-end (when field-p 4))))

(fiveam:test read-full-approval-detail-before-publishing-the-ready-cut
  (test-call-with-session
   (lambda (session original queue)
     (declare (ignore original))
     (let* ((subscription (make-instance 'test-detail-subscription :session session :identifier "channel"))
            (descriptor   '(:id "approval" :revision 4 :kind :approval :detail-available-p t
                            :content (:entry "preview" :field-count 1 :fields-cut-p t)))
            (cut          (list :status ':resumed :interactions (list descriptor))))
       (autolith-protocol:channel-subscription-attachment-ready subscription cut "connection")
       (let* ((event   (channel-event-payload (first (ui-queue-drain queue))))
              (content (getf (first (getf (rest event) :data)) :content)))
         (fiveam:is (equal "complete request" (getf content :entry)))
         (fiveam:is (equal '((:name "name" :value "=value")) (getf content :fields))))
       (fiveam:is (equal "preview" (getf (getf descriptor :content) :entry)))
       (fiveam:is (null (session--complete-interaction
                         subscription (list* :revision 3 (alexandria:remove-from-plist descriptor :revision)))))))))

(fiveam:test sidebar-folds-server-display-rows-without-losing-channel-parentage
  (let* ((world    (make-instance 'world))
         (source   (list :test-connection))
         (snapshot (make-catalogue-snapshot
                    :topology '((:kind :workspace :key "workspace" :name "Workspace" :path "/workspace/")
                                (:kind :channel :channel-id "a" :name "parent" :path "/workspace/" :depth 0 :rank 0)
                                (:kind :channel :channel-id "b" :name "child" :parent "a" :path "/workspace/"
                                 :depth 1 :rank 1))
                    :statuses '((:channel-id "a" :state :working) (:channel-id "b" :state :idle)))))
    (setf (world--catalogue-source world) source
          (world--catalogue-latest world) (cons snapshot source))
    (fiveam:is (world-refresh world))
    (setf (world-current-channel world) "a")
    (fiveam:is (equal '(nil "a") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (let ((rows (world-channel-rows world)))
      (fiveam:is (equal '("a" "b") (mapcar (lambda (row) (getf row :id)) rows)))
      (fiveam:is (equal '(0 1) (mapcar (lambda (row) (getf row :depth)) rows)))
      (fiveam:is (equal '(:working :idle) (mapcar (lambda (row) (getf row :state)) rows))))
    (world-toggle-node world "a")
    (fiveam:is (equal '(nil "a" "b") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (setf (world-current-channel world) "b")
    (fiveam:is (getf (third (world-entries world)) :current-p))
    (setf (world-current-channel world) "a")
    (fiveam:is (equal '(nil "a" "b") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (world-toggle-node world "a")
    (setf (world-current-channel world) "b")
    (setf (world-current-channel world) "a")
    (fiveam:is (equal '(nil "a") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (world-toggle-node world "workspace")
    (fiveam:is (= 1 (length (world-entries world))))
    (fiveam:is (equal '("b") (mapcar (lambda (row) (getf row :id))
                                    (channel-descendants "a" (world-channel-rows world)))))))

(fiveam:test catalogue-paging-restarts-stale-continuations-and-reuses-topology-for-status
  (let* ((previous (make-catalogue-snapshot :revision 4 :topology-revision 3
                                           :topology '((:kind :home :channel-id "old"))))
         (pages    '((:kind :status :revision 5 :topology-revision 3 :offset 0 :next-offset 1
                      :records ((:kind :status :channel-id "old")))
                     (:kind :status :stale-p t)
                     (:kind :full :revision 6 :topology-revision 6 :offset 0 :next-offset 1
                      :records ((:kind :home :channel-id "home")))
                     (:kind :full :revision 6 :topology-revision 6 :offset 1
                      :records ((:kind :status :channel-id "home" :pending 2)))
                     (:kind :status :revision 7 :topology-revision 6 :offset 0
                      :records ((:kind :status :channel-id "home" :pending 3)))))
         (calls    nil)
         (request  (lambda (fields) (push fields calls) (pop pages)))
         (full     (catalogue--read request previous))
         (updated  (catalogue--read request full)))
    (fiveam:is (equal '(4 5 nil 6 6) (mapcar (lambda (fields) (getf fields :revision)) (reverse calls))))
    (fiveam:is (equal '((:kind :home :channel-id "home")) (catalogue-snapshot-topology updated)))
    (fiveam:is (= 3 (getf (first (catalogue-snapshot-statuses updated)) :pending)))))

(fiveam:test attachment-uploads-send-exact-chunks
  "Test that images and general files transfer exact bytes, including empty files."
  (test-call-with-session
   (lambda (session subscription queue)
     (declare (ignore subscription queue))
     (let ((original-call (symbol-function 'session--call))
           (refusal       nil)
           (calls         nil))
       (unwind-protect
            (progn
              (setf (symbol-function 'session--call)
                    (lambda (session command fields)
                      (declare (ignore session))
                      (fiveam:is (eq ':upload command))
                      (when refusal (error refusal))
                      (push fields calls)
                      '(:resource-id "upload")))
              (loop for (extension size) in '(("PNG" 3) ("md" 9) ("md" 0) ("bin" 2097155))
                    do (setf calls nil)
                       (uiop:with-temporary-file (:stream output :pathname path :type extension
                                                  :element-type '(unsigned-byte 8))
                         (write-sequence (make-array size :element-type '(unsigned-byte 8) :initial-element 65) output)
                         :close-stream
                         (fiveam:is (equal "upload" (session--upload-file session (namestring path))))
                         (let* ((chunks (reverse calls))
                                (first  (first chunks))
                                (file-p (not (string= extension "PNG"))))
                           (fiveam:is (equal (file-namestring path) (getf first :name)))
                           (fiveam:is (eq (and file-p ':file) (getf first :kind)))
                           (fiveam:is (= (max 1 (ceiling size 2097152)) (length chunks)))
                           (loop for chunk in chunks
                                 for offset from 0 by 2097152
                                 for bytes = (cl-base64:base64-string-to-usb8-array (getf chunk :content))
                                 do (fiveam:is (= (min 2097152 (- size offset)) (length bytes)))
                                    (fiveam:is (every (lambda (byte) (= 65 byte)) bytes))
                                    (fiveam:is (eq (< (+ offset (length bytes)) size) (getf chunk :more-p)))
                                    (when (plusp offset)
                                      (fiveam:is (equal '("upload" nil nil) (list (getf chunk :resource-id)
                                                                               (getf chunk :name) (getf chunk :kind))))
                                      (fiveam:is (= offset (getf chunk :offset))))))))
              (loop for (code message details translated-p)
                      in '((:invalid-arguments "Invalid world request fields." nil t)
                           (:invalid-arguments "Invalid content." nil nil)
                           (:invalid-arguments "Invalid world request fields." (:field :content) nil)
                           (:busy "Invalid world request fields." nil nil)
                           (:io-error "Disk full." nil nil))
                    do (setf refusal (make-condition 'autolith-protocol:world-mux-request-error
                                                     :code code :message message :details details))
                       (handler-case (session--upload-chunk session nil :new-file-p t)
                         (client-error (condition)
                          (fiveam:is (not (null translated-p)))
                          (fiveam:is (search (princ-to-string refusal) (condition-report condition))))
                         (autolith-protocol:world-mux-request-error (condition)
                           (fiveam:is (not translated-p))
                           (fiveam:is (eq refusal condition))))
                       (handler-case (session--upload-chunk session nil)
                         (autolith-protocol:world-mux-request-error (condition)
                          (fiveam:is (eq refusal condition))))))
         (setf (symbol-function 'session--call) original-call))))))
