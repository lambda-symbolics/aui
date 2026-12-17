(in-package #:aui)

;;;; -- Session Tests --

(fiveam:def-suite session
  :description "Tests for the order of the events posted by a session that attaches to a channel."
  :in          aui)

(fiveam:in-suite session)

(-> test-call-with-session (function) t)
(defun test-call-with-session (function)
  "Call FUNCTION with a disconnected session, its subscription and its event queue."
  (let* ((queue   (make-ui-queue))
         (session (make-instance 'session :world (make-instance 'world) :queue queue
                                          :generation 1 :identifier "channel")))
    (funcall function session (make-instance 'session-subscription :session session :identifier "channel") queue)))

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

(fiveam:test sidebar-visible-rows-and-full-channel-rows-follow-the-shared-index
  (let* ((world   (make-instance 'world))
         (sidebar (autolith::world-sidebar-create (constantly nil)))
         (inputs  '(:topology ((:kind :workspace :key "workspace" :name "Workspace" :path "/workspace/")
                               (:kind :channel :channel-id "a" :name "parent" :path "/workspace/" :depth 0 :rank 0)
                               (:kind :channel :channel-id "b" :name "child" :parent "a" :path "/workspace/"
                                :depth 1 :rank 1))
                    :statuses ((:channel-id "a" :state :working) (:channel-id "b" :state :idle)))))
    (setf (world--sidebar world) sidebar)
    (autolith::world-sidebar--take sidebar inputs)
    (fiveam:is (equal '(nil "a") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (let ((rows (world-channel-rows world)))
      (fiveam:is (equal '("a" "b") (mapcar (lambda (row) (getf row :id)) rows)))
      (fiveam:is (equal '(0 1) (mapcar (lambda (row) (getf row :depth)) rows)))
      (fiveam:is (equal '(:working :idle) (mapcar (lambda (row) (getf row :state)) rows))))
    (world-toggle-node world "a")
    (fiveam:is (equal '(nil "a" "b") (mapcar (lambda (row) (getf row :id)) (world-entries world))))
    (setf (world-current-channel world) "b")
    (fiveam:is (getf (third (world-entries world)) :current-p))
    (world-toggle-node world "workspace")
    (fiveam:is (= 1 (length (world-entries world))))
    (fiveam:is (equal '("a" "b") (mapcar (lambda (row) (getf row :id)) (world-channel-rows world))))))
