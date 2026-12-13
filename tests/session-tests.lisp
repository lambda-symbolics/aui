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
     (autolith::channel-subscription-forget subscription)
     (autolith::channel-subscription-forget subscription)
     (fiveam:is (session-closed-p session))
     (fiveam:is (equal '(:closed) (mapcar #'attachment-event-state (ui-queue-drain queue)))))))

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
