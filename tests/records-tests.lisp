(in-package #:aui)

;;;; -- Record Projection Tests --

(fiveam:def-suite records
  :description "Tests for turning the records of Autolith into transcript entries."
  :in          aui)

(fiveam:in-suite records)

(-> test-item-record (integer string) list)
(defun test-item-record (sequence wire-json)
  "Return a durable provider item record.
The sequence number of the record is SEQUENCE, and the wire JSON is WIRE-JSON."
  (list :provider-item :seq sequence :time 4000000000 :wire-json wire-json))

(defparameter *test-history*
  (list (list :message :seq 1 :time 4000000000 :role :user :content "Fix the build.")
        (test-item-record 2 "{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Look at the Makefile.\"}]}")
        (test-item-record 3 "{\"type\":\"function_call\",\"call_id\":\"call-a\",\"name\":\"shell_run\",\"arguments\":\"{\\\"command\\\":\\\"make\\\"}\"}")
        (list :tool-result :seq 4 :time 4000000001 :call-id "call-a" :tool "shell.run" :status :ok
                           :output "built" :real-microseconds 2500000)
        (test-item-record 5 "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"It builds now.\"}]}")
        (list :message :seq 6 :time 4000000002 :role :user :automatic-p t
                       :content "x" :job-completion (list :outcome :failure :job-id "job-7" :summary "exit 2"))
        (list :summary :seq 7 :time 4000000003 :through-seq 6 :content "summary"))
  "A short durable history in the format written by Autolith.")

(fiveam:test history-becomes-entries-in-order
  (let* ((projector (make-projector (make-transcript)))
         (entries   (records->entries projector *test-history*)))
    (fiveam:is (equal '(user-entry reasoning-entry tool-entry assistant-entry notice-entry marker-entry)
                      (mapcar #'type-of entries)))
    (fiveam:is (string= "Fix the build." (user-entry-text (first entries))))
    (fiveam:is (string= "Look at the Makefile." (reasoning-entry-text (second entries))))
    (fiveam:is (string= "It builds now." (assistant-entry-text (fourth entries))))))

(fiveam:test a-result-settles-its-call
  (let* ((projector (make-projector (make-transcript)))
         (tool      (third (records->entries projector *test-history*))))
    (fiveam:is (eq ':completed (tool-entry-status tool)))
    (fiveam:is (string= "built" (tool-entry-output tool)))
    (fiveam:is (= 5/2 (tool-entry-seconds tool)))
    (fiveam:is (equal '(("command" . "make")) (tool-entry-arguments tool)))))

(fiveam:test a-failed-job-reads-as-a-failure
  (let* ((projector (make-projector (make-transcript)))
         (notice    (fifth (records->entries projector *test-history*))))
    (fiveam:is (eq ':failure (notice-entry-tone notice)))
    (fiveam:is (search "job-7" (notice-entry-text notice)))
    (fiveam:is (string= "exit 2" (notice-entry-detail notice)))))

(fiveam:test portable-values-read-back
  (let ((object (portable-object "name" "model" "value" nil "list" '(:array 1 2))))
    (fiveam:is (string= "model" (portable-get object "name")))
    (fiveam:is (null (portable-get object "value")))
    (fiveam:is (eq ':missing (portable-get object "absent" ':missing)))
    (fiveam:is (equal '(1 2) (portable-items (portable-get object "list"))))
    (fiveam:is (portable-true-p t))
    (fiveam:is (not (portable-true-p ':false)))))

(fiveam:test command-text-names-its-command
  (dolist (case '(("/model" nil nil)
                  ("(model)" "model" nil)
                  ("  (settings )" "settings" nil)
                  ("(model \"gpt-6\")" "model" t)
                  ("(open \"b-6\")" "open" t)
                  ("hello there" nil nil)
                  ("(" nil nil)))
    (destructuring-bind (text name arguments-p) case
      (multiple-value-bind (found found-arguments-p) (command-text-name text)
        (fiveam:is (equal name found) "~S was read as the command name ~S" text found)
        (fiveam:is (eq arguments-p found-arguments-p) "~S has the arguments flag ~S" text found-arguments-p)))))

(fiveam:test a-stopped-turn-is-not-a-failure
  (let* ((projector (make-projector (make-transcript)))
         (entries   (records->entries
                     projector
                     (list '(:turn-aborted :seq 1 :reason :cancelled
                             :message "#<APPLICATION-TURN-CANCELLED {1}>")
                           '(:turn-aborted :seq 2 :reason :application-error :message "the provider refused")))))
    (fiveam:is (equal '(notice-entry notice-entry) (mapcar #'type-of entries)))
    (fiveam:is (string= "stopped" (notice-entry-text (first entries))))
    (fiveam:is (eq ':quiet (notice-entry-tone (first entries))))
    (fiveam:is (null (notice-entry-detail (first entries))))
    (fiveam:is (eq ':failure (notice-entry-tone (second entries))))
    (fiveam:is (string= "the provider refused" (notice-entry-detail (second entries))))))

(fiveam:test structured-shell-details-and-legacy-output
  (let* ((details '(:output-streams ((:stream :stdout :head "hello" :tail " world"
                                              :complete-p t))))
         (tool    (record--tool-entry "shell.run" "{}")))
    (tool-entry-settle tool :success-p t :output "legacy" :details details)
    (flet ((result-lines ()
             (mapcar (lambda (leaf) (paragraph-text (first leaf)))
                     (block-leaves (first (entries--result-blocks tool (tool-entry-output tool)))))))
      (fiveam:is (equal '("hello world") (result-lines)))
      (tool-entry-settle tool :success-p t :output "legacy")
      (fiveam:is (equal '("legacy") (result-lines))))))

(fiveam:test procedure-calls-use-direct-arguments-in-history
  (let* ((source "{\"id\":\"inspect-build\",\"arguments\":{\"command\":\"make check\",\"retries\":2,\"dry-run\":false}}")
         (wire   (autolith::json-encode (autolith::json-object "type" "function_call" "call_id" "p-1"
                                                              "name" "procedure.run" "arguments" source)))
         (entry  (record--item-entry (list :provider-item :wire-json wire))))
        (fiveam:is (equal "procedure.run" (tool-entry-name entry)))
        (fiveam:is (equal '(("command" . "make check") ("retries" . 2) ("dry-run" . :false))
                          (tool-entry-arguments entry)))
        (let ((row (first (entry-blocks entry (constantly nil)))))
          (fiveam:is (equal '("inspect-build  " "procedure  " "make check")
                            (mapcar #'span-text (row-block-title row)))))
    (let ((entry (record--tool-entry "procedure.run" "{\"id\":\"inspect-build\",\"arguments\":[]}")))
      (fiveam:is (null (tool-entry-procedure-name entry))))))

(fiveam:test background-shell-notice-displays-retained-output
  "Test that retained shell output is closed initially and readable after opening."
  (let* ((details '(:exit-code 0 :output-streams ((:stream :combined :head "hello"))
                    :shell-logs ((:captures ((:reference "shell-log:example"))))))
         (notice  (record--job-notice (list :outcome ':success :job-id "exec:1" :summary "transport summary"
                                           :transcript-shell (list :details details)) nil)))
    (fiveam:is (null (notice-entry-detail notice)))
    (fiveam:is (= 1 (length (entry-blocks notice (constantly nil)))))
    (setf (entry-expanded-p notice) t)
    (fiveam:is (equal "hello" (paragraph-text (text-block-paragraph (second (entry-blocks notice (constantly nil)))))))))
(fiveam:test side-status-diagnostics-in-history
  (let ((records (list
                  '(:side-status :seq 1 :time 4000000000 :source "prompt-cache"
                    :spans ((:failure . "! ") (:notice . "cache miss ")
                            (:code . "259.8K") (:dim . " cached tokens lost · ")
                            (:code . "0") (:dim . " / ") (:code . "278.7K")
                            (:dim . " input tokens cached") (:dim . "") (:dim . " · request prefix intact")))
                  '(:side-status :seq 2 :time 4000000001 :source "prompt-cache"
                    :spans ((:failure . "! ") (:notice . "cache stalled · ")
                            (:code . "153.0K") (:dim . " / ") (:code . "191.2K")
                            (:dim . " input tokens cached") (:dim . " · shared history grew 319.3K characters")
                            (:dim . " · request cache markers moved")))
                  (list :side-status :seq 3 :time 4000000002 :source "mission failed"
                        :spans (list (cons ':failure "■ mission failed")
                                     (cons ':dim (format nil "~%  No worker reported success."))))
                  '(:side-status :seq 4 :time 4000000003 :source "prompt-cache"
                    :spans ((:notice . "· Cache metrics are not available."))))))
    (let ((history (records->entries (make-projector (make-transcript)) records)))
      (destructuring-bind (miss stalled mission fallback) history
          (fiveam:is (eq :warning (notice-entry-tone miss)))
          (fiveam:is (search "259.8K cached tokens lost" (notice-entry-body miss)))
          (fiveam:is (search "0 / 278.7K input tokens cached" (notice-entry-body miss)))
          (fiveam:is (search "request prefix intact" (notice-entry-body miss)))
          (fiveam:is (search "shared history grew 319.3K characters" (notice-entry-body stalled)))
          (fiveam:is (search "request cache markers moved" (notice-entry-body stalled)))
          (fiveam:is (eq :failure (notice-entry-tone mission)))
          (fiveam:is (string= "No worker reported success." (notice-entry-body mission)))
        (fiveam:is (search "metrics are not available" (notice-entry-text fallback)))))))

(fiveam:test learn-calls-that-follow-one-another-are-one-entry
  (flet ((call (sequence namespace)
           (test-item-record sequence
                             (autolith::json-encode
                              (autolith::json-object "type" "function_call" "call_id" (princ-to-string sequence)
                                                     "name" "learn"
                                                     "arguments" (autolith::json-encode
                                                                  (autolith::json-object "namespace" namespace)))))))
    (let* ((projector (make-projector (make-transcript)))
           (entries   (records->entries
                       projector
                       (list (list :message :seq 1 :time 4000000000 :role :user :content "Look around.")
                             (call 2 "shell")
                             '(:tool-result :seq 3 :call-id "2" :tool "learn" :category :success :output "schemas")
                             (call 4 "lisp")
                             (call 5 "shell")
                             (test-item-record 6 "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Looked.\"}]}")
                             (call 7 "plan")))))
      (fiveam:is (equal '(user-entry schemas-entry assistant-entry schemas-entry) (mapcar #'type-of entries)))
      (fiveam:is (equal '("shell" "lisp") (schemas-entry-names (second entries))))
      (fiveam:is (equal '("plan") (schemas-entry-names (fourth entries))))
      (fiveam:is (= 4000000000 (entry-time (second entries))))
      (fiveam:is (null (projector--unsettled projector))))))

(fiveam:test a-message-from-another-channel-keeps-where-it-was-written
  (flet ((message (source)
           (list :message :seq 1 :time 4000000000 :role :user :content "x"
                          :operation-request (list :operation "channel"
                                                   :summary   "The Makefile reads well."
                                                   :message   (list :sender-name "review"
                                                                    :source      source
                                                                    :target      "B2Qweni"
                                                                    :kind        ':direct)))))
    (let ((projector (make-projector (make-transcript))))
      (setf (projector-channel projector) "B2Qweni")
      (let ((from-child (first (records->entries projector (list (message "C4puSYz")))))
            (from-here  (first (records->entries projector (list (message "B2Qweni"))))))
        (fiveam:is (string= "review" (user-entry-sender from-child)))
        (fiveam:is (string= "The Makefile reads well." (user-entry-text from-child)))
        (fiveam:is (equal "C4puSYz" (user-entry-origin from-child)))
        (fiveam:is (null (user-entry-origin from-here)))))))

(fiveam:test select-lisp-parenthesis-highlighting
  (fiveam:is (highlight--lisp-p "lisp" nil))
  (fiveam:is (highlight--lisp-p nil "src/view/window.lisp"))
  (fiveam:is (not (highlight--lisp-p "bash" "src/view/window.lisp"))))

(fiveam:test a-goal-record-states-the-goal-or-its-clearing
  (let ((goal (record-goal (list :goal :seq 9 :objective "Ship it." :status :paused :continuations 2
                                       :created-at 4000000000))))
    (fiveam:is (equal "Ship it." (getf goal :objective)))
    (fiveam:is (eq ':paused (getf goal :status)))
    (fiveam:is (eq ':goal (getf goal :kind)))
    (fiveam:is (eql 4000000000 (getf goal :created-at))))
  (fiveam:is (eq ':mission
                 (getf (record-goal (list :goal :seq 3 :kind :mission :objective "Port it." :status :active))
                       :kind)))
  ;; The record that Autolith writes for a cleared goal contains no goal.
  (fiveam:is (null (record-goal (list :goal :seq 10 :objective nil :status :cleared :continuations 0
                                            :created-at nil))))
  (fiveam:is (null (record-goal (list :goal :seq 11 :objective "" :status :active))))
  (fiveam:is (null (record-goal (list :goal :seq 12 :objective "Ship it." :status 7)))))

(fiveam:test the-newest-goal-record-is-the-one-with-the-highest-sequence
  (let ((early (list :goal :seq 4 :objective "First." :status :active))
        (late  (list :goal :seq 30 :objective "Second." :status :active))
        (other (list :message :seq 40 :role :user :content "x")))
    (fiveam:is (eq late (records-newest-goal (list early other late) nil)))
    ;; The newer goal is kept when a page of older history is read.
    (fiveam:is (eq late (records-newest-goal (list early other) late)))
    (fiveam:is (eq late (records-newest-goal (list late) early)))
    (fiveam:is (null (records-newest-goal (list other nil) nil)))))

(fiveam:test a-state-names-its-goal
  (let ((goal (portable-goal (portable-object "objective" "Ship it." "status" "active" "kind" "mission"
                                              "createdAt" 4000000000 "continuations" 1))))
    (fiveam:is (equal "Ship it." (getf goal :objective)))
    (fiveam:is (eq ':active (getf goal :status)))
    (fiveam:is (eq ':mission (getf goal :kind))))
  (fiveam:is (null (portable-goal ':null)))
  (fiveam:is (null (portable-goal nil)))
  ;; A state that has a goal member set to nil is different from a state without a goal member.
  (fiveam:is (portable-member-p (portable-object "goal" nil) "goal"))
  (fiveam:is (not (portable-member-p (portable-object "title" "x") "goal")))
  (fiveam:is (not (portable-member-p nil "goal"))))

(fiveam:test channels-beneath-a-channel-are-listed-under-their-parents
  (let ((rows (list (list :id "a" :parent "home")
                    (list :id "c" :parent "b" :title "grandchild")
                    (list :id "b" :parent "a" :title "child")
                    (list :id "d" :parent "a")
                    (list :id "e" :parent "other"))))
    (fiveam:is (equal '(("b" . 0) ("c" . 1) ("d" . 0))
                      (mapcar (lambda (row)
                                (cons (getf row :id) (getf row :depth)))
                              (channel-descendants "a" rows))))
    (fiveam:is (equal "grandchild" (getf (second (channel-descendants "a" rows)) :title)))
    (fiveam:is (null (channel-descendants "c" rows)))
    (fiveam:is (null (channel-descendants nil rows))))
  ;; Channels that are parents of each other are listed once.
  (fiveam:is (equal '("y")
                    (mapcar (lambda (row)
                              (getf row :id))
                            (channel-descendants "x" (list (list :id "x" :parent "y")
                                                           (list :id "y" :parent "x"))))))
  ;; Working channels are listed first among siblings.
  ;; Channels that are absent from the server are listed last.
  (fiveam:is (equal '("busy" "under-busy" "agents" "waits" "rests" "gone")
                    (mapcar (lambda (row)
                              (getf row :id))
                            (channel-descendants
                             "top"
                             (list (list :id "gone" :parent "top" :state ':absent)
                                   (list :id "rests" :parent "top" :state ':idle)
                                   (list :id "agents" :parent "top" :state ':idle :waiting-for-agents-p t)
                                   (list :id "waits" :parent "top" :state ':working :waiting-for-jobs-p t)
                                   (list :id "under-busy" :parent "busy" :state ':absent)
                                   (list :id "busy" :parent "top" :state ':working))))))
  (fiveam:is (channel-row-working-p (list :id "a" :state ':working)))
  (fiveam:is (not (channel-row-working-p (list :id "a" :state ':idle)))))

(fiveam:test a-result-read-before-its-call-settles-it-on-the-page-before
  (let* ((projector (make-projector (make-transcript)))
         (newer     (records->entries projector (nthcdr 3 *test-history*)))
         (older     (records->entries projector (subseq *test-history* 0 3))))
    (fiveam:is (equal '(assistant-entry notice-entry marker-entry) (mapcar #'type-of newer)))
    (fiveam:is (eq ':completed (tool-entry-status (third older))))
    (fiveam:is (string= "built" (tool-entry-output (third older))))
    (fiveam:is (null (projector--unsettled projector)))))

(fiveam:test edit-history-reconstructs-an-anchored-multiple-edit
  (let* ((uri     "workspace:sample")
         (header  (format nil "URI: ~A~%Revision: R1~%Visible lines: 4-6 of 20~%Elided: none~%Content:~%" uri))
         (body    (format nil "~6D:~A  old~%~6D:~A  ~%~6D:~A    next" 4 (cl-hashline:line-anchor "old")
                          5 (cl-hashline:line-anchor "") 6 (cl-hashline:line-anchor "  next")))
         (read    (make-instance 'tool-entry :name "resource.read" :status ':completed :output (concatenate 'string header body)))
         (edit    (make-instance 'tool-entry :name "resource.edit" :status ':completed
                                 :output    (format nil "Applied replace-lines 4-5; delete-lines 6-6.~%URI: ~A~%Revision: R2~%" uri)
                                 :arguments `(("base-revision" . "R1")
                                              ("operations" (("op" . "delete-lines") ("start-line" . 6) ("end-line" . 6))
                                                            (("op" . "replace-lines") ("start-line" . 3)
                                                             ("start-anchor" . ,(cl-hashline:line-anchor "old"))
                                                             ("end-line" . 5) ("content" . "new"))))))
         (entries (vector read edit)))
    (fiveam:is (equal (format nil "--- ~A~%+++ ~A~%@@ -4,2 +4,1 @@~%-old~%-~%+new~%@@ -6,1 +4,0 @@~%-  next~%" uri uri)
                      (edit-history--reconstruct edit entries 1)))
    (setf (tool-entry-patch edit) nil)
    (flet ((unavailable () (null (edit-history--reconstruct edit entries 1))))
      (setf (tool-entry-status edit) ':failed)
      (fiveam:is (unavailable))
      (setf (tool-entry-status edit) ':completed (tool-entry-output read) (concatenate 'string header (subseq body 0 5)))
      (fiveam:is (unavailable))
      (setf (tool-entry-output read) (concatenate 'string (substitute #\2 #\1 header) body))
      (fiveam:is (unavailable))
      (setf (tool-entry-output read) (concatenate 'string (substitute #\z #\w header) body))
      (fiveam:is (unavailable)))))

(fiveam:test native-edits-use-recorded-lines-and-resolved-coordinates
  "Test that an edit diff uses the recorded lines without an earlier file read."
  (let* ((arguments (autolith::json-object
                     "uri" "workspace:sample" "base-revision" "R1"
                     "operations" (vector (autolith::json-object "op" "delete-lines" "start-line" 6 "end-line" 6)
                                          (autolith::json-object "op" "replace-lines" "start-line" 3 "end-line" 5 "content" "new")
                                          (autolith::json-object "op" "insert-after" "line" 1 "content" "intro"))))
         (records   (list (list :id "call" :kind ':tool-call
                                :data (list :call-id "edit" :name "resource.edit" :arguments arguments
                                            :edited-lines '((:start 6 :lines ("last") :added-start nil)
                                                            (:start 4 :lines ("old" "") :added-start 5)
                                                            (:start 1 :lines nil :added-start 2))))
                          (list :id "result" :kind ':tool-result
                                :data (list :call-id "edit" :name "resource.edit" :status ':ok
                                            :text (format nil "Applied edits.~%URI: workspace:sample~%Revision: R2~%")))))
         (entry     (first (native-transcript-entries records))))
    (fiveam:is (equal (format nil "--- workspace:sample~%+++ workspace:sample~%@@ -1,0 +2,1 @@~%+intro~%@@ -4,2 +5,1 @@~%-old~%-~%+new~%@@ -6,1 +5,0 @@~%-last~%")
                      (tool-entry-patch entry)))))

(fiveam:test native-edits-handle-empty-files-and-empty-replacements
  "Test the zero-line coordinates of an empty file and a replacement with no added lines."
  (loop for (kind content preimage hunk) in
          `(("replace-empty" "new" (:start 0 :lines nil :added-start 1) ,(format nil "@@ -0,0 +1,1 @@~%+new~%"))
            ("replace-lines" "" (:start 1 :lines ("old") :added-start nil) ,(format nil "@@ -1,1 +0,0 @@~%-old~%")))
        for arguments = (autolith::json-object "operations" (vector (autolith::json-object "op" kind "content" content)))
        for entry = (first (native-transcript-entries
                            (list (list :id "call" :kind ':tool-call
                                        :data (list :call-id "edit" :name "resource.edit" :arguments arguments :edited-lines (list preimage)))
                                  (list :id "result" :kind ':tool-result
                                        :data (list :call-id "edit" :status ':ok
                                                    :text (format nil "Applied edit.~%URI: workspace:sample~%Revision: R2~%"))))))
        do (fiveam:is (equal (concatenate 'string (format nil "--- workspace:sample~%+++ workspace:sample~%") hunk)
                             (tool-entry-patch entry)))))


(fiveam:test native-evaluation-parts-retain-their-format-and-outcome
  "Test that evaluation output, values and terminal outcomes produce visible entries."
  (loop for (name format expected-type expected-tone) in
          '(("stdout" :plain output-entry nil)
            ("value" :lisp output-entry nil)
            ("value" :plain output-entry nil)
            ("handoff" :plain notice-entry :warning)
            ("no-values" :plain notice-entry :quiet)
            ("aborted" :plain notice-entry :warning)
            ("error" :plain notice-entry :failure))
        for entry = (first (native-transcript-entries
                            (list (list :id "evaluation" :kind ':output
                                        :data (list :name name :format format :text "result")))))
        do (fiveam:is (typep entry expected-type))
           (if expected-tone
               (progn
                 (fiveam:is (eq expected-tone (notice-entry-tone entry)))
                 (fiveam:is (equal "result" (notice-entry-text entry))))
               (progn
                 (fiveam:is (eq format (output-entry-format entry)))
                 (fiveam:is (equal "result" (output-entry-text entry)))))))


(fiveam:test native-channel-deliveries-use-their-semantic-origins
  "Test that message deliveries retain their channel and notifications use one line."
  (loop for (delivery origin) in '((:post "target") (:notice "source")
                                   (:subscription "target") (:mention "target"))
        for entry = (first (native-transcript-entries
                            (list (list :id "delivery" :kind ':message
                                        :data (list :role ':user :delivery delivery :author "@sam"
                                                    :channel-id "target" :source-channel-id "source"
                                                    :mentioned '((:label "@pat" :participant-id "p2"))
                                                    :text      "message body")))))
        do (if (typep entry 'user-entry)
               (progn
                 (fiveam:is (equal "source" (user-entry-origin entry)))
                 (fiveam:is (equal "target" (user-entry-recipient entry)))
                 (fiveam:is (equal "message body" (user-entry-text entry))))
               (progn
                 (fiveam:is (equal origin (notice-entry-channel entry)))
                 (fiveam:is (search "@sam" (notice-entry-text entry)))
                 (when (eq delivery ':mention)
                   (fiveam:is (search "@pat" (notice-entry-text entry))))))))
