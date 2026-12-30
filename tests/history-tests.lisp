(in-package #:aui)

;;;; -- History Tests --

(fiveam:def-suite history
  :description "Tests for merging native history pages and live transcript updates."
  :in          aui)

(fiveam:in-suite history)

(fiveam:test overlapping-pages-and-live-records-share-one-order
  (let* ((live  '((:id "c" :order (3 0)) (:id "d" :order (3 1))))
         (page  '((:id "a" :order (1 0)) (:id "c" :order (3 0)) (:id "b" :order (2 0))))
         (rows  (native-transcript--merge live page))
         (final (native-transcript-update rows '(:op :replace :remove-ids ("c" "d")
                                                 :records ((:id "e" :order (3 0)))))))
    (flet ((ids (records)
             (mapcar (lambda (record) (getf record :id)) records)))
      (fiveam:is (equal '("a" "b" "e") (ids final)))
      (fiveam:is (equal '("a" "b" "c" "d") (ids rows))))))

(fiveam:test streaming-offsets-count-characters-including-discarded-text
  (let* ((rows '((:id "a" :data (:text "αβ" :start 4 :end 6))))
         (next (native-transcript-update rows '(:op :append :id "a" :offset 6 :text "γδ" :retain-from 5)))
         (data (getf (first next) :data)))
    (fiveam:is (equal "βγδ" (getf data :text)))
    (fiveam:is (= 5 (getf data :start)))
    (fiveam:is (= 8 (getf data :end)))
    (fiveam:signals native-transcript-gap
      (native-transcript-update next '(:op :append :id "a" :offset 6 :text "δ")))
    (fiveam:signals native-transcript-gap
      (native-transcript-update next '(:op :append :id "b" :offset 0 :text "δ")))))

(fiveam:test yield-notices-show-the-author-and-the-positive-counts
  (let* ((records '((:id "a" :kind :notice :data (:name "yield" :text "" :author "review" :live-agent-count 1 :live-job-count nil))
                    (:id "b" :kind :notice :data (:name "yield" :text "" :author "build" :live-agent-count 2 :live-job-count 1))
                    (:id "c" :kind :notice :data (:name "yield" :text "" :live-job-count 3))
                    (:id "d" :kind :notice :data (:name "yield" :text "" :live-job-count 0))))
         (reply   (autolith-protocol:world-frame-decode
                    (autolith-protocol:world-frame-encode (list :reply :result records))))
         (notices (native-transcript-entries (getf (rest reply) :result))))
    (fiveam:is (loop for notice in notices for author in '("review" "build" "the agent")
                    always (search author (notice-entry-text notice))))
    (fiveam:is (search "1 agent" (notice-entry-text (first notices))))
    (fiveam:is (search "2 agents and 1 job" (notice-entry-text (second notices))))
    (fiveam:is (search "3 jobs" (notice-entry-text (third notices))))))

(fiveam:test paging-in-a-call-joins-its-nested-arguments-to-the-result
  (let* ((result '(:id "r" :order (3 0) :kind :tool-result
                   :data (:call-id ("scope" "c") :name "procedure.run" :status :error :text "failed")))
         (params (autolith::json-object "targets" (vector "app" nil (autolith::json-false))))
         (args   (autolith::json-object "id" "build" "arguments" params))
         (call   (list :id "t" :order '(2 0) :kind ':tool-call
                       :data (list :call-id '("scope" "c") :name "procedure.run" :arguments args)))
         (page   (getf (rest (autolith-protocol:world-frame-decode
                              (autolith-protocol:world-frame-encode (list :reply :result (list call))))) :result))
         (rows   (native-transcript--merge (list result) page))
         (items  (native-transcript-entries rows))
         (entry  (first items)))
    (fiveam:is (= 1 (length items)))
    (fiveam:is (equal "build" (tool-entry-procedure-name entry)))
    (fiveam:is (equal '(("targets" "app" :null :false)) (tool-entry-arguments entry)))
    (fiveam:is (eq ':failed (tool-entry-status entry)))
    (fiveam:is (equal "failed" (tool-entry-output entry)))))

(fiveam:test shell-completion-joins-the-handoff-when-it-enters-the-page
  (let* ((handoff '(:id "r" :kind :tool-result :data (:call-id "c" :job-id "j" :name "shell.run" :status :ok)))
         (finish  '(:id "f" :kind :notice
                    :data (:name "job-completion" :label "shell.run" :job-id "j" :status "failure" :text "exit 2"
                           :details (:output-streams ((:stream :stdout :head "a" :tail "b" :omitted-bytes 42)
                                                      (:stream :stderr :head "err" :tail "" :omitted-bytes 0))))))
         (notice  (first (native-transcript-entries (list finish))))
         (entries (native-transcript-entries (list handoff finish)))
         (tool    (first entries))
         (streams (getf (tool-entry-details tool) :output-streams)))
    (fiveam:is (eq ':running (tool-entry-status (first (native-transcript-entries (list handoff))))))
    (fiveam:is (= 1 (length entries)))
    (fiveam:is (eq ':failed (tool-entry-status tool)))
    (fiveam:is (equal (notice-entry-shell-details notice) (tool-entry-details tool)))
    (fiveam:is (equal '(:stdout :stderr) (mapcar (lambda (item) (getf item :stream)) streams)))
    (fiveam:is (= 42 (getf (first streams) :omitted-bytes)))))

(fiveam:test tool-results-include-the-public-details-and-text
  (loop for (name status details) in '(("shell.run" :ok (:output-streams ((:stream :combined :head "a" :tail "b" :omitted-bytes 1))))
                                       ("resource.edit" :ok (:resource-edit (:delimiter-warning-p t)))
                                       ("lisp.eval" :error (:evaluation (:backtrace "frame"))))
        for data = (list :call-id "c" :name name :status status :text "result" :details details)
        for entry = (first (native-transcript-entries (list (list :id "r" :kind ':tool-result :data data))))
        do (fiveam:is (equal details (tool-entry-details entry)))
           (fiveam:is (equal "result" (tool-entry-output entry)))))

(fiveam:test native-learn-results-keep-failures-visible
  (flet ((call (id namespace)
           (list :id id :kind ':tool-call
                 :data (list :name "learn" :call-id id :arguments (autolith::json-object "namespace" namespace)))))
    (let* ((records (list (call "a" "shell") (call "b" "lisp") (call "c" "unknown")
                          '(:id "r1" :kind :tool-result :data (:call-id "a" :name "learn" :status :ok))
                          '(:id "r2" :kind :tool-result :data (:call-id "c" :name "learn" :status :error :text "failed"))))
           (entries (native-transcript-entries records)))
      (fiveam:is (equal '(schemas-entry tool-entry) (mapcar #'type-of entries)))
      (fiveam:is (equal '("shell" "lisp") (schemas-entry-names (first entries))))
      (fiveam:is (eq ':failed (tool-entry-status (second entries))))
      (fiveam:is (equal "failed" (tool-entry-output (second entries)))))))
