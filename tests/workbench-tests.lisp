(in-package #:aui)

;;;; -- Workbench Tests --

(fiveam:def-suite workbench
  :description "Tests for partial channel state in the window."
  :in          aui)

(fiveam:in-suite workbench)

(fiveam:test apply-partial-channel-state
  (let ((workbench (make-instance 'workbench)))
    (workbench--native-state workbench '(:turn-state :running :turn-token "turn-1" :model "model-1"))
    (workbench--native-state workbench '(:queue (:queued 2 :steering 1)))
    (fiveam:is (workbench-working-p workbench))
    (fiveam:is (eq ':running (getf (workbench-status workbench) :state)))
    (fiveam:is (equal "turn-1" (getf (workbench-status workbench) :turn-token)))
    (fiveam:is (equal "model-1" (portable-get (workbench-state workbench) "model")))
    (fiveam:is (equal '(:queued 2 :steering 1) (workbench--pending-counts workbench)))
    (workbench--native-state workbench '(:turn-state :idle :turn-token nil :model nil :queue (:queued 0 :steering 0)))
    (fiveam:is (eq ':idle (getf (workbench-status workbench) :state)))
    (fiveam:is (null (getf (workbench-status workbench) :turn-token)))
    (fiveam:is (null (portable-get (workbench-state workbench) "model")))
    (fiveam:is (null (workbench-waiting workbench)))))

(fiveam:test native-messages-retain-authors-across-state-and-transcript-order
  "Test that agent names are shown for both attachment event orders."
  (dolist (state-first-p '(nil t))
    (let ((workbench (make-instance 'workbench))
          (state     '(:agent-name "builder" :annealing-progress (:phase "review" :completed 1 :total 2 :status :running))))
      (setf (workbench-document workbench) (make-document (workbench-transcript workbench)))
      (when state-first-p (workbench--native-state workbench state))
      (workbench--native-transcript
       workbench '(:records ((:id "a" :kind :message :data (:role :assistant :text "one"))
                             (:id "b" :kind :message :data (:role :assistant :author "reviewer" :text "two")))))
      (unless state-first-p (workbench--native-state workbench state))
      (fiveam:is (equal '("builder" "reviewer")
                        (map 'list #'assistant-entry-author (transcript-entries (workbench-transcript workbench)))))
      (fiveam:is (equal "review" (portable-get (portable-get (workbench-state workbench) "annealingProgress") "phase")))
      (workbench--native-state workbench '(:annealing-progress nil))
      (fiveam:is (null (portable-get (workbench-state workbench) "annealingProgress"))))))


(fiveam:test delete-command-is-intercepted-before-first-submission
  (let ((workbench (make-instance 'workbench)))
    (fiveam:is (workbench-submit workbench "(delete)" :start-p t))
    (fiveam:is (null (workbench--first-submission workbench)))))

(fiveam:test only-the-current-deletion-result-settles-the-request
  (let ((workbench (make-instance 'workbench))
        (request   (list ':delete-channel)))
    (setf (workbench--deletion workbench) request)
    (workbench--result-event
     workbench (make-instance 'result-event :request (copy-list request) :outcome ':ok))
    (fiveam:is (eq request (workbench--deletion workbench)))
    (workbench--result-event
     workbench (make-instance 'result-event :request request :outcome ':ok
                                            :value '(:status :deleted :source "source" :target "target"
                                                     :operation-id "op-1")))
    (fiveam:is (null (workbench--deletion workbench)))))

(fiveam:test deletion-close-correlation-does-not-confirm-success
  (dolist (kind '(:matching :different :transport))
    (let ((workbench (make-instance 'workbench))
          (request   (list ':delete-channel))
          (report    "Native transport was lost."))
      (setf (workbench--deletion workbench) request
            (workbench-attachment workbench) ':attached)
      (workbench--attachment-event
       workbench (make-instance 'attachment-event :state ':closed
                                :detail                  (when (eq kind ':transport) report)
                                :deletion-request        (case kind
                                                           (:matching
                                                            request)
                                                           (:different
                                                            (copy-list request)))))
      (fiveam:is (eq request (workbench--deletion workbench)))
      (fiveam:is (eq (if (eq kind ':different) ':attached ':closed)
                     (workbench-attachment workbench))))))

(fiveam:test deletion-refusal-before-or-after-the-provisional-close
  (dolist (close-first-p '(nil t))
    (let* ((workbench (make-instance 'workbench))
           (request   (list ':delete-channel))
           (report    "The server refused Delete.")
           (close     (make-instance 'attachment-event :state ':closed :deletion-request request))
           (result    (make-instance 'result-event :request request :outcome ':condition :report report)))
      (setf (workbench--deletion workbench) request
            (workbench-attachment workbench) ':attached)
      (when close-first-p
        (workbench--attachment-event workbench close))
      (workbench--result-event workbench result)
      (unless close-first-p
        (workbench--attachment-event workbench close))
      (fiveam:is (eq ':closed (workbench-attachment workbench)))
      (fiveam:is (null (workbench--deletion workbench)))
      (fiveam:is (stringp (workbench-failure workbench))))))

(fiveam:test unread-count-follows-focus-and-channel-changes
  "Test that the window reports new activity once and clears it on reading or closing."
  (let* ((world     (make-instance 'world))
         (workbench (make-instance 'workbench :world world :launch (make-instance 'launch) :queue (make-ui-queue)))
         (counts    nil))
    (setf (workbench-unread-callback workbench) (lambda (count) (push count counts))
          (world-current-channel world) "one")
    (flet ((publish (one two)
             (setf (world--catalogue-latest world)
                   (list (make-catalogue-snapshot
                          :topology '((:kind :workspace :key "a")
                                      (:kind :channel :channel-id "one" :depth 0)
                                      (:kind :channel :channel-id "two" :depth 0))
                          :statuses (list (list :channel-id "one" :message-count one)
                                          (list :channel-id "two" :message-count two)))))))
      (publish 10 5)
      (workbench-drain workbench)
      (fiveam:is (null counts))
      (publish 12 6)
      (workbench-drain workbench)
      (workbench-drain workbench)
      (fiveam:is (equal '(3) counts))
      (workbench--native-state workbench '(:title "First"))
      (fiveam:is (equal "(3) First - Autolith" (workbench--window-title workbench)))
      (world-refresh world :focused-p t)
      (workbench--report-unread workbench)
      (fiveam:is (equal '(1 3) counts))
      (setf (world-current-channel world) "two")
      (workbench--native-state workbench '(:title "Second"))
      (workbench-drain workbench)
      (fiveam:is (equal "Second - Autolith" (workbench--window-title workbench)))
      (publish 13 6)
      (workbench-drain workbench)
      (workbench-close workbench)
      (workbench-close workbench)
      (fiveam:is (equal '(0 1 0 1 3) counts)))))
