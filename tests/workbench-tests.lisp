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
