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

(fiveam:test paging-in-a-call-joins-its-nested-arguments-to-the-result
  (let* ((result '(:id "r" :order (3 0) :kind :tool-result
                   :data (:call-id ("scope" "c") :name "procedure.run" :status :error :text "failed")))
         (call   '(:id "t" :order (2 0) :kind :tool-call
                   :data (:call-id ("scope" "c") :name "procedure.run"
                          :arguments (:object ("id" "build") ("arguments" (:object ("targets" (:array "app" "lib"))))))))
         (rows   (native-transcript--merge (list result) (list call)))
         (items  (native-transcript-entries rows))
         (entry  (first items)))
    (fiveam:is (= 1 (length items)))
    (fiveam:is (equal "build" (tool-entry-procedure-name entry)))
    (fiveam:is (equal '(("targets" "app" "lib")) (tool-entry-arguments entry)))
    (fiveam:is (eq ':failed (tool-entry-status entry)))
    (fiveam:is (equal "failed" (tool-entry-output entry)))))
