(in-package #:aui)

;;;; -- Catalogue Tests --

(fiveam:def-suite catalogue
  :description "Tests for the graphical projection of server catalogue pages."
  :in          aui)

(fiveam:in-suite catalogue)

(fiveam:test catalogue-separates-display-order-from-durable-parentage
  (let* ((view  (make-catalogue-view :current "child"))
         (pages '((:revision 1 :topology-revision 1 :kind :full :offset 0 :next-offset 3
                   :records ((:kind :home :channel-id "inbox")
                             (:kind :workspace :key "workspace-a")
                             (:kind :channel :channel-id "parent" :depth 0)))
                  (:revision 1 :topology-revision 1 :kind :full :offset 3
                   :records ((:kind :channel :channel-id "child" :parent "elsewhere" :depth 1)
                             (:kind :status :channel-id "child" :state :running)))))
         (first (catalogue--read (lambda (request)
                                  (let ((page (pop pages)))
                                    (fiveam:is (eql (getf request :offset) (getf page :offset)))
                                    page))
                                nil)))
    (fiveam:is (catalogue-project view first t))
    (fiveam:is (equal '("inbox" "workspace-a" "parent" "child")
                     (mapcar (lambda (row) (or (getf row :id) (getf row :key))) (catalogue-view-entries view))))
    (let ((child (second (catalogue-view-channels view))))
      (fiveam:is (equal "elsewhere" (getf child :parent)))
      (fiveam:is (eq ':running (getf child :state))))
    (dolist (open-p '(nil t))
      (setf (gethash "workspace-a" (catalogue-view-folds view)) open-p)
      (catalogue-project view first t)
      (fiveam:is (= 2 (getf (find "workspace-a" (catalogue-view-entries view)
                                :key (lambda (row) (getf row :key)) :test #'equal)
                           :nested))))
    (let ((updated (catalogue--read
                    (lambda (request)
                      (fiveam:is (eql 1 (getf request :topology-revision)))
                      (fiveam:is (getf request :status-only-p))
                      '(:revision 2 :topology-revision 1 :kind :status :offset 0
                        :records ((:kind :status :channel-id "child" :state :idle))))
                    first)))
      (setf (gethash "parent" (catalogue-view-folds view)) nil)
      (fiveam:is (catalogue-project view updated t))
      (fiveam:is (not (find "child" (catalogue-view-entries view) :key (lambda (row) (getf row :id)) :test #'equal)))
      (let ((child (second (catalogue-view-channels view))))
        (fiveam:is (equal "elsewhere" (getf child :parent)))
        (fiveam:is (eq ':idle (getf child :state)))))))
