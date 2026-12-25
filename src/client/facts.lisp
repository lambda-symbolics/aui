(in-package #:aui)

;;;; -- Native Facts --

(-> session-facts (session &key (:query string) (:scope keyword)) list)
(defun session-facts (session &key (query "") (scope ':all))
  "Return every visible fact summary that matches QUERY and SCOPE. Read all continuation pages."
  (loop with items = nil
        for offset = 0 then next
        for page = (session--call session ':facts (list :query query :scope scope :offset offset :limit 100))
        for next = (getf page :next-offset)
        do (setf items (nconc items (copy-list (getf page :items))))
        unless next return items))

(-> session-fact (session string) list)
(defun session-fact (session reference)
  "Resolve the exact visible REFERENCE or a case-sensitive identifier prefix. Return a detail, ambiguous summaries or a missing result."
  (let* ((items   (session-facts session))
         (exact   (find-if (lambda (item)
                             (or (equal reference (getf item :id)) (equal reference (getf item :uri))))
                           items))
         (matches (if exact (list exact)
                      (remove-if-not (lambda (item) (uiop:string-prefix-p reference (getf item :id))) items))))
    (cond
      ((null matches)
       (list :status ':missing :reference reference))
      ((rest matches)
       (list :status ':ambiguous :reference reference :items matches))
      (t
       (list :status ':found :fact (session--call session ':fact-get (list :fact-id (getf (first matches) :id))))))))

(-> session-fact-forget (session list) list)
(defun session-fact-forget (session fact)
  "Retract the observed editable FACT at its exact revision and return the dependent impact."
  (session--call session ':fact-forget (list :fact-id (getf fact :id) :revision (getf fact :revision))))
