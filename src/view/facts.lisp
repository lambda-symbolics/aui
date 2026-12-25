(in-package #:aui)

;;;; -- Facts --

(-> facts--button (t string function) button-block)
(defun facts--button (identifier label action)
  "Return a button with LABEL that calls ACTION."
  (make-instance 'button-block :identifier identifier :label label :action action :margin-bottom 10))

(-> facts--link (workbench string &key (:label string)) text-block)
(defun facts--link (workbench identifier &key (label identifier))
  "Return a link labelled LABEL that opens the fact IDENTIFIER."
  (make-text-block (list (make-span label (text-style ':label :color *blue*)
                                    :link (lambda () (facts-show-fact workbench identifier))))
                   :style (text-style ':label) :margin-bottom 6))

(-> facts--heading (string) text-block)
(defun facts--heading (text)
  "Return a section heading for TEXT."
  (panel--line text :style (text-style ':heading-2) :margin-bottom 8))

(-> facts--summary-card (workbench list) box-block)
(defun facts--summary-card (workbench item)
  "Return a fact card with a clickable title and its scope, status and exact reference."
  (panel--card
   (list (facts--link workbench (getf item :id) :label (or (getf item :title) (getf item :id)))
         (panel--card-head (list (string-downcase (symbol-name (getf item :status)))
                                (string-downcase (symbol-name (getf item :scope)))
                                (getf item :uri))))))

(-> facts--show-list (workbench list &key (:query string)) null)
(defun facts--show-list (workbench items &key (query ""))
  "Show fact summaries as cards with search and scope tabs."
  (let ((controls (list (facts--button ':facts-search "Search facts…"
                                      (lambda () (workbench-ask workbench "Search facts"
                                                               (lambda (text) (facts-show workbench :query text))
                                                               :initial query))))))
    (workbench-show-board
     workbench "Facts"
     (loop for (scope . label) in '((:all . "All") (:workspace . "Workspace") (:global . "Global") (:personal . "Personal"))
           for shown = (if (eq scope ':all) items (remove scope items :key (lambda (item) (getf item :scope)) :test-not #'eq))
           collect (list* label (length shown)
                          (append controls
                                  (when (plusp (length query)) (list (panel--line (format nil "Search: ~A" query))))
                                  (if shown (mapcar (lambda (item) (facts--summary-card workbench item)) shown)
                                      (panel--empty "No matching facts.")))))))
  nil)

(-> facts-show (workbench &key (:query string)) null)
(defun facts-show (workbench &key (query ""))
  "Browse the native facts visible to the current channel, narrowed by QUERY."
  (let ((session (workbench-session workbench)))
    (if session
        (panel--show-read workbench "Facts"
                          :read (lambda () (session-facts session :query query))
                          :show (lambda (items) (facts--show-list workbench items :query query)))
        (workbench-show-panel workbench "Facts" (panel--empty "Open a channel to browse its facts."))))
  nil)

(-> facts--proof (workbench list &key (:depth integer)) list)
(defun facts--proof (workbench tree &key (depth 0))
  "Return nested proof cards with links to premises, rule bindings, evidence and conflicts."
  (when tree
    (list
     (make-instance 'box-block :frame-p nil :padding-x (if (zerop depth) 0 16) :padding-y 4
                    :children
                    (append
                     (when (getf tree :claim)
                       (list (facts--link workbench (getf tree :claim) :label (or (getf tree :text) (getf tree :claim)))))
                     (list (panel--line (format nil "~(~A~) · ~(~A~)" (getf tree :status) (getf tree :applicability))))
                     (cond
                       ((getf tree :repeated)
                        (panel--empty "Shown above."))
                       ((getf tree :more)
                        (panel--empty "Open the premise to continue."))
                       (t
                        (append
                         (loop for support in (getf tree :supports)
                               collect (panel--card
                                        (list (panel--line (format nil "~(~A~) · ~(~A~)" (getf support :state) (getf support :basis)))
                                              (panel--line (getf support :text "") :style (text-style ':small)))))
                         (loop for rule in (getf tree :justifications)
                               append (append
                                       (list (panel--line (format nil "Derived by ~A" (autolith::knowledge-justification-label rule))
                                                          :style (text-style ':label-bold)))
                                       (loop for binding in (getf rule :bindings)
                                             collect (panel--line (format nil "~A = ~A" (getf binding :name) (getf binding :text))))
                                       (loop for premise in (getf rule :premises)
                                             append (facts--proof workbench premise :depth (1+ depth)))))
                         (loop for identifier in (getf tree :conflicts)
                               collect (facts--link workbench identifier :label (format nil "Conflicts with ~A" identifier)))))))))))

(-> facts--source (list) box-block)
(defun facts--source (source)
  "Return a card with the assessed source, its quote and its validation note."
  (multiple-value-bind (label quote note) (autolith::fact-resource--source-parts source)
    (panel--card (append (list (panel--line label :style (text-style ':label-bold)))
                        (when quote (prose-blocks quote :style (text-style ':small)))
                        (when note (list (panel--line note)))))))

(-> facts--forget (workbench list) null)
(defun facts--forget (workbench fact)
  "Confirm retraction of FACT, submit its observed revision and display the dependent impact."
  (let ((session (workbench-session workbench)))
    (workbench-pick
     workbench (list (make-choice :label "Cancel" :value ':cancel)
                     (make-choice :label "Forget this fact" :value ':forget))
     (lambda (choice)
       (when (eq choice ':forget)
         (panel--show-read
          workbench "Forget fact"
          :read (lambda () (session-fact-forget session fact))
          :show (lambda (result)
                  (workbench-show-panel
                   workbench "Forget fact"
                   (append (list (panel--line "Fact forgotten."))
                           (when (getf result :dependents)
                             (cons (facts--heading "Dependent facts")
                                   (loop for item in (getf result :dependents)
                                         collect (facts--link workbench (getf item :id) :label (getf item :title)))))
                           (loop for change in (getf result :changes)
                                 collect (panel--line (or (getf change :text) (getf change :from) "A dependent fact changed.")))))))))
     :title "Forget this fact?"))
  nil)

(-> facts--detail (workbench list) list)
(defun facts--detail (workbench fact)
  "Return the fact content, assessed evidence, proof, dependents and guarded retraction control."
  (let ((assessment (getf fact :assessment)))
    (append
     (list (facts--button ':facts-back "Browse facts" (lambda () (facts-show workbench)))
           (facts--heading (getf fact :label (getf fact :id)))
           (panel--card-head (list (string-downcase (symbol-name (getf fact :status)))
                                  (string-downcase (symbol-name (getf fact :scope))) (getf fact :uri))))
     (when (getf assessment :summary) (list (panel--line (getf assessment :summary))))
     (prose-blocks (or (getf fact :content) "") :style (text-style ':body))
     (when (getf fact :proposition-text)
       (list (facts--heading "Proposition") (panel--line (getf fact :proposition-text) :style (text-style ':code))))
     (when (getf assessment :sources)
       (cons (facts--heading "Sources") (mapcar #'facts--source (getf assessment :sources))))
     (when (getf assessment :premises)
       (cons (facts--heading "Premises")
             (loop for item in (getf assessment :premises)
                   collect (facts--link workbench (getf item :id)
                                        :label (format nil "~A · ~(~A~)" (getf item :id) (getf item :outcome))))))
     (when (getf fact :proof) (cons (facts--heading "Proof") (facts--proof workbench (getf fact :proof))))
     (when (getf fact :dependents)
       (cons (facts--heading "Relied on by")
             (loop for item in (getf fact :dependents)
                   collect (facts--link workbench (getf item :id) :label (getf item :title)))))
     (when (getf fact :tags) (list (panel--line (format nil "Tags: ~{~A~^, ~}" (getf fact :tags)))))
     (when (getf fact :editable-p)
       (list (facts--button ':fact-forget "Forget fact…" (lambda () (facts--forget workbench fact))))))))

(-> facts--show-result (workbench list) null)
(defun facts--show-result (workbench result)
  "Show a resolved fact, an ambiguity picker or a missing-fact panel."
  (case (getf result :status)
    (:found
     (workbench-show-panel workbench "Fact" (facts--detail workbench (getf result :fact))))
    (:ambiguous
     (workbench-pick workbench
                     (loop for item in (getf result :items)
                           collect (make-choice :label (getf item :title) :detail (getf item :uri) :value (getf item :id)))
                     (lambda (identifier) (facts-show-fact workbench identifier)) :title "Choose a fact"))
    (otherwise
     (workbench-show-panel workbench "Fact"
                           (append (panel--empty (format nil "No fact matches ~S." (getf result :reference)))
                                   (list (facts--button ':facts-back "Browse facts" (lambda () (facts-show workbench))))))))
  nil)

(-> facts-show-fact (workbench string) null)
(defun facts-show-fact (workbench reference)
  "Inspect REFERENCE in a native fact panel with evidence and linked proofs."
  (let ((session (workbench-session workbench)))
    (if session
        (panel--show-read workbench "Fact" :read (lambda () (session-fact session reference))
                          :show                  (lambda (result) (facts--show-result workbench result)))
        (workbench-show-panel workbench "Fact" (panel--empty "Open a channel to inspect its facts."))))
  nil)

(-> facts-handle-command (workbench string) boolean)
(defun facts-handle-command (workbench text)
  "Handle literal facts, fact and why forms locally. Return true for a recognized command."
  (let ((form (autolith::application-client--read-invocation text)))
    (when (and form (member (symbol-name (first form)) '("facts" "fact" "why") :test #'string-equal))
      (let ((name (symbol-name (first form))) (arguments (rest form)))
        (cond
          ((or (null arguments) (and (null (rest arguments)) (stringp (first arguments))))
           (if (or (string-equal name "facts") (null arguments))
               (facts-show workbench :query (or (first arguments) ""))
               (facts-show-fact workbench (first arguments))))
          (t
           (setf (workbench-notice workbench) (format nil "use (~(~A~)) or (~(~A~) \"~A\")" name name
                                                                    (if (string-equal name "facts") "QUERY" "ID"))))))
      t)))
