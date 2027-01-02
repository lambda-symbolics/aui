(in-package #:aui)

;;;; -- Document Tests --

(fiveam:def-suite document
  :description "Tests for the document, in which only the items near the view are laid out."
  :in          aui)

(fiveam:in-suite document)

(fiveam:test message-times-include-dates-after-24-hours
  "Test that message times include their date at 24 hours, including across a year boundary."
  (let ((time (encode-universal-time 0 59 23 31 12 2025)))
    (loop for (age expected) in '((0 "23:59")
                                  (86399 "23:59")
                                  (86400 "2025-12-31 23:59")
                                  (172800 "2025-12-31 23:59")
                                  (-60 "2025-12-31 23:59"))
          do (fiveam:is (equal expected (entries--clock time :now (+ time age)))))))

(fiveam:test structured-native-notice-blocks
  "Test that structured notices retain block content, inline actions and selectable cells."
  (let* ((inserted                nil)
         (*notice-insert-handler* (lambda (text) (setf inserted text)))
         (data                    '(:format :document :level :error :subject :prompt-cache
                                    :blocks ((:heading "Status")
                                             (:paragraph ("Read " (:kind :command :text "status" :action (:insert "(status)"))))
                                             (:fields (("Model" (:kind :model :text "mock-1"))))
                                             (:table :columns ("Name" "Count") :rows (("cached" "42")))
                                             (:list ((:state :done :text "ready" :detail "checked")))
                                             (:code :language :lisp :text "(+ 19 23)")
                                             (:markdown "**Details**")
                                             (:meter :label "Cache" :value 42 :maximum 100 :note "tokens"))))
         (entry                   (first (native-transcript-entries (list (list :id "document" :kind ':output :data data)))))
         (blocks                  (entry-blocks entry nil))
         (paragraph               (text-block-paragraph (second blocks)))
         (link                    (find-if #'span-link (paragraph-spans paragraph))))
    (fiveam:is (equal data (notice-entry-document entry)))
    (fiveam:is (eq ':failure (notice-entry-tone entry)))
    (fiveam:is (search "Model: mock-1" (notice-entry-text entry)))
    (fiveam:is (= 9 (length blocks)))
    (fiveam:is (equal "Read status" (paragraph-text paragraph)))
    (fiveam:is (typep (fourth blocks) 'table-block))
    (fiveam:is (equal "42" (paragraph-text (second (second (table-block-rows (fourth blocks)))))))
    (fiveam:is (typep (seventh blocks) 'code-block))
    (fiveam:is (equal "Cache: 42 of 100 (tokens)" (paragraph-text (text-block-paragraph (ninth blocks)))))
    (fiveam:is (functionp (span-link link)))
    (funcall (span-link link))
    (fiveam:is (equal "(status)" inserted))))

(fiveam:test permission-receipts-use-a-neutral-row
  "Test that permission confirmations are rendered as compact, neutral rows."
  (loop for mode in '(:ask :auto :sandboxed :full-access)
        for kind in '(:notice :output :notice :output)
        do (let* ((data   (autolith::application/permission-mode-document mode "Command permissions changed."))
                  (entry  (first (native-transcript-entries (list (list :id "permission" :kind kind :data data)))))
                  (blocks (entry-blocks entry nil)))
             (fiveam:is (eq ':quiet (notice-entry-tone entry)))
             (fiveam:is (= 1 (length blocks)))
             (fiveam:is (typep (first blocks) 'row-block)))))

(fiveam:test long-reports-open-with-complete-selectable-content
  "Test that long command results and notices expand without losing their text."
  (let* ((text (format nil "Report~%~{~A~%~}" (loop repeat 20 collect "one item")))
         (data (list :format ':document :blocks (list (list ':paragraph text)))))
    (dolist (entry (list (make-instance 'output-entry :text text)
                         (make-instance 'notice-entry :text text :heading "(report)")
                         (first (native-transcript-entries (list (list :id "r" :kind ':output :data data))))))
      (let* ((toggle (lambda () (setf (entry-expanded-p entry) (not (entry-expanded-p entry)))))
             (closed (entry-blocks entry toggle))
             (row    (first (last closed))))
        (fiveam:is (typep row 'row-block))
        (funcall (row-block-action row))
        (let ((opened (entry-blocks entry toggle)))
          (when (and (typep entry 'notice-entry) (notice-entry-heading entry))
            (fiveam:is (equal (notice-entry-heading entry) (paragraph-text (text-block-paragraph (first opened))))))
          (fiveam:is (search (string-right-trim '(#\Newline) text)
                             (format nil "~{~A~}" (mapcar (lambda (leaf) (paragraph-text (first leaf)))
                                                         (block-leaves (first (last opened))))))))
        (funcall (row-block-action row))
        (fiveam:is (= (length closed) (length (entry-blocks entry toggle))))))))

(fiveam:test follow-only-complete-mentions-in-prose
  (let* ((target                 nil)
         (*prose-mention-opener* (lambda (id) (setf target id)))
         (blocks                 (prose-blocks "**@sam**, x@sam @samuel `@sam` [@sam](https://example.org)"
                                               :mentions '((:label "@sam" :participant-id "p17"))))
         (spans                  (paragraph-spans (text-block-paragraph (first blocks))))
         (links                  (remove nil (mapcar #'span-link spans))))
    (fiveam:is (= 2 (length links)))
    (fiveam:is (equal "https://example.org" (second links)))
    (funcall (first links))
    (fiveam:is (equal "p17" target))))

(fiveam:test native-notice-documents-retain-text-styles-and-actions
  "Test that a semantic notice has selectable text and locally executable links."
  (let* ((inserted                nil)
         (*notice-insert-handler* (lambda (text) (setf inserted text)))
         (text                    "Saved **fact**: insert or visit")
         (entry                   (first (native-transcript-entries
                                          (list (list :id "notice" :kind ':notice
                                                      :data (list :name "operation" :label "Facts" :level ':success :text text
                                                                  :ranges '((:start 0 :end 5 :kind :success)
                                                                            (:start 6 :end 14 :kind :future-kind))
                                                                  :links  '((:start 16 :end 22 :insert-text "(facts)")
                                                                            (:start 26 :end 31 :url "https://example.org"))))))))
         (blocks                  (entry-blocks entry nil))
         (spans                   (paragraph-spans (row-block-paragraph (second blocks))))
         (links                   (remove nil (mapcar #'span-link spans))))
    (fiveam:is (eq ':success (notice-entry-tone entry)))
    (fiveam:is (equal "Facts" (paragraph-text (text-block-paragraph (first blocks)))))
    (fiveam:is (equal text (format nil "~{~A~}" (mapcar #'span-text spans))))
    (fiveam:is (equal *green* (text-style-color (span-style (first spans)))))
    (fiveam:is (= 2 (length links)))
    (funcall (first links))
    (fiveam:is (equal "(facts)" inserted))
    (fiveam:is (equal "https://example.org" (second links)))))

(defclass test-block (flow-block)
  ()
  (:documentation "A block without text.
The height of the block only depends on the width.
The block can be laid out without a display."))

(defmethod block-layout ((block test-block) width)
  "Return a height of a hundred units at a WIDTH of four hundred.
The height grows as WIDTH gets smaller."
  (floor 40000 width))

(defmethod block-paint ((block test-block) x y)
  "Draw nothing."
  (declare (ignore x y))
  nil)

(defclass test-entry (entry)
  ()
  (:documentation "An entry that is typeset as one test block."))

(defmethod entry-blocks ((entry test-entry) toggle)
  "Return a list of one test block."
  (declare (ignore toggle))
  (list (make-instance 'test-block)))

(-> test-document (integer) document)
(defun test-document (count)
  "Return a document of COUNT test entries.
The view is four hundred units tall, and the column is four hundred units wide.
The estimated height of an entry is equal to the real height."
  (let* ((transcript               (make-transcript))
         (document                 (make-document transcript))
         (*document-item-estimate* 100))
    (dotimes (index count)
      (transcript-append transcript (make-instance 'test-entry)))
    (setf (document--viewport document) (list 0 0 400 400))
    (document-sync document 400)
    document))

(-> test-laid-out (document) list)
(defun test-laid-out (document)
  "Return the indices of the items in DOCUMENT that have blocks."
  (loop for item across (document--items document)
        for index from 0
        when (item-blocks item)
          collect index))

(fiveam:test only-what-is-near-the-view-is-laid-out
  (let ((document (test-document 1000)))
    (fiveam:is (null (test-laid-out document)))
    (document--bring-near document)
    (fiveam:is (equal '(0 1 2 3 4 5 6 7) (test-laid-out document)))))

(fiveam:test items-far-from-the-view-keep-their-height-and-nothing-else
  (let ((document (test-document 1000)))
    (fiveam:is (= 100000 (document-content-height document)))
    (setf (document-scroll document) 50000)
    (document--bring-near document)
    (let ((laid (test-laid-out document)))
      (fiveam:is (member 500 laid))
      (fiveam:is (< (length laid) (+ 20 (* 2 *document-kept-items*))))
      (fiveam:is (null (member 0 laid)))
      (fiveam:is (null (member 999 laid))))
    (fiveam:is (= 100000 (document-content-height document)))
    ;; Scroll back to the start. The items there are laid out again.
    (setf (document-scroll document) 0)
    (document--bring-near document)
    (fiveam:is (member 0 (test-laid-out document)))
    (fiveam:is (null (member 500 (test-laid-out document))))))

(fiveam:test a-new-width-is-met-by-what-is-near-and-the-view-stays-on-what-it-showed
  (let ((document (test-document 1000)))
    (setf (document-following-p document) nil
          (document-scroll document)      50000)
    (document--bring-near document)
    ;; At half the width, the items that are laid out again are twice as tall.
    (document-sync document 200)
    (document--bring-near document)
    (let ((items (document--items document)))
      (fiveam:is (= 200 (item-height (aref items 500))))
      (fiveam:is (= 100 (item-height (aref items 0))))
      ;; The same entry is at the top of the view as before.
      (fiveam:is (= (item-top (aref items 500)) (document-scroll document))))))

(fiveam:test prose-input-is-not-a-file-addition
  (let* ((entry  (make-instance 'tool-entry :name "papercut.report" :status ':completed
                                :arguments '(("content" . "Clicking Retry closed the window.") ("tags" "UI" "Linux"))
                                :output    "Recorded."))
         (blocks (box-block-children (entries--tool-detail entry))))
    (fiveam:is (typep (first blocks) 'text-block))
    (fiveam:is (search "Clicking Retry" (paragraph-text (text-block-paragraph (first blocks)))))
    (fiveam:is (typep (third blocks) 'row-block))
    (let* ((document (make-document (make-transcript))))
      (setf (entry-expanded-p entry) t)
      (transcript-append (document-transcript document) entry)
      (funcall (row-block-action (third (box-block-children (second (document--entry-blocks document entry))))))
      (let ((fields (first (last (box-block-children (entries--tool-detail entry))))))
        (fiveam:is (some (lambda (leaf) (search "Linux" (paragraph-text (first leaf)))) (block-leaves fields)))))))

(fiveam:test a-failed-plan-shows-the-error-instead-of-a-checklist
  (let* ((entry  (make-instance 'tool-entry :name "plan.update" :status ':failed :expanded-p t
                                :output "Unknown step."))
         (detail (second (entry-blocks entry (constantly nil)))))
    (let ((report (first (box-block-children detail))))
      (fiveam:is (not (box-block-frame-p report)))
      (fiveam:is (equal '("Failed" "Unknown step.")
                        (mapcar (lambda (leaf) (paragraph-text (first leaf))) (block-leaves report)))))))

(fiveam:test bounded-tool-output-retains-the-final-diagnostic
  (let* ((message (format nil "Start~%~A~%Disk full" (make-string 20000 :initial-element #\a)))
         (preview (entries--preview message :lines 3)))
    (fiveam:is (uiop:string-prefix-p "Start" preview))
    (fiveam:is (uiop:string-suffix-p preview "Disk full"))
    (fiveam:is (search "omitted" preview))
    (fiveam:is (< (length preview) (length message)))))

(fiveam:test file-edit-disclosure-keeps-long-lines-out-of-the-closed-row
  "Test that a long edit opens completely and closes through the document action."
  (let* ((body       (format nil "@@ -1,1 +1,1 @@~%-~A~%+~A~%" (make-string 5000 :initial-element #\a) (make-string 5000 :initial-element #\b)))
         (patch      (format nil "--- workspace:notes.txt~%+++ workspace:notes.txt~%~A" body))
         (entry      (make-instance 'tool-entry :name "resource.edit" :status ':completed :patch patch
                                    :arguments '(("uri" . "workspace:notes.txt"))))
         (transcript (make-transcript))
         (document   (make-document transcript)))
    (transcript-append transcript entry)
    (let ((closed (document--entry-blocks document entry)))
      (fiveam:is (= 1 (length closed)))
      (fiveam:is (search "+1 −1" (row-block-trailing (first closed))))
      (funcall (row-block-action (first closed)))
      (fiveam:is (not (document-following-p document)))
      (let* ((opened (document--entry-blocks document entry))
             (detail (second opened)))
        (fiveam:is (entry-expanded-p entry))
        (fiveam:is (equal body (paragraph-text (first (first (block-leaves detail))))))
        (funcall (row-block-action (first opened))))
      (fiveam:is (= 1 (length (document--entry-blocks document entry))))
      (fiveam:is (equal patch (tool-entry-patch entry))))))

(fiveam:test native-edit-diff-disclosure
  "Test that one server diff covers two edits and that failures show the result instead."
  (let* ((operations (vector (autolith::json-object "op" "replace-lines" "start-line" 1 "end-line" 1 "content" "A")
                             (autolith::json-object "op" "delete-lines" "start-line" 3 "end-line" 3)))
         (arguments  (autolith::json-object "uri" "workspace:file" "operations" operations))
         (rows       '(((:strong "file")) nil ((:dim "1 ") (:remove "- ") (:remove-highlight "a"))
                       ((:dim "1 ") (:add "+ ") (:add-highlight "A"))
                       ((:plain "  b")) ((:dim "3 ") (:remove "- c"))))
         (receipt    (format nil "URI: workspace:file~%Revision: R2~%")))
    (flet ((open-edit (diff status text)
             (let* ((call    (list :name "resource.edit" :call-id "edit" :arguments arguments :edit-diff diff
                                   :edited-lines '((:start 1 :lines ("a") :added-start 1) (:start 3 :lines ("c")))))
                    (result  (list :call-id "edit" :status status :text text))
                    (records (cons (list :id 1 :kind ':tool-call :data call)
                                   (when status (list (list :id 2 :kind ':tool-result :data result)))))
                    (entry   (first (native-transcript-entries records))))
               (setf (entry-expanded-p entry) t)
               (entry-blocks entry (constantly nil)))))
      (let* ((blocks    (open-edit rows ':ok receipt))
             (paragraph (first (first (block-leaves (second blocks)))))
             (removed   (find "a" (paragraph-spans paragraph) :key #'span-text :test #'equal))
             (added     (find "A" (paragraph-spans paragraph) :key #'span-text :test #'equal)))
        (fiveam:is (= 2 (length blocks)))
        (fiveam:is (search "+1 −2" (row-block-trailing (first blocks))))
        (fiveam:is (equal (format nil "file~%~%1 - a~%1 + A~%  b~%3 - c") (paragraph-text paragraph)))
        (fiveam:is (equal *green* (text-style-color (span-style added))))
        (fiveam:is (equal *red* (text-style-color (span-style removed))))
        (fiveam:is (eq ':mono-bold (text-style-face (span-style removed)))))
      (let ((preview (open-edit rows nil nil)))
        (fiveam:is (eq ':spinner (row-block-mark (first preview))))
        (fiveam:is (search "1 + A" (paragraph-text (first (first (block-leaves (second preview))))))))
      (dolist (diff '(nil (nil) (((:add "x" :extra))) (((:unknown "x")))))
        (let ((body (first (first (block-leaves (second (open-edit diff ':ok receipt)))))))
          (fiveam:is (search "-a" (paragraph-text body)))
          (fiveam:is (search "-c" (paragraph-text body)))))
      (let ((blocks (open-edit rows ':error "revision mismatch")))
        (fiveam:is (eq ':cross (row-block-mark (first blocks))))
        (fiveam:is (some (lambda (leaf) (search "revision mismatch" (paragraph-text (first leaf))))
                         (block-leaves (second blocks))))))))

(fiveam:test incoming-messages-open-with-full-markdown
  "Test that a participant message links to its sender and opens with its code and links, then closes."
  (let* ((target                  nil)
         (*entry-channel-opener*  (lambda (identifier) (setf target identifier)))
         (*entry-channel-labeler* (lambda (identifier)
                                    (if (equal identifier "channel-b") "@recipient" identifier)))
         (text                    (format nil "## Review~%~%Use **the full message** and [the notes](https://example.org).~%~%```lisp~%(+ 20 22)~%```~%~%All details are here."))
         (entry                   (make-instance 'user-entry :sender "review" :origin "channel-a" :recipient "channel-b" :text text))
         (transcript              (make-transcript))
         (document                (make-document transcript)))
    (transcript-append transcript entry)
    (let ((closed (document--entry-blocks document entry)))
      (fiveam:is (typep (first closed) 'row-block))
      (fiveam:is (equal " to @recipient" (span-text (second (row-block-title (first closed))))))
      (funcall (span-link (first (row-block-title (first closed)))))
      (fiveam:is (equal "channel-a" target))
      (funcall (row-block-action (first closed)))
      (let* ((opened (document--entry-blocks document entry))
             (blocks (box-block-children (second opened)))
             (code   (find-if (lambda (block) (typep block 'code-block)) blocks)))
        (fiveam:is (equal "(+ 20 22)" (paragraph-text (code-block-paragraph code))))
        (fiveam:is (some (lambda (block)
                          (some (lambda (leaf)
                                  (find "https://example.org" (paragraph-spans (first leaf)) :key #'span-link :test #'equal))
                                (block-leaves block))) blocks))
        (fiveam:is (equal "All details are here." (paragraph-text (text-block-paragraph (first (last blocks))))))
        (funcall (row-block-action (first opened))))
      (fiveam:is (= (length closed) (length (document--entry-blocks document entry)))))))

(fiveam:test edited-source-has-syntax-inside-the-diff-gutters
  (let* ((patch (format nil "--- workspace:x.lisp~%+++ workspace:x.lisp~%@@ -1,1 +1,2 @@~%-(defun old () 1)~%+(defun new ()~%+  2)~%"))
         (parts (patch-spans patch :pathname "x.lisp")))
    (fiveam:is (equal patch (format nil "~{~A~}" (mapcar #'span-text parts))))
    (dolist (change (list (cons "-" *red*) (cons "+" *green*)))
      (let ((mark (find (first change) parts :key #'span-text :test #'equal)))
        (fiveam:is (and mark (equal (text-style-color (span-style mark)) (rest change))))))
    (fiveam:is (= 2 (count-if (lambda (part)
                                (and (search "defun" (span-text part)) (span-style part)
                                     (equal *plum* (text-style-color (span-style part))))) parts)))))

(fiveam:test shell-detail-is-command-and-output-not-capture-bookkeeping
  (let* ((entry  (make-instance 'tool-entry :name "shell.run" :status ':completed
                                :arguments '(("command" . "make test") ("description" . "test") ("async" . :false))
                                :output    "capture summary"
                                :details   '(:exit-code 0 :output-streams ((:stream :combined :complete-p t :head "ok")
                                                                           (:stream :stderr :complete-p t :head ""))
                                             :shell-logs ((:captures ((:reference "shell-log:example")))))))
         (blocks (box-block-children (entries--tool-detail entry))))
    (fiveam:is (= 2 (length blocks)))
    (fiveam:is (equal "make test" (paragraph-text (text-block-paragraph (first blocks)))))
    (fiveam:is (equal "ok" (paragraph-text (text-block-paragraph (second blocks)))))
    (setf (tool-entry-status entry) ':failed
          (tool-entry-details entry) '(:exit-code 2 :output-streams ((:stream :stdout :head "start")
                                                                     (:stream :stderr :head "before" :tail "after"
                                                                      :omitted-bytes 10))))
    (let ((blocks (box-block-children (entries--tool-detail entry))))
      (fiveam:is (equal (list "make test" "stdout" "start" "stderr" (format nil "before~%… 10 bytes omitted …~%after"))
                        (mapcar (lambda (leaf) (paragraph-text (first leaf))) (mapcan #'block-leaves blocks)))))
    (setf (tool-entry-details entry) (list :shell-invocation-diagnostic-p t)
          (tool-entry-output entry) "Could not start the shell.")
    (let ((failure (second (box-block-children (entries--tool-detail entry)))))
      (fiveam:is (equal '("Failed" "Could not start the shell.")
                        (mapcar (lambda (leaf) (paragraph-text (first leaf))) (block-leaves failure)))))))

(fiveam:test expanded-lisp-input-uses-the-shared-source-layout
  (let* ((sources    (list "(loop for file in (directory \"src/**/*.lisp\") for text = (uiop:read-file-string file) when (search \"defun\" text) collect (list file (length text)) finally (return :done))"
                           (format nil "(loop for n below 3~%      collect n)")
                           "(list #| a (nested #| comment |#) |# #'absent-package:item #.(error \"display only\") #\\( #1=(shared) #1#) ; trailing (("
                           "(loop for n below 10 collect (list n"
                           "(list :extra))"))
         (diagnostic (format nil "(loop   diagnostic)~%  unmatched ("))
         (entry      (make-instance 'tool-entry :name "lisp.eval" :status ':failed
                                    :arguments (list (cons "forms" sources)) :output diagnostic))
         (blocks     (box-block-children (entries--tool-detail entry))))
    (fiveam:is (equal sources (lisp-source-block-sources (first blocks))))
    (fiveam:is (lisp-source-block-align-values-p (first blocks)))
    (dolist (columns '(36 100 200))
      (let ((width (min columns *lisp-source-columns*)))
        (fiveam:is (string= (format nil "~{~A~^~%~}"
                                   (loop for source in sources
                                         for layout = (if (find #\Newline source)
                                                          source
                                                          (clinedi:lisp-source-layout source width))
                                         collect (lisp-layout:format-source layout)))
                           (lisp-source--layout (lisp-source-block-sources (first blocks)) columns :align-values-p t)))))
    (fiveam:is (equal (list "Failed" diagnostic)
                      (mapcar (lambda (leaf) (paragraph-text (first leaf))) (block-leaves (second blocks)))))))

(fiveam:test a-protected-folder-refusal-is-distinguished-from-other-tool-failures
  (let* ((report "resource.read failed: Path /example/private/notes.txt is denied by the folder blacklist.")
         (entry  (make-instance 'tool-entry :name "resource.read" :status ':failed :output report))
         (row    (first (entry-blocks entry (constantly nil)))))
    (fiveam:is (find "Blocked by folder policy" (row-block-title row) :key #'span-text :test #'equal))
    (setf (tool-entry-output entry) "resource.read failed: Permission denied.")
    (fiveam:is (not (entries--protected-path-refusal-p entry)))
    (setf (tool-entry-output entry) report (tool-entry-status entry) ':completed)
    (fiveam:is (not (entries--protected-path-refusal-p entry)))))
