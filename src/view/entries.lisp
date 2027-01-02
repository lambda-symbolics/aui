(in-package #:aui)

;;;; -- Entries as Blocks --

(defparameter *tool-preview-keys*
  '("command" "forms" "form" "uri" "path" "query" "pattern" "patterns" "url" "system" "name" "task" "text")
  "A list of the argument names that are tried in order for the one-line preview of a tool call.")

(defvar *entry-channel-labeler* nil
  "A function that returns an agent name for a channel address, or NIL.
A NIL address refers to the current channel.")

(defparameter *output-preview-lines* 14
  "The number of lines shown from the detail of an opened notice.")

(defparameter *output-open-lines* 200
  "The number of lines shown from the result of an opened tool call.")

(defgeneric entry-blocks (entry toggle)
  (:documentation "Return the blocks that draw ENTRY. TOGGLE is a function of no arguments that opens or closes the detail of the entry."))

(-> entries--value-text (t) string)
(defun entries--value-text (value)
  "Return the decoded JSON VALUE as text on one line."
  (cond
    ((stringp value)
     value)
    ((eq value ':false)
     "false")
    ((eq value ':null)
     "null")
    ((eq value t)
     "true")
    ((and (consp value) (consp (first value)) (stringp (first (first value))))
     (format nil "{~{~A~^, ~}}"
             (mapcar (lambda (member)
                       (format nil "~A: ~A" (first member) (entries--value-text (rest member))))
                     value)))
    ((listp value)
     (format nil "~{~A~^, ~}" (mapcar #'entries--value-text value)))
    (t
     (princ-to-string value))))

(-> entries--one-line (string) string)
(defun entries--one-line (text)
  "Return TEXT with every run of whitespace replaced by one space. Line breaks count as whitespace."
  (let ((result  (make-string-output-stream))
        (space-p nil))
    (loop for character across (string-trim '(#\Space #\Newline #\Tab #\Return) text)
          do (if (member character '(#\Space #\Newline #\Tab #\Return))
                 (setf space-p t)
                 (progn
                   (when space-p
                     (write-char #\Space result)
                     (setf space-p nil))
                   (write-char character result))))
    (get-output-stream-string result)))

(-> tool-entry-preview (tool-entry) string)
(defun tool-entry-preview (entry)
  "Return the recipient of a channel send, or a one-line preview of other tool arguments."
  (let ((arguments (tool-entry-arguments entry)))
    (when (equal (tool-entry-name entry) "channel.send")
      (let ((channel (portable-string (rest (assoc "channel" arguments :test #'string=)))))
        (return-from tool-entry-preview
          (format nil "to ~A" (if *entry-channel-labeler*
                                  (funcall *entry-channel-labeler* channel)
                                  (or channel "current channel"))))))
    (let ((member (or (loop for key in *tool-preview-keys*
                            for found = (assoc key arguments :test #'string=)
                            when found
                              do (return found))
                      (first arguments))))
      (if member
          (entries--one-line (entries--value-text (rest member)))
          ""))))

(-> entries--duration (real) string)
(defun entries--duration (seconds)
  "Return SECONDS as a readable duration, such as 0.4s, 12s or 3m 05s."
  (cond
    ((< seconds 10)
     (format nil "~,1Fs" seconds))
    ((< seconds 60)
     (format nil "~Ds" (round seconds)))
    (t
     (multiple-value-bind (minutes rest) (floor (round seconds) 60)
       (format nil "~Dm ~2,'0Ds" minutes rest)))))

(-> entries--clock (integer &key (:now integer)) string)
(defun entries--clock (universal-time &key (now (get-universal-time)))
  "Return the local time of UNIVERSAL-TIME, with its date unless it is less than 24 hours before NOW."
  (multiple-value-bind (second minute hour day month year) (decode-universal-time universal-time)
    (declare (ignore second))
    (if (and (<= universal-time now) (< (- now universal-time) 86400))
        (format nil "~2,'0D:~2,'0D" hour minute)
        (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day hour minute))))


;;;; -- Messages --

(defvar *entry-channel-opener* nil
  "A function that takes the identifier of a channel and shows that channel, or NIL.

If it is NIL, messages and notices do not lead to the channel they came from.")

(defvar *entry-image-preview* nil
  "A function that returns a local pathname, failure report and retry action for an image descriptor, or NIL.")

(-> entries--image-attachment-blocks (user-entry) list)
(defun entries--image-attachment-blocks (entry)
  "Return image previews or loading and retry controls for the attachments of ENTRY."
  (loop for image in (user-entry-image-attachments entry)
        for preview = (when *entry-image-preview* (funcall *entry-image-preview* image))
        for pathname = (getf preview :pathname)
        collect (if pathname
                    (make-instance 'image-block :pathname pathname :margin-bottom 8)
                    (make-text-block
                     (list (make-span (if (getf preview :report) "Image unavailable. Retry" "Loading image…")
                                      (text-style ':label :color (if (getf preview :report) *red* *blue*))
                                      :link (getf preview :retry)))
                     :margin-bottom 8))))

(-> entries--message-body (user-entry) list)
(defun entries--message-body (entry)
  "Return the blocks of the message ENTRY. The images come first, then the text.

The text is Markdown, and the line breaks in it are kept."
  (let ((text (user-entry-text entry)))
    (append
     (mapcar (lambda (pathname)
               (make-instance 'image-block :pathname pathname :margin-bottom 8))
             (user-entry-images entry))
     (entries--image-attachment-blocks entry)
     (when (plusp (length text))
       (let ((blocks (prose-blocks text :breaks-p t :mentions (entry-mentions entry))))
         (when blocks
           (setf (block-margin-top (first blocks))           0
                 (block-margin-bottom (first (last blocks))) 0))
         blocks)))))

(defclass entry-footer-block (flow-block)
  ((entry
    :initarg       :entry
    :reader        entry-footer-block-entry
    :type          entry
    :documentation "The message or answer above the footer.")
   (copy-action
    :initarg       :copy-action
    :reader        entry-footer-block-copy-action
    :type          function
    :documentation "The action that copies the original text.")
   (align
    :initarg       :align
    :initform      ':left
    :reader        entry-footer-block-align
    :type          (member :left :right)
    :documentation "The alignment of the timestamp."))
  (:documentation "A small timestamp and copy icon beneath a message or answer."))

(defmethod block-layout ((block entry-footer-block) width)
  "Return the height of the timestamp and copy control."
  (declare (ignore width))
  24)

(defmethod block-paint ((block entry-footer-block) x y)
  "Draw the recorded time and a right-aligned copy icon."
  (let* ((entry   (entry-footer-block-entry block))
         (style   (text-style ':meta))
         (clock   (if (entry-time entry) (entries--clock (entry-time entry)) ""))
         (copy-w  (min 24 (block-width block)))
         (copy-x  (+ x (- (block-width block) copy-w)))
         (clock-w (max 0 (- copy-x x 8)))
         (copy-id (list ':copy-entry (entry-identifier entry)))
         (hot-p   (and *paint-stage* (stage-hot-p *paint-stage* copy-id))))
    (paint-text-in clock style :x x :y y :width clock-w :height 24 :align (entry-footer-block-align block))
    (flet ((icon ()
             (paint-frame (+ copy-x 6) (+ y 5) :width 9 :height 10)
             (paint-fill (+ copy-x 9) (+ y 8) :width 9 :height 10 :color (ground-color))
             (paint-frame (+ copy-x 9) (+ y 8) :width 9 :height 10)))
      (if hot-p
          (with-inversion (copy-x y copy-w 24)
            (icon))
          (icon)))
    (when *paint-stage*
      (stage-region *paint-stage* copy-id
                    :x       copy-x
                    :y       y
                    :width   copy-w
                    :height  24
                    :action  (entry-footer-block-copy-action block)
                    :tooltip "Copy raw text")))
  nil)

(-> entries--participant-blocks (user-entry function) list)
(defun entries--participant-blocks (entry toggle)
  "Return a closed message row with the sender and a preview. Open messages contain the full Markdown body."
  (let* ((recipient  (user-entry-recipient entry))
         (origin     (user-entry-origin entry))
         (opener     *entry-channel-opener*)
         (sender     (make-span (user-entry-sender entry)
                                (if (and origin opener)
                                    (text-style ':label-bold :color *blue*)
                                    (text-style ':label-bold))
                                :link (when (and origin opener)
                                        (lambda () (funcall opener origin)))))
         (expanded-p (entry-expanded-p entry))
         (row        (make-instance 'row-block
                                    :identifier (list ':entry (entry-identifier entry))
                                    :mark       (if expanded-p ':open ':closed)
                                    :title      (append (list sender)
                                                        (when (or recipient origin)
                                                          (list (make-span (if recipient
                                                                                (format nil " to ~A" (if *entry-channel-labeler*
                                                                                                         (funcall *entry-channel-labeler* recipient)
                                                                                                         (channel-display-name recipient)))
                                                                               (format nil " (~A)" (channel-display-name origin)))
                                                                           (text-style ':label))))
                                                        (let ((count (+ (length (user-entry-images entry))
                                                                        (length (user-entry-image-attachments entry)))))
                                                          (when (plusp count)
                                                            (list (make-span (format nil "  [~D image~:P]" count)
                                                                             (text-style ':label :color *blue*)))))
                                                        (list (make-span (format nil "  ~A" (entries--one-line (user-entry-text entry))) nil)))
                                    :style      (text-style ':label)
                                    :action     toggle :margin-top 12 :margin-bottom 6)))
    (append (list row)
            (when expanded-p
              (list (make-instance 'box-block
                                   :frame-p nil :padding-x 28 :padding-y 4 :margin-bottom 4
                                   :children (entries--message-body entry))))
            (list (make-instance 'entry-footer-block
                                 :entry entry :margin-bottom 12
                                 :copy-action (lambda () (lightfast:copy-text (user-entry-text entry))))))))

(defmethod entry-blocks ((entry user-entry) toggle)
  "Draw personal messages at the right and messages from other participants as collapsible rows."
  (if (user-entry-sender entry)
      (entries--participant-blocks entry toggle)
      (list (make-instance 'box-block
                           :children      (or (entries--message-body entry) (list (make-text-block (list (make-span "" nil)))))
                           :align         ':right
                           :fraction      85/100
                           :padding-x     16
                           :padding-y     10
                           :margin-top    22
                           :margin-bottom 4)
            (make-instance 'entry-footer-block
                           :entry entry :align ':right :margin-bottom 16
                           :copy-action (lambda () (lightfast:copy-text (user-entry-text entry)))))))

(defvar *answers-under-way* (make-hash-table :test #'eq :weakness ':key)
  "A table of the answers that are still streaming. The value for each answer is (END . BLOCKS).

BLOCKS are the finished blocks of the answer, and END is the position in the text where they end.")

(-> entries--streaming-blocks (assistant-entry) list)
(defun entries--streaming-blocks (entry)
  "Return the blocks of the text of ENTRY so far.

The blocks of the settled part of the text are kept between calls. Only the text
after the settled part is typeset again."
  (let* ((text    (assistant-entry-text entry))
         (known   (gethash entry *answers-under-way*))
         (from    (if known (first known) 0))
         (end     (markdown-settled-end text :start from))
         (settled (append (rest known) (and (> end from) (prose-blocks (subseq text from end))))))
    (setf (gethash entry *answers-under-way*) (cons end settled))
    (append settled (prose-blocks (subseq text end)))))

(defmethod entry-blocks ((entry assistant-entry) toggle)
  "Draw the answer of the agent as prose. A finished answer is typeset whole."
  (declare (ignore toggle))
  (let ((blocks (if (assistant-entry-streaming-p entry)
                    (entries--streaming-blocks entry)
                    (progn
                      (remhash entry *answers-under-way*)
                      (prose-blocks (assistant-entry-text entry) :mentions (entry-mentions entry))))))
    (when blocks
      (setf (block-margin-top (first blocks)) (max 8 (block-margin-top (first blocks)))))
    (cons (make-text-block (spans (or (assistant-entry-author entry) "agent"))
                           :style (text-style ':heading-2) :margin-top 16 :margin-bottom 4)
          (append blocks
                  (list (make-instance 'entry-footer-block
                                       :entry entry :margin-top 2 :margin-bottom 8
                                       :copy-action (lambda () (lightfast:copy-text (assistant-entry-text entry)))))))))

(-> entries--reasoning-preview (string) string)
(defun entries--reasoning-preview (text)
  "Return a one-line reasoning preview with centered dots between paragraphs."
  (entries--one-line
   (with-output-to-string (stream)
     (loop with separator = nil
           for line in (markdown-lines (subseq text 0 (min 200 (length text))))
           for body = (string-trim '(#\Space #\Tab) line)
           do (if (zerop (length body))
                  (when separator (setf separator " · "))
                  (progn
                    (when separator (write-string separator stream))
                    (write-string body stream)
                    (setf separator " ")))))))

(defmethod entry-blocks ((entry reasoning-entry) toggle)
  "Draw the reasoning of the agent as a closed row. The reasoning is shown in small italics in the opened row."
  (let* ((text       (reasoning-entry-text entry))
         (expanded-p (entry-expanded-p entry))
         (label      (text-style ':label :face ':mono-italic))
         (row        (make-instance 'row-block
                                    :identifier (list ':entry (entry-identifier entry))
                                    :mark       (cond
                                                  ((reasoning-entry-streaming-p entry)
                                                   ':spinner)
                                                  (expanded-p
                                                   ':open)
                                                  (t
                                                   ':closed))
                                    ;; The emphasis of the summary is drawn without the Markdown markers.
                                    :title      (cons (make-span (if (reasoning-entry-streaming-p entry)
                                                                     "thinking  "
                                                                     "thought  ")
                                                                 label)
                                                      (prose-spans
                                                       (markdown-inline
                                                        (entries--reasoning-preview text))
                                                       (text-style ':label)))
                                    :style      label
                                    :action     toggle
                                    :margin-top 2)))
    (if expanded-p
        (list row
              (make-instance 'box-block
                             :children      (prose-blocks text :style (text-style ':small :face ':serif-italic))
                             :frame-p       nil
                             :padding-x     28
                             :padding-y     2
                             :margin-bottom 8))
        (list row))))


;;;; -- Tools --

(-> entries--plan-steps (tool-entry) list)
(defun entries--plan-steps (entry)
  "Return the blocks of the plan update ENTRY.

The explanation comes first. The steps follow as a checklist, and the current step is bold blue."
  (let* ((arguments   (tool-entry-arguments entry))
         (explanation (rest (assoc "explanation" arguments :test #'string=)))
         (steps       (rest (or (assoc "plan" arguments :test #'string=)
                                (assoc "steps" arguments :test #'string=))))
         (style       (text-style ':list)))
    (append
     (when (and (stringp explanation) (plusp (length explanation)))
       (list (make-text-block (list (make-span explanation nil))
                              :style (text-style ':small :face ':serif-italic) :margin-bottom 6)))
     (loop for step in (and (listp steps) steps)
           for text = (and (consp step)
                           (rest (or (assoc "step" step :test #'string=)
                                     (assoc "text" step :test #'string=))))
           for status = (and (consp step) (rest (assoc "status" step :test #'string=)))
           when (stringp text)
             collect (make-text-block
                      (list (make-span text
                                       (cond
                                         ((member status '("in_progress" "doing") :test #'equal)
                                          (text-style ':list-bold :color *blue*))
                                         ((member status '("completed" "done") :test #'equal)
                                          (text-style ':list :strike-p t))
                                         (t
                                          nil))))
                      :style  style
                      :indent 26
                      :marker (if (member status '("completed" "done") :test #'equal) ':done ':open)
                      :margin-top 2 :margin-bottom 2)))))

(-> entries--plan-blocks (tool-entry) list)
(defun entries--plan-blocks (entry)
  "Return the blocks of the plan update ENTRY, which are a framed box with the heading plan."
  (list
   (make-instance
    'box-block
    :padding-x     14
    :padding-y     10
    :margin-top    10
    :margin-bottom 10
    :children      (cons (make-text-block (spans (list "plan" (text-style ':label-bold)))
                                          :style (text-style ':label-bold) :margin-bottom 4)
                         (entries--plan-steps entry)))))

(defparameter *diff-preview-lines* 40
  "The number of lines shown from each side of an edit in an opened row.")

(-> entries--diff-spans (string string) list)
(defun entries--diff-spans (old new)
  "Return the spans of an edit as a diff. The lines of OLD are marked as removed, then the lines of NEW are marked as added.

Removed lines are red and added lines are green."
  (let ((removed (text-style ':code :color *red*))
        (added   (text-style ':code :color *green*))
        (spans   nil))
    (flet ((side (text mark style)
             (let ((lines (markdown-lines (string-right-trim '(#\Newline) text))))
               (loop for line in lines
                     for index from 0
                     while (< index *diff-preview-lines*)
                     do (push (make-span (format nil "~A~A~%" mark line) style) spans))
               (when (> (length lines) *diff-preview-lines*)
                 (push (make-span (format nil "  … ~D more lines~%" (- (length lines) *diff-preview-lines*))
                                  (text-style ':code :face ':mono-italic))
                       spans)))))
      (when (plusp (length old))
        (side old "- " removed))
      (when (plusp (length new))
        (side new "+ " added)))
    (nreverse spans)))

(-> entries--argument (tool-entry &rest string) t)
(defun entries--argument (entry &rest names)
  "Return the value of the first argument of ENTRY that has one of NAMES, or NIL."
  (loop for name in names
        for member = (assoc name (tool-entry-arguments entry) :test #'string=)
        when member
          do (return (rest member))))

(-> entries--preview (string &key (:lines integer)) string)
(defun entries--preview (text &key (lines *output-preview-lines*))
  "Show the beginning and end of TEXT, marking material omitted for display."
  (let* ((length (length text))
         (sample (if (> length 16000)
                     (format nil "~A~%… ~D characters omitted …~%~A" (subseq text 0 12000) (- length 16000) (subseq text (- length 4000)))
                     text))
         (rows   (markdown-lines (string-right-trim '(#\Newline) sample)))
         (count  (length rows))
         (tail   (max 1 (floor lines 4))))
    (if (<= count lines) sample
        (format nil "~{~A~%~}… ~D lines omitted …~%~{~A~^~%~}"
                (subseq rows 0 (- lines tail)) (- count lines) (last rows tail)))))

(defparameter *lisp-argument-names* '("forms" "form" "definition" "source" "expression" "code")
  "A list of the argument names that hold the source for tools that evaluate Lisp.")

(-> entries--lisp-tool-p (tool-entry) boolean)
(defun entries--lisp-tool-p (entry)
  "Return T if the tool of ENTRY takes and returns Lisp. These tools are the evaluators of the workspace image and of Autolith."
  (let ((name (tool-entry-name entry)))
    (and (or (uiop:string-prefix-p "lisp." name)
             (uiop:string-prefix-p "self." name))
         t)))

(-> entries--lisp-sources (tool-entry) (values list (or null string)))
(defun entries--lisp-sources (entry)
  "Return the original Lisp source strings of ENTRY and their argument name."
  (loop for name in *lisp-argument-names*
        for value = (entries--argument entry name)
        when value
          do (return (values (if (and (listp value) (every #'stringp value))
                                 value
                                 (list (entries--value-text value)))
                             name))
        finally (return (values nil nil))))

(-> entries--output-block (string &key (:label (or null string)) (:spans list) (:indent integer)
                                       (:margin-top integer) (:margin-bottom integer))
    flow-block)
(defun entries--output-block (text &key label spans (indent 0) (margin-top 0) (margin-bottom 8))
  "Return selectable output without a code frame or copy button. Use SPANS instead of TEXT if supplied."
  (let ((body (make-instance 'text-block
                             :paragraph (make-paragraph (or spans (list (make-span text nil)))
                                                        :style (text-style ':code) :wrap ':anywhere)
                             :indent    indent)))
    (cond (label
           (make-instance 'box-block
                          :children (append (list (make-text-block (list (make-span label nil))
                                                                   :style (text-style ':meta-bold) :indent indent :margin-bottom 2))
                                            (when (or spans (plusp (length text))) (list body)))
                          :frame-p nil :padding-x 0 :padding-y 0
                          :margin-top margin-top :margin-bottom margin-bottom))
          (t
           (setf (block-margin-top body) margin-top (block-margin-bottom body) margin-bottom)
           body))))

(-> entries--shell-stream-blocks (t &key (:indent integer)) list)
(defun entries--shell-stream-blocks (details &key (indent 0))
  "Return the retained text of the streams in DETAILS."
  (let* ((sections (and (job-view--fields-p details) (getf details :output-streams)))
         (streams  (when (alexandria:proper-list-p sections)
                     (loop for section in sections
                           when (job-view--fields-p section)
                             append (let ((stream  (getf section :stream))
                                          (head    (getf section :head))
                                          (tail    (getf section :tail))
                                          (omitted (getf section :omitted-bytes)))
                                      (when (and (member stream '(:combined :stdout :stderr))
                                                 (typep head '(or null string)) (typep tail '(or null string))
                                                 (or (portable-string head) (portable-string tail)))
                                        (list (cons stream (concatenate 'string head
                                                                        (when (and (integerp omitted) (plusp omitted))
                                                                          (format nil "~%… ~D byte~:P omitted …~%" omitted))
                                                                        tail)))))))))
    (loop for (stream . text) in streams
          collect (entries--output-block (entries--preview text :lines *output-open-lines*)
                                         :indent indent
                                         :label  (when (and (rest streams) (member stream '(:stdout :stderr)))
                                                   (string-downcase stream))))))

(-> entries--shell-result-blocks (tool-entry string) list)
(defun entries--shell-result-blocks (entry output)
  "Render the shell streams or a diagnostic for ENTRY."
  (let* ((raw     (tool-entry-details entry))
         (details (and (job-view--fields-p raw) raw)))
    (cond
      ((get-properties details '(:output-streams :execution-status :exit-code :shell-logs))
       (entries--shell-stream-blocks details))
      ((and (not (autolith::tool-execution-handoff-p raw)) (plusp (length output)))
       (list (entries--output-block (entries--preview output :lines *output-open-lines*)
                                    :label (when (eq (tool-entry-status entry) ':failed) "Failed")))))))

(-> entries--result-blocks (tool-entry string) list)
(defun entries--result-blocks (entry output)
  "Render OUTPUT with the layout appropriate to the tool and outcome of ENTRY."
  (cond
    ((equal (tool-entry-name entry) "shell.run")
     (entries--shell-result-blocks entry output))
    ((plusp (length output))
     (let ((shown (entries--preview output :lines *output-open-lines*)))
       (list (if (and (eq (tool-entry-status entry) ':completed) (equal (tool-entry-name entry) "lisp.source"))
                 (make-code-block shown :label "Source" :margin-bottom 8 :spans (code-spans shown "lisp"))
                 (entries--output-block shown :label (when (eq (tool-entry-status entry) ':failed) "Failed"))))))))

(-> entries--ordinary-input (list) list)
(defun entries--ordinary-input (arguments)
  "Show the human-authored part of the request without its transport fields."
  (loop for (key . value) in arguments
        when (and (stringp value) (member key '("task" "text" "content" "title") :test #'equal))
          collect (make-text-block (list (make-span (entries--preview value :lines 40) nil))
                                   :style (text-style ':small) :margin-bottom 8)))

(-> entries--argument-blocks (list) list)
(defun entries--argument-blocks (arguments)
  "Lay out ordinary arguments as labeled fields. Indent nested objects and array members."
  (when arguments
    (let ((remaining 100))
      (labels ((row (out key value depth)
                 (when (plusp remaining)
                   (decf remaining)
                   (format out "~&~V@T~A:" (* 2 depth) key)
                   (cond ((and (consp value) (< depth 6))
                          (if (and (consp (first value)) (stringp (first (first value))))
                              (loop for (label . item) in value while (plusp remaining) do (row out label item (1+ depth)))
                              (loop for item in value for index from 1 while (plusp remaining) do (row out index item (1+ depth)))))
                         ((consp value)
                          (write-string " … nested value" out))
                         (t
                          (format out " ~A" (entries--preview (entries--value-text value) :lines 20)))))))
        (list (entries--output-block (entries--preview
                                      (with-output-to-string (out)
                                        (loop for (key . value) in arguments while (plusp remaining) do (row out key value 0))
                                        (when (zerop remaining) (format out "~%… field limit reached"))) :lines 100)
                                     :label "Input"))))))

(-> entries--edit-operation (list) string)
(defun entries--edit-operation (operation)
  "Describe the requested change without revision tokens or line anchors."
  (flet ((field (key) (rest (assoc key operation :test #'equal))))
    (let* ((op (field "op")) (start (field "start-line")) (end (field "end-line"))
           (action (substitute #\Space #\- (or (portable-string op) "edit"))))
      (with-output-to-string (out)
        (cond ((and (integerp start) (integerp end))
               (format out "~A ~D~:[~;–~D~]" action start (/= start end) end))
              ((integerp (field "line"))
               (format out "~A line ~D" action (field "line")))
              (t
               (write-string action out)))
        (dolist (pair operation)
          (unless (member (first pair) '("op" "line" "anchor" "start-line" "end-line" "start-anchor" "end-anchor") :test #'equal)
            (format out "~%~A~A" (if (equal (first pair) "content") "" (format nil "~A: " (first pair)))
                    (entries--value-text (rest pair)))))))))

(-> entries--patch-summary (string) string)
(defun entries--patch-summary (patch)
  "Return the counts of added and removed lines in PATCH."
  (let ((added 0) (removed 0) (hunk-p nil))
    (dolist (line (markdown-lines patch))
      (when (plusp (length line))
        (case (char line 0)
          (#\@
           (setf hunk-p t))
          (#\+
           (when hunk-p (incf added)))
          (#\-
           (when hunk-p (incf removed))))))
    (format nil "+~D −~D" added removed)))

(-> entries--edit-diff-style (keyword) (or null text-style))
(defun entries--edit-diff-style (style)
  "Return the code style for STYLE. Use the same character width for every column."
  (ecase style
    (:plain
     nil)
    (:dim
     (text-style ':code :face ':mono-italic))
    (:strong
     (text-style ':code :face ':mono-bold))
    ((:add :add-highlight)
     (text-style ':code :color *green* :face (when (eq style ':add-highlight) ':mono-bold)))
    ((:remove :remove-highlight)
     (text-style ':code :color *red* :face (when (eq style ':remove-highlight) ':mono-bold)))))

(-> entries--edit-diff-spans (list) list)
(defun entries--edit-diff-spans (rows)
  "Join the styled ROWS of a file diff with a hard break between each pair of rows."
  (loop for (row . more) on rows
        append (loop for (style text) in row collect (make-span text (entries--edit-diff-style style)))
        when more collect (make-span (string #\Newline) nil)))

(-> entries--patch-blocks (tool-entry (or null string)) list)
(defun entries--patch-blocks (entry patch)
  "Show the server diff or the body of PATCH. Copy the full patch when available."
  (let* ((rows      (tool-entry-edit-diff entry))
         (spans     (if rows
                        (entries--edit-diff-spans rows)
                        (with-input-from-string (stream patch)
                          (read-line stream nil)
                          (read-line stream nil)
                          (patch-spans (uiop:slurp-stream-string stream)
                                       :pathname (highlight-resource-path (entries--argument entry "uri"))))))
         (paragraph (make-paragraph spans :style (text-style ':code) :wrap ':anywhere :hanging 18)))
    (list (make-instance 'box-block
                         :frame-p nil :padding-x 28 :padding-y 4 :margin-bottom 8
                         :children (list (make-instance 'text-block :paragraph paragraph)
                                         (make-instance 'button-block
                                                        :identifier (list ':copy-diff (entry-identifier entry))
                                                        :label "copy diff" :align ':right :margin-top 6
                                                        :action     (lambda () (lightfast:copy-text (or patch (paragraph-text paragraph))))))))))

(-> entries--resource-edit-blocks (tool-entry boolean) list)
(defun entries--resource-edit-blocks (entry expanded-p)
  "Return the expanded edit preview, completed patch or failure report for ENTRY."
  (let* ((status     (tool-entry-status entry))
         (patch      (tool-entry-patch entry))
         (output     (tool-entry-output entry))
         (details    (getf (tool-entry-details entry) :resource-edit))
         (operations (entries--argument entry "operations")))
    (cond ((not expanded-p)
           nil)
          ((or (and (not (eq status ':failed)) (tool-entry-edit-diff entry))
               (and (eq status ':completed) patch))
           (append (entries--patch-blocks entry patch)
                   (when (and output (getf details :delimiter-warning-p))
                     (entries--result-blocks entry output))))
          ((and (eq status ':failed) output)
           (entries--result-blocks entry output))
          (t
           (append (loop for operation in (and (listp operations) operations)
                         when (and (consp operation) (every #'consp operation))
                           collect (make-code-block (entries--edit-operation operation)
                                                    :label (if (and (eq status ':completed)
                                                                    (member (rest (assoc "op" operation :test #'equal))
                                                                            '("replace-lines" "delete-lines") :test #'equal))
                                                               "Original lines unavailable"
                                                               "Requested edit")))
                   (when (and output (or (getf details :delimiter-warning-p) (null operations)))
                     (entries--result-blocks entry output)))))))

(-> entries--tool-detail (tool-entry &optional function) flow-block)
(defun entries--tool-detail (entry &optional (toggle (constantly nil)))
  "Return the opened detail of the tool call ENTRY.

The detail contains the input of the call and the result. The input is shown as a
command, Lisp source, a diff or a list of arguments."
  (let* ((arguments (tool-entry-arguments entry))
         (output    (tool-entry-output entry))
         (command   (and (equal (tool-entry-name entry) "shell.run") (entries--argument entry "command")))
         (old-text  (entries--argument entry "old-text" "old_text" "old"))
         (new-text  (entries--argument entry "new-text" "new_text" "new" "content")))
    (multiple-value-bind (source source-name) (if (entries--lisp-tool-p entry)
                                                (entries--lisp-sources entry)
                                                (values nil nil))
      (let* ((parameters (unless command
                           (remove-if (lambda (pair)
                                        (or (equal (first pair) source-name)
                                            (and (stringp (rest pair)) (member (first pair) '("task" "text" "content" "title") :test #'equal))))
                                      arguments)))
             (evaluation (and (job-view--fields-p (tool-entry-details entry)) (getf (tool-entry-details entry) :evaluation)))
             (trace      (and (equal (tool-entry-status entry) ':failed) (job-view--fields-p evaluation)
                              (portable-string (getf evaluation :backtrace)))))
       (make-instance
        'box-block
        :frame-p       nil
        :padding-x     28
        :padding-y     2
        :margin-bottom 10
        :children
        (or (entries--file-tool-blocks entry)
            (append
             (cond
               ((stringp command)
                (list (make-text-block (code-spans command "bash") :style (text-style ':code) :margin-bottom 6)))
               (source
                 (list (make-lisp-source-block source :align-values-p (equal (tool-entry-name entry) "lisp.eval"))))
               ((and (equal (tool-entry-name entry) "fs.edit") (or (stringp old-text) (stringp new-text)))
                (let* ((path (entries--argument entry "path" "uri"))
                       (old  (if (stringp old-text) old-text ""))
                       (new  (if (stringp new-text) new-text "")))
                  (list (make-code-block ""
                                         :label         (if (stringp path) path "change")
                                         :spans         (or (edit-spans old new :pathname (and (stringp path) path))
                                                            (entries--diff-spans old new))
                                         :margin-bottom 8))))
               (t
                (entries--ordinary-input arguments)))
             (or (entries--job-tool-blocks entry) (entries--evaluation-result-blocks entry) (entries--mcp-result-blocks entry)
                 (when (or output (tool-entry-details entry)) (entries--result-blocks entry (or output ""))))
             (when (or parameters trace)
               (cons (make-instance 'row-block :identifier (list ':call-details (entry-identifier entry))
                                    :mark                  (if (tool-entry-show-details-p entry) ':open ':closed)
                                    :title (list (make-span "Details" nil)) :style (text-style ':meta)
                                    :action                (lambda () (funcall toggle t)))
                     (when (tool-entry-show-details-p entry)
                       (append (entries--argument-blocks parameters)
                               (when trace
                                 (list (entries--output-block (entries--preview trace :lines 60)
                                                              :label "Backtrace"))))))))))))))

(-> entries--preview-spans (tool-entry) list)
(defun entries--preview-spans (entry)
  "Return the spans of the one-line preview of ENTRY.

Commands are highlighted as shell, Lisp is highlighted as Lisp, and the rest is plain."
  (let* ((preview  (tool-entry-preview entry))
         (language (cond
                     ((and (equal (tool-entry-name entry) "shell.run") (stringp (entries--argument entry "command")))
                      "bash")
                     ((entries--lisp-tool-p entry)
                      "lisp")
                     (t
                      nil)))
         (parts    (and language (source-highlight preview :language language))))
    (if parts
        (loop for (role . text) in parts
              collect (let ((style (code-role-style role)))
                        ;; The row is smaller than a code block. However, it has the same inks.
                        (make-span text (if style
                                            (text-style ':label
                                                        :face  (text-style-face style)
                                                        :color (text-style-color style))
                                            (text-style ':label)))))
        (list (make-span preview (text-style ':label))))))

(-> entries--protected-path-refusal-p (tool-entry) boolean)
(defun entries--protected-path-refusal-p (entry)
  "Recognize the folder-policy refusal in a retained failure report."
  (let ((output (tool-entry-output entry)))
    (and (eq (tool-entry-status entry) ':failed) output
         (let* ((line   (subseq output 0 (position #\Newline output)))
                (prefix (format nil "~A failed: Path " (tool-entry-name entry))))
           (and (or (uiop:string-prefix-p prefix line) (uiop:string-prefix-p "Path " line))
                (uiop:string-suffix-p line " is denied by the folder blacklist."))))))

(defmethod entry-blocks ((entry tool-entry) toggle)
  "Draw a tool call as one row that contains the name of the tool and the preview.

The arguments and the result are shown in the opened row. A plan update is drawn as the plan."
  (if (and (string= (tool-entry-name entry) "plan.update") (eq (tool-entry-status entry) ':completed))
      (entries--plan-blocks entry)
      (let* ((status     (tool-entry-status entry))
             (expanded-p (entry-expanded-p entry))
             (seconds    (tool-entry-seconds entry))
             (color      (ecase status
                           ((:pending :running)
                            *amber*)
                           (:completed
                            *green*)
                           (:failed
                            *red*)))
             (row        (make-instance
                          'row-block
                          :identifier (list ':entry (entry-identifier entry))
                          :mark       (ecase status
                                        ((:pending :running)
                                         ':spinner)
                                        (:completed
                                         (if expanded-p ':open ':closed))
                                        (:failed
                                         ':cross))
                          :mark-color color
                          :title      (append (list (make-span (format nil "~A  " (or (tool-entry-procedure-name entry) (tool-entry-name entry)))
                                                               (text-style ':label-bold :color color)))
                                              (when (tool-entry-procedure-name entry)
                                                (list (make-span "procedure  " (text-style ':meta))))
                                              (cond ((entries--protected-path-refusal-p entry)
                                                     (list (make-span "Blocked by folder policy" (text-style ':label :color *red*))))
                                                    ((and expanded-p (equal (tool-entry-name entry) "shell.run")
                                                          (stringp (entries--argument entry "command")))
                                                     nil)
                                                    (t
                                                     (entries--preview-spans entry))))
                          :trailing   (let ((change (and (equal (tool-entry-name entry) "resource.edit")
                                                         (tool-entry-patch entry)
                                                         (entries--patch-summary (tool-entry-patch entry)))))
                                        (format nil "~@[~A~]~@[  ~A~]" change (and seconds (entries--duration seconds))))
                          :style      (text-style ':label)
                          :action     toggle)))
          (cond ((equal (tool-entry-name entry) "resource.edit")
                 (cons row (entries--resource-edit-blocks entry expanded-p)))
                (expanded-p
                 (list row (entries--tool-detail entry toggle)))
                (t
                 (list row))))))


;;;; -- Notices, Output and Markers --

(-> entries--long-output-p (string) boolean)
(defun entries--long-output-p (text)
  "Return true if TEXT needs a collapsed preview."
  (or (> (length text) 1200) (> (count #\Newline text) 8)))

(-> entries--report-blocks (notice-entry (or null function)) list)
(defun entries--report-blocks (entry toggle)
  "Return a collapsible report with styled, selectable content when opened."
  (let* ((text       (notice-entry-text entry))
         (end        (min 160 (or (position #\Newline text) (length text))))
         (expanded-p (entry-expanded-p entry))
         (color      (case (notice-entry-tone entry)
                       (:failure
                        *red*)
                       (:warning
                        *amber*)
                       (:success
                        *green*)))
         (row        (make-instance 'row-block
                                    :identifier (list ':entry (entry-identifier entry))
                                    :mark       (if expanded-p ':open ':closed)
                                    :mark-color color
                                    :title      nil
                                    :paragraph  (make-paragraph (notice-document-spans entry :end end :color color)
                                                                :style (text-style ':label-bold))
                                    :trailing   (format nil "~D lines" (1+ (count #\Newline text)))
                                    :style      (text-style ':label)
                                    :action     toggle :margin-top 8)))
    (append (when (notice-entry-heading entry)
              (list (make-text-block (spans (notice-entry-heading entry))
                                     :style (text-style ':label-bold) :indent 28 :margin-top 4)))
            (list row)
          (when expanded-p
            (list (make-instance 'box-block :frame-p nil :padding-x 28 :padding-y 4
                                 :children (append
                                            (if (notice-entry-document entry)
                                                (notice-document-blocks entry)
                                                (list (make-text-block (notice-document-spans entry :color color)
                                                                       :style (text-style ':label))))
                                            (when (notice-entry-body entry)
                                              (list (make-text-block (spans (text-clean (notice-entry-body entry)))
                                                                     :style (text-style ':small))))
                                            (when (notice-entry-detail entry)
                                              (list (entries--output-block (notice-entry-detail entry))))
                                            (entries--shell-stream-blocks (notice-entry-shell-details entry)))))))))

(defmethod entry-blocks ((entry notice-entry) toggle)
  "Draw the statement and supporting text. Open retained output on a click."
  (when (entries--long-output-p (notice-entry-text entry))
    (return-from entry-blocks (entries--report-blocks entry toggle)))
  (when (notice-entry-document entry)
    (return-from entry-blocks (notice-document-blocks entry)))
  (let* ((tone       (notice-entry-tone entry))
         (body       (notice-entry-body entry))
         (detail     (notice-entry-detail entry))
         (shell      (notice-entry-shell-details entry))
         (foldable-p (or detail shell))
         (expanded-p (and foldable-p (entry-expanded-p entry)))
         (style      (text-style ':label))
         (color      (ecase tone
                       (:quiet
                        nil)
                       (:success
                        *green*)
                       (:warning
                        *amber*)
                       (:failure
                        *red*)))
         (row        (make-instance 'row-block
                                    :identifier (list ':entry (entry-identifier entry))
                                    :mark       (cond
                                                  (expanded-p
                                                   ':open)
                                                  (foldable-p
                                                   ':closed)
                                                  (t
                                                   (ecase tone
                                                     (:quiet
                                                      ':point)
                                                     (:success
                                                      ':check)
                                                     (:warning
                                                      ':ring)
                                                     (:failure
                                                      ':cross))))
                                    :mark-color color
                                    :title      nil
                                    :paragraph  (make-paragraph
                                                 (notice-document-spans entry :color color)
                                                 :style style)
                                    :trailing   (and (entry-time entry) (entries--clock (entry-time entry)))
                                    :style      style
                                    :action     (cond
                                                  (foldable-p
                                                   toggle)
                                                  ((and (notice-entry-channel entry) *entry-channel-opener*)
                                                   (let ((opener  *entry-channel-opener*)
                                                         (channel (notice-entry-channel entry)))
                                                     (lambda () (funcall opener channel)))))
                                    :margin-top 4)))
    (append (when (notice-entry-heading entry)
              (list (make-text-block (spans (notice-entry-heading entry))
                                     :style (text-style ':label-bold) :indent 28 :margin-top 4)))
            (list row)
            (when body
              (list (make-text-block (spans (text-clean body))
                                     :style (text-style ':small) :indent 28 :margin-bottom 6)))
            (when expanded-p
              (append (when detail
                        (list (entries--output-block (entries--preview detail :lines *output-open-lines*)
                                                     :indent 28)))
                      (entries--shell-stream-blocks shell :indent 28))))))

(defmethod entry-blocks ((entry schemas-entry) toggle)
  "Draw a quiet, wrapping list of the groups of tools looked up by the agent."
  (declare (ignore toggle))
  (let* ((style      (text-style ':label))
         (name-style (text-style ':label :color *blue*))
         (title      (cons (make-span "tool schemas  " style)
                           (loop for name in (schemas-entry-names entry)
                                 for first-p = t then nil
                                 unless first-p collect (make-span ", " style)
                                 collect (make-span name name-style)))))
    (list (make-instance 'row-block
                         :identifier (list ':entry (entry-identifier entry))
                         :mark       ':point
                         :title      nil
                         :paragraph  (make-paragraph title :style style)
                         :style      style
                         :margin-top 4))))

(defmethod entry-blocks ((entry output-entry) toggle)
  "Draw selectable command output, with long results collapsed by default."
  (let* ((text       (output-entry-text entry))
         (long-p     (entries--long-output-p text))
         (expanded-p (entry-expanded-p entry)))
    (append
     (when long-p
       (list (make-instance 'row-block
                            :identifier (list ':entry (entry-identifier entry))
                            :mark       (if expanded-p ':open ':closed)
                            :title      (spans (or (output-entry-invocation entry) "Output"))
                            :trailing   (format nil "~D lines" (1+ (count #\Newline text)))
                            :style      (text-style ':label)
                            :action     toggle :margin-top 8)))
     (when (or (not long-p) expanded-p)
       (list (entries--output-block text
                                    :spans (when (eq (output-entry-format entry) ':lisp)
                                             (loop for (role . part) in (source-highlight text :language "lisp")
                                                   collect (make-span part (code-role-style role))))
                                    :label (unless long-p (output-entry-invocation entry)) :margin-top 8))))))

(defmethod entry-blocks ((entry marker-entry) toggle)
  "Draw the marker as a rule across the column, with the label of the marker."
  (declare (ignore toggle))
  (list (make-instance 'rule-block
                       :label         (string-downcase (marker-entry-label entry))
                       :margin-top    18
                       :margin-bottom 18)))
