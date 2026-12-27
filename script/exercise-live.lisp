;;;; -- Live exercise --

;;; Drive real turns through a temporary world and scripted model.
;;;
;;; Usage: script/exercise-live

(load (merge-pathnames "exercise-support.lisp" *load-truename*))

(in-package #:aui)


;;;; -- A Scripted Model --

(defparameter *mock-title*
  "{\"title\": \"A short title\", \"agent_name\": \"bridge-builder\"}"
  "Mock channel title response.")

(defparameter *mock-answer*
  "## What I found

The bridge builds on both systems now. Three things changed:

1. The **Makefile** asks `fltk-config` for its flags.
2. Fonts are found through *CoreText* on a Mac.
3. The smoke tests run in CI.

```lisp
(defun bridge-library-name ()
  \"Return the file name of the bridge.\"
  #+darwin \"liblightfast.dylib\"
  #-darwin \"liblightfast.so\")
```

| System | Library | Fonts |
|--------|---------|-------|
| Linux | `.so` | Pango |
| macOS | `.dylib` | CoreText |

That is all of it.
"
  "Mock Markdown response.")

(-> mock--octets (string) (simple-array (unsigned-byte 8) (*)))
(defun mock--octets (string)
  "Encode STRING as UTF-8."
  (sb-ext:string-to-octets string :external-format ':utf-8))

(-> mock--pieces (string integer) list)
(defun mock--pieces (text size)
  "Split TEXT into pieces of SIZE characters."
  (loop for start from 0 below (length text) by size
        collect (subseq text start (min (length text) (+ start size)))))

(-> mock--read-request (stream) (values string string))
(defun mock--read-request (stream)
  "Read an HTTP method and body from STREAM."
  (let ((header (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t)))
    (loop for octet = (read-byte stream nil nil)
          while octet
          do (vector-push-extend octet header)
          until (let ((length (length header)))
                  (and (>= length 4)
                       (= (aref header (- length 1)) 10)
                       (= (aref header (- length 2)) 13)
                       (= (aref header (- length 3)) 10)
                       (= (aref header (- length 4)) 13))))
    (let* ((text   (sb-ext:octets-to-string (coerce header '(simple-array (unsigned-byte 8) (*)))
                                            :external-format ':latin-1))
           (method (subseq text 0 (or (position #\Space text) 0)))
           (marker (search "content-length:" text :test #'char-equal))
           (length (if marker
                       (parse-integer text :start (+ marker 15) :junk-allowed t)
                       0))
           (body   (make-array (or length 0) :element-type '(unsigned-byte 8))))
      (read-sequence body stream)
      (values method (sb-ext:octets-to-string body :external-format ':utf-8)))))

(-> mock--send (stream string) null)
(defun mock--send (stream string)
  "Write STRING to STREAM."
  (write-sequence (mock--octets string) stream)
  (finish-output stream)
  nil)

(-> mock--send-json (stream t) null)
(defun mock--send-json (stream value)
  "Send JSON VALUE on STREAM."
  (let ((body (mock--octets (autolith::json-encode value))))
    (mock--send stream (format nil "HTTP/1.1 200 OK~C~CContent-Type: application/json~C~CContent-Length: ~D~C~CConnection: close~C~C~C~C"
                               #\Return #\Newline #\Return #\Newline (length body)
                               #\Return #\Newline #\Return #\Newline #\Return #\Newline))
    (write-sequence body stream)
    (finish-output stream))
  nil)

(-> mock--send-event (stream string) null)
(defun mock--send-event (stream data)
  "Send DATA as one chunked server-sent event."
  (let ((octets (mock--octets (format nil "data: ~A~C~C" data #\Newline #\Newline))))
    (mock--send stream (format nil "~X~C~C" (length octets) #\Return #\Newline))
    (write-sequence octets stream)
    (mock--send stream (format nil "~C~C" #\Return #\Newline)))
  nil)

(-> mock--chunk (t &key (:finish (or null string))) string)
(defun mock--chunk (delta &key finish)
  "Build a streamed completion chunk for DELTA."
  (autolith::json-encode
   (autolith::json-object
    "id"      "chatcmpl-mock"
    "object"  "chat.completion.chunk"
    "model"   "mock-1"
    "choices" (vector (autolith::json-object "index"         0
                                             "delta"         delta
                                             "finish_reason" (or finish ':null))))))

(-> mock--text (t) string)
(defun mock--text (content)
  "Extract text from CONTENT."
  (cond
    ((stringp content)
     content)
    ((vectorp content)
     (format nil "~{~A~^ ~}"
             (loop for part across content
                   when (and (autolith::json-object-p part) (stringp (autolith::json-get part "text")))
                     collect (autolith::json-get part "text"))))
    (t
     "")))

(-> mock--spoken (t) list)
(defun mock--spoken (request)
  "Return request messages without temporary context."
  (let ((messages (autolith::json-get request "messages")))
    (remove-if (lambda (message)
                 (let ((text (mock--text (autolith::json-get message "content"))))
                   (and (>= (length text) 17) (string= "Temporary context" text :end2 17))))
               (coerce (if (vectorp messages) messages #()) 'list))))

(-> mock--attachment-path (string) (or null string))
(defun mock--attachment-path (text)
  "Read the saved server path from the final attached-file suffix in TEXT."
  (let ((marker (search "Attached file " text :from-end t))
        (start  (search "): " text :from-end t)))
    (when (and marker start (< marker start))
      (let* ((*read-eval* nil)
             (path        (read-from-string text nil nil :start (+ start 3))))
        (and (stringp path) path)))))

(-> mock--stream (stream t) null)
(defun mock--stream (stream request)
  "Stream an answer to REQUEST on STREAM, as a model would.

Requests without tools come from Autolith itself, for a title or a
classification. They are answered with *MOCK-TITLE*. A tool result is answered
with a closing sentence. If a goal is active, the answer contains the marker for
a met goal. A message that contains the word shell is answered with a call of
the shell tool. Other messages are answered with a thought and *MOCK-ANSWER*.
The answer is streamed slowly if the message contains the word slowly."
  (let* ((tools     (let ((value (autolith::json-get request "tools")))
                      (if (vectorp value) (coerce value 'list) nil)))
         (spoken    (mock--spoken request))
         (last      (first (last spoken)))
         (last-user (mock--text
                     (autolith::json-get
                      (find "user" spoken
                            :key      (lambda (message)
                                        (autolith::json-get message "role"))
                            :test     #'equal
                            :from-end t)
                      "content")))
         (slow-p    (search "slowly" last-user :test #'char-equal))
         ;; If a goal is active, each request from Autolith contains the marker
         ;; for a met goal.
         (goal-p    (some (lambda (message)
                            (and (not (equal (autolith::json-get message "role") "assistant"))
                                 (search autolith::*application-goal-complete-marker*
                                         (mock--text (autolith::json-get message "content")))))
                          (let ((messages (autolith::json-get request "messages")))
                            (coerce (if (vectorp messages) messages #()) 'list)))))
    (flet ((say (text &key (member "content") (pause 0.02))
             (dolist (piece (mock--pieces text 14))
               (mock--send-event stream (mock--chunk (autolith::json-object member piece)))
               (sleep pause))))
      (mock--send stream (format nil "HTTP/1.1 200 OK~C~CContent-Type: text/event-stream~C~CTransfer-Encoding: chunked~C~CConnection: close~C~C~C~C"
                                 #\Return #\Newline #\Return #\Newline #\Return #\Newline
                                 #\Return #\Newline #\Return #\Newline))
      (mock--send-event stream (mock--chunk (autolith::json-object "role" "assistant" "content" "")))
      (cond
        ((null tools)
         (say *mock-title*)
         (mock--send-event stream (mock--chunk (autolith::json-object) :finish "stop")))
        ((equal (autolith::json-get last "role") "tool")
         (say "The command ran and printed what you see above.")
         (mock--send-event stream (mock--chunk (autolith::json-object) :finish "stop")))
        ((search "Read the attached Markdown file" last-user)
         (let ((name (find-if (lambda (name)
                               (and (stringp name) (search "resource" name) (search "read" name)))
                             (mapcar (lambda (tool)
                                       (autolith::json-get (autolith::json-get tool "function") "name"))
                                     tools)))
               (path (some (lambda (message)
                             (mock--attachment-path (mock--text (autolith::json-get message "content"))))
                           (reverse spoken))))
           (say "I will read the uploaded file.")
           (mock--send-event
            stream
            (mock--chunk
             (autolith::json-object
              "tool_calls" (vector (autolith::json-object
                                    "index" 0 "id" "call_attachment" "type" "function"
                                    "function" (autolith::json-object
                                                "name" name
                                                "arguments" (autolith::json-encode
                                                             (autolith::json-object "uri" path))))))))
           (mock--send-event stream (mock--chunk (autolith::json-object) :finish "tool_calls"))))
        ;; A turn toward a goal. The answer contains the marker for a met goal.
        (goal-p
         (say (format nil "The bridge builds. ~A" autolith::*application-goal-complete-marker*))
         (mock--send-event stream (mock--chunk (autolith::json-object) :finish "stop")))
        ((search "shell" last-user :test #'char-equal)
         (let ((name (or (find-if (lambda (name)
                                    (and (stringp name) (search "shell" name)))
                                  (mapcar (lambda (tool)
                                            (autolith::json-get (autolith::json-get tool "function") "name"))
                                          tools))
                         "shell_run")))
           (say "I will run one command to look.")
           (mock--send-event
            stream
            (mock--chunk
             (autolith::json-object
              "tool_calls" (vector (autolith::json-object
                                    "index"    0
                                    "id"       "call_mock_1"
                                    "type"     "function"
                                    "function" (autolith::json-object
                                                "name"      name
                                                "arguments" "{\"command\": \"echo hello from the mock\"}"))))))
           (mock--send-event stream (mock--chunk (autolith::json-object) :finish "tool_calls"))))
        (t
         (say "The person asks about the bridge. I should say what changed and show it."
              :member "reasoning_content")
         (say *mock-answer* :pause (if slow-p 0.3 0.02))
         (mock--send-event stream (mock--chunk (autolith::json-object) :finish "stop"))))
      (mock--send-event
       stream
       (autolith::json-encode
        (autolith::json-object
         "id"      "chatcmpl-mock"
         "object"  "chat.completion.chunk"
         "model"   "mock-1"
         "choices" (vector)
          "usage"   (autolith::json-object
                     "prompt_tokens" 1200 "completion_tokens" 180 "total_tokens" 1380
                     "prompt_tokens_details"
                     (autolith::json-object "cached_tokens" (if (search "slowly" last-user) 1024 0))))))
      (mock--send-event stream "[DONE]")
      (mock--send stream (format nil "0~C~C~C~C" #\Return #\Newline #\Return #\Newline))))

  nil)

(-> mock--answer (stream) null)
(defun mock--answer (stream)
  "Answer the request on STREAM."
  (multiple-value-bind (method body) (mock--read-request stream)
    (cond
      ((string= method "GET")
       (mock--send-json stream
                        (autolith::json-object
                         "object" "list"
                         "data"   (vector (autolith::json-object "id" "mock-1" "object" "model")))))
      (t
       (let ((request (autolith::json-decode body)))
         (if (eq (autolith::json-get request "stream") t)
             (mock--stream stream request)
             (mock--send-json
              stream
              (autolith::json-object
               "id"      "chatcmpl-mock"
               "object"  "chat.completion"
               "model"   "mock-1"
               "choices" (vector (autolith::json-object
                                  "index"         0
                                  "finish_reason" "stop"
                                  "message"       (autolith::json-object "role"    "assistant"
                                                                         "content" *mock-title*)))
               "usage"   (autolith::json-object "prompt_tokens" 10 "completion_tokens" 3 "total_tokens" 13))))))))
  nil)

(-> mock-start () integer)
(defun mock-start ()
  "Start the mock model on a free local port. Returns the port.

Each request is answered on a separate thread. If a client disconnects in the
middle of an answer, only that thread ends."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
    (sb-bsd-sockets:socket-listen socket 16)
    (sb-thread:make-thread
     (lambda ()
       (loop
         (let ((client (sb-bsd-sockets:socket-accept socket)))
           (sb-thread:make-thread
            (lambda ()
              (let ((stream (sb-bsd-sockets:socket-make-stream client
                                                               :input        t
                                                               :output       t
                                                               :element-type '(unsigned-byte 8)
                                                               :buffering    ':full)))
                (unwind-protect
                     (handler-case (mock--answer stream)
                       (error ()
                         nil))
                  (ignore-errors (close stream :abort t)))))
            :name "mock model answer"))))
     :name "mock model")
    (nth-value 1 (sb-bsd-sockets:socket-name socket))))


;;;; -- A Separate World --

(-> exercise-live--world-root () string)
(defun exercise-live--world-root ()
  "Return the directory of the temporary world from AUI_EXERCISE_WORLD.

Exit if the variable is empty. Also exit if a directory for the state or the
logins of Autolith is outside the world directory. The world of a person must
not be changed by the exercise."
  (let ((root (uiop:getenv "AUI_EXERCISE_WORLD")))
    (unless (and root
                 (plusp (length root))
                 (every (lambda (name)
                          (let ((value (uiop:getenv name)))
                            (and value (uiop:string-prefix-p root value))))
                        '("XDG_DATA_HOME" "XDG_STATE_HOME" "XDG_CONFIG_HOME" "CODEX_HOME" "GROK_HOME")))
      (format t "~&Run script/exercise-live. The exercise needs the separate world created by that script.~%")
      (finish-output)
      (sb-ext:exit :code 64 :abort t))
    root))

(-> exercise-live--prepare (string integer) null)
(defun exercise-live--prepare (root port)
  "Register two mock providers on PORT in the world under ROOT."
  (let* ((configuration (autolith::configuration-create :immutable-p t :defer-provider-validation-p t))
         (init          (merge-pathnames "init.lisp" (autolith::config :config-root configuration)))
         (keys          (autolith::configuration-api-keys-path configuration)))
    (unless (and (uiop:string-prefix-p root (namestring init))
                 (uiop:string-prefix-p root (namestring keys)))
      (format t "~&The configuration of Autolith is not under ~A. It is left as it is.~%" root)
      (finish-output)
      (sb-ext:exit :code 64 :abort t))
    ;; script/exercise-live uses this file to stop the server if this process dies first.
    (with-open-file (stream (format nil "~A/autolith-program" root) :direction ':output :if-exists ':supersede)
      (write-line (installation-program) stream))
    (ensure-directories-exist init)
    (with-open-file (stream init :direction ':output :if-exists ':supersede)
      (loop for (provider model) in '(("mock" "mock-1") ("mock-alt" "mock-2"))
            do (format stream "(register-openai-compatible-provider~% :name        ~S~% :description \"A provider for the live exercise\"~% :endpoint    \"http://127.0.0.1:~D/v1/chat/completions\"~% :models      '(~S))~%"
                       provider port model))
      (write-line "(setf (config :cache-miss-notices-p) t)" stream))
    (ensure-directories-exist keys)
    (dolist (name '("mock" "mock-alt"))
      (autolith::api-key-credential-manager-save-key
       (autolith::api-key-credential-manager-create :provider-name name :pathname keys)
       "a-key-that-opens-nothing")))
  nil)


;;;; -- The Exercise --

(-> exercise-live--until (workbench function &key (:seconds real) (:observe (or null function))) boolean)
(defun exercise-live--until (workbench predicate &key (seconds 60) observe)
  "Apply events until PREDICATE is true or SECONDS elapse. Call OBSERVE on each queued event if given."
  (let ((deadline (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))
    (loop
      (when (funcall predicate)
        (return t))
      (when (> (get-internal-real-time) deadline)
        (return nil))
      (if observe
          (progn
            (dolist (event (ui-queue-drain (workbench-queue workbench)))
              (funcall observe event)
              (workbench-apply workbench event))
            (lightfast:wait 0.05))
          (main--settle workbench 0.2)))))

(-> exercise-live--type (workbench string integer) null)
(defun exercise-live--type (workbench text code)
  "Put TEXT in the composer and press the key with the code CODE in the composer."
  (setf (composer-text workbench) text)
  (window--editor-key workbench (make-key-event :code code))
  nil)

(-> exercise-live--entries (workbench symbol) list)
(defun exercise-live--entries (workbench class)
  "Return the entries of CLASS in the transcript, oldest first."
  (remove-if-not (lambda (entry)
                   (typep entry class))
                 (coerce (transcript-entries (workbench-transcript workbench)) 'list)))

(-> exercise-live--picture (workbench string) null)
(defun exercise-live--picture (workbench name)
  "Write a picture of the window as NAME.png into the directory from AUI_EXERCISE_SHOTS, if the variable is set."
  (let ((directory (uiop:getenv "AUI_EXERCISE_SHOTS")))
    (when (and directory (plusp (length directory)))
      (window-arrange workbench)
      (save-window-picture
       (workbench-window workbench)
       (uiop:native-namestring
        (merge-pathnames (format nil "~A.png" name)
                         (uiop:ensure-directory-pathname directory))))))
  nil)

(-> exercise-live--idle-p (workbench) boolean)
(defun exercise-live--idle-p (workbench)
  "Return T if the channel is attached and has no active or pending work."
  (and (workbench-attached-p workbench)
       (not (workbench-working-p workbench))
       (null (workbench-approval workbench))
       (null (workbench-pending workbench))))

(-> exercise-live--goal-met-p (workbench) boolean)
(defun exercise-live--goal-met-p (workbench)
  "Check the terminal status of the mock goal on mission and legacy servers."
  (let ((goal (workbench-goal workbench)))
    (eq (getf goal :status) (if (eq (getf goal :kind) ':mission) ':verified ':complete))))

(-> exercise-live--current-p (workbench) boolean)
(defun exercise-live--current-p (workbench)
  "Check that the attached channel has a selected sidebar row."
  (and (workbench-attached-p workbench)
       (some (lambda (row)
               (and (equal (workbench-channel workbench) (getf row :id)) (getf row :current-p)))
             (sidebar-entries workbench))))

(-> exercise-live--native-status (workbench) null)
(defun exercise-live--native-status (workbench)
  "Invoke (status), then evaluate Lisp through the composer and inspect both native results."
  (let ((known   (map 'list #'entry-identifier (transcript-entries (workbench-transcript workbench))))
        (panel-p nil))
    (exercise-live--type workbench "(status)" #xff0d)
    (exercise-expect
     "(status) produces a structured status panel through native invocation"
     (exercise-live--until
      workbench (lambda () panel-p)
      :observe (lambda (event)
                 (when (typep event 'channel-event)
                   (destructuring-bind (kind &rest fields) (channel-event-payload event)
                     (when (eq kind ':native-transcript)
                       (dolist (record (getf fields :records))
                         (let* ((body (getf record :data))
                                (text (native-transcript--text record)))
                           (when (and (not (member (native-transcript--identifier (getf record :id)) known :test #'equal))
                                      (eq (getf record :kind) ':notice)
                                      (eq (getf body :format) ':document)
                                      (stringp text) (search "mock-1" text))
                             (setf panel-p t)))))))))))
  (exercise-live--picture workbench "live-native-status")
  (let ((known   (map 'list #'entry-identifier (transcript-entries (workbench-transcript workbench))))
        (value-p nil))
    (exercise-live--type workbench "(+ 19 23)" #xff0d)
    (exercise-expect
     "Lisp entered in the composer produces a native Lisp value"
     (exercise-live--until
      workbench (lambda () value-p)
      :observe (lambda (event)
                 (when (typep event 'channel-event)
                   (destructuring-bind (kind &rest fields) (channel-event-payload event)
                     (when (eq kind ':native-transcript)
                       (dolist (record (getf fields :records))
                         (let ((body (getf record :data)))
                           (when (and (not (member (native-transcript--identifier (getf record :id)) known :test #'equal))
                                      (eq (getf record :kind) ':output)
                                      (eq (getf body :format) ':lisp)
                                      (equal (getf body :text) "42"))
                             (setf value-p t)))))))))))
  nil)

(-> exercise-live--files (workbench string) null)
(defun exercise-live--files (workbench root)
  "Upload Markdown, remove the client original, reopen the channel and check an agent read."
  (let* ((original (concatenate 'string root "client-files/notes.md"))
         (content  (format nil "# Uploaded notes~%Attachment evidence: glacier-7349~%"))
         (prompt   "Keep this attached Markdown file")
         (saved    nil))
    (ensure-directories-exist original)
    (with-open-file (stream original :direction ':output :if-exists ':supersede)
      (write-string content stream))
    (workbench-invoke workbench "permissions" ':full)
    (exercise-expect "the attachment exercise can read server files"
                     (exercise-live--until workbench (lambda () (eq ':full-access (workbench-permission-mode workbench)))))
    (setf (workbench-attachments workbench) (list original)
          (composer-text workbench) prompt)
    (exercise-live--picture workbench "live-file-draft")
    (composer-send workbench)
    (exercise-expect
     "the uploaded file has a server path in ordinary message text"
     (exercise-live--until
      workbench
      (lambda ()
        (let ((entry (find-if (lambda (entry) (search prompt (user-entry-text entry)))
                              (exercise-live--entries workbench 'user-entry))))
          (when entry (setf saved (mock--attachment-path (user-entry-text entry))))))))
    (delete-file original)
    (exercise-expect "the file-upload turn finishes"
                     (exercise-live--until workbench (lambda () (exercise-live--idle-p workbench))))
    (let ((valid-p (and saved (uiop:string-prefix-p root saved)
                        (not (equal saved original))
                        (equal content (uiop:read-file-string saved)))))
      (exercise-expect "the saved copy is under the private world and contains the original bytes" valid-p)
      (unless valid-p (return-from exercise-live--files nil)))
    (let ((channel (workbench-channel workbench)))
      (workbench-open workbench :channel channel)
      (exercise-expect
       "reopened history includes the saved server path"
       (exercise-live--until
        workbench
        (lambda ()
          (and (workbench-attached-p workbench)
               (some (lambda (entry) (equal saved (mock--attachment-path (user-entry-text entry))))
                     (exercise-live--entries workbench 'user-entry)))))))
    (exercise-live--type workbench "Read the attached Markdown file" #xff0d)
    (exercise-expect "the agent reads the saved file after reopen without the client original"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (and (exercise-live--idle-p workbench)
                             (some (lambda (entry)
                                     (and (equal "resource.read" (tool-entry-name entry))
                                          (eq ':completed (tool-entry-status entry))
                                          (search "glacier-7349" (tool-entry-output entry))))
                                   (exercise-live--entries workbench 'tool-entry))))))
    (exercise-live--picture workbench "live-file-history"))
  nil)

(-> exercise-live--native-mode (workbench &key (:modes list)) null)
(defun exercise-live--native-mode (workbench &key modes)
  "Test that permission menu clicks change the native channel mode."
  (let* ((state (unless modes (session--call (workbench-session workbench) ':state nil)))
         (modes (or modes
                    (append '(:full-access)
                            (when (member ':sandboxed (getf state :permission-modes))
                              '(:sandboxed))
                            '(:ask :auto)))))
    (dolist (mode modes)
      (exercise--draw workbench)
      (exercise-expect "click the permission chip" (exercise--click workbench ':mode))
      (exercise--draw workbench)
      (let* ((menu  (workbench-overlay workbench))
             (index (and menu (position mode (overlay-shown-choices menu) :key #'choice-value))))
        (exercise-expect (format nil "click the ~A permission menu row" mode)
                         (and index (exercise--click workbench (list ':choice index)))))
      (exercise-expect (format nil "the selected ~A permission mode appears in channel state" mode)
                       (exercise-live--until workbench
                                             (lambda () (eq (workbench-permission-mode workbench) mode))
                                             :seconds 30))))
  (exercise-live--picture workbench "live-permissions")
  nil)

(-> exercise-live--drop-socket (workbench) null)
(defun exercise-live--drop-socket (workbench)
  "Shut down the current TCP socket without unsubscribing or stopping the server."
  (let* ((connection (world--connection (workbench-world workbench)))
         (socket     (autolith-protocol::world-mux-connection-socket connection)))
    (sb-bsd-sockets:socket-shutdown socket :direction ':io))
  nil)

(-> exercise-live--native-reconnect (workbench) null)
(defun exercise-live--native-reconnect (workbench)
  "Drop the TCP socket and check that retry resumes the operation scope."
  (let* ((world              (workbench-world workbench))
         (connection         (world--connection world))
         (hello              (autolith-protocol:world-mux-connection-hello connection))
         (channel            (workbench-channel workbench))
         (previous-operation nil))
    ;; Compare an acknowledged open with its receipt after losing the socket.
    (let* ((ticket    (autolith-protocol:world-mux-begin-call connection ':open :fields (list :channel channel)))
           (reply     (autolith-protocol:world-mux-await-call connection ticket))
           (operation (autolith-protocol:world-mux-ticket-operation-id ticket)))
      (setf previous-operation operation)
      (exercise-live--drop-socket workbench)
      (autolith-protocol:world-mux-await-closed connection)
      (exercise-expect "the server returns the original open receipt after TCP loss"
                       (and (equal channel (getf reply :channel-id))
                            (equal (list :result reply)
                                   (world--receipt world (getf hello :server-id) (getf hello :operation-scope)
                                                   :operation operation)))))
    (exercise-expect "the attachment closes after TCP loss"
                     (exercise-live--until workbench
                                           (lambda () (eq (workbench-attachment workbench) ':closed))))
    (workbench-retry workbench)
    (exercise-expect "after retry, the same channel is open on a new connection to the same server"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (let* ((next  (world--connection world))
                               (reply (autolith-protocol:world-mux-connection-hello next)))
                          (and (workbench-attached-p workbench) (not (eq next connection))
                               (equal channel (workbench-channel workbench))
                               (equal (getf hello :server-id) (getf reply :server-id))
                               (not (equal (getf hello :connection-id) (getf reply :connection-id))))))))
    (exercise-expect "the operation scope is the same on the new connection"
                     (let ((scope (getf hello :operation-scope)))
                       (and (stringp scope)
                            (equal scope (getf (autolith-protocol:world-mux-connection-hello
                                                (world--connection world)) :operation-scope)))))
    (let* ((next      (world--connection world))
           (ticket    (autolith-protocol:world-mux-begin-call next ':open :fields (list :channel channel)))
           (reply     (autolith-protocol:world-mux-await-call next ticket))
           (operation (autolith-protocol:world-mux-ticket-operation-id ticket)))
      (exercise-expect "a mutation after recovery receives a new operation ID and a recoverable receipt"
                       (and (not (equal operation previous-operation))
                            (equal channel (getf reply :channel-id))
                            (equal (list :result reply)
                                   (world--receipt world (getf hello :server-id) (getf hello :operation-scope)
                                                   :operation operation))))))
  nil)

(-> exercise-live--delete-child (workbench) string)
(defun exercise-live--delete-child (workbench)
  "Register a saved child with one message in the exercise world."
  (let* ((configuration (world-configuration (workbench-world workbench)))
         (root          (concatenate 'string (exercise-live--world-root) "/"))
         (parent        (workbench-channel workbench)))
    (unless (and parent
                 (every (lambda (path) (uiop:string-prefix-p root (namestring path)))
                        (list (autolith::configuration-world-path configuration)
                              (autolith::configuration-conversation-root configuration)))
                 (autolith::world-channel-find (autolith::world-load configuration) parent))
      (error 'client-error :message "The exercise parent is not in the temporary world."))
    (let ((child (autolith::conversation-create configuration :parent-identifier parent
                                                             :agent-name         "delete-child")))
      (autolith::conversation-append-user-message child "Delete this child with its parent.")
      (autolith::world-register-conversation configuration child)
      (autolith::conversation-identifier child))))

(-> exercise-live--native-delete (workbench) null)
(defun exercise-live--native-delete (workbench)
  "Exercise native Delete and the older server refusal path."
  (let* ((channel       (workbench-channel workbench))
         (world         (workbench-world workbench))
         (configuration (world-configuration world))
         (root          (concatenate 'string (exercise-live--world-root) "/"))
         (old-server-p  (equal "1" (uiop:getenvp "AUI_EXERCISE_OLD_SERVER")))
         (parent        (and (not old-server-p)
                             (world-request world ':resolve :designator channel)))
         (child         (exercise-live--delete-child workbench))
         (identity      (autolith::conversation-pathname-for-id configuration child)))
    (exercise-expect "the selected channel is a temporary-world channel"
                     (and (not (sidebar--home-p workbench channel))
                          (autolith::world-channel-find (autolith::world-load configuration) channel)
                          (uiop:string-prefix-p root
                                                (namestring
                                                 (autolith::conversation-pathname-for-id configuration channel)))))
    (when parent
      (exercise-expect "the current server resolves the selected channel"
                       (equal channel (getf parent :channel-id))))
    (exercise-expect
     (if old-server-p
         "the old server catalogue contains the saved child"
         "the current server catalogue contains the saved child")
     (exercise-live--until
      workbench
      (lambda ()
         (find child (world-channel-rows world)
               :test #'equal
               :key  (lambda (row) (getf row :id))))
      :seconds 30))
    (exercise-expect
     "the saved child has history before it is opened"
     (exercise-live--until
      workbench
      (lambda ()
        (getf (world-request world ':history :channel-id child :limit 1) :records))
      :seconds 30))
    (when old-server-p
      (let* ((session (workbench-session workbench))
             (route   (session-deletion-route session))
             (report  nil))
        (workbench-delete-channel workbench channel)
        (let ((overlay (workbench-overlay workbench)))
          (exercise-expect
           "the old server refuses Delete without confirmation"
           (exercise-live--until
            workbench
            (lambda ()
              (and overlay report
                   (equal (notice-text report) (workbench-notice workbench))
                   (null (workbench-overlay workbench))
                   (null (workbench--deletion workbench))
                   (workbench-attached-p workbench)
                   (eq session (workbench-session workbench))
                   (eq route (session-deletion-route session))
                   (equal channel (workbench-channel workbench))
                   (autolith::world-channel-find (autolith::world-load configuration) channel)
                   (autolith::world-channel-find (autolith::world-load configuration) child)
                   (autolith::conversation-storage-active-pathname identity)))
            :observe (lambda (event)
                         (when (typep event 'result-event)
                           (let ((request (result-event-request event)))
                             (when (and (consp request)
                                        (eq ':resolve-deletion (first request))
                                        (eq route (second request))
                                        (eq overlay (third request))
                                        (eq ':condition (result-event-outcome event)))
                               (setf report (result-event-report event))))))
            :seconds 30))))
      (return-from exercise-live--native-delete nil))
    (dolist (action '(:cancel :delete))
      (exercise--draw workbench)
      (exercise-expect "click Delete in the channel toolbar"
                       (exercise--click workbench ':delete-channel))
      (exercise-expect "the current server uses the local Delete picker"
                       (exercise-live--until
                        workbench
                        (lambda ()
                          (let ((overlay (workbench-overlay workbench)))
                            (and overlay
                                 (eq (overlay-kind overlay) ':picker)
                                 (equal '("Cancel" "Delete")
                                        (mapcar #'choice-label (overlay-choices overlay))))))
                        :seconds 5))
      (let ((choice (find action (overlay-choices (workbench-overlay workbench))
                          :key #'choice-value)))
        (exercise--draw workbench)
        (exercise-expect "click the selected option in the local Delete picker"
                         (and choice
                              (exercise--click
                               workbench
                               (list ':choice
                                     (position choice (overlay-choices (workbench-overlay workbench))))))))
      (if (eq action ':cancel)
          (exercise-expect "dismissing Delete leaves the durable source and child intact"
                           (exercise-live--until
                            workbench
                            (lambda ()
                              (and (null (workbench-overlay workbench))
                                   (workbench-attached-p workbench)
                                   (equal channel (workbench-channel workbench))
                                   (autolith::world-channel-find
                                    (autolith::world-load configuration) channel)
                                   (autolith::world-channel-find
                                    (autolith::world-load configuration) child)
                                   (autolith::conversation-storage-active-pathname identity)))))
          (let ((request (workbench--deletion workbench))
                (receipt nil))
            (exercise-expect
             "the native Delete receipt is observed before the inbox opens"
             (exercise-live--until
              workbench (lambda () (not (null receipt)))
              :observe (lambda (event)
                         (when (and request
                                    (typep event 'result-event)
                                    (eq request (result-event-request event))
                                    (eq ':ok (result-event-outcome event))
                                    (equal channel (workbench-channel workbench)))
                           (setf receipt (result-event-value event))))
              :seconds 30))
            (exercise-expect "the receipt identifies the deleted channel and names a destination"
                             (and (equal channel (getf receipt :source))
                                  (equal channel (getf receipt :target))
                                  (stringp (getf receipt :operation-id))
                                  (stringp (getf receipt :destination))))
            (exercise-expect "confirming Delete opens the inbox and removes the old channel"
                             (exercise-live--until
                              workbench
                              (lambda ()
                                (and (workbench-attached-p workbench)
                                     (equal (getf receipt :destination) (workbench-channel workbench))
                                     (sidebar--home-p workbench (workbench-channel workbench))
                                     (not (find channel (sidebar-entries workbench)
                                                :test #'equal
                                                :key  (lambda (row) (getf row :id)))))))))))
    (exercise-expect "the child is gone from the catalogue"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (not (autolith::world-channel-find
                              (autolith::world-load configuration) child)))))
    (exercise-expect "the saved history of the child is gone"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (null (autolith::conversation-storage-active-pathname identity)))))
    (workbench-delete-channel workbench (workbench-channel workbench))
    (exercise-expect "the inbox cannot be deleted"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (and (equal (workbench-notice workbench) "the inbox cannot be deleted")
                             (null (workbench-approval workbench))))))))

(-> exercise-live--launcher (workbench string string) null)
(defun exercise-live--launcher (workbench root directory)
  "Open the current channel in a second AUI process and send a prompt through it."
  (let ((shot    (format nil "~A/client.png" root))
        (program (namestring (asdf:system-relative-pathname :aui "script/run")))
        (text    "Message from the framed AUI client."))
    (uiop:run-program (list (installation-program) "client" "--" program "--client" "-C" directory
                            "--size" "900x650" "--shot" shot "--shot-after" "3" "--prompt" text
                            "open" (workbench-channel workbench))
                      :output ':interactive :error-output ':interactive)
    (exercise-expect "the framed AUI client sends its prompt to the selected channel"
                     (and (probe-file shot)
                          (exercise-live--until workbench
                                                (lambda ()
                                                  (find text (exercise-live--entries workbench 'user-entry)
                                                        :key #'user-entry-text :test #'equal)))))
    (exercise-live--until workbench (lambda () (not (workbench-working-p workbench)))))
  nil)

(-> exercise-live--native-history (workbench) null)
(defun exercise-live--native-history (workbench)
  "Load an older page from a two-record cut on the live channel."
  (let* ((world   (workbench-world workbench))
         (channel (workbench-channel workbench))
         (latest  (world-request world ':history :channel-id channel :limit 2))
         (before  (getf latest :next-cursor))
         (records (getf latest :records))
         (queue   (make-ui-queue))
         (session (make-instance 'session :world world :queue queue :generation 0 :identifier channel)))
    (setf (session--records session) records
          (session--history-cursor session) before)
    (when before
      (session--deliver-history session))
    (let* ((event  (first (ui-queue-drain queue)))
           (merged (and event (getf (rest (channel-event-payload event)) :records))))
      (exercise-expect "the session prepends an older page to the two latest records"
                       (and (= 2 (length records)) (> (length merged) 2)
                            (equal records (last merged 2))
                            (native-transcript--order< (getf (first merged) :order)
                                                       (getf (first records) :order))))))
  nil)

(-> exercise-live--peer-answer (workbench string) null)
(defun exercise-live--peer-answer (workbench value)
  "Answer on a second connection and check that the original route receives the settlement."
  (let* ((configuration (world-configuration (workbench-world workbench)))
         (connection    (autolith-protocol:world-mux-connect (endpoint-from-launcher configuration)
                                                           :capabilities '(:approvals)))
         (approval      (workbench-approval workbench)))
    (unwind-protect
         (progn
           (exercise-expect
            "both connections reach the same server"
            (equal (getf (autolith-protocol:world-mux-connection-hello connection) :server-id)
                   (getf (autolith-protocol:world-mux-connection-hello (world--connection (workbench-world workbench)))
                         :server-id)))
          (multiple-value-bind (identifier started-p incarnation)
              (autolith::world-client-open connection :channel (workbench-channel workbench))
            (declare (ignore started-p))
            (let* ((session (make-instance 'session :world (workbench-world workbench) :queue (make-ui-queue)
                                                    :generation 0 :identifier identifier))
                   (peer    (make-instance 'session-subscription :session session :identifier identifier
                                                                  :connection connection
                                                                  :fields     (list :incarnation incarnation :approves-p t)
                                                                  :topics     '(:interaction-opened :interaction-updated
                                                                                :interaction-settled))))
              (unwind-protect
                   (progn
                     (autolith-protocol:channel-subscription-attach peer)
                     (let ((reply     (autolith-protocol:channel-subscription-call
                                       peer ':answer-interaction :interaction-id (getf approval :id)
                                       :revision (getf approval :revision) :action ':choose :value value))
                           (settled-p nil))
                       (exercise-expect "the second connection can answer the approval"
                                        (eq (getf reply :status) ':accepted))
                       (exercise-expect
                        "the original connection receives the approval settlement"
                        (exercise-live--until workbench
                                              (lambda () (and settled-p (null (workbench-approval workbench))))
                                              :seconds 10
                                              :observe
                                              (lambda (event)
                                                (when (typep event 'channel-event)
                                                  (let* ((fields (rest (channel-event-payload event)))
                                                         (data   (getf fields :data)))
                                                    (when (and (eq (getf fields :topic) ':interaction-settled)
                                                               (equal (getf data :id) (getf approval :id))
                                                               (eql (getf data :revision) (getf approval :revision))
                                                               (eq (getf data :status) ':accepted))
                                                      (setf settled-p t))))))))
                     (exercise-expect
                      "the approved turn ends while both connections are open"
                      (exercise-live--until workbench
                                            (lambda () (exercise-live--idle-p workbench))
                                            :seconds 25)))
                 (session--release peer)))))
      (autolith-protocol:world-mux-close connection)))
  nil)

(-> exercise-live--rename (workbench string) null)
(defun exercise-live--rename (workbench target)
  "Rename the agent in TARGET from another channel and check its participant ID."
  (let* ((current (workbench-channel workbench))
         (name    "renamed-from-sidebar")
         (world   (workbench-world workbench))
         (row     (find target (world-channel-rows world) :test #'equal
                        :key                                    (lambda (entry) (getf entry :id))))
         (agent   (find-if (lambda (participant)
                            (and (eq (getf participant :kind) ':agent)
                                 (equal (getf participant :residence) target)))
                          (world-participants world))))
    (exercise-expect "the rename target is a participant in a different channel"
                     (and (not (equal current target)) (stringp (getf agent :identifier))))
    (window-show-sidebar workbench t)
    (setf (workbench-filter workbench) (channel-display-name target))
    (exercise--draw workbench)
    (when (exercise--click workbench (list ':channel target) :button 3)
      (exercise-live--picture workbench "live-sidebar-rename")
      (let* ((menu   (workbench-overlay workbench))
             (choice (and menu (find "Rename…" (overlay-choices menu) :test #'equal :key #'choice-label))))
        (when choice
          (overlay-choose workbench choice))))
    (let ((prompt (workbench-overlay workbench)))
      (exercise-expect "right-click Rename prefills the name of the clicked channel"
                       (and (getf row :name)
                            prompt (eq (overlay-kind prompt) ':prompt)
                            (equal (getf row :name) (overlay-query prompt))))
      (when (and prompt (eq (overlay-kind prompt) ':prompt))
        (setf (overlay-query prompt) name)
        (overlay-accept workbench)))
    (exercise-expect "Rename updates the clicked channel without switching to it"
                     (exercise-live--until
                      workbench
                      (lambda ()
                        (and (equal current (workbench-channel workbench))
                             (some (lambda (entry)
                                     (and (equal target (getf entry :id))
                                          (equal name (getf entry :name))))
                                   (world-channel-rows world))))))
    (exercise-expect "the same participant ID has the new name"
                     (let ((updated (find (getf agent :identifier) (world-participants world) :test #'equal
                                          :key                                                      (lambda (participant) (getf participant :identifier)))))
                       (equal name (getf updated :name)))))
  nil)

(-> exercise-live-run () integer)
(defun exercise-live-run ()
  "Exercise live turns against the mock model. Returns the number of failed expectations."
  (let ((root (exercise-live--world-root)))
    (exercise-live--prepare root (mock-start))
    (lightfast:load-library)
    (lightfast:enable-thread-wakeups)
    (theme-install)
    (let* ((directory                (uiop:native-namestring
                                      (ensure-directories-exist
                                       (uiop:ensure-directory-pathname (format nil "~A/work/bridge" root)))))
           (launch                   (launch-parse (list "-C" directory "--model" "mock/mock-1"
                                                         "--size" "1200x800" "--shot" "unused.png")))
           (workbench                (make-instance 'workbench
                                                    :launch launch
                                                    :world  (launch-world launch)
                                                    :queue  (make-ui-queue :wakeup #'lightfast:awake)))
           (*stage-failure-function* (lambda (report)
                                       (incf *exercise-failures*)
                                       (format t "~&  FAIL  ~A~%" report))))
      (workbench--reset-channel workbench)
      (window-build workbench)
      (main--start workbench)
      (window-show workbench)
      (unwind-protect
           (progn
             (exercise-expect "the launcher starts a server and AUI attaches to a channel"
                              (exercise-live--until workbench
                                                    (lambda () (workbench-attached-p workbench))
                                                    :seconds 90))
             (main--settle workbench 1)
             (exercise-expect "the model of the channel is the model given on the command line"
                              (search "mock-1" (or (workbench-model workbench) "")))
             (loop for selection in '(("mock-2" "mock-alt") ("mock-1" "mock"))
                   for model = (first selection)
                   do (composer--choose-model workbench)
                      (let ((choice (find selection (composer--model-choices workbench) :test #'equal :key #'choice-value)))
                        (when choice
                          (overlay-choose workbench choice))
                        (exercise-expect
                         "the model picker changes providers"
                         (and choice
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (search model (or (workbench-model workbench) "")))
                                                    :seconds 5)))))
             (main--settle workbench 0.5)
             (exercise-expect
              "switching models does not abort in the terminal effort picker"
              (flet ((effort-error-p (text)
                       (and text (search "Usage: (effort" text))))
                (and (notany (lambda (entry)
                               (or (effort-error-p (notice-entry-text entry))
                                   (effort-error-p (notice-entry-body entry))))
                             (exercise-live--entries workbench 'notice-entry))
                     (notany (lambda (entry)
                               (effort-error-p (output-entry-text entry)))
                             (exercise-live--entries workbench 'output-entry)))))
             ;; A turn that is watched while it streams.
             (exercise-live--type workbench "Tell me about the bridge, slowly" #xff0d)
             (exercise-expect "pressing Enter sends the message, and the agent starts to work"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (workbench-working-p workbench))))
             (exercise-expect "the answer is streamed while the agent works"
                              (exercise-live--until
                               workbench
                               (lambda ()
                                 (and (workbench-working-p workbench)
                                      (some (lambda (entry)
                                              (search "What I found" (assistant-entry-text entry)))
                                            (exercise-live--entries workbench 'assistant-entry))))))
             (exercise-expect "the reasoning of the model is shown as a thought"
                              (exercise-live--entries workbench 'reasoning-entry))
             (exercise-live--picture workbench "live-streaming")
             ;; A follow-up message queued while the agent works.
             (exercise-live--type workbench "Now use a shell tool to look around" #xff09)
             (main--settle workbench 0.5)
             (exercise-expect "pressing Tab queues a follow-up message"
                              (find "Now use a shell tool to look around" (workbench-pending workbench)
                                    :key #'second :test #'equal))
             (exercise-expect "the follow-up is queued on the server"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (plusp (getf (workbench--pending-counts workbench) :queued 0)))
                                                    :seconds 20))
             ;; The follow-up message leads to a command. The command needs an approval.
             (exercise-expect "an approval is requested before the command runs"
                              (and (exercise-live--until workbench
                                                         (lambda ()
                                                            (and (workbench-attached-p workbench)
                                                                 (workbench-approval workbench)))
                                                         :seconds 120)
                                   (progn
                                     (exercise--draw workbench)
                                     (exercise--region workbench '(:approval nil "once")))))
             (exercise-live--picture workbench "live-approval")
             (when (workbench-approval workbench)
               (if (uiop:getenv "AUI_EXERCISE_LOCAL_APPROVAL")
                   (exercise-expect "the original window answers the approval"
                                    (exercise--click workbench '(:approval nil "once")))
                   (exercise-live--peer-answer workbench "once")))
             (exercise-live--until workbench
                                   (lambda () (or (exercise-live--idle-p workbench)
                                                  (eq (workbench-attachment workbench) ':closed)))
                                   :seconds 25)
             (main--settle workbench 1)
             (unless (workbench-attached-p workbench)
               (workbench-retry workbench)
               (exercise-expect "the window reattaches after the approval channel exits"
                                (exercise-live--until workbench
                                                      (lambda () (workbench-attached-p workbench))
                                                      :seconds 25)))
             (exercise-expect "the provider cache document includes measured lost reads"
                              (some (lambda (notice)
                                      (and (eq (getf (notice-entry-document notice) :subject) ':prompt-cache)
                                           (eq (notice-entry-tone notice) ':failure)
                                           (search "cached tokens lost" (notice-entry-text notice))))
                                    (exercise-live--entries workbench 'notice-entry)))
             (exercise-live--picture workbench "live-cache-miss")
             (let ((tool (first (exercise-live--entries workbench 'tool-entry))))
               (exercise-expect "the shell call includes the command and the output stream"
                                (and tool
                                     (equal "echo hello from the mock" (entries--argument tool "command"))
                                     (search "hello from the mock" (tool-entry-output tool))
                                     (getf (tool-entry-details tool) :output-streams)))
               (when tool
                 (setf (entry-expanded-p tool) t)
                 (workbench-redraw workbench)
                 (exercise-live--picture workbench "live-tool")
                 (setf (entry-expanded-p tool) nil)))
             (exercise-live--native-reconnect workbench)
             (exercise-live--native-history workbench)
             (exercise-live--launcher workbench root directory)
             ;; Stopping a turn in the middle.
             (let ((previous    (getf (workbench-status workbench) :turn-token))
                   (cancelled-p nil))
               (exercise-live--type workbench "Tell me again, slowly" #xff0d)
               (exercise-expect
                "a new turn is running before Escape"
                (exercise-live--until workbench
                                      (lambda ()
                                        (let ((token (getf (workbench-status workbench) :turn-token)))
                                          (and (workbench-attached-p workbench) (workbench-working-p workbench)
                                               token (not (equal previous token)))))
                                      :seconds 20))
               (window--editor-key workbench (make-key-event :code #xff1b))
               (exercise-expect
                "after pressing Escape, the submission is cancelled and the channel is open"
                (exercise-live--until workbench
                                      (lambda () (and cancelled-p (exercise-live--idle-p workbench)))
                                      :seconds 20
                                      :observe (lambda (event)
                                                 (when (typep event 'channel-event)
                                                   (let ((fields (rest (channel-event-payload event))))
                                                     (when (and (eq (getf fields :topic) ':work-finished)
                                                                (eq (getf (getf fields :data) :outcome) ':cancelled))
                                                       (setf cancelled-p t))))))))
             ;; Steering a running turn.
             (exercise-live--type workbench "Tell me once more, slowly, @bridge-builder" #xff0d)
             (exercise-live--until workbench
                                   (lambda ()
                                     (workbench-working-p workbench)))
             (main--settle workbench 1)
             (exercise-live--type workbench "Also say which fonts" #xff0d)
             (exercise-expect "pressing Enter while the agent works sends the message as steering"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (third (find "Also say which fonts" (workbench-pending workbench)
                                                                   :key #'second :test #'equal)))
                                                    :seconds 5))
             (exercise-expect "the agent takes up the steering message"
                              (and (exercise-live--until workbench
                                                         (lambda ()
                                                           (exercise-live--idle-p workbench))
                                                         :seconds 180)
                                   (find "Also say which fonts" (exercise-live--entries workbench 'user-entry)
                                         :key #'user-entry-text :test #'equal)))
             (exercise-expect "the mention in the prompt resolves to the agent in this channel"
                              (let* ((message (find "Tell me once more, slowly, @bridge-builder"
                                                    (exercise-live--entries workbench 'user-entry)
                                                    :key #'user-entry-text :test #'equal))
                                     (binding (and message (first (entry-mentions message)))))
                                (and (equal (getf binding :label) "@bridge-builder")
                                     (equal (workbench-channel workbench)
                                            (world-participant-channel (workbench-world workbench)
                                                                       (getf binding :participant-id))))))
             (exercise-live--native-status workbench)
             (exercise-expect "the channel has the title given by the model"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (search "short title" (workbench-title workbench)))))
             (exercise-expect "the channel list contains the agent name given by the model"
                              (exercise-live--until
                               workbench
                               (lambda ()
                                 (equal "bridge-builder"
                                        (getf (find (workbench-channel workbench)
                                                    (world-entries (workbench-world workbench))
                                                    :key  (lambda (entry)
                                                            (getf entry :id))
                                                    :test #'equal)
                                              :name)))))
             ;; The chips under the composer are used to change the settings of the channel.
             (workbench-invoke workbench "effort" "low")
             (exercise-expect "the effort of the channel can be changed"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (equal "low" (workbench-effort workbench)))
                                                    :seconds 30))
             (exercise-live--native-mode workbench)
             (exercise-live--type workbench "Check permissions, slowly" #xff0d)
             (exercise-expect "the permission picker is exercised while the agent works"
                              (exercise-live--until workbench (lambda () (workbench-working-p workbench))))
             (exercise-live--native-mode workbench :modes '(:ask :auto))
             (exercise-expect "the permission test turn finishes"
                              (exercise-live--until workbench (lambda () (exercise-live--idle-p workbench))))
             ;; The folder of the channel can be changed by the person.
             (let ((folder (namestring (uiop:ensure-directory-pathname (format nil "~A/work/elsewhere" root)))))
               (ensure-directories-exist folder)
               (workbench-submit workbench (format nil "(cwd ~S)" folder))
               (exercise-expect "the folder of a channel can be changed, and the new folder is shown in the window"
                                (exercise-live--until workbench
                                                      (lambda ()
                                                        (equal folder (workbench-directory workbench)))
                                                      :seconds 30)))
             ;; A goal is set in the channel and read by the window.
             ;; The goal is met if the agent says so.
             (workbench-submit workbench "(goal \"Keep the bridge building.\")")
             (exercise-expect "a goal set in the channel is read by the window"
                              (exercise-live--until
                               workbench
                               (lambda ()
                                 (equal "Keep the bridge building." (getf (workbench-goal workbench) :objective)))
                               :seconds 60))
             (exercise-expect "the goal is complete after the agent says that it is met"
                              (exercise-live--until
                               workbench
                               (lambda ()
                                 (and (exercise-live--goal-met-p workbench)
                                      (exercise-live--idle-p workbench)))
                               :seconds 180))
             ;; From Autolith 0.67.57 on, the state of the channel contains the goal.
             (let ((state (workbench-state workbench)))
               (format t "~&  note  the goal is read from ~:[the newest goal record~;the state of the channel~]~%"
                       (portable-member-p state "goal"))
               (exercise-expect "if the state contains a goal, it is the goal shown in the window"
                                (or (not (portable-member-p state "goal"))
                                    (equal "Keep the bridge building."
                                           (portable-get (portable-get state "goal") "objective")))))
             (stage-resize (workbench-stage workbench) 1500 900)
             (exercise--draw workbench)
             (exercise-expect "the completed goal can be cleared, but only a legacy goal can be edited"
                              (and (exercise--region workbench '(:console-section :goal))
                                  (eq (null (exercise--region workbench '(:console-goal :update)))
                                      (eq (getf (workbench-goal workbench) :kind) ':mission))
                                  (exercise--region workbench '(:console-goal :clear))))
             (exercise-live--picture workbench "live-goal")
             (stage-resize (workbench-stage workbench) 1200 800)
             (exercise--draw workbench)
             ;; The same channel is opened again from its history.
             (let ((channel (workbench-channel workbench)))
               (workbench-open workbench :channel channel)
               (exercise-expect "the channel is reopened from its history"
                                (and (exercise-live--until workbench
                                                           (lambda ()
                                                             (workbench-attached-p workbench))
                                                           :seconds 120)
                                     (progn
                                       (main--settle workbench 1.5)
                                       (equal channel (workbench-channel workbench)))))
               (exercise-expect "the history contains the messages, the tool call and the output of the call"
                                (and (>= (length (exercise-live--entries workbench 'user-entry)) 4)
                                     (let ((tool (first (exercise-live--entries workbench 'tool-entry))))
                                       (and tool
                                            (search "hello from the mock"
                                                    (princ-to-string (tool-entry-output tool)))))))
               (exercise-live--picture workbench "live-history")
               (exercise-expect "the goal is read from the history of the channel"
                                (and (equal "Keep the bridge building."
                                            (getf (workbench-goal workbench) :objective))
                                     (exercise-live--goal-met-p workbench)))
               (workbench-goal-request workbench ':clear)
               (exercise-expect "a goal cleared from the window is removed"
                                (exercise-live--until workbench
                                                      (lambda ()
                                                        (null (workbench-goal workbench)))
                                                      :seconds 30)))
             (exercise-expect "no failure was reported" (null (workbench-notice workbench)))
             (let ((channel (workbench-channel workbench)))
               (workbench-stop-server workbench)
               (exercise-expect "the attachment closes when the server stops"
                                (exercise-live--until workbench
                                                      (lambda ()
                                                        (and (eq (workbench-attachment workbench) ':closed)
                                                             (not (world-served-p (workbench-world workbench)))))
                                                      :seconds 90))
               (let* ((launch (launch-parse (list "-C" directory "--model" "mock/mock-1"
                                                  "--size" "700x800" "--shot" "unused.png" "open")))
                      (world  (launch-world launch))
                      (picker (make-instance 'workbench :launch launch :world world :queue (make-ui-queue))))
                 (workbench--reset-channel picker)
                 (window-build picker)
                 (unwind-protect
                      (progn
                        (main--start picker)
                        (window-show picker)
                        (exercise-expect "the desktop picker starts a stopped server and lists the saved channel without attaching"
                                         (exercise-live--until picker
                                                               (lambda ()
                                                                 (and (eq (workbench-attachment picker) ':none)
                                                                      (null (workbench-channel picker))
                                                                      (find channel (sidebar-entries picker) :test #'equal
                                                                            :key                                   (lambda (row) (getf row :id)))
                                                                      (world-served-p world)))
                                                               :seconds 120))
                        (exercise-live--picture picker "live-desktop-start")
                        (exercise--draw picker)
                        (exercise-expect "a narrow picker starts with the composer available"
                                         (and (not (window-drawer-p picker))
                                              (exercise--region picker ':send)))
                        (let ((text      "Hello from the channel picker.")
                              (directory (workbench-directory picker)))
                          (exercise-live--type picker text #xff0d)
                          (window--editor-key picker (make-key-event :code #xff0d))
                          (exercise-expect "repeat Enter neither clears the draft nor starts another channel"
                                           (and (equal text (composer-text picker))
                                                (eq (workbench-attachment picker) ':opening)
                                                (not (workbench-can-send-p picker))))
                          (exercise-expect "Enter creates a channel in the launch folder and sends the first message once"
                                           (exercise-live--until
                                            picker
                                            (lambda ()
                                              (and (workbench-attached-p picker)
                                                   (not (equal channel (workbench-channel picker)))
                                                   (equal directory (workbench-directory picker))
                                                   (equal "" (composer-text picker))
                                                   (= 1 (count text (exercise-live--entries picker 'user-entry)
                                                               :key #'user-entry-text :test #'equal))))))
                          (exercise-live--picture picker "live-picker-first-message")
                          (exercise-live--rename picker channel))
                        (world-stop-server world))
                    (workbench-close picker)))
               (exercise--draw workbench)
               (exercise-live--picture workbench "live-disconnected")
               (exercise-expect "the disconnect report can be copied before retrying"
                                (exercise--click workbench ':copy-error))
               (exercise-expect "Try again is available after shutdown" (exercise--click workbench ':retry))
               (exercise-expect "the reopened channel is current in the sidebar after restart"
                                (exercise-live--until
                                 workbench
                                 (lambda ()
                                  (and (equal (workbench-channel workbench) channel)
                                       (exercise-live--current-p workbench)))
                                 :seconds 120))
               (exercise-live--picture workbench "live-restart"))
             ;; Open another channel through the server, without changing this window's session.
             (let* ((world (workbench-world workbench))
                    (peer  (autolith::world-client-open (world-connect world) :directory directory :new-p t)))
                (exercise-expect "the sidebar catalogue includes a channel opened elsewhere after reconnect"
                                 (exercise-live--until workbench
                                                       (lambda ()
                                                         (and (exercise-live--current-p workbench)
                                                              (find peer (world-channel-rows world) :test #'equal
                                                                    :key                                  (lambda (row) (getf row :id)))))
                                                       :seconds 60)))
             (exercise-live--files workbench root)
             (exercise-live--native-delete workbench)
             ;; The world server was started only for this exercise. It is stopped from the window.
             (workbench-stop-server workbench)
             (exercise-expect "the world server is stopped from the window"
                              (exercise-live--until workbench
                                                    (lambda ()
                                                      (not (world-served-p (workbench-world workbench))))
                                                    :seconds 60)))
        (workbench-close workbench)
        ;; Stop the world server here if the exercise did not stop it.
        (uiop:run-program (list (installation-program) "stop")
                          :ignore-error-status t))))
  *exercise-failures*)

(exercise-live-run)
(exercise--finish)
