;;;; -- Interface exercise --

;;; Drive the demonstration offscreen and check the result of each input.
;;;
;;; Usage: script/exercise

(load (merge-pathnames "exercise-support.lisp" *load-truename*))

(in-package #:aui)

(-> exercise-run () integer)
(defun exercise-run ()
  "Exercise the demonstration. Returns the number of failed expectations."
  (lightfast:load-library)
  (lightfast:enable-thread-wakeups)
  (theme-install)
  (let* ((launch                   (launch-parse '("--demo" "--size" "1200x800" "--shot" "unused.png")))
         (workbench                (make-instance 'workbench
                                                  :launch launch
                                                  :world  (launch-world launch)
                                                  :queue  (make-ui-queue)))
         (*stage-failure-function* (lambda (report)
                                     (incf *exercise-failures*)
                                     (format t "~&  FAIL  ~A~%" report))))
    (workbench--reset-channel workbench)
    (window-build workbench)
    (demo-install workbench)
    (window-show workbench)
    (let ((stage      (workbench-stage workbench))
          (document   (workbench-document workbench))
          (transcript (workbench-transcript workbench)))
      (exercise--draw workbench)
      (exercise-expect "the window has a region for every control"
                       (every (lambda (identifier) (exercise--region workbench identifier))
                              '(:new-channel :delete-channel :model :effort :mode :attach :stop :channel-menu
                                :open-settings :open-files :open-commands :header-directory :document)))
      (exercise-expect "the channel list is docked in a wide window"
                       (exercise--region workbench '(:channel "B2Qweni")))
      ;; Scrolling.
      (setf (document-following-p document) nil
            (document-scroll document)      0)
      (exercise--draw workbench)
      (stage--pointer stage ':wheel (lightfast:make-pointer-event :x 700 :y 400 :dy 3))
      (exercise-expect "turning the wheel scrolls the conversation" (plusp (document-scroll document)))
      (setf (document-scroll document) 0)
      (exercise--draw workbench)
      ;; Expanding a tool call.
      (let ((entry (find-if (lambda (entry)
                              (and (typep entry 'tool-entry) (eq (tool-entry-status entry) ':failed)))
                            (transcript-entries transcript))))
        (exercise-expect "clicking a tool call expands the call"
                         (and (exercise--click workbench (list ':entry (entry-identifier entry)))
                              (entry-expanded-p entry)))
        (exercise--draw workbench)
        (let* ((detail (second (document--entry-blocks document entry)))
               (report (second (box-block-children detail))))
          (exercise-expect "a failed command has selectable diagnostics without a code frame"
                           (and (typep report 'box-block) (not (box-block-frame-p report))
                                (some (lambda (leaf) (search "Error 1" (paragraph-text (first leaf))))
                                      (block-leaves report))))))
      (let ((entry (find "demo-3" (transcript-entries transcript)
                         :key  (lambda (entry) (and (typep entry 'tool-entry) (tool-entry-call-identifier entry)))
                         :test #'equal)))
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (let* ((item  (find entry (document--items document) :key #'item-entry))
               (patch (first (box-block-children (first (second (item-blocks item)))))))
          (exercise-expect "an expanded patch has a copy button"
                           (and (typep patch 'code-block)
                                (exercise--region workbench (list ':copy (code-block-identifier patch)))))))
      (setf (document-scroll document) 0)
      (exercise--draw workbench)
      (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
        (save-window-picture (workbench-window workbench)
                             (namestring (merge-pathnames "transcript-output.png" (uiop:ensure-directory-pathname directory)))))
      ;; The same Lisp source is reformatted after a resize, before highlighting.
      (let* ((entry     (find "demo-5" (transcript-entries transcript)
                              :key  (lambda (entry) (and (typep entry 'tool-entry) (tool-entry-call-identifier entry)))
                              :test #'equal))
             (arguments (tool-entry-arguments entry))
             (source    "(loop for file in (directory \"src/**/*.lisp\") for text = (uiop:read-file-string file) when (search \"defun\" text) collect (list file (length text)) finally (return :done))"))
        (setf (tool-entry-arguments entry) (list (cons "forms" (list source))))
        (incf (entry-revision entry))
        (dolist (width '(1200 680))
          (stage-resize stage width 800)
          (document-scroll-to-entry document entry)
          (exercise--draw workbench)
          (let* ((item      (find entry (document--items document) :key #'item-entry))
                 (block     (first (box-block-children (first (second (item-blocks item))))))
                 (paragraph (text-block-paragraph block))
                 (width     (lisp-source-block-columns block))
                 (layout    (clinedi:lisp-source-layout source width)))
            (exercise-expect "expanded LOOP source matches shared layout at its measured width"
                             (string= (if (lisp-source-block-align-values-p block)
                                          (lisp-layout:format-source layout)
                                          layout)
                                      (paragraph-text paragraph)))
            (exercise-expect "expanded Lisp source has syntax highlighting"
                             (some #'span-style (paragraph-spans paragraph))))
          (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
            (save-window-picture (workbench-window workbench)
                                 (namestring (merge-pathnames (format nil "lisp-source-~D.png" width)
                                                             (uiop:ensure-directory-pathname directory))))))
        (setf (tool-entry-arguments entry) arguments)
        (incf (entry-revision entry))
        (stage-resize stage 1200 800)
        (setf (document-scroll document) 0)
        (exercise--draw workbench))
      ;; Selecting.
      (stage--pointer stage ':push (lightfast:make-pointer-event :x 560 :y 120 :button 1))
      (stage--pointer stage ':drag (lightfast:make-pointer-event :x 900 :y 600 :button 1))
      (exercise--draw workbench)
      (exercise-expect "dragging selects text across several entries"
                       (let ((text (document-selected-text document)))
                         (and text (find #\Newline text))))
      (document-clear-selection document)
      ;; The command list.
      (window--stage-key workbench (make-key-event :code  (char-code #\k)
                                                   :state lightfast:+modifier-command+))
      (exercise--draw workbench)
      (exercise-expect "pressing the command key opens the command list"
                       (and (workbench-overlay workbench)
                            (exercise--region workbench '(:operation "status"))))
      ;; In a window too low for all commands, the command list can be scrolled with the wheel.
      (stage-resize stage 1200 420)
      (exercise--draw workbench)
      (stage--pointer stage ':wheel (lightfast:make-pointer-event :x 600 :y 250 :dy 2))
      (exercise--draw workbench)
      (exercise-expect "turning the wheel scrolls the command list"
                       (plusp (overlay-scroll (workbench-overlay workbench))))
      (stage-resize stage 1200 800)
      (exercise--draw workbench)
      (overlay-key workbench (make-key-event :code #xff1b))
      (exercise-expect "pressing Escape closes the command list" (null (workbench-overlay workbench)))
      ;; Settings.
      (workbench-show-overlay workbench ':settings)
      (exercise--draw workbench)
      (exercise-expect "the settings are listed with their values"
                       (exercise--region workbench '(:setting "reasoning-effort")))
      ;; A setting with choices is changed in a picker over the settings.
      (exercise--click workbench '(:setting "reasoning-effort"))
      (exercise--draw workbench)
      (exercise-expect "clicking a setting with choices opens a picker, and the current choice is marked"
                       (and (eq ':picker (overlay-kind (workbench-overlay workbench)))
                            (find-if #'choice-current-p (overlay-choices (workbench-overlay workbench)))
                            (exercise--region workbench '(:choice 0))))
      (exercise-expect "the picker is drawn over the settings, and the settings are drawn beneath it"
                       (and (exercise--region workbench '(:overlay-window :settings))
                            (exercise--region workbench '(:overlay-window :picker))))
      (overlay-key workbench (make-key-event :code #xff1b))
      (exercise-expect "closing the picker shows the settings again"
                       (eq ':settings (overlay-kind (workbench-overlay workbench))))
      ;; A setting with a number value is changed in a prompt.
      (exercise--draw workbench)
      (exercise--click workbench '(:setting "channel-idle-minutes"))
      (exercise--draw workbench)
      (exercise-expect "clicking a setting with a free value opens a prompt that contains the current value"
                       (and (eq ':prompt (overlay-kind (workbench-overlay workbench)))
                            (equal "30" (overlay-query (workbench-overlay workbench)))
                            (exercise--region workbench ':prompt-accept)))
      (workbench-show-overlay workbench nil)
      ;; Switch colors through the menu and reread the saved choice.
      (uiop:with-temporary-file (:pathname pathname)
        (let ((*preferences-pathname* pathname)
              (*preferences-read-p*   nil)
              (*preferences*          nil)
              (draft                  (composer-text workbench)))
          (exercise-expect "a fresh interface uses the light theme" (not *theme-dark-p*))
          (setf (composer-text workbench) "Keep this draft")
          (dolist (dark-p '(t nil))
            (exercise--draw workbench)
            (exercise--click workbench ':channel-menu)
            (exercise--draw workbench)
            (let ((index (position (if dark-p "Use dark theme" "Use light theme")
                                   (overlay-choices (workbench-overlay workbench))
                                   :key #'choice-label :test #'equal)))
              (exercise--click workbench (list ':choice index)))
            (exercise--draw workbench)
            (setf *preferences-read-p* nil)
            (exercise-expect "choosing a theme changes the colors and saves the choice"
                             (and (eq dark-p *theme-dark-p*)
                                  (eq dark-p (preference ':dark-theme))
                                  (equal *paper* (if dark-p '(0 0 0) '(255 254 250)))
                                  (equal *ink* (if dark-p '(255 254 250) '(0 0 0)))))
            (exercise-expect "accent inks have contrast on ordinary and selected grounds"
                             (loop for inverted-p in '(nil t)
                                   always (let ((*on-ink-p* inverted-p))
                                            (every (lambda (pair)
                                                     (equal (ground-tint (first pair))
                                                            (if (eq dark-p inverted-p) (first pair) (rest pair))))
                                                   *accents-on-ink*))))
            (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
              (save-window-picture (workbench-window workbench)
                                   (namestring (merge-pathnames (if dark-p "dark-theme.png" "light-theme.png")
                                                               (uiop:ensure-directory-pathname directory))))))
          (exercise-expect "switching themes preserves the draft" (equal "Keep this draft" (composer-text workbench)))
          (setf (composer-text workbench) draft)))
      ;; The channel menu and the panels opened from it.
      (exercise--draw workbench)
      (exercise--click workbench ':channel-menu)
      (exercise--draw workbench)
      (exercise-expect "clicking the menu button of the channel opens the channel menu"
                       (and (eq ':menu (overlay-kind (workbench-overlay workbench)))
                            (exercise--region workbench '(:choice 0))))
      (let ((folders (position "Protected folders" (overlay-choices (workbench-overlay workbench))
                               :key #'choice-label :test #'equal)))
        (exercise-expect "the channel menu opens the protected folders panel"
                         (and folders (exercise--click workbench (list ':choice folders))
                              (equal "Protected folders" (overlay-title (workbench-overlay workbench)))))
        (exercise--draw workbench)
        (exercise-expect "the protected folders panel offers the native folder picker"
                         (exercise--region workbench ':add-protected-folder))
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (save-window-picture (workbench-window workbench)
                               (namestring (merge-pathnames "protected-folders.png" (uiop:ensure-directory-pathname directory)))))
        (workbench-show-overlay workbench nil)
        (exercise--draw workbench)
        (exercise--click workbench ':channel-menu)
        (exercise--draw workbench))
      (let ((agenda (position "Agenda" (overlay-choices (workbench-overlay workbench))
                              :key #'choice-label :test #'equal)))
        (exercise--click workbench (list ':choice agenda)))
      (exercise--draw workbench)
      (exercise-expect "the agenda is opened as a board that has a tab for each state"
                       (and (eq ':board (overlay-kind (workbench-overlay workbench)))
                            (equal '("All" "Doing" "To do" "Blocked" "Notes" "Done")
                                   (mapcar #'first (overlay-tabs (workbench-overlay workbench))))
                            (exercise--region workbench '(:tab 1))))
      (exercise--click workbench '(:tab 1))
      (exercise--draw workbench)
      (exercise-expect "clicking a tab selects the items in the state of the tab"
                       (and (= 1 (overlay-selection (workbench-overlay workbench)))
                            (= 1 (second (nth 1 (overlay-tabs (workbench-overlay workbench)))))))
      (workbench-show-overlay workbench nil)
      (panel-show-memories workbench)
      (exercise--draw workbench)
      (exercise-expect "the memories are opened as a board"
                       (equal '("All" "Stale" "Unverified" "Current")
                              (mapcar #'first (overlay-tabs (workbench-overlay workbench)))))
      (workbench-show-overlay workbench nil)
      ;; The chips under the composer.
      (exercise--draw workbench)
      (exercise--click workbench ':mode)
      (exercise--draw workbench)
      (exercise-expect "clicking the permission chip opens a menu that contains a description of each mode"
                       (and (eq ':menu (overlay-kind (workbench-overlay workbench)))
                            (every #'choice-detail (overlay-choices (workbench-overlay workbench)))))
      (workbench-show-overlay workbench nil)
      (exercise--draw workbench)
      (exercise--click workbench ':model)
      (exercise--draw workbench)
      (exercise-expect "clicking the model chip opens a picker"
                       (eq ':picker (overlay-kind (workbench-overlay workbench))))
      (workbench-show-overlay workbench nil)
      ;; If the list of models did not arrive, the choices of the model setting are offered.
      (let ((models (workbench-models workbench)))
        (setf (workbench-models workbench) nil)
        (exercise--draw workbench)
        (exercise--click workbench ':model)
        (exercise-expect "if there is no list of models, the model picker contains the choices of the model setting"
                         (and (workbench-overlay workbench)
                              (equal '("gpt-6.1-sol" "gpt-6.1-terra")
                                     (mapcar #'choice-label (overlay-choices (workbench-overlay workbench))))))
        (workbench-show-overlay workbench nil)
        (setf (workbench-models workbench) models))
      ;; Open a message from another agent and follow the link to its channel.
      (let ((message (find-if (lambda (entry)
                               (and (typep entry 'user-entry) (user-entry-sender entry)))
                             (transcript-entries transcript))))
        (document-scroll-to-entry document message)
        (exercise--draw workbench)
        (exercise-expect "clicking an agent message opens it"
                         (and (exercise--click workbench (list ':entry (entry-identifier message)))
                              (entry-expanded-p message)))
        (document-scroll-to-entry document message)
        (exercise--draw workbench)
        (exercise-expect "an open agent message has a link to the channel of the sender"
                         (exercise--region workbench (list ':row-link (list ':entry (entry-identifier message)) 1)))
        (exercise-expect "clicking an agent message closes it"
                         (and (exercise--click workbench (list ':entry (entry-identifier message)))
                              (not (entry-expanded-p message)))))
      ;; The files linked by an answer.
      (let* ((directory (uiop:ensure-directory-pathname
                         (format nil "~Aaui-exercise-~D/" (uiop:temporary-directory) (random 1000000))))
             (file      (merge-pathnames "notes on fonts.md" directory))
             (plan      (merge-pathnames "plan.md" directory)))
        (ensure-directories-exist file)
        (dolist (written (list file plan))
          (with-open-file (stream written :direction ':output :if-exists ':supersede)
            (write-line "placeholder" stream)))
        (unwind-protect
             (progn
               (setf (getf (workbench-status workbench) :cwd) (namestring directory))
               (transcript-append transcript
                                  (make-instance 'assistant-entry
                                                 :text (format nil "See [the notes](notes%20on%20fonts.md#L3), `~A:12`, the notes [again](notes%20on%20fonts.md), `make` and [the site](https://www.fltk.org)."
                                                               (uiop:native-namestring plan))))
               (exercise-expect "the files linked or named in an answer are found in the folder of the channel, once each, and the file named last is first"
                                (equal (list (truename file) (truename plan)) (files-linked workbench)))
               ;; A file changed by a tool is marked in the console.
               (transcript-append transcript
                                  (make-instance 'tool-entry
                                                 :name "resource.edit" :status ':completed
                                                 :arguments '(("uri" . "workspace:plan.md"))))
               (stage-resize stage 1500 900)
               (exercise--draw workbench)
               (exercise-expect "the console contains the files, and the file changed by a tool is marked and listed first"
                                (and (equal (list (cons (truename plan) t) (cons (truename file) nil))
                                            (digest-files (workbench-digest workbench)))
                                     (exercise--region workbench
                                                       (list ':console-file
                                                             (uiop:native-namestring (truename plan))))))
               (stage-resize stage 1200 800)
               (exercise--draw workbench)
               (exercise-expect "a link to a web page is treated as a web link"
                                (and (link-web-p "https://www.fltk.org")
                                     (null (link-file "https://www.fltk.org" (namestring directory)))))
               (exercise--draw workbench)
               (exercise--click workbench ':open-files)
               (exercise-expect "clicking the files button opens a list of the files linked by the agent"
                                (and (workbench-overlay workbench)
                                     (equal '("plan.md" "notes on fonts.md")
                                            (mapcar #'choice-label
                                                    (overlay-choices (workbench-overlay workbench))))))
               (workbench-show-overlay workbench nil))
          (setf (getf (workbench-status workbench) :cwd) "/home/you/lightfast/")
          (uiop:delete-directory-tree directory :validate (lambda (checked)
                                                            (search "aui-exercise-" (namestring checked))))))
      ;; The keys of the line editor.
      (setf (composer-text workbench) "one two three")
      (composer-caret-to-end workbench)
      (window--editor-key workbench (make-key-event :code #xff08 :state lightfast:+modifier-control+))
      (exercise-expect "pressing Ctrl-Backspace deletes a word" (string= "one two " (composer-text workbench)))
      (window--editor-key workbench (make-key-event :code (char-code #\u) :state lightfast:+modifier-control+))
      (exercise-expect "pressing Ctrl-U deletes the text up to the start of the line" (string= "" (composer-text workbench)))
      ;; The channel list can be hidden with the pointer.
      (exercise--draw workbench)
      (exercise--click workbench ':hide-sidebar)
      (exercise--draw workbench)
      (exercise-expect "the channel list can be hidden with one button and shown again with another button"
                       (and (not (workbench-sidebar-shown-p workbench))
                            (exercise--region workbench ':toggle-sidebar)))
      (exercise--click workbench ':toggle-sidebar)
      (exercise--draw workbench)
      ;; An approval.
      (setf (workbench-approval workbench) (demo-approval))
      (exercise--draw workbench)
      (exercise-expect "an approval has a button for each choice"
                       (every (lambda (option)
                                (exercise--region workbench (list ':approval (getf option :action) (getf option :value))))
                              (getf (workbench-approval workbench) :options)))
      (exercise-expect "the choices of an approval are in order and inside the window"
                       (let ((first (exercise--region workbench '(:approval nil "auto")))
                             (last  (exercise--region workbench '(:approval nil "deny"))))
                         (and first last
                              (or (< (region-x first) (region-x last))
                                  (< (region-y first) (region-y last)))
                              (every (lambda (region)
                                       (let ((identifier (region-identifier region)))
                                         (or (not (and (consp identifier) (eq (first identifier) ':approval)))
                                             (and (>= (region-x region) 0)
                                                  (<= (+ (region-x region) (region-width region))
                                                      (stage-width stage))))))
                                     (stage--regions stage)))))
      ;; The same card in a narrow window.
      (stage-resize stage 620 800)
      (exercise--draw workbench)
      (exercise-expect "in a narrow window, the choices are inside the window"
                       (let ((first (exercise--region workbench '(:approval nil "auto")))
                             (last  (exercise--region workbench '(:approval nil "deny"))))
                         (and first last
                              (< (region-y first) (region-y last))
                              (<= (+ (region-x last) (region-width last)) (stage-width stage)))))
      ;; Read a full approval entry with fixed choice rows at both window sizes.
      (setf (getf (workbench-approval workbench) :entry)
            (format nil "~{~A~%~}" (loop for index below 180 collect (format nil "line ~D: inspect this command" index))))
      (dolist (size '((1200 . 800) (520 . 420)))
        (lightfast:set-size-range (workbench-window workbench)
                                  :min-width 520 :min-height 420 :max-width 1200 :max-height 800)
        (lightfast:resize-widget (workbench-window workbench)
                                :width (first size) :height (rest size))
        (stage-resize stage (first size) (rest size))
        (setf (workbench-approval-scroll workbench) 0)
        (exercise--draw workbench)
        (let* ((entry-region  (exercise--region workbench ':approval-entry))
               (choice-region (exercise--region workbench '(:approval nil "deny")))
               (choice-y      (region-y choice-region)))
          (stage--pointer stage ':wheel
                          (lightfast:make-pointer-event :x (+ (region-x entry-region) 4)
                                                        :y (+ (region-y entry-region) 4) :dy 3))
          (exercise-expect "turning the wheel scrolls the full approval entry"
                           (plusp (workbench-approval-scroll workbench)))
          (window--stage-key workbench (make-key-event :code #xff57))
          (exercise-expect "End reaches the end of the approval entry"
                           (= (workbench-approval-scroll workbench)
                              (workbench-approval-scroll-limit workbench)))
          (exercise--draw workbench)
          (exercise-expect "approval choices are accessible while reading the entry"
                           (and (= choice-y (region-y (exercise--region workbench '(:approval nil "deny"))))
                                (>= (region-y (exercise--region workbench ':approval-card)) *header-height*)
                                (<= (+ choice-y (region-height choice-region)) (stage-height stage))
                                (= (lightfast:widget-width (workbench-window workbench)) (first size))
                                (= (lightfast:widget-height (workbench-window workbench)) (rest size))))
          (let ((activity (getf (window--layout workbench (first size) (rest size)) :activity)))
            (exercise-expect "the activity list fits between the header and approval"
                             (or (zerop (fourth activity))
                                 (and (>= (second activity) *header-height*)
                                      (<= (+ (second activity) (fourth activity))
                                          (region-y (exercise--region workbench ':approval-card)))))))
          (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
            (save-window-picture (workbench-window workbench)
                                 (namestring (merge-pathnames (format nil "approval-~D.png" (first size))
                                                              (uiop:ensure-directory-pathname directory)))))
          (window--stage-key workbench (make-key-event :code #xff50))
          (exercise-expect "Home returns to the start of the approval entry"
                           (zerop (workbench-approval-scroll workbench)))))
      (lightfast:resize-widget (workbench-window workbench) :width 1200 :height 800)
      (stage-resize stage 1200 800)
      (setf (workbench-approval workbench) nil)
      ;; Pair an opening paren, then complete a command inside the pair.
      (setf (composer-text workbench) "")
      (window--editor-key workbench (make-key-event :code (char-code #\9) :text "("))
      (exercise-expect "typing an opening paren leaves the caret inside the pair"
                       (and (string= "()" (composer-text workbench)) (= 1 (composer--caret workbench))))
      (composer--insert workbench (composer--caret workbench) "st")
      (exercise--draw workbench)
      (exercise-expect "commands are offered inside the pair"
                       (equal '("(status") (mapcar #'completion-label (completion-current workbench))))
      (window--editor-key workbench (make-key-event :code #xff09))
      (exercise-expect "pressing Tab completes the command" (string= "(status)" (composer-text workbench)))
      (setf (composer-text workbench) "/st")
      (composer--move workbench 3)
      (exercise--draw workbench)
      (exercise-expect "nothing is offered after a slash" (null (completion-current workbench)))
      ;; Sending. The demonstration has no channel, so a notice is shown.
      (setf (composer-text workbench) "hello")
      (window--editor-key workbench (make-key-event :code #xff0d))
      (exercise-expect "pressing Enter in the composer sends the text"
                       (and (workbench-notice workbench)
                            (search "not attached" (workbench-notice workbench))))
      (setf (workbench-notice workbench) nil
            (composer-text workbench)    "")
      ;; In a wide window, the console is beside the conversation.
      (stage-resize stage 1500 900)
      (exercise--draw workbench)
      (exercise-expect "in a wide window, the console is beside the conversation"
                       (let ((document (exercise--region workbench ':document))
                             (menu     (exercise--region workbench ':channel-menu))
                             (job      (exercise--region workbench '(:job "job-1"))))
                         (and document menu job
                              (>= (region-x menu) (+ (region-x document) (region-width document)))
                              (>= (region-x job) (+ (region-x document) (region-width document))))))
      (exercise-expect "the composer is under the conversation, and the status line is under the composer"
                       (let ((document (exercise--region workbench ':document))
                             (stop     (exercise--region workbench ':stop))
                             (meter    (exercise--region workbench ':context-meter)))
                         (and document stop meter
                              (< (region-x stop) (+ (region-x document) (region-width document)))
                              (>= (region-y stop) (+ (region-y document) (region-height document)))
                              (< (region-x meter) (+ (region-x document) (region-width document)))
                              (> (region-y meter) (region-y stop)))))
      ;; The edge between the conversation and the console can be dragged.
      (let* ((edge   (exercise--region workbench ':console-edge))
             (before (and edge (region-x edge))))
        (when edge
          (let ((from (lightfast:make-pointer-event :x (+ (region-x edge) 4) :y 400 :button 1))
                (to   (lightfast:make-pointer-event :x (- (region-x edge) 120) :y 400 :button 1)))
            (stage--pointer stage ':push from)
            (stage--pointer stage ':drag to)
            (stage--pointer stage ':release to)))
        (exercise--draw workbench)
        (exercise-expect "dragging the edge of the console makes the console wider"
                         (let ((after (exercise--region workbench ':console-edge)))
                           (and before after (< (region-x after) (- before 80))))))
      ;; Under the activity list, the console contains what was read from the conversation.
      (let ((first (find-if (lambda (entry)
                              (typep entry 'user-entry))
                            (transcript-entries transcript))))
        (exercise-expect "the console has a section for the plan and a section for the messages"
                         (and (exercise--region workbench '(:console-section :plan))
                              (exercise--region workbench '(:console-section :messages))
                              (exercise--region workbench (list ':console-message (entry-identifier first)))))
        (document-scroll-to-end document)
        (exercise--draw workbench)
        (exercise--click workbench (list ':console-message (entry-identifier first)))
        (exercise--draw workbench)
        (exercise-expect "clicking a message in the console scrolls the conversation to the message"
                         (and (not (document-following-p document))
                              (< (document-scroll document) 40)))
        (exercise--click workbench '(:console-section :messages))
        (exercise--draw workbench)
        (exercise-expect "clicking the name of a section closes the section"
                         (and (console--closed-p ':messages)
                              (exercise--region workbench '(:console-section :messages))
                              (null (exercise--region workbench (list ':console-message (entry-identifier first))))))
        (exercise--click workbench '(:console-section :messages))
        (exercise--draw workbench)
        (document-scroll-to-end document)
        (exercise--draw workbench))
      ;; The goal of the channel and the buttons used to change it.
      (exercise-expect "the console contains the goal and buttons to pause, change and clear it"
                       (and (exercise--region workbench '(:console-section :goal))
                            (exercise--region workbench '(:console-goal :pause))
                            (exercise--region workbench '(:console-goal :update))
                            (exercise--region workbench '(:console-goal :clear))
                            (null (exercise--region workbench '(:console-goal :resume)))))
      (exercise--click workbench '(:console-goal :clear))
      (exercise-expect "clicking Clear on the goal opens a confirmation"
                       (and (workbench-overlay workbench)
                            (eq ':picker (overlay-kind (workbench-overlay workbench)))
                            (search "Clear" (overlay-title (workbench-overlay workbench)))))
      (workbench-show-overlay workbench nil)
      (exercise--draw workbench)
      (exercise--click workbench '(:console-goal :update))
      (exercise-expect "changing the goal opens a prompt that contains the current goal"
                       (and (workbench-overlay workbench)
                            (eq ':prompt (overlay-kind (workbench-overlay workbench)))
                            (search "Lightfast builds" (overlay-query (workbench-overlay workbench)))))
      (workbench-show-overlay workbench nil)
      (let ((state (workbench-state workbench)))
        (setf (workbench-state workbench)
              (portable-object "goal" (portable-object "objective" "Port it." "status" "paused"
                                                       "kind" "mission")))
        (exercise--draw workbench)
        (exercise-expect "a paused mission has a button to resume it, and no buttons to pause or change it"
                         (and (exercise--region workbench '(:console-goal :resume))
                              (null (exercise--region workbench '(:console-goal :pause)))
                              (null (exercise--region workbench '(:console-goal :update)))))
        ;; If the state of the channel has no goal, the goal is taken from the newest goal record.
        (setf (workbench-state workbench)        (portable-object "title" "x")
              (workbench--goal-record workbench) (list :goal :seq 5 :objective "From a record." :status :active))
        (exercise--draw workbench)
        (exercise-expect "if the state has no goal, the goal is taken from the newest goal record"
                         (and (equal "From a record." (getf (workbench-goal workbench) :objective))
                              (exercise--region workbench '(:console-section :goal))))
        (setf (workbench--goal-record workbench) (list :goal :seq 6 :objective nil :status :cleared))
        (exercise--draw workbench)
        (exercise-expect "a cleared goal is not shown in the console"
                         (null (exercise--region workbench '(:console-section :goal))))
        (setf (workbench-state workbench)        state
              (workbench--goal-record workbench) nil)
        (exercise--draw workbench))
      ;; The child channels of the shown channel.
      (exercise-expect "the console contains the channels beneath the shown channel, and each channel is under the parent"
                       (let ((child      (exercise--region workbench '(:console-child "C4puSYz")))
                             (grandchild (exercise--region workbench '(:console-child "D7mWx2a"))))
                         (and (exercise--region workbench '(:console-section :children))
                              (equal '(("C4puSYz" . 0) ("D7mWx2a" . 1) ("E3nQr8b" . 0))
                                     (mapcar (lambda (row)
                                               (cons (getf row :id) (getf row :depth)))
                                             (workbench-children workbench)))
                              child grandchild
                              (< (region-y child) (region-y grandchild))
                              (null (exercise--region workbench '(:console-child "A55TkQx"))))))
      ;; More child channels than fit in the console.
      (let ((tree (workbench-demo-entries workbench)))
        (setf (workbench-demo-entries workbench)
              (append tree
                      (loop for index from 1 to 10
                            collect (list :kind ':channel :id (format nil "extra-~D" index)
                                          :name (format nil "extra-~D" index) :parent "B2Qweni" :depth 1
                                          :indent 2 :state ':absent :unread 0 :mentions 0 :pending 0))))
        (exercise--draw workbench)
        (exercise-expect "the channels that do not fit are counted in the last row"
                         (and (exercise--region workbench ':console-more-children)
                              (exercise--region workbench '(:console-child "extra-5"))
                              (null (exercise--region workbench '(:console-child "extra-6")))))
        (exercise--click workbench ':console-more-children)
        (exercise-expect "clicking that row opens a picker of all channels beneath the shown channel"
                         (and (workbench-overlay workbench)
                              (eq ':picker (overlay-kind (workbench-overlay workbench)))
                              (= 13 (length (overlay-choices (workbench-overlay workbench))))))
        (workbench-show-overlay workbench nil)
        (setf (workbench-demo-entries workbench) tree)
        (exercise--draw workbench))
      (exercise-expect "the running jobs are listed by kind, and each job has a cancel button"
                       (and (exercise--region workbench '(:cancel-job "job-1"))
                            (exercise--region workbench '(:job "job-2"))
                            (equal '("Agents" "Commands") (mapcar #'first (activity-sections workbench)))))
      (stage-resize stage 1200 800)
      (exercise--draw workbench)
      ;; A narrow window.
      (stage-resize stage 700 900)
      (exercise--draw workbench)
      (exercise-expect "a narrow window has the conversation and a button to show the channel list"
                       (and (exercise--region workbench ':toggle-sidebar)
                            (exercise--region workbench ':document)
                            (null (exercise--region workbench '(:channel "B2Qweni")))))
      (exercise--click workbench ':toggle-sidebar)
      (exercise--draw workbench)
      (exercise-expect "in a narrow window, the channel list is shown alone and is as wide as the window"
                       (let ((row (exercise--region workbench '(:channel "C4puSYz"))))
                         (and row
                              (= (region-width row) 700)
                              (null (exercise--region workbench ':document))
                              (null (exercise--region workbench ':send))
                              (null (exercise--region workbench ':stop)))))
      (window--stage-key workbench (make-key-event :code #xff1b))
      (exercise--draw workbench)
      (exercise-expect "pressing Escape closes the channel list and shows the conversation"
                       (and (exercise--region workbench ':document)
                            (null (exercise--region workbench '(:channel "C4puSYz")))))
      ;; The folder of an idle channel is shown under the composer, and it can be clicked.
      (setf (workbench-working-p workbench) nil)
      (exercise--draw workbench)
      (exercise-expect "the folder under the composer can be clicked"
                       (exercise--region workbench ':status-directory))
      (setf (workbench-working-p workbench) t)
      ;; Native notices contain literal text, local styles and local actions.
      (stage-resize stage 1200 800)
      (let* ((records '((:id "notice-fixture" :kind :notice
                         :data (:name "operation" :label "Facts" :level :success
                                :text   "Saved **fact**: insert or visit"
                                :ranges ((:start 0 :end 5 :kind :success))
                                :links  ((:start 16 :end 22 :insert-text "(facts)")
                                         (:start 26 :end 31 :url "https://example.org"))))
                        (:id "stdout-fixture" :kind :output
                         :data (:name "stdout" :format :plain :text "captured output"))
                        (:id "value-fixture" :kind :output
                         :data (:name "value" :format :lisp :text "(:saved 1)"))
                        (:id "handoff-fixture" :kind :output
                         :data (:name "handoff" :format :plain :text "background job is running"))))
             (entries (native-transcript-entries records)))
        (dolist (entry entries)
          (transcript-append transcript entry))
        (setf (composer-text workbench) "prefix suffix"
              (lightfast:text-insert-position (workbench-editor workbench)) 7)
        (document-scroll-to-entry document (first entries))
        (exercise--draw workbench)
        (let ((link (find-if (lambda (region)
                              (let ((id (region-identifier region)))
                                (and (consp id) (eq (first id) ':link) (functionp (second id)))))
                            (stage--regions stage))))
          (exercise-expect "a native notice insertion link preserves the draft around the caret"
                           (and link
                                (exercise--click workbench (region-identifier link))
                                (string= "prefix (facts)suffix" (composer-text workbench))
                                (= 14 (lightfast:text-insert-position (workbench-editor workbench))))))
        (exercise--draw workbench)
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (save-window-picture (workbench-window workbench)
                               (namestring (merge-pathnames "native-notices.png" (uiop:ensure-directory-pathname directory))))))
      (let* ((entry  (first (native-transcript-entries
                             '((:id "typed-document" :kind :output
                                :data (:format :document :level :info :subject :status
                                       :blocks ((:heading "Channel status")
                                                (:fields (("Model" (:kind :model :text "mock-1"))
                                                          ("Permission" "Ask first")))
                                                (:table :columns ("Work" "Count") :rows (("Jobs" "2") ("Agents" "1")))
                                                (:meter :label "Cached input" :value 42 :maximum 100 :note "tokens")
                                                (:paragraph ("Next: " (:kind :command :text "Show status"
                                                                       :action (:insert "(status)")))))))))))
             (blocks (entry-blocks entry nil)))
        (transcript-append transcript entry)
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (exercise-expect "a typed native document includes selectable fields and a table"
                         (and (= 6 (length blocks))
                              (typep (fourth blocks) 'table-block)
                              (search "Model: mock-1" (notice-entry-text entry))))
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (save-window-picture (workbench-window workbench)
                               (namestring (merge-pathnames "typed-document.png" (uiop:ensure-directory-pathname directory))))))
      ;; Long catalogues open as structured documents, and progress appears while idle.
      (let* ((data  (list :format ':document :blocks
                          (list '(:heading "Skills")
                                (list ':list
                                      (loop for index from 1 to 10
                                            collect (list :text   (list (list :kind ':code :text (format nil "skill-~D" index))
                                                                        " " (list :kind ':path :text (format nil "~~/.config/autolith/skills/skill-~D/SKILL.md" index)))
                                                          :detail "A description of the skill and the task it applies to."))))))
             (entry (first (native-transcript-entries (list (list :id "skills-document" :kind ':output :data data))))))
        (transcript-append transcript entry)
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (exercise-expect "a long catalogue starts collapsed"
                         (and (not (entry-expanded-p entry))
                              (exercise--region workbench (list ':entry (entry-identifier entry)))))
        (exercise--click workbench (list ':entry (entry-identifier entry)))
        (workbench--native-state workbench '(:annealing-progress (:phase "review" :completed 1 :total 2 :status :running)))
        (exercise--draw workbench)
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (exercise-expect "opening a catalogue reveals structured content"
                         (and (entry-expanded-p entry)
                              (> (length (box-block-children (second (document--entry-blocks document entry)))) 10)))
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (dolist (dark-p '(nil t))
            (theme-apply dark-p)
            (exercise--draw workbench)
            (save-window-picture (workbench-window workbench)
                                 (namestring (merge-pathnames (if dark-p "skills-annealing-dark.png" "skills-annealing.png")
                                                             (uiop:ensure-directory-pathname directory)))))
          (theme-apply nil))
        (exercise--click workbench (list ':entry (entry-identifier entry)))
        (workbench--native-state workbench '(:annealing-progress nil))
        (exercise--draw workbench)
        (exercise-expect "the catalogue closes and finished annealing clears the status"
                         (and (not (entry-expanded-p entry))
                              (null (portable-get (workbench-state workbench) "annealingProgress")))))
      (let ((entries (native-transcript-entries
                      '((:id "named-reply" :kind :message :data (:role :assistant :author "bridge-port" :text "The skills catalogue is ready."))
                        (:id "annealing-result" :kind :notice
                         :data (:format :document :subject :annealing
                                :blocks ((:paragraph ((:kind :title :text "annealing") " " (:kind :detail :text "1 change, 3 traces reviewed")))
                                         (:fields (("modified" "procedure build-check"))))))))))
        (dolist (entry entries) (transcript-append transcript entry))
        (exercise--draw workbench)
        (document-scroll-to-entry document (first entries))
        (exercise--draw workbench)
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (dolist (dark-p '(nil t))
            (theme-apply dark-p)
            (exercise--draw workbench)
            (save-window-picture (workbench-window workbench)
                                 (namestring (merge-pathnames (if dark-p "agent-annealing-result-dark.png" "agent-annealing-result.png")
                                                             (uiop:ensure-directory-pathname directory)))))
          (theme-apply nil)))
      (let* ((old   (format nil "~{~A~^ ~}" (make-list 20 :initial-element "The build passed on the release installation.")))
             (new   (format nil "~{~A~^ ~}" (make-list 20 :initial-element "Open the file row to inspect the full change.")))
             (entry (make-instance 'tool-entry :name "resource.edit" :status ':completed
                                   :arguments '(("uri" . "workspace:release-notes.txt"))
                                   :patch     (format nil "--- workspace:release-notes.txt~%+++ workspace:release-notes.txt~%@@ -1,1 +1,1 @@~%-~A~%+~A~%" old new))))
        (transcript-append transcript entry)
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (let ((item (find entry (document--items document) :key #'item-entry)))
          (exercise-expect "a closed edit with long lines occupies a single row" (< (item-height item) 60)))
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (save-window-picture (workbench-window workbench)
                               (namestring (merge-pathnames "edit-closed.png" (uiop:ensure-directory-pathname directory)))))
        (exercise-expect "clicking a file row opens the change"
                         (and (exercise--click workbench (list ':entry (entry-identifier entry)))
                              (entry-expanded-p entry)))
        (exercise--draw workbench)
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (alexandria:when-let ((directory (uiop:getenvp "AUI_EXERCISE_SHOTS")))
          (save-window-picture (workbench-window workbench)
                               (namestring (merge-pathnames "edit-open.png" (uiop:ensure-directory-pathname directory)))))
        (document-scroll-to-end document)
        (exercise--draw workbench)
        (exercise-expect "an open edit has a copy action"
                         (exercise--region workbench (list ':copy-diff (entry-identifier entry))))
        (document-scroll-to-entry document entry)
        (exercise--draw workbench)
        (exercise-expect "clicking a file row closes the change"
                         (and (exercise--click workbench (list ':entry (entry-identifier entry)))
                              (not (entry-expanded-p entry)))))
      (exercise-expect "no failure was reported" (null (workbench-notice workbench)))))
  *exercise-failures*)

(exercise-run)
(exercise--finish)
