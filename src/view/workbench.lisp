(in-package #:aui)

;;;; -- Workbench --

(defclass workbench ()
  ((launch
    :initarg       :launch
    :reader        workbench-launch
    :type          launch
    :documentation "The options given on the command line.")
   (world
    :initarg       :world
    :reader        workbench-world
    :type          world
    :documentation "The world of channels shown in the window.")
   (queue
    :initarg       :queue
    :reader        workbench-queue
    :type          ui-queue
    :documentation "The queue to which the client threads post events.")
   (window
    :initform      nil
    :accessor      workbench-window
    :documentation "The window.")
   (unread-count
    :initform      0
    :accessor      workbench-unread-count
    :type          (integer 0)
    :documentation "The number of unread messages last reported for this window.")
   (unread-callback
    :initform      nil
    :accessor      workbench-unread-callback
    :type          (or null function)
    :documentation "The function to call with the new unread count on the interface thread and with zero on close.")
   (stage
    :initform      nil
    :accessor      workbench-stage
    :documentation "The drawing surface of the window.")
   (generation
    :initform      0
    :accessor      workbench-generation
    :type          integer
    :documentation "The number of channel attachments so far. Events of an earlier attachment are dropped.")
   (session
    :initform      nil
    :accessor      workbench-session
    :documentation "The attachment to the channel shown, or NIL.")
   (open-request
    :initform      nil
    :accessor      workbench--open-request
    :type          list
    :documentation "The channel selection to retry if opening fails.")
   (first-submission
    :initform      nil
    :accessor      workbench--first-submission
    :type          list
    :documentation "A first draft as (TEXT IMAGES [IDENTIFIER]), bound to the current generation.")
   (transcript
    :initform      (make-transcript)
    :accessor      workbench-transcript
    :type          transcript
    :documentation "The history of the channel shown.")
   (image-previews
    :initform      (make-hash-table :test #'equal)
    :reader        workbench--image-previews
    :type          hash-table
    :documentation "The loading state, cached pathname or failure of each image in the channel shown.")
   (projector
    :initform      nil
    :accessor      workbench-projector
    :documentation "The projector used to convert the records and events of the channel shown into the transcript.")
   (document
    :initform      nil
    :accessor      workbench-document
    :documentation "The scrolling view of the transcript.")
   (attachment
    :initform      ':none
    :accessor      workbench-attachment
    :type          (member :none :opening :attached :failed :closed)
    :documentation "The state of the attachment to the channel shown.")
   (progress
    :initform      nil
    :accessor      workbench-progress
    :type          list
    :documentation "The progress of the opening, as a list (STEP DESCRIPTION), or NIL.")
   (failure
    :initform      nil
    :accessor      workbench-failure
    :type          (or null string)
    :documentation "The reason why the last opening failed or the channel closed, or NIL.")
   (status
    :initform      nil
    :accessor      workbench-status
    :type          list
    :documentation "The last status reported by the channel, as a property list with :STATE, :MODEL, :CWD and other keys.")
   (state
    :initform      nil
    :accessor      workbench-state
    :documentation "The detailed state of the channel in portable form, such as the usage, the title and the plan.")
   (working-p
    :initform      nil
    :accessor      workbench-working-p
    :type          boolean
    :documentation "True while the channel does work that the person can stop.")
   (working-since
    :initform      nil
    :accessor      workbench-working-since
    :type          (or null integer)
    :documentation "The universal time at which the current work began.")
   (timing-observed-at
    :initform      nil
    :accessor      workbench-timing-observed-at
    :type          (or null integer)
    :documentation "The monotonic time of the latest elapsed-time snapshot.")
   (compacting-since
    :initform      nil
    :accessor      workbench-compacting-since
    :type          (or null integer)
    :documentation "The monotonic time at which the current compaction indicator began.")
   (compacting-timer
    :initform      nil
    :accessor      workbench--compacting-timer
    :type          (or null integer)
    :documentation "The pending repaint timeout for the next compaction blink boundary.")
   (approval
    :initform      nil
    :accessor      workbench-approval
    :type          list
    :documentation "The approval that waits for an answer, as a property list of :ID, :KIND, :TITLE, :ENTRY and :OPTIONS, or NIL.")
   (approval-scroll
    :initform      0
    :accessor      workbench-approval-scroll
    :type          integer
    :documentation "The vertical offset of the approval entry in pixels.")
   (approval-scroll-limit
    :initform      0
    :accessor      workbench-approval-scroll-limit
    :type          integer
    :documentation "The maximum vertical offset of the approval entry.")
   (approval-viewport-height
    :initform      120
    :accessor      workbench-approval-viewport-height
    :type          integer
    :documentation "The visible height of the approval entry in pixels.")
   (pending
    :initform      nil
    :accessor      workbench-pending
    :type          list
    :documentation "The messages sent and not yet taken up by the agent, the oldest first. Each message is a list (IDENTIFIER TEXT STEER-P).")
   (operations
    :initform      nil
    :accessor      workbench-operations
    :type          list
    :documentation "The commands and tools of the channel as portable rows, once fetched.")
   (completion-revision
    :initform      nil
    :accessor      workbench--completion-revision
    :documentation "The revision of the fetched operation catalogue.")
   (settings
    :initform      nil
    :accessor      workbench-settings
    :type          list
    :documentation "The settings of the channel as portable rows, once fetched.")
   (models
    :initform      nil
    :accessor      workbench-models
    :type          list
    :documentation "The available models as portable rows, once fetched.")
   (refreshes
    :initform      nil
    :accessor      workbench--refreshes
    :type          list
    :documentation "The snapshots that are being fetched, each as (METHOD . AGAIN-P). AGAIN-P is true if the snapshot was asked for again in the meantime.")
   (jobs
    :initform      nil
    :accessor      workbench-jobs
    :type          list
    :documentation "The background jobs of the channel as portable rows, as last fetched.")
   (jobs-fetched-at
    :initform      0
    :accessor      workbench-jobs-fetched-at
    :type          integer
    :documentation "The universal time at which the jobs were last asked for.")
   (notice
    :initform      nil
    :reader        workbench-notice
    :type          (or null string)
    :documentation "The text of the line above the composer about something that did not work, or NIL.")
   (update
    :initform      nil
    :accessor      workbench-update
    :type          (or null installation-update)
    :documentation "The newer Autolith release offered in this window, if any.")
   (update-phase
    :initform      nil
    :accessor      workbench-update-phase
    :type          (member nil :installing :stopping)
    :documentation "The current step of the update, or NIL while idle.")
   (sidebar-shown-p
    :initform      t
    :accessor      workbench-sidebar-shown-p
    :type          boolean
    :documentation "True if the person wants the channel list beside the conversation in a wide window.")
   (drawer-open-p
    :initform      nil
    :accessor      workbench-drawer-open-p
    :type          boolean
    :documentation "True if the channel list is open as a drawer that fills a narrow window.")
   (sidebar-width
    :initform      nil
    :accessor      workbench-sidebar-width
    :type          (or null integer)
    :documentation "The channel-list width dragged in this window, or NIL to use the saved preference.")
   (sidebar-scroll
    :initform      0
    :accessor      workbench-sidebar-scroll
    :type          integer
    :documentation "The scroll position of the channel list.")
   (filter
    :initform      ""
    :accessor      workbench-filter
    :type          string
    :documentation "The text typed by the person to narrow the channel list.")
   (editor
    :initform      nil
    :accessor      workbench-editor
    :documentation "The native text editor of the composer.")
   (drafts
    :initform      (make-hash-table :test #'equal)
    :reader        workbench--drafts
    :type          hash-table
    :documentation "The unfinished text, attachments and caret position of each channel in this window.")
   (draft-channel
    :initform      nil
    :accessor      workbench--draft-channel
    :type          (or null string)
    :documentation "The channel of the composer draft, or NIL for the channel picker.")
   (attachments
    :initform      nil
    :accessor      workbench-attachments
    :type          list
    :documentation "The namestrings of local files attached to the next message.")
   (overlay
    :initform      nil
    :accessor      workbench-overlay
    :documentation "The view drawn over the window, such as the list of commands, or NIL.")
   (deletion
    :initform      nil
    :accessor      workbench--deletion
    :documentation "The identity of a submitted deletion awaiting its receipt.")
   (completion-index
    :initform      0
    :accessor      workbench-completion-index
    :type          integer
    :documentation "The index of the highlighted completion.")
   (completion-dismissed
    :initform      nil
    :accessor      workbench-completion-dismissed
    :type          (or null cons)
    :documentation "The draft and caret for which the person closed the list of completions, or NIL.")
   (history
    :initform      nil
    :accessor      workbench-history
    :type          list
    :documentation "The texts sent by the person from this window, the newest first. They can be recalled with the arrow keys.")
   (history-index
    :initform      nil
    :accessor      workbench-history-index
    :type          (or null integer)
    :documentation "The index in the history of the text shown in the composer during a recall, or NIL.")
   (demo-entries
    :initform      nil
    :accessor      workbench-demo-entries
    :type          list
    :documentation "The channel tree of the scripted demonstration, used in place of the tree of a world.")
   (interactions
    :initform      nil
    :accessor      workbench--interactions
    :type          list
    :documentation "The approval requests offered to this subscription.")
   (pending-counts
    :initform      nil
    :accessor      workbench--pending-counts
    :type          list
    :documentation "The counts of queued and steering inputs in the channel.")
   (early-work
    :initform      nil
    :accessor      workbench--early-work
    :type          list
    :documentation "Submission identifiers received before the matching admission reply.")
   (participants
    :initform      nil
    :accessor      workbench--participants
    :type          list
    :documentation "The participants of the world as last read. Each participant is a property list of :NAME, :KIND, :IDENTIFIER and :RESIDENCE.")
   (participants-asked-at
    :initform      nil
    :accessor      workbench--participants-asked-at
    :type          (or null integer)
    :documentation "The internal time at which the participants were last asked for, or NIL before the first time.")
   (digest
    :initform      nil
    :accessor      workbench--digest
    :documentation "The digest of the conversation shown, with the plan, the files and the messages for the console, or NIL before the first reading.")
   (goal-record
    :initform      nil
    :accessor      workbench--goal-record
    :type          list
    :documentation "The newest goal record seen for the channel shown, or NIL.")
   (goal-layout
    :initform      nil
    :accessor      workbench--goal-layout
    :type          list
    :documentation "The last layout of the goal objective for the console, as (OBJECTIVE WIDTH BLOCK), or NIL.")
   (console-scroll
    :initform      0
    :accessor      workbench-console-scroll
    :type          integer
    :documentation "The scroll position of the console parts.")
   (console-share
    :initform      nil
    :accessor      workbench-console-share
    :type          (or null real)
    :documentation "The share of the console in the width beside the channel list, as dragged by the person, or NIL to use the saved preference."))
  (:documentation "The state of one AUI window."))

(-> notice-text (string) string)
(defun notice-text (text)
  "Return the first line of TEXT in the voice of the interface, with a lowercase first letter and without a closing period.

The first letter is only lowercased if the second letter is lowercase, so that
names in capitals are kept."
  (let* ((line  (string-right-trim '(#\Space #\Newline #\.)
                                   (subseq text 0 (or (position #\Newline text) (length text)))))
         (small (and (> (length line) 1)
                     (upper-case-p (char line 0))
                     (not (upper-case-p (char line 1))))))
    (if small
        (concatenate 'string (string (char-downcase (char line 0))) (subseq line 1))
        line)))

(-> (setf workbench-notice) ((or null string) workbench) (or null string))
(defun (setf workbench-notice) (text workbench)
  "Set the line above the composer to TEXT, or remove the line if TEXT is NIL."
  (setf (slot-value workbench 'notice) (and text (notice-text text))))

(-> workbench-redraw (workbench) null)
(defun workbench-redraw (workbench)
  "Ask for the window of WORKBENCH to be drawn again."
  (when (workbench-stage workbench)
    (stage-redraw (workbench-stage workbench)))
  nil)

(-> workbench-demo-p (workbench) boolean)
(defun workbench-demo-p (workbench)
  "Return T if WORKBENCH shows the scripted demonstration."
  (launch-demo-p (workbench-launch workbench)))

(-> workbench-attached-p (workbench) boolean)
(defun workbench-attached-p (workbench)
  "Return T if WORKBENCH is attached to a channel."
  (and (eq (workbench-attachment workbench) ':attached) t))

(-> workbench--picker-p (workbench) boolean)
(defun workbench--picker-p (workbench)
  "Return T if the picker can start a fresh channel for a first message."
  (and (not (workbench-demo-p workbench))
       (launch-pick-p (workbench-launch workbench))
       (null (workbench-session workbench))
       (member (workbench-attachment workbench) '(:none :opening))
       t))

(-> workbench-can-send-p (workbench) boolean)
(defun workbench-can-send-p (workbench)
  "Return T if the composer can submit to the channel or start one."
  (and (null (workbench--first-submission workbench))
       (or (workbench-attached-p workbench)
           (workbench--picker-p workbench))))

(-> workbench-channel (workbench) (or null string))
(defun workbench-channel (workbench)
  "Return the identifier of the channel shown in WORKBENCH, or NIL."
  (let ((session (workbench-session workbench)))
    (or (and session (session-identifier session))
        (getf (workbench-status workbench) :session-id))))


;;;; -- Channel State --

(-> workbench-title (workbench) string)
(defun workbench-title (workbench)
  "Return the title of the channel shown, or a placeholder if the channel has no title yet."
  (or (portable-string (getf (workbench-status workbench) :conversation-title))
      (portable-string (portable-get (workbench-state workbench) "title"))
      ;; The channel tree has the title of a first turn before the turn ends.
      (and (not (workbench-demo-p workbench))
           (world-channel-title (workbench-world workbench) (workbench-channel workbench)))
      (case (workbench-attachment workbench)
        (:none
         "Autolith")
        (:opening
         "Opening")
        (otherwise
         "New channel"))))

(-> workbench--window-title (workbench) string)
(defun workbench--window-title (workbench)
  "Return the window title with the unread count if it is positive."
  (let ((count (workbench-unread-count workbench))
        (title (if (or (workbench-status workbench) (workbench-channel workbench))
                   (format nil "~A - Autolith" (workbench-title workbench))
                   "Autolith")))
    (if (plusp count) (format nil "(~D) ~A" count title) title)))

(-> workbench--update-title (workbench) null)
(defun workbench--update-title (workbench)
  "Set the native window title from the current channel and unread count."
  (when (workbench-window workbench)
    (setf (lightfast:label (workbench-window workbench)) (workbench--window-title workbench)))
  nil)

(-> workbench--report-unread (workbench) null)
(defun workbench--report-unread (workbench)
  "Update the window title and report a change in the total unread count."
  (let ((count (world-unread-count (workbench-world workbench))))
    (unless (= count (workbench-unread-count workbench))
      (setf (workbench-unread-count workbench) count)
      (workbench--update-title workbench)
      (when (workbench-unread-callback workbench)
        (funcall (workbench-unread-callback workbench) count))))
  nil)

(-> workbench-model (workbench) (or null string))
(defun workbench-model (workbench)
  "Return the model of the channel shown, or NIL if the model is not known."
  (or (portable-string (portable-get (workbench-state workbench) "model"))
      (portable-string (getf (workbench-status workbench) :model))))

(-> workbench-effort (workbench) (or null string))
(defun workbench-effort (workbench)
  "Return the reasoning effort of the channel shown, or NIL if the effort is not known."
  (or (portable-string (portable-get (workbench-state workbench) "effort"))
      (portable-string (getf (workbench-status workbench) :reasoning-effort))))

(-> workbench-permission-mode (workbench) keyword)
(defun workbench-permission-mode (workbench)
  "Return the permission mode of the channel shown."
  (let ((mode (getf (workbench-status workbench) :permission-mode)))
    (if (keywordp mode) mode ':ask)))

(-> workbench-directory (workbench) string)
(defun workbench-directory (workbench)
  "Return the folder of the channel shown, or the launch directory if no channel is attached.

The folder in the state of the channel is used first, because the state is
fetched after each piece of work. The status sent by the channel can be older
than a change of folder."
  (or (portable-string (portable-get (workbench-state workbench) "workspace"))
      (portable-string (getf (workbench-status workbench) :cwd))
      (world-working-directory (workbench-world workbench))))

(-> workbench-context (workbench) (values (or null integer) (or null integer) boolean))
(defun workbench-context (workbench)
  "Return three values: the tokens of context used, the context limit, and T if Autolith estimated the use instead of measuring it. The first two values are NIL if they are not known."
  (let ((usage (portable-get (workbench-state workbench) "usage")))
    (values (let ((used (portable-get usage "contextUsed")))
              (and (integerp used) used))
            (let ((limit (portable-get usage "contextLimit")))
              (and (integerp limit) limit))
            (eq (portable-get usage "contextMeasured") ':false))))

(-> workbench-goal (workbench) list)
(defun workbench-goal (workbench)
  "Return the goal of the channel shown as a property list of :OBJECTIVE, :STATUS, :KIND and :CREATED-AT, or NIL if there is no goal.

The goal is taken from the state of the channel, if the state contains a goal.
Older versions of Autolith do not put the goal into the state. For them, the
goal comes from the newest goal record seen in the history and in live events."
  (let ((state (workbench-state workbench)))
    (if (portable-member-p state "goal")
        (portable-goal (portable-get state "goal"))
        (let ((record (workbench--goal-record workbench)))
          (and record (record-goal record))))))

(-> short-directory (string) string)
(defun short-directory (directory)
  "Return DIRECTORY with the home directory written as a tilde and without a trailing slash."
  (let* ((home    (namestring (user-homedir-pathname)))
         (trimmed (string-right-trim "/" directory)))
    (if (and (> (length home) 1)
             (>= (length directory) (length home))
             (string= home directory :end2 (length home)))
        (format nil "~~/~A" (string-right-trim "/" (subseq directory (length home))))
        (if (zerop (length trimmed)) "/" trimmed))))


;;;; -- Opening and Leaving Channels --

(-> workbench--stop-compacting (workbench) null)
(defun workbench--stop-compacting (workbench)
  "Cancel the pending compaction repaint and clear its phase origin."
  (let ((timer (shiftf (workbench--compacting-timer workbench) nil)))
    (setf (workbench-compacting-since workbench) nil)
    (when timer
      (lightfast:remove-timeout timer)))
  nil)

(-> workbench--schedule-compacting (workbench) null)
(defun workbench--schedule-compacting (workbench)
  "Schedule one repaint at the next half-cycle of the original three-Hz blink."
  (let ((started (workbench-compacting-since workbench))
        (stage   (workbench-stage workbench)))
    (when (and started stage (not (workbench--compacting-timer workbench)))
      (let* ((now   (get-internal-real-time))
             (phase (floor (* 6 (- now started)) internal-time-units-per-second))
             (due   (+ started (ceiling (* (1+ phase) internal-time-units-per-second) 6)))
             (timer nil))
        (setf timer
              (lightfast:add-timeout
               (/ (- due now) internal-time-units-per-second)
               (lambda ()
                 (with-stage-guard ("Drawing compaction activity")
                   (when (eql timer (workbench--compacting-timer workbench))
                     (setf (workbench--compacting-timer workbench) nil)
                     (stage-redraw stage)
                     (stage-flush stage)
                     (workbench--schedule-compacting workbench)))))
              (workbench--compacting-timer workbench) timer))))
  nil)

(-> workbench--reset-channel (workbench) null)
(defun workbench--reset-channel (workbench)
  "Clear the state of the channel shown and start an empty transcript."
  (workbench--stop-compacting workbench)
  (images-forget)
  (clrhash (workbench--image-previews workbench))
  (let ((transcript (make-transcript)))
    (setf (workbench-transcript workbench)    transcript
          (workbench-projector workbench)     (make-projector transcript)
          (workbench-document workbench)      (make-document
                                               transcript
                                               :load-earlier (lambda () (workbench-load-earlier workbench)))
          (workbench-status workbench)        nil
          (workbench-state workbench)         nil
          (workbench-operations workbench)    nil
          (workbench--completion-revision workbench) nil
          (workbench-working-p workbench)     nil
          (workbench-working-since workbench) nil
          (workbench-timing-observed-at workbench) nil
          (workbench-approval workbench)      nil
          (workbench--deletion workbench)    nil
          (workbench-pending workbench)       nil
          (workbench--first-submission workbench) nil
          (workbench--refreshes workbench)        nil
          (workbench--interactions workbench)     nil
          (workbench--pending-counts workbench)   nil
          (workbench--early-work workbench)       nil
          (workbench--digest workbench)           nil
          (workbench--goal-record workbench)      nil
          (workbench-console-scroll workbench)    0
          (workbench-jobs workbench)          nil
          (workbench-progress workbench)      nil
          (workbench-failure workbench)       nil
          (workbench-notice workbench)        nil))
  nil)

(-> workbench-open
    (workbench &key (:channel (or null string)) (:directory (or null string)) (:new-p boolean) (:resume (or null session))) null)
(defun workbench-open (workbench &rest selection &key channel directory new-p resume)
  "Open CHANNEL, or select the latest channel in DIRECTORY. With NEW-P create a channel if CHANNEL does not exist."
  (composer-switch-draft workbench channel)
  (let ((old (workbench-session workbench)))
    (when old
      (session-close old)))
  (incf (workbench-generation workbench))
  (workbench--reset-channel workbench)
  (setf (workbench-attachment workbench) ':opening
        (workbench--open-request workbench) (if resume (list :channel channel :directory directory :new-p new-p) selection)
        (workbench-overlay workbench)    nil)
  (unless (workbench-demo-p workbench)
    (setf (world-current-channel (workbench-world workbench)) nil)
    (setf (workbench-session workbench)
          (session-open (workbench-world workbench) (workbench-queue workbench)
                        :generation (workbench-generation workbench)
                        :channel    channel
                        :directory  (or directory
                                        (and (or (null channel) new-p)
                                             (world-working-directory (workbench-world workbench))))
                        :new-p      new-p
                        :resume     resume)))
  (workbench-redraw workbench)
  nil)

(-> workbench--same-draft-p (workbench list) boolean)
(defun workbench--same-draft-p (workbench submission)
  "Return T if SUBMISSION still matches the text and attachments in the composer."
  (and (equal (composer-text workbench) (first submission))
       (equal (workbench-attachments workbench) (second submission))))

(-> workbench-retry (workbench) null)
(defun workbench-retry (workbench)
  "Reconnect a closed channel in its folder, or repeat a failed open request."
  (let* ((submission (workbench--first-submission workbench))
         (resend-p   (and submission (eq (workbench-attachment workbench) ':failed)
                          (null (third submission)) (workbench--same-draft-p workbench submission))))
    (cond ((and (launch-pick-p (workbench-launch workbench)) (null (workbench-session workbench)))
           (workbench-open-picker workbench))
          ((eq (workbench-attachment workbench) ':closed)
           (workbench-open workbench :channel (workbench-channel workbench)
                           :directory (workbench-directory workbench) :new-p t
                           :resume            (workbench-session workbench)))
          (t
           (apply #'workbench-open workbench (workbench--open-request workbench))))
    (when resend-p
      (setf (workbench--first-submission workbench) submission)))
  nil)

(-> workbench-run-aside (workbench t function &key (:generation (or null integer))) null)
(defun workbench-run-aside (workbench request function &key generation)
  "Call FUNCTION on a new thread, and post the value or the error report as the result of REQUEST.

Supply GENERATION to discard the result after a switch. Otherwise apply it
regardless of which channel is shown when the function returns."
  (let ((queue (workbench-queue workbench)))
    (bordeaux-threads:make-thread
     (lambda ()
       (multiple-value-bind (outcome value report)
           (handler-case (values ':ok (funcall function) nil)
             (error (condition)
               (values ':condition nil (condition-report condition))))
         (ui-queue-push queue (make-instance 'result-event
                                             :generation generation
                                             :request    request
                                             :outcome    outcome
                                             :value      value
                                             :report     report))))
     :name "AUI aside"))
  nil)

(-> workbench-open-picker (workbench) null)
(defun workbench-open-picker (workbench)
  "Start the world server for the channel picker without opening a channel."
  (let ((world (workbench-world workbench)))
    (setf (workbench-sidebar-shown-p workbench) t
          (workbench--first-submission workbench) nil
          (workbench-attachment workbench) ':opening
          (workbench-progress workbench) '(0 "connecting to the world server")
          (workbench-failure workbench) nil)
    (workbench-run-aside workbench ':open-picker (lambda () (world-start-server world))
                         :generation (incf (workbench-generation workbench))))
  (workbench-redraw workbench)
  nil)

(defparameter *participants-seconds* 3
  "The number of seconds for which the participants last read are used before they are read again.")

(-> workbench-participants (workbench) list)
(defun workbench-participants (workbench)
  "Return the participants of the world as last read. If the last reading is older than *PARTICIPANTS-SECONDS*, read them again on another thread."
  (let ((now   (get-internal-real-time))
        (asked (workbench--participants-asked-at workbench)))
    (when (and (not (workbench-demo-p workbench))
               (or (null asked)
                   (>= (- now asked) (* *participants-seconds* internal-time-units-per-second))))
      (setf (workbench--participants-asked-at workbench) now)
      (let ((world (workbench-world workbench)))
        (workbench-run-aside workbench ':participants (lambda () (world-participants world))))))
  (workbench--participants workbench))

(-> workbench-rename-channel-agent (workbench string string) null)
(defun workbench-rename-channel-agent (workbench channel name)
  "Find the agent of CHANNEL and submit its rename on the open channel."
  (let ((world (workbench-world workbench)))
    (cond
      ((not (workbench-attached-p workbench))
       (setf (workbench-notice workbench) "open a channel before renaming an agent")
       (workbench-redraw workbench))
      ((equal channel (workbench-channel workbench))
       (workbench-submit workbench (format nil "(rename ~S)" name) :steer-p t))
      (t
       (workbench-run-aside
        workbench ':rename-agent
        (lambda ()
          (let ((agent (find-if (lambda (participant)
                                  (and (eq (getf participant :kind) ':agent)
                                       (equal (getf participant :residence) channel)))
                                (world-participants world))))
            (when agent
              (format nil "(rename ~S ~S)" (getf agent :identifier) name))))
        :generation (workbench-generation workbench)))))
  nil)

(-> workbench-delete-channel (workbench (or null string)) null)
(defun workbench-delete-channel (workbench target)
  "Ask the server for the scope of TARGET before offering local confirmation."
  (let* ((session (workbench-session workbench))
         (route   (and session (session-deletion-route session))))
    (cond
      ((workbench--deletion workbench)
       (setf (workbench-notice workbench) "Waiting for the deletion result."))
      ((not (and route (workbench-attached-p workbench)))
       (setf (workbench-notice workbench) "Not attached to a channel yet."))
      (t
       (workbench-pick workbench (list (make-choice :label "Cancel" :value ':cancel))
                       (constantly nil) :title "Resolving the deletion scope")
       (session-resolve-deletion session route target
                                 :request (list ':resolve-deletion route (workbench-overlay workbench)))))
    (workbench-redraw workbench))
  nil)

(-> workbench--deletion-scope-p (session t) boolean)
(defun workbench--deletion-scope-p (session scope)
  "Return true if SCOPE names the exact source, target and ordered channel identifiers."
  (and (alexandria:proper-list-p scope)
       (evenp (length scope))
       (loop for key in scope by (lambda (tail) (rest (rest tail))) always (keywordp key))
       (let ((target   (getf scope :target))
             (channels (getf scope :channels))
             (title    (getf scope :title)))
         (and (equal (getf scope :source) (session-identifier session))
              (autolith::identifier-p target)
              (consp channels) (alexandria:proper-list-p channels)
              (equal (first channels) target)
              (every #'autolith::identifier-p channels)
              (= (length channels) (length (remove-duplicates channels :test #'equal)))
              (or (null title) (stringp title))))))

(-> workbench--offer-deletion (workbench result-event) null)
(defun workbench--offer-deletion (workbench event)
  "Replace the resolving picker with the exact native scope, if it is still current."
  (destructuring-bind (method route overlay) (result-event-request event)
    (declare (ignore method))
    (when (eq overlay (workbench-overlay workbench))
      (overlay-dismiss workbench)
      (let ((scope   (result-event-value event))
            (session (workbench-session workbench)))
        (cond
          ((not (eq (result-event-outcome event) ':ok))
           (setf (workbench-notice workbench) (result-event-report event)))
          ((not (and session (eq route (session-deletion-route session))))
           (setf (workbench-notice workbench) "The channel attachment changed."))
          ((not (workbench--deletion-scope-p session scope))
           (setf (workbench-notice workbench) "The server did not return an exact deletion scope."))
          (t
           (let ((target   (getf scope :target))
                 (children (1- (length (getf scope :channels)))))
             (workbench-pick
              workbench
              (list (make-choice :label "Cancel" :value ':cancel)
                    (make-choice :label "Delete" :value ':delete
                                 :detail (format nil "~A and ~D nested channel~:P" target children)))
              (lambda (choice)
                (when (and (eq choice ':delete) (eq session (workbench-session workbench))
                           (eq route (session-deletion-route session)) (not (workbench--deletion workbench)))
                  (let ((request (list ':delete-channel)))
                    (setf (workbench--deletion workbench) request
                          (workbench-notice workbench) "Waiting for the deletion result.")
                    (session-delete session route scope :request request)
                    (workbench-redraw workbench))))
              :title (format nil "Delete ~A?" (or (portable-string (getf scope :title)) target)))))))))
  nil)

(-> workbench--delete-input-p (workbench string) boolean)
(defun workbench--delete-input-p (workbench text)
  "Handle a literal Delete command locally. Return true if TEXT names Delete."
  (let ((form (autolith::application-client/read-invocation text)))
    (when (and form (string-equal (symbol-name (first form)) "delete"))
      (let ((target (second form)))
        (if (or (null (rest form))
                (and (null (rest (rest form))) (stringp target) (plusp (length target))))
            (workbench-delete-channel workbench target)
            (progn
              (setf (workbench-notice workbench) "Use (delete) or (delete \"TARGET\").")
              (workbench-redraw workbench))))
      t)))

(-> workbench-new-channel (workbench &key (:directory (or null string))) null)
(defun workbench-new-channel (workbench &key directory)
  "Open a new channel in DIRECTORY. The default DIRECTORY is the folder of the channel shown."
  (workbench-open workbench :directory (or directory (workbench-directory workbench)) :new-p t))

(-> workbench-new-channel-elsewhere (workbench) null)
(defun workbench-new-channel-elsewhere (workbench)
  "Let the person choose a folder and open a new channel there."
  (let ((directory (lightfast:choose-directory :title       "A folder for the new channel"
                                               :preset-path (workbench-directory workbench))))
    (when (and directory (plusp (length directory)))
      (workbench-new-channel workbench
                             :directory (namestring (uiop:ensure-directory-pathname directory)))))
  nil)

(-> workbench-change-directory (workbench) null)
(defun workbench-change-directory (workbench)
  "Let the person choose a new folder for the channel shown, and ask the channel to work there."
  (when (workbench-attached-p workbench)
    (let ((directory (lightfast:choose-directory :title       "A folder for the agent to work in"
                                                 :preset-path (workbench-directory workbench))))
      (when (and directory (plusp (length directory)))
        (workbench-submit workbench
                          (format nil "(cwd ~S)" (namestring (uiop:ensure-directory-pathname directory)))))))
  nil)

(-> workbench-goal-request (workbench keyword) null)
(defun workbench-goal-request (workbench action)
  "Apply ACTION to the goal of the channel shown. ACTION is :PAUSE, :RESUME or :CLEAR, or :UPDATE to ask the person for a new objective."
  (when (workbench-attached-p workbench)
    (if (eq action ':update)
        (workbench-ask workbench "Change the goal"
                       (lambda (objective)
                         (let ((objective (string-trim '(#\Space #\Newline #\Tab) objective)))
                           (when (plusp (length objective))
                             (workbench-submit workbench (format nil "(goal :update ~S)" objective)))))
                       :initial (or (getf (workbench-goal workbench) :objective) ""))
        (workbench-submit workbench (format nil "(goal ~(~S~))" action))))
  nil)

(-> workbench-stop-server (workbench) null)
(defun workbench-stop-server (workbench)
  "Stop the world server on another thread. This stops the work in all channels and closes the channel shown."
  (unless (workbench-demo-p workbench)
    (let ((world (workbench-world workbench)))
      (workbench-run-aside workbench ':stop-server
                           (lambda ()
                             (world-stop-server world)))))
  nil)

(-> workbench--restart-blocker (workbench) (or null string))
(defun workbench--restart-blocker (workbench)
  "Explain which edits would be lost on restart, or return NIL."
  (cond
    ((workbench-overlay workbench)
     "close the open panel before updating")
    ((or (plusp (length (composer-text workbench))) (workbench-attachments workbench))
     "send or clear the draft before updating")
    (t
     (loop for channel being the hash-keys of (workbench--drafts workbench)
           unless (equal channel (workbench--draft-channel workbench))
             return (format nil "send or clear the draft in ~A before updating" (or channel "the channel picker"))))))

(-> workbench-start-update (workbench) null)
(defun workbench-start-update (workbench)
  "Prepare the offered release on a worker before stopping the shared world."
  (let ((update (workbench-update workbench)))
    (when (and update (installation-update-root update) (not (workbench-update-phase workbench)))
      (unless (setf (workbench-notice workbench) (workbench--restart-blocker workbench))
        (workbench-run-aside workbench ':prepare-update (lambda () (installation-prepare-update update)))
        (setf (workbench-update-phase workbench) ':installing))
      (workbench-redraw workbench)))
  nil)

(-> workbench--continue-update (workbench result-event) null)
(defun workbench--continue-update (workbench event)
  "Stop the world after a successful build, then restart AUI after shutdown."
  (let ((world   (workbench-world workbench))
        (program (result-event-value event)))
    (setf (workbench-update-phase workbench) nil)
    ;; The person may have started a draft while the worker was busy.
    (unless (setf (workbench-notice workbench)
                  (or (result-event-report event) (workbench--restart-blocker workbench)))
      (ecase (result-event-request event)
        (:prepare-update
         (workbench-run-aside workbench ':restart-aui
                              (lambda ()
                                (world-stop-for-update world)
                                program))
         (setf (workbench-update-phase workbench) ':stopping))
        (:restart-aui
         (launch-restart program world (workbench-directory workbench) :channel (workbench-channel workbench))))))
  nil)

(-> workbench-load-earlier (workbench) null)
(defun workbench-load-earlier (workbench)
  "Fetch the page of history before the earliest entry shown."
  (let ((session (workbench-session workbench)))
    (when (and session (workbench-attached-p workbench))
      (setf (document-more-p (workbench-document workbench)) nil)
      (session-load-earlier session)))
  nil)

(-> workbench-close (workbench) null)
(defun workbench-close (workbench)
  "Leave the channel shown and stop watching the world."
  (workbench--stop-compacting workbench)
  (let ((session (workbench-session workbench)))
    (when session
      (session-close session)
      (setf (workbench-session workbench) nil)))
  (unless (workbench-demo-p workbench)
    (world-stop-watching (workbench-world workbench)))
  (let ((callback (shiftf (workbench-unread-callback workbench) nil)))
    (when callback
      (funcall callback 0)))
  nil)


;;;; -- Asking the Channel --

(-> workbench-refresh (workbench &rest string) null)
(defun workbench-refresh (workbench &rest methods)
  "Fetch the snapshots of the channel named by METHODS again, such as _autolith/state.

If a snapshot is asked for while it is being fetched, it is fetched only once
more after the answer arrives, because only the last answer matters."
  (let ((session (workbench-session workbench)))
    (when (and session (workbench-attached-p workbench))
      (dolist (method methods)
        (let ((under-way (assoc method (workbench--refreshes workbench) :test #'string=)))
          (if under-way
              (setf (rest under-way) t)
              (progn
                (push (cons method nil) (workbench--refreshes workbench))
                (session-operation session method)))))))
  nil)

(-> workbench--refreshed (workbench string) null)
(defun workbench--refreshed (workbench method)
  "Note that the snapshot METHOD arrived. Fetch it again if it was asked for in the meantime."
  (let ((under-way (assoc method (workbench--refreshes workbench) :test #'string=)))
    (setf (workbench--refreshes workbench) (remove under-way (workbench--refreshes workbench)))
    (when (rest under-way)
      (workbench-refresh workbench method)))
  nil)

(-> workbench--command-p (string) boolean)
(defun workbench--command-p (text)
  "Return T if TEXT is a Lisp form instead of a message to the agent."
  (let ((trimmed (string-left-trim '(#\Space #\Newline #\Tab) text)))
    (and (plusp (length trimmed))
         (member (char trimmed 0) '(#\( #\?))
         t)))

(defparameter *interface-commands*
  (list (cons "settings" (lambda (workbench)
                           (workbench-show-overlay workbench ':settings)))
        (cons "model" 'composer--choose-model)
        (cons "effort" 'composer--choose-effort)
        (cons "permissions" 'composer--choose-mode)
        (cons "agenda" 'panel-show-agenda)
        (cons "memories" 'panel-show-memories)
        (cons "facts" 'facts-show)
        (cons "fact" 'facts-show)
        (cons "why" 'facts-show)
        (cons "open" 'window-focus-filter)
        (cons "new" 'workbench-new-channel))
  "A list of the commands that open a view of the window if they are given no argument. Each entry is (NAME . FUNCTION). FUNCTION is called with the workbench and opens the view. In the terminal, these commands open a picker or a page.")

(defparameter *terminal-only-commands*
  '("close" "exit" "detach" "rollback" "complain" "wtf")
  "The commands that need a terminal and have no counterpart in the window yet. These commands are left out of the lists.")

(-> command-text-name (string) (values (or null string) boolean))
(defun command-text-name (text)
  "Return the name of the command in TEXT, and T if TEXT gives the command arguments.

TEXT is a Lisp form such as (model). The name is NIL if TEXT is not a form."
  (let* ((trimmed (string-trim '(#\Space #\Newline #\Tab) text))
         (length  (length trimmed)))
    (if (and (> length 1) (char= (char trimmed 0) #\())
        (let* ((end  (or (position-if (lambda (character)
                                        (member character '(#\Space #\Newline #\Tab #\))))
                                      trimmed :start 1)
                         length))
               (rest (string-trim '(#\Space #\Newline #\Tab #\)) (subseq trimmed end))))
          (values (string-downcase (subseq trimmed 1 end))
                  (plusp (length rest))))
        (values nil nil))))

(-> workbench--operation-rows (t) list)
(defun workbench--operation-rows (catalog)
  "Include server catalogue entries for commands with a local view."
  (let ((rows    (copy-list (portable-items (portable-get catalog "items"))))
        (handled (append (mapcar #'first *interface-commands*) '("rename" "tell" "auth" "onboard"))))
    (dolist (entry (portable-items (portable-get catalog "completions")))
      (multiple-value-bind (name arguments-p) (command-text-name (portable-get entry "name" ""))
        (when (and name (not arguments-p) (member name handled :test #'string=)
                   (not (find name rows :key (lambda (row) (portable-get row "name")) :test #'equal)))
          (setf rows (append rows (list (portable-object "name" name "kind" "command"
                                                       "description" (portable-get entry "description")
                                                       "argumentHint" (portable-get entry "argument"))))))))
    rows))

(-> workbench-run-interface-command (workbench string) boolean)
(defun workbench-run-interface-command (workbench name)
  "Open the view of the window for the command NAME. Return T if there is such a view."
  (let ((command (assoc name *interface-commands* :test #'string=)))
    (if command
        (progn (funcall (rest command) workbench) t)
        (workbench-run-client-command workbench (format nil "(~A)" name)))))

(defparameter *history-recall-limit* 200
  "The number of sent texts kept for recall with the arrow keys.")

(-> workbench--open-first-channel (workbench list) null)
(defun workbench--open-first-channel (workbench submission)
  "Start a fresh channel for SUBMISSION, which is sent only if that channel attaches."
  (workbench-new-channel workbench)
  (setf (workbench--first-submission workbench) submission)
  nil)

(-> workbench-submit
    (workbench string &key (:steer-p boolean) (:queue-p boolean) (:attachments list) (:start-p boolean) (:first-p boolean)) boolean)
(defun workbench-submit (workbench text &key steer-p queue-p attachments start-p first-p)
  "Send TEXT with ATTACHMENTS to the channel. Return T if the composer can be cleared now.

With START-P, submit from the composer, starting a channel from the picker if
needed. With FIRST-P, send a pending first submission and wait for its receipt.

While the agent works, a message steers the running turn if STEER-P is true.
Otherwise, the message waits as a follow-up. The message is shown above the
composer until the agent takes it up."
  (let ((session (workbench-session workbench))
        (trimmed (string-trim '(#\Space #\Newline #\Tab #\Return) text)))
    (cond
      ((and (zerop (length trimmed)) (null attachments))
       nil)
      ((and start-p (workbench--first-submission workbench))
       nil)
      ((workbench--delete-input-p workbench trimmed)
       t)
      ;; Open the view of the window for commands that open a picker in the terminal.
      ((and (not first-p)
            (or (facts-handle-command workbench trimmed)
                (workbench-run-client-command workbench trimmed)
                (multiple-value-bind (name arguments-p) (command-text-name trimmed)
                  (and name (not arguments-p)
                       (workbench-run-interface-command workbench name)))))
       t)
      ((and start-p (workbench--picker-p workbench))
       (let ((submission (list text attachments)))
         (if (eq (workbench-attachment workbench) ':opening)
             ;; Wait for the picker startup rather than starting the server twice.
             (setf (workbench--first-submission workbench) submission)
             (workbench--open-first-channel workbench submission)))
       (workbench-redraw workbench)
       nil)
      ((not (and session (workbench-attached-p workbench)))
       (setf (workbench-notice workbench) "Not attached to a channel yet.")
       (workbench-redraw workbench)
       nil)
      (t
       (let ((identifier (format nil "aui-~D-~D" (get-universal-time) (random 1000000))))
         (when first-p
           (setf (workbench--first-submission workbench) (list text attachments identifier)))
         (unless (workbench--command-p trimmed)
           (setf (workbench-pending workbench)
                 (append (workbench-pending workbench) (list (list identifier trimmed steer-p t)))))
         (setf (workbench-notice workbench)        nil
               (workbench-history-index workbench) nil)
         (unless (equal trimmed (first (workbench-history workbench)))
           (let ((history (cons trimmed (workbench-history workbench))))
             (setf (workbench-history workbench)
                   (subseq history 0 (min (length history) *history-recall-limit*)))))
         (session-submit session trimmed
                          :attachments attachments
                         :steer-p      steer-p
                          :source      (and queue-p ':queue)
                         :request      (list ':submit identifier))
         (document-scroll-to-end (workbench-document workbench))
         (workbench-redraw workbench)
         t)))))

(-> workbench-stop (workbench) null)
(defun workbench-stop (workbench)
  "Stop the running turn of the channel."
  (let ((session (workbench-session workbench)))
    (when (and session (workbench-attached-p workbench))
      (session-cancel session (getf (workbench-status workbench) :turn-token))))
  nil)

(-> workbench-answer (workbench list) null)
(defun workbench-answer (workbench option)
  "Send the action and value of OPTION for the displayed approval."
  (let ((session  (workbench-session workbench))
        (approval (workbench-approval workbench)))
    (when (and session approval (member option (getf approval :options)))
      (session-answer session approval (or (getf option :action) ':choose) :value (getf option :value ':null))))
  nil)

(-> workbench-invoke (workbench string (or string keyword) &key (:provider (or null string))) null)
(defun workbench-invoke (workbench name input &key provider)
  "Run NAME with the native argument INPUT. For a model selection include the chosen PROVIDER."
  (let ((session (workbench-session workbench)))
    (cond
      ((string-equal name "delete")
       (check-type input string)
       (workbench-delete-channel workbench (and (plusp (length input)) input)))
      ((and session (workbench-attached-p workbench))
       (session-operation session "_autolith/invoke"
                          :params  (portable-object "operation" name "arguments"
                                                    (if provider (list input :provider provider) (list input)))
                          :request (list ':invoke name input)))
      (t
       (setf (workbench-notice workbench) "Not attached to a channel yet.")
       (workbench-redraw workbench))))
  nil)

(-> workbench-set-setting (workbench string t) null)
(defun workbench-set-setting (workbench name value)
  "Set the setting NAME of the channel to VALUE."
  (let ((session (workbench-session workbench)))
    (when (and session (workbench-attached-p workbench))
      (session-operation session "_autolith/set-setting"
                         :params  (portable-object "name" name "value" value)
                         :request (list ':set-setting name value))))
  nil)


;;;; -- Jobs --

(defparameter *jobs-poll-seconds* 3
  "The interval in seconds between fetches of the jobs while any job is live.")

(-> workbench-live-jobs (workbench) list)
(defun workbench-live-jobs (workbench)
  "Return the live jobs, which are pending, running, blocked or yielded, as portable rows."
  (remove-if-not (lambda (job)
                   (member (portable-get job "state") '("pending" "running" "blocked" "yielded")
                           :test #'equal))
                 (workbench-jobs workbench)))

(-> workbench-refresh-jobs (workbench) null)
(defun workbench-refresh-jobs (workbench)
  "Fetch the jobs of the channel again."
  (setf (workbench-jobs-fetched-at workbench) (get-universal-time))
  (workbench-refresh workbench "_autolith/jobs")
  nil)

(-> workbench-poll-jobs (workbench) null)
(defun workbench-poll-jobs (workbench)
  "Fetch the jobs again if some jobs are live and the last fetch is older than *JOBS-POLL-SECONDS*. Jobs are live if the last fetch contains live jobs or if the status of the channel counts live jobs."
  (when (and (workbench-attached-p workbench)
             (or (workbench-live-jobs workbench)
                 ;; Before Autolith 0.67.39, the count of live jobs was named :TASK-LIVE-COUNT.
                 (let ((count (or (getf (workbench-status workbench) :job-live-count)
                                  (getf (workbench-status workbench) :task-live-count))))
                   (and (integerp count) (plusp count))))
             (>= (- (get-universal-time) (workbench-jobs-fetched-at workbench)) *jobs-poll-seconds*))
    (workbench-refresh-jobs workbench))
  nil)

(-> workbench-cancel-job (workbench string) null)
(defun workbench-cancel-job (workbench identifier)
  "Cancel the job IDENTIFIER and the jobs it started."
  (let ((session (workbench-session workbench)))
    (when (and session (workbench-attached-p workbench))
      (session-operation session "_autolith/job-cancel"
                         :params  (portable-object "jobId" identifier)
                         :request (list ':cancel-job identifier))))
  nil)


;;;; -- Events --

(-> workbench--note-status (workbench list) null)
(defun workbench--note-status (workbench status)
  "Store STATUS as the current status of the channel, and update whether the channel works. Set the title of the window."
  ;; A change of folder makes the fetched state stale, so fetch the state again.
  (let ((known (getf (workbench-status workbench) :cwd)))
    (when (and known (not (equal known (getf status :cwd))))
      (workbench-refresh workbench "_autolith/state")))
  (setf (workbench-status workbench) status)
  (let ((working-p (not (null (member (getf status :state) '(:running :cancelling))))))
    (unless (eq working-p (workbench-working-p workbench))
      (setf (workbench-working-p workbench)     working-p
            (workbench-working-since workbench) (and working-p (get-universal-time)))))
  (workbench--update-title workbench))

(-> workbench-waiting (workbench) list)
(defun workbench-waiting (workbench)
  "Return waiting inputs as rows of (TEXT STEER-P). Use counts for inputs whose text is unavailable."
  (let* ((counts (workbench--pending-counts workbench))
         (own    (workbench-pending workbench))
         (queued (max 0 (- (getf counts :queued 0) (count-if-not #'third own))))
         (steers (max 0 (- (getf counts :steering 0) (count-if #'third own)))))
    (append (loop for (nil text steer-p) in own collect (list text steer-p))
            (when (plusp queued) (list (list (format nil "~D queued from other clients" queued) nil)))
            (when (plusp steers) (list (list (format nil "~D steering from other clients" steers) t))))))

(-> workbench--show-native-approval (workbench) null)
(defun workbench--show-native-approval (workbench)
  "Show the first pending approval and use the choice identifiers supplied by the server."
  (let* ((descriptor (find ':approval (workbench--interactions workbench)
                           :key (lambda (item) (getf item :kind))))
         (content    (getf descriptor :content))
         (actions    (getf descriptor :actions))
         (cancel     (find ':cancel actions :key (lambda (item) (getf item :id)))))
    (unless (and (equal (getf descriptor :id) (getf (workbench-approval workbench) :id))
                 (eql (getf descriptor :revision) (getf (workbench-approval workbench) :revision)))
      (setf (workbench-approval-scroll workbench) 0
            (workbench-approval-scroll-limit workbench) 0))
    (setf (workbench-approval workbench)
          (when descriptor
            (list :id       (getf descriptor :id)
                  :revision (getf descriptor :revision)
                  :kind     (getf content :kind)
                  :title    (getf descriptor :title)
                  :entry    (getf content :entry)
                  :options  (append
                             (loop for choice in (getf content :choices)
                                   collect (list :value       (getf choice :id)
                                                 :name        (getf choice :label)
                                                 :description (getf choice :description)))
                             (when cancel
                               (list (list :action ':cancel :name (getf cancel :label)))))))))
  nil)

(-> workbench--native-state (workbench list) null)
(defun workbench--native-state (workbench state)
  "Apply the fields in native channel STATE to the window."
  (when (get-properties state '(:compacting-p))
    (if (getf state :compacting-p)
        (progn
          (unless (workbench-compacting-since workbench)
            (setf (workbench-compacting-since workbench) (get-internal-real-time)))
          (workbench--schedule-compacting workbench))
        (workbench--stop-compacting workbench)))
  (when (get-properties state '(:elapsed-ms))
    (setf (workbench-timing-observed-at workbench) (get-internal-real-time)))
  (let* ((known  (workbench-state workbench))
         (update (session--portable-value state))
         (status (copy-list (workbench-status workbench))))
    (setf (workbench-state workbench)
          (cons ':object
                (append (rest update)
                        (loop for (key value) on (rest known) by (lambda (tail) (rest (rest tail)))
                              unless (portable-member-p update key) append (list key value)))))
    (loop for (key value) on state by (lambda (tail) (rest (rest tail)))
          for mapped = (second (assoc key '((:turn-state :state) (:turn-token :turn-token)
                                            (:workspace :cwd) (:permission-mode :permission-mode)
                                            (:title :conversation-title) (:model :model)
                                            (:effort :reasoning-effort) (:live-job-count :job-live-count))))
          when mapped do (setf (getf status mapped) value))
    (workbench--note-status workbench status))
  (when (getf state :agent-name)
    (loop for entry across (transcript-entries (workbench-transcript workbench))
          when (and (typep entry 'assistant-entry) (null (assistant-entry-author entry)))
            do (setf (assistant-entry-author entry) (getf state :agent-name))
               (transcript-touch (workbench-transcript workbench) entry)))
  (when (get-properties state '(:queue))
    (let ((queue (getf state :queue)))
      (setf (workbench--pending-counts workbench) queue
            (workbench-pending workbench)
            (loop for entry in (getf queue :entries)
                  for status = (getf entry :status)
                  when (member status '(:queued :steering))
                    collect (list (getf entry :submission-id) (getf entry :text) (eq status ':steering))))))
  (when (and (get-properties state '(:completion-revision))
             (not (equal (getf state :completion-revision) (workbench--completion-revision workbench))))
    (workbench-refresh workbench "_autolith/operations"))
  nil)

(-> workbench--native-transcript (workbench list) null)
(defun workbench--native-transcript (workbench fields)
  "Replace the transcript with the records in FIELDS. Preserve the open rows."
  (let* ((transcript (workbench-transcript workbench))
         (entries    (native-transcript-entries (getf fields :records))))
    (dolist (entry entries)
      (when (and (typep entry 'assistant-entry) (null (assistant-entry-author entry)))
        (setf (assistant-entry-author entry) (portable-string (portable-get (workbench-state workbench) "agentName"))))
      (let ((old (transcript-find transcript (entry-identifier entry))))
        (when old
          (setf (entry-expanded-p entry) (entry-expanded-p old)
                (entry-revision entry) (1+ (entry-revision old))))))
    (transcript-clear transcript)
    (dolist (entry entries)
      (transcript-append transcript entry)))
  (setf (document-more-p (workbench-document workbench)) (getf fields :more-p))
  nil)

(-> workbench--channel-event (workbench list) null)
(defun workbench--channel-event (workbench payload)
  "Apply a native subscription event or transcript update to WORKBENCH."
  (let* ((fields (rest payload))
         (data   (getf fields :data)))
    (case (first payload)
      (:native-transcript
       (workbench--native-transcript workbench fields))
      (:event
       (case (getf fields :topic)
         (:state
          (workbench--native-state workbench data))
         (:interactions
          (setf (workbench--interactions workbench) data)
          (workbench--show-native-approval workbench))
         ((:interaction-opened :interaction-updated :interaction-settled)
          (let* ((identifier (getf data :id))
                 (revision   (getf data :revision))
                 (entries    (workbench--interactions workbench))
                 (old        (find identifier entries :test #'equal :key (lambda (item) (getf item :id))))
                 (previous   (getf old :revision)))
            (if (eq (getf fields :topic) ':interaction-settled)
                (when (and old (eql revision previous))
                  (setf (workbench--interactions workbench) (remove old entries)))
                (when (or (null old) (> revision previous))
                  (setf (workbench--interactions workbench)
                        (if old (substitute data old entries) (append entries (list data)))))))
          (workbench--show-native-approval workbench))
         (:activities
          (setf (getf (workbench-status workbench) :job-live-count) (getf data :live-job-count))
          (workbench-refresh-jobs workbench))
         (:work-finished
          (let* ((identifier (getf data :submission-id))
                 (pending    (workbench-pending workbench)))
            (when identifier
              (unless (find identifier pending :key #'first :test #'equal)
                (when (some #'fourth pending)
                  (pushnew identifier (workbench--early-work workbench) :test #'equal)))
              (setf (workbench-pending workbench) (remove identifier pending :key #'first :test #'equal))))
          (workbench-refresh-jobs workbench))))))
  nil)

(-> workbench--attachment-event (workbench attachment-event) null)
(defun workbench--attachment-event (workbench event)
  "Update the state of the attachment to the channel shown from EVENT."
  (let* ((detail        (attachment-event-detail event))
         (request       (attachment-event-deletion-request event))
         (deletion      (workbench--deletion workbench))
         (provisional-p (and request (eq request deletion))))
    (ecase (attachment-event-state event)
      (:opening
       (setf (workbench-attachment workbench) ':opening
             (workbench-progress workbench)   detail))
      (:attached
       (unless (workbench--draft-channel workbench)
         (remhash nil (workbench--drafts workbench)))
       (setf (workbench--draft-channel workbench) (ui-event-channel event))
       (setf (workbench-attachment workbench) ':attached
             (workbench-progress workbench) nil)
       (setf (world-current-channel (workbench-world workbench)) (ui-event-channel event))
       (workbench-refresh workbench "_autolith/state" "_autolith/operations" "_autolith/settings"
                          "_autolith/models")
       ;; Send the prompt from the command line once, to the first channel that attaches.
       (let ((prompt (shiftf (launch-prompt (workbench-launch workbench)) nil)))
         (when prompt
           (workbench-submit workbench prompt)))
       (let ((submission (workbench--first-submission workbench)))
         (when (and submission (null (third submission)))
            (workbench-submit workbench (first submission) :attachments (second submission) :first-p t))))
      (:failed
       (setf (workbench-attachment workbench) ':failed
             (workbench-progress workbench)   nil
             (workbench-failure workbench)    (or detail "The channel could not be opened.")))
      (:closed
       (unless (and request deletion (not provisional-p))
         (setf (workbench--first-submission workbench) nil
               (workbench-attachment workbench) ':closed
               (workbench-working-p workbench)  nil
               (workbench-approval workbench)   nil
               (workbench-failure workbench)
               (cond (provisional-p
                      "Waiting for the deletion result.")
                     (request
                      (or (workbench-failure workbench) (workbench-notice workbench)))
                     (t
                      (or (and (stringp detail) detail) "The channel closed."))))))))
  nil)

(-> workbench--follow-deletion (workbench result-event) null)
(defun workbench--follow-deletion (workbench event)
  "Apply a receipt for the exact pending deletion. Reopen a refused source only if it exists."
  (when (eq (result-event-request event) (workbench--deletion workbench))
    (setf (workbench--deletion workbench) nil)
    (let ((value (result-event-value event)))
      (cond
        ((eq (result-event-outcome event) ':ok)
         (if (getf value :destination)
             (workbench-open workbench :channel (getf value :destination))
             (setf (workbench-notice workbench) "The channel was deleted.")))
        (t
         (when (and (eq (result-event-outcome event) ':condition) value)
           (workbench-open workbench :channel value))
         (when (eq (workbench-attachment workbench) ':closed)
           (setf (workbench-failure workbench) (result-event-report event)))
         (setf (workbench-notice workbench) (result-event-report event))))))
  nil)

(-> workbench--result-event (workbench result-event) boolean)
(defun workbench--result-event (workbench event)
  "Apply the result EVENT of a request made by WORKBENCH. Return T if the window needs to be drawn again."
  (let ((request   (result-event-request event))
        (value     (result-event-value event))
        (ok-p      (eq (result-event-outcome event) ':ok))
        (changed-p t))
    (when (stringp request)
      (workbench--refreshed workbench request))
    (cond
      ((and (consp request) (eq (first request) ':image-preview))
       (workbench--image-result workbench event))
      ((and (consp request) (eq (first request) ':resolve-deletion))
       (workbench--offer-deletion workbench event))
      ((and (consp request) (eq (first request) ':delete-channel))
       (workbench--follow-deletion workbench event))
      ((and (eq (result-event-outcome event) ':unknown)
            (not (and (consp request) (eq (first request) ':submit))))
       (setf (workbench-notice workbench) (result-event-report event)))
      ((eq request ':mention)
       (if (and ok-p value)
           (workbench-open workbench :channel value)
           (setf (workbench-notice workbench) (or (result-event-report event) "no channel for this participant"))))
      ((eq request ':open-picker)
       (setf (workbench-progress workbench) nil
             (workbench-attachment workbench) (if ok-p ':none ':failed)
             (workbench-failure workbench) (result-event-report event))
       (when (and ok-p (workbench--first-submission workbench))
         (workbench--open-first-channel workbench (workbench--first-submission workbench))))
      ((eq request ':check-update)
       (setf changed-p (and ok-p (not (null value))))
       (when changed-p
         (setf (workbench-update workbench) value)))
      ((member request '(:prepare-update :restart-aui))
       (workbench--continue-update workbench event))
      ((equal request "_autolith/state")
       (when ok-p
         (setf (workbench-state workbench) value)))
      ((equal request "_autolith/operations")
       (when ok-p
         (setf (workbench-operations workbench) (workbench--operation-rows value)
              (workbench--completion-revision workbench) (portable-get value "revision"))))
      ((equal request "_autolith/settings")
       (when ok-p
         (setf (workbench-settings workbench) (portable-items (portable-get value "items")))))
      ((equal request "_autolith/models")
       (when ok-p
         (setf (workbench-models workbench) (portable-items (portable-get value "items")))))
      ((equal request "_autolith/jobs")
       (when ok-p
         (setf (workbench-jobs workbench) (portable-items (portable-get value "items")))))
      ((and (consp request) (eq (first request) ':cancel-job))
       (workbench-refresh-jobs workbench)
       (unless ok-p
         (setf (workbench-notice workbench)
               (format nil "Could not cancel the job: ~A"
                       (or (result-event-report event) "the channel refused.")))))
      ((and (consp request) (eq (first request) ':invoke))
       (if ok-p
           (workbench-refresh workbench "_autolith/state" "_autolith/settings")
           (setf (workbench-notice workbench)
                 (format nil "(~A ~A) failed: ~A" (second request) (third request)
                         (or (result-event-report event) "the channel refused it")))))
      ((and (consp request) (eq (first request) ':set-setting))
       (if ok-p
           (workbench-refresh workbench "_autolith/state" "_autolith/settings")
           (setf (workbench-notice workbench)
                 (format nil "could not change ~A: ~A" (second request)
                         (or (result-event-report event) "no reason given")))))
      ;; Repeated readings usually return the same value. Only redraw if it changed.
      ((eq request ':participants)
       (setf changed-p (and ok-p (not (equal value (workbench--participants workbench)))))
       (when changed-p
         (setf (workbench--participants workbench) value)))
      ((eq request ':rename-agent)
       (if (and ok-p value)
           (workbench-submit workbench value :steer-p t)
           (setf (workbench-notice workbench)
                 (or (result-event-report event) "the selected channel has no agent to rename"))))
      ((and (consp request) (eq (first request) ':read))
       (panel-take-read workbench request
                        :value  value
                        :report (and (not ok-p) (or (result-event-report event) "The content could not be read."))))
      ((eq request ':stop-server)
       (unless ok-p
         (setf (workbench-notice workbench)
               (or (result-event-report event) "The world server did not stop."))))
      ((and (consp request) (eq (first request) ':open-link))
       (unless ok-p
         (setf (workbench-notice workbench)
               (format nil "Could not open ~A with any program on this machine." (second request)))))
      ((and (consp request) (eq (first request) ':sign-in))
       (workbench-show-panel
        workbench (format nil "Sign in to ~A" (second request))
        (panel--empty (if ok-p
                          (princ-to-string value)
                          (format nil "The sign-in did not go through: ~A"
                                  (or (result-event-report event) "no reason was given.")))))
       (workbench-refresh workbench "_autolith/models" "_autolith/state"))
      ((and (consp request) (eq (first request) ':panel))
       (panel-take-output workbench (second request)
                          (or (and ok-p (panel-output-text value))
                              (result-event-report event)
                              "The channel had nothing to report.")))
      ((and (consp request) (eq (first request) ':submit))
       (let ((submission (workbench--first-submission workbench)))
         (when (and (third submission) (equal (second request) (third submission)))
           (setf (workbench--first-submission workbench) nil)
           (when (and ok-p (workbench--same-draft-p workbench submission))
             (setf (workbench-attachments workbench) nil
                   (composer-text workbench) ""))))
       (let ((pending (find (second request) (workbench-pending workbench) :key #'first :test #'equal)))
         (when pending
           (let ((identifier (and ok-p (getf value :submission-id))))
             (setf (workbench-pending workbench)
                   (if (and identifier (member (getf value :status) '(:queued :steering :pending-delivery))
                            (not (member identifier (workbench--early-work workbench) :test #'equal)))
                       (substitute (list identifier (second pending) (third pending)) pending
                                   (workbench-pending workbench) :test #'eq)
                       (remove pending (workbench-pending workbench) :test #'eq))))))
       (unless (some #'fourth (workbench-pending workbench))
         (setf (workbench--early-work workbench) nil))
       (unless ok-p
         (setf (workbench-notice workbench)
               (or (result-event-report event) "could not send the message"))))
      ((not ok-p)
       (when (result-event-report event)
         (setf (workbench-notice workbench) (result-event-report event)))))
    ;; The route may close before or after the pending request reports its loss.
    (when (eq (result-event-outcome event) ':unknown)
      (setf (workbench-failure workbench) (result-event-report event)))
    changed-p))

(-> workbench-apply (workbench ui-event) null)
(defun workbench-apply (workbench event)
  "Apply EVENT, which was posted by a client thread, to WORKBENCH. Events of a channel that was left are dropped."
  (when (and (or (null (ui-event-generation event))
                 (= (ui-event-generation event) (workbench-generation workbench)))
             (etypecase event
               (channel-event
                (workbench--channel-event workbench (channel-event-payload event))
                t)
               (history-event
                (let ((projector (workbench-projector workbench)))
                  (transcript-prepend (workbench-transcript workbench)
                                      (records->entries projector (history-event-records event)))
                  (setf (workbench--goal-record workbench)
                        (records-newest-goal (history-event-records event) (workbench--goal-record workbench)))
                  (setf (document-more-p (workbench-document workbench)) (history-event-more-p event)))
                t)
               (attachment-event
                (workbench--attachment-event workbench event)
                t)
               (result-event
                (workbench--result-event workbench event))))
    (workbench-redraw workbench))
  nil)

(-> workbench-drain (workbench) null)
(defun workbench-drain (workbench)
  "Apply all events waiting in the queue of WORKBENCH, and update the channel tree of the world."
  ;; Sample the focus of the whole window before an attachment can mark a channel as read.
  (unless (workbench-demo-p workbench)
    (let ((window (workbench-window workbench)))
      (when (world-refresh (workbench-world workbench) :focused-p (and window (lightfast:window-focused-p window)))
        (workbench-redraw workbench))))
  ;; Guard each event by itself, so that a failed event does not stop the rest.
  (dolist (event (ui-queue-drain (workbench-queue workbench)))
    (with-stage-guard ("Applying what the channel said")
      (workbench-apply workbench event)))
  ;; Switching channels also projects the catalogue without a new server revision.
  (unless (workbench-demo-p workbench)
    (workbench--report-unread workbench))
  nil)
