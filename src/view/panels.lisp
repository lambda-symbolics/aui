(in-package #:aui)

;;;; -- Panels --

(-> panel--line (string &key (:style text-style) (:margin-bottom integer)) text-block)
(defun panel--line (text &key (style (text-style ':meta)) (margin-bottom 10))
  "Return a block of TEXT in STYLE. The default STYLE is the small style of the interface."
  (make-text-block (list (make-span text nil)) :style style :margin-bottom margin-bottom))

(-> panel--empty (string) list)
(defun panel--empty (text)
  "Return the blocks of an empty panel, which contain only TEXT."
  (list (panel--line text :style (text-style ':small :face ':serif-italic))))


;;;; -- Cards --

(-> panel--card (list) box-block)
(defun panel--card (blocks)
  "Return a card, which is a framed box that contains BLOCKS."
  (make-instance 'box-block
                 :children      blocks
                 :padding-x     16
                 :padding-y     12
                 :margin-bottom 14))

(-> panel--card-head (list) text-block)
(defun panel--card-head (parts)
  "Return the head line of a card, made of PARTS. Each part is a string or a list (TEXT STYLE). The parts are separated by middle dots."
  (make-text-block (loop for (part . more) on (remove nil parts)
                         collect (if (consp part)
                                     (make-span (first part) (second part))
                                     (make-span part nil))
                         when more
                           collect (make-span "  ·  " nil))
                   :style         (text-style ':meta)
                   :margin-bottom 6))

(-> panel--tabs (list list function) list)
(defun panel--tabs (names things card)
  "Return the tabs of a board for THINGS. The first tab contains all THINGS.

NAMES is a list of (KEY . LABEL). Each entry adds a tab named LABEL, which
contains the things whose :STATUS is KEY. The function CARD returns the card
of a thing. Empty tabs contain a short note."
  (flet ((tab (label members)
           (list* label
                  (length members)
                  (or (mapcar card members)
                      (panel--empty "Nothing here.")))))
    (cons (tab "All" things)
          (loop for (key . label) in names
                collect (tab label (remove-if-not (lambda (thing)
                                                    (eq (getf thing :status) key))
                                                  things))))))


;;;; -- Agenda --

(-> panel--agenda-preview (string) string)
(defun panel--agenda-preview (text)
  "Return at most 240 characters of TEXT, followed by an ellipsis if cut."
  (if (> (length text) 240)
      (concatenate 'string (string-right-trim '(#\Space #\Newline #\Return #\Tab) (subseq text 0 240)) "…")
      text))

(-> panel--agenda-open (workbench list) null)
(defun panel--agenda-open (workbench item)
  "Open the full text of ITEM in a reader above the current board."
  (overlay-open workbench
                (make-instance 'overlay
                               :kind    ':panel
                               :title   (format nil "Agenda entry ~A" (getf item :id))
                               :parent  (workbench-overlay workbench)
                               :content (make-instance 'box-block
                                                       :frame-p nil :padding-x 0 :padding-y 0
                                                       :children (prose-blocks (or (getf item :text) "")
                                                                               :style (text-style ':body) :breaks-p t))))
  nil)

(-> panel--agenda-card (workbench list) box-block)
(defun panel--agenda-card (workbench item)
  "Return the metadata and a clickable preview of the agenda ITEM."
  (let ((status (getf item :status)))
    (panel--card
     (append
      (list (panel--card-head
             (list (list (ecase status
                           (:doing
                            "Doing")
                           (:todo
                            "To do")
                           (:blocked
                            "Blocked")
                           (:note
                            "Note")
                           (:done
                            "Done"))
                         (text-style ':meta-bold
                                     :color (ecase status
                                              (:doing
                                               *blue*)
                                              (:blocked
                                               *red*)
                                              (:done
                                               *green*)
                                              (:note
                                               *plum*)
                                              (:todo
                                               nil))))
                   (getf item :id)
                   (and (getf item :memories)
                        (format nil "~D memor~:@P" (length (getf item :memories)))))))
      (list (make-instance 'row-block
                           :identifier (list ':agenda-item (getf item :id))
                           :title      nil
                           :paragraph  (make-paragraph (list (make-span (panel--agenda-preview (or (getf item :text) "")) nil))
                                                       :style (text-style ':list))
                           :style      (text-style ':list)
                           :action     (lambda () (panel--agenda-open workbench item))))))))

(-> panel--shown-p (workbench string) boolean)
(defun panel--shown-p (workbench title)
  "Return T if the overlay shown is the panel titled TITLE."
  (let ((overlay (workbench-overlay workbench)))
    (and overlay
         (eq (overlay-kind overlay) ':panel)
         (equal (overlay-title overlay) title))))

(-> panel--show-read (workbench string &key (:read function) (:show function)) null)
(defun panel--show-read (workbench title &key read show)
  "Open an empty panel titled TITLE. Run READ on another thread, and call SHOW with the value of READ."
  (workbench-show-panel workbench title nil)
  (let ((overlay (workbench-overlay workbench)))
    (workbench-run-aside workbench (list ':read title show overlay) read
                         :generation (workbench-generation workbench)))
  nil)

(-> panel-take-read (workbench list &key (:value t) (:report (or null string))) null)
(defun panel-take-read (workbench request &key value report)
  "Show VALUE in the panel opened by REQUEST, if that panel is still shown. REPORT is the reason why nothing was read, or NIL."
  (destructuring-bind (title show &optional overlay) (rest request)
    (when (and (panel--shown-p workbench title)
               (or (null overlay) (eq overlay (workbench-overlay workbench))))
      (if report
          (workbench-show-panel workbench title (panel--empty report))
          (funcall show value))))
  nil)

(-> panel-show-agenda (workbench) null)
(defun panel-show-agenda (workbench)
  "Show the agenda of the workspace of the channel as a board. The items are shown as cards, on one tab for each status."
  (let* ((directory (workbench-directory workbench))
         (title     (format nil "Agenda of ~A" (short-directory directory))))
    (flet ((show (items)
             (workbench-show-board
              workbench title
              (panel--tabs '((:doing . "Doing") (:todo . "To do") (:blocked . "Blocked")
                             (:note . "Notes") (:done . "Done"))
                           (stable-sort (copy-list items) #'<
                                        :key (lambda (item)
                                               (or (position (getf item :status)
                                                             '(:doing :todo :blocked :note :done))
                                                   1)))
                           (lambda (item) (panel--agenda-card workbench item))))))
      (if (workbench-demo-p workbench)
          (show (demo-agenda))
          (panel--show-read workbench title
                            :read (lambda () (workspace-agenda directory))
                            :show #'show))))
  nil)


;;;; -- Memories --

(-> panel--memory-card (list) box-block)
(defun panel--memory-card (memory)
  "Return the card of MEMORY. The head line contains the status, scope, date and identifier of the memory. The title, the summary of a stale or unverified memory, the content as Markdown and the provenance follow."
  (let ((status (getf memory :status)))
    (panel--card
     (append
      (list (panel--card-head
             (list (list (ecase status
                           (:current
                            "Current")
                           (:stale
                            "Stale")
                           (:unverified
                            "Unverified"))
                         (text-style ':meta-bold
                                     :color (ecase status
                                              (:current
                                               *green*)
                                              (:stale
                                               *red*)
                                              (:unverified
                                               *amber*))))
                   (string-downcase (princ-to-string (getf memory :scope)))
                   (getf memory :date)
                   (getf memory :id)))
            (make-text-block (list (make-span (or (getf memory :title) "") nil))
                             :style         (text-style ':list-bold)
                             :margin-bottom 4))
      (unless (eq status ':current)
        (list (panel--line (entries--one-line (or (getf memory :summary) ""))
                           :style         (text-style ':meta :color (if (eq status ':stale) *red* *amber*))
                           :margin-bottom 6)))
      (let ((blocks (prose-blocks (or (getf memory :content) "") :style (text-style ':small))))
        (when blocks
          (setf (block-margin-top (first blocks))           0
                (block-margin-bottom (first (last blocks))) 0))
        blocks)
      (when (getf memory :provenance)
        (list (panel--line (format nil "from ~A" (getf memory :provenance)) :margin-bottom 0)))))))

(-> panel-show-memories (workbench) null)
(defun panel-show-memories (workbench)
  "Show the memories of the workspace of the channel as a board. The memories are shown as cards, on one tab for each status."
  (let ((directory (workbench-directory workbench)))
    (flet ((show (memories)
             (workbench-show-board workbench
                                   "Memories"
                                   (panel--tabs '((:stale . "Stale") (:unverified . "Unverified")
                                                  (:current . "Current"))
                                                memories
                                                #'panel--memory-card))))
      (if (workbench-demo-p workbench)
          (show (demo-memories))
          (panel--show-read workbench "Memories"
                            :read (lambda () (workspace-memories directory))
                            :show #'show))))
  nil)


;;;; -- Output --

(defclass protected-folder-row (flow-block)
  ((directory
    :initarg       :directory
    :reader        protected-folder-row-directory
    :type          string
    :documentation "The protected folder path.")
   (paragraph
    :initarg       :paragraph
    :reader        protected-folder-row-paragraph
    :type          paragraph
    :documentation "The selectable path text.")
   (remove-action
    :initarg       :remove-action
    :reader        protected-folder-row-remove-action
    :type          function
    :documentation "The function called to remove the folder."))
  (:documentation "A compact path row with a removal cross at the right edge."))

(defmethod block-layout ((block protected-folder-row) width)
  "Return the height of the path and the removal control."
  (max 26 (+ 4 (paragraph-layout (protected-folder-row-paragraph block) (max 1 (- width 34))))))

(defmethod block-leaves ((block protected-folder-row))
  "Return the selectable path at the left of the row."
  (list (list (protected-folder-row-paragraph block) 0 2)))

(defmethod block-paint ((block protected-folder-row) x y)
  "Draw the path and a removal cross at the right edge."
  (block--paint-paragraph (protected-folder-row-paragraph block) x (+ y 2))
  (let* ((stage      *paint-stage*)
         (identifier (list ':remove-protected-folder (protected-folder-row-directory block)))
         (right      (- (+ x (block-width block)) 24)))
    (flet ((cross () (paint-mark ':cross (+ right 6) (+ y 6) :size 12)))
      (if (and stage (stage-hot-p stage identifier))
          (with-inversion (right y 24 24) (cross))
          (cross)))
    (when stage
      (stage-region stage identifier :x right :y y :width 24 :height 24
                    :action  (protected-folder-row-remove-action block)
                    :tooltip "Remove folder"))))

(-> panel-show-protected-folders (workbench &key (:changed-p boolean) (:report (or null string))) null)
(defun panel-show-protected-folders (workbench &key changed-p report)
  "Show the folders managed from AUI and controls to add or remove them."
  (let ((world (workbench-world workbench)))
    (labels ((change (directory &key remove-p)
               (handler-case
                   (progn
                     (world-change-protected-folder world directory :remove-p remove-p)
                     (panel-show-protected-folders workbench :changed-p t))
                 (error (condition)
                   (panel-show-protected-folders workbench :changed-p changed-p :report (condition-report condition))))))
      (workbench-show-panel
       workbench "Protected folders"
       (append
        (when report
          (list (panel--line report :style (text-style ':small :color *red*))))
        (if (or (workbench-demo-p workbench) (world-protected-folders-supported-p))
            (handler-case
                (let ((folders (unless (workbench-demo-p workbench) (world-protected-folders world))))
                  (append
                   (list (make-instance 'button-block
                                        :identifier    ':add-protected-folder
                                        :label         "Add folder…"
                                        :margin-bottom 14
                                        :action        (lambda ()
                                                         (let ((directory (lightfast:choose-directory
                                                                           :title       "Add protected folder"
                                                                           :preset-path (workbench-directory workbench))))
                                                           (when directory (change directory))))))
                   (when changed-p
                     (list (panel--line "Saved. Restart Autolith to apply the changes." :style (text-style ':small))))
                   (if folders
                       (loop for folder in folders
                             collect (let ((directory folder))
                                        (make-instance 'protected-folder-row
                                                       :directory     directory
                                                       :paragraph     (make-paragraph (list (make-span directory nil))
                                                                                      :style (text-style ':small)
                                                                                      :wrap  ':anywhere)
                                                       :remove-action (lambda () (change directory :remove-p t)))))
                       (panel--empty "No folders added."))))
              (error (condition)
                (panel--empty (condition-report condition))))
            (panel--empty "Update Autolith to manage protected folders."))))))
  nil)

(-> panel-show-output (workbench string string) null)
(defun panel-show-output (workbench title operation)
  "Show the report of the operation OPERATION of the channel in a panel titled TITLE."
  (let ((session (workbench-session workbench)))
    (cond
      ((and session (workbench-attached-p workbench))
       (workbench-show-panel workbench title nil :fit-content-p t)
       (session-operation session "_autolith/invoke"
                          :params  (portable-object "operation" operation)
                          :request (list ':panel title operation)))
      (t
       (workbench-show-panel workbench title (panel--empty "Not attached to a channel yet.") :fit-content-p t))))
  nil)

(-> panel-output-text (list) (or null string))
(defun panel-output-text (value)
  "Return the text of the command report VALUE for its panel."
  (or (portable-string (portable-get value "text")) (portable-string (portable-get value "result"))))

(-> panel-take-output (workbench string string) null)
(defun panel-take-output (workbench title text)
  "Put TEXT into the panel titled TITLE, if that panel is still shown."
  (let ((overlay (workbench-overlay workbench)))
    (when (panel--shown-p workbench title)
      (setf (overlay-content overlay)
            (make-instance 'box-block
                           :children  (list (make-text-block
                                             (list (make-span (string-right-trim '(#\Newline #\Space) text) nil))
                                             :style (text-style ':code)))
                           :frame-p   nil
                           :padding-x 0
                           :padding-y 0))
      (workbench-redraw workbench)))
  nil)


;;;; -- Plan --

(-> panel-show-plan (workbench) null)
(defun panel-show-plan (workbench)
  "Show the plan of the agent. Use the latest plan update in the conversation, or ask the channel for the plan if there is no update."
  (let ((update (find-if (lambda (entry)
                           (and (typep entry 'tool-entry) (string= (tool-entry-name entry) "plan.update")))
                         (transcript-entries (workbench-transcript workbench))
                         :from-end t)))
    (if update
        (workbench-show-panel workbench "Plan" (entries--plan-steps update) :fit-content-p t)
        (panel-show-output workbench "Plan" "plan.list")))
  nil)
