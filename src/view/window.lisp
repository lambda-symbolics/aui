(in-package #:aui)

;;;; -- Window --

(defparameter *window-default-size* '(1180 . 820)
  "The default size of the window, as (WIDTH . HEIGHT). It is used if no size is given on the command line.")

(defparameter *window-minimum-size* '(520 . 420)
  "The smallest size of the window, as (WIDTH . HEIGHT).")

(defparameter *console-minimum-reading* 520
  "The smallest width of the conversation if the console is beside it.")

(defparameter *console-minimum-width* 380
  "The smallest width of the console.")

(defparameter *console-default-share* 42/100
  "The default share of the console in the width beside the channel list.")

(-> window-console-share (workbench) real)
(defun window-console-share (workbench)
  "Return the share of the console in the width beside the channel list. The share is the value dragged in this window, the saved preference, or the default, in this order."
  (let ((share (or (workbench-console-share workbench)
                   (preference ':console-share))))
    (if (and (realp share) (< 0 share 1))
        share
        *console-default-share*)))

(-> (setf window-console-share) (real workbench) real)
(defun (setf window-console-share) (share workbench)
  "Set the share of the console in the width beside the channel list to SHARE, which is limited to the range from 1/10 to 9/10."
  (setf (workbench-console-share workbench) (max 1/10 (min 9/10 share)))
  (workbench-redraw workbench)
  share)

(-> window-sidebar-width (workbench integer) integer)
(defun window-sidebar-width (workbench width)
  "Return the preferred sidebar width, limited to leave room in a window of WIDTH."
  (let ((preferred (or (workbench-sidebar-width workbench) (preference ':sidebar-width))))
    (max 260 (min (- width 520) (if (integerp preferred) preferred *sidebar-width*)))))

(-> window--layout (workbench integer integer) list)
(defun window--layout (workbench width height)
  "Return the layout of a window of the size WIDTH by HEIGHT, as a property list of boxes (X Y WIDTH HEIGHT).

The conversation is a column with the composer at the bottom and the status
line under the composer. In a wide window, the console is at the right of the
column, with the header and the activity list at the top. In a narrow window,
the header is above the conversation and the activity list is above the
composer.

The property list also contains three flags. :DOCKED-P is true if the channel
list is beside the conversation. :DRAWER-P is true if the channel list fills a
narrow window. :SIDE-P is true if the console is beside the conversation."
  (let* ((roomy-p    (>= width *sidebar-docked-minimum*))
         (docked-p   (and roomy-p (workbench-sidebar-shown-p workbench)))
         (drawer-p   (and (not roomy-p) (workbench-drawer-open-p workbench)))
         (side-width (if docked-p (window-sidebar-width workbench width) 0))
         (main-x     side-width)
         (main-width (- width side-width))
         (side-p     (>= main-width (+ *console-minimum-reading* *console-minimum-width* 60)))
         (console-w  (if side-p
                         (max *console-minimum-width*
                              (min (- main-width *console-minimum-reading*)
                                   (round (* main-width (window-console-share workbench)))))
                         0))
         (reading-w  (- main-width console-w))
         (console-x  (+ main-x reading-w))
         (column     (max 200 (min (+ *document-measure* 24) (- reading-w 40))))
         (column-x   (+ main-x (floor (- reading-w column) 2)))
         (composer-h (composer-height workbench column))
         (composer-y (- height *status-height* 6 composer-h 2))
         (notice-h   (if (or (workbench-notice workbench) (workbench-update workbench)) 26 0))
         (pending-h  (pending-height workbench))
         (approval-h (approval-height workbench column
                                      :most (- composer-y notice-h pending-h *header-height* 18)))
         (below      (+ notice-h pending-h approval-h))
         ;; Limit the height of the activity list. Beside the conversation,
         ;; the limit is half of the height under the header. Stacked, the
         ;; limit is a few rows above the composer.
         (activity-h (if side-p
                         (activity-height workbench :most (max 0 (floor (- height *header-height* 20) 2)))
                         (let ((available (max 0 (- composer-y 10 below *header-height*))))
                           (if (< available (+ *activity-heading-height* *activity-row-height*))
                               0
                               (activity-height workbench
                                                :most (min available (+ *activity-heading-height*
                                                                        (* 4 *activity-row-height*))))))))
         (console-y  (+ *header-height* 8 activity-h))
         (top        (if side-p 0 *header-height*))
         (stack-top  (- composer-y 10 below (if side-p 0 activity-h))))
    (list :docked-p   docked-p
          :drawer-p   drawer-p
          :side-p     side-p
          :sidebar    (if drawer-p
                          (list 0 0 width height)
                          (list 0 0 side-width height))
          :header     (if side-p
                          (list console-x 0 console-w *header-height*)
                          (list main-x 0 main-width *header-height*))
          :document   (list main-x top (- reading-w (if side-p 3 0)) (max 40 (- stack-top top)))
          :divider    (list (- console-x 3) 0 3 height)
          :activity   (if side-p
                          (list (+ console-x 16) (+ *header-height* 8) (- console-w 32) activity-h)
                          (list column-x stack-top column activity-h))
          :console    (list (+ console-x 16) console-y (- console-w 32) (max 0 (- height console-y 12)))
          :completion (let ((height (completion-height workbench)))
                        (list column-x (- composer-y height 4) column height))
          :approval   (list column-x (- composer-y 10 below) column approval-h)
          :pending    (list column-x (- composer-y 10 notice-h pending-h) column pending-h)
          :notice     (list column-x (- composer-y 10 notice-h) column notice-h)
          :composer   (list column-x composer-y column composer-h)
          :status     (list (+ column-x 2) (- height *status-height* 6) (- column 4) *status-height*))))

(-> window--narrow-p (workbench) boolean)
(defun window--narrow-p (workbench)
  "Return T if the window is too narrow for the channel list beside the conversation."
  (let ((stage (workbench-stage workbench)))
    (and stage (< (stage-width stage) *sidebar-docked-minimum*))))

(-> window-drawer-p (workbench) boolean)
(defun window-drawer-p (workbench)
  "Return T if the channel list is open as a drawer that fills a narrow window."
  (and (window--narrow-p workbench)
       (workbench-drawer-open-p workbench)))

(-> window-show-sidebar (workbench boolean) null)
(defun window-show-sidebar (workbench shown-p)
  "Show the channel list if SHOWN-P is true, or hide it otherwise. In a narrow window, the channel list is a drawer. Give the keyboard focus to the filter field of the drawer or to the composer."
  (if (window--narrow-p workbench)
      (setf (workbench-drawer-open-p workbench) shown-p)
      (setf (workbench-sidebar-shown-p workbench) shown-p))
  (window-arrange workbench)
  (if (window-drawer-p workbench)
      (lightfast:take-focus (second (stage-natives (workbench-stage workbench))))
      (window-focus-composer workbench))
  (workbench-redraw workbench)
  nil)

(-> window-toggle-sidebar (workbench) null)
(defun window-toggle-sidebar (workbench)
  "Show the channel list if it is hidden, or hide it if it is shown."
  (window-show-sidebar workbench
                       (not (if (window--narrow-p workbench)
                                (workbench-drawer-open-p workbench)
                                (workbench-sidebar-shown-p workbench)))))


;;;; -- Painting --

(-> window--paint-console-edge (workbench stage list) null)
(defun window--paint-console-edge (workbench stage layout)
  "Draw the band of dither between the conversation and the console. The band can be dragged, and the position is saved as a preference at the end of a drag."
  (destructuring-bind (x y width height) (getf layout :divider)
    (paint-dither x y
                  :width  width
                  :height height
                  :step   (if (or (stage-hot-p stage ':console-edge)
                                  (stage-pressed-p stage ':console-edge))
                              2
                              3))
    (let* ((main-x     (if (getf layout :docked-p) (third (getf layout :sidebar)) 0))
           (main-width (- (stage-width stage) main-x)))
      (stage-region stage ':console-edge
                    :x      (- x 3)
                    :y      y
                    :width  10
                    :height height
                    :drag   (lambda (phase drag-x drag-y)
                              (declare (ignore drag-y))
                              (setf (window-console-share workbench)
                                    (/ (- (+ main-x main-width) drag-x) main-width))
                              (when (eq phase ':end)
                                (setf (preference ':console-share)
                                      (float (workbench-console-share workbench)))))
                    :cursor ':west-east)))
  nil)

(-> window--paint-sidebar-edge (workbench stage list) null)
(defun window--paint-sidebar-edge (workbench stage layout)
  "Draw the draggable sidebar divider and save the width after a drag."
  (destructuring-bind (x y width height) (getf layout :sidebar)
    (let ((edge (+ x width)))
      (paint-dither (- edge 3) y :width 3 :height height
                    :step (if (or (stage-hot-p stage ':sidebar-edge)
                                  (stage-pressed-p stage ':sidebar-edge)) 2 3))
      (stage-region stage ':sidebar-edge
                    :x (- edge 5) :y y :width 10 :height height
                    :drag (lambda (phase drag-x drag-y)
                            (declare (ignore drag-y))
                            (setf (workbench-sidebar-width workbench)
                                  (max 260 (min (- (stage-width stage) 520) drag-x)))
                            (window-arrange workbench)
                            (workbench-redraw workbench)
                            (when (eq phase ':end)
                              (setf (preference ':sidebar-width) (workbench-sidebar-width workbench))))
                    :cursor ':west-east :tooltip "Drag to resize the channel list")))
  nil)

(-> window--paint-draft (workbench list) null)
(defun window--paint-draft (workbench box)
  "Draw the text of the composer in BOX, which is the box of the editor. The editor itself is hidden while an overlay is shown."
  (destructuring-bind (x y width height) box
    (let* ((text  (composer-text workbench))
           (draft (make-paragraph (if (plusp (length text))
                                      (list (make-span text nil))
                                      (list (make-span "Write to the agent"
                                                       (text-style ':body :face ':serif-italic))))
                                  :style (text-style ':body))))
      (paragraph-layout draft (- width 8))
      (with-clip (x y width height)
        (paragraph-paint draft (+ x 4) y))))
  nil)

(-> window--paint-notice (workbench stage list) null)
(defun window--paint-notice (workbench stage box)
  "Draw the notice, update action or progress above the composer in BOX."
  (destructuring-bind (x y width height) box
    (let* ((update   (workbench-update workbench))
           (phase    (workbench-update-phase workbench))
           (failure  (and (not phase) (workbench-notice workbench)))
           (color    (if failure *red* *amber*))
           (button-p (and update (installation-update-root update) (not phase)))
           (text     (case phase
                       (:installing
                        "updating Autolith and building images")
                       (:stopping
                        "stopping the world server")
                       (t
                        (or failure (notice-text (installation-update-notice update)))))))
      (if phase
          (progn
            (setf (stage-animating-p stage) t)
            (paint-spinner x (+ y 6) :phase (stage-phase stage) :color color))
          (paint-mark (if failure ':cross ':dot) x (+ y 6) :size 14 :color color))
      (paint-text-in text (text-style ':meta :color color)
                     :x      (+ x 20)
                     :y      y
                     :width  (- width 20 (if button-p 90 0))
                     :height height)
      (when button-p
        (paint-button stage ':update "Update"
                      :x       (+ x width -80)
                      :y       y
                      :width   80
                      :height  height
                      :action  (lambda () (chrome-confirm-update workbench))
                      :tooltip "Update Autolith and restart AUI"))))
  nil)

(-> window--paint (workbench stage) null)
(defun window--paint (workbench stage)
  "Draw the whole window. If the channel list fills the window, draw only the channel list. Otherwise, draw all panes. Draw the overlays over everything."
  (let* ((layout (window--layout workbench (stage-width stage) (stage-height stage)))
         (side-p (getf layout :side-p)))
    (flet ((box (name)
             (getf layout name)))
      (cond
        ;; In a narrow window, the drawer is the only pane.
        ((getf layout :drawer-p)
         (destructuring-bind (x y width height) (box :sidebar)
           (sidebar-paint workbench stage :x x :y y :width width :height height)))
        (t
         (when (getf layout :docked-p)
           (destructuring-bind (x y width height) (box :sidebar)
             (sidebar-paint workbench stage :x x :y y :width width :height height)))
         (destructuring-bind (x y width height) (box :document)
           (if (and (workbench-attached-p workbench)
                    (plusp (transcript-length (workbench-transcript workbench))))
               (document-paint (workbench-document workbench) stage :x x :y y :width width :height height)
               (empty-paint workbench stage :x x :y y :width width :height height))
           ;; Draw a band of dither at the bottom of the conversation.
           (paint-dither x (+ y height -3) :width width :height 3 :step 3)
           (when (and side-p (not (getf layout :docked-p)))
             (paint-button stage ':toggle-sidebar ""
                           :x       (+ x 14)
                           :y       (+ y 14)
                           :width   28
                           :height  28
                           :mark    ':panel
                           :action  (lambda () (window-toggle-sidebar workbench))
                           :tooltip "Show the channels (Ctrl+S)")))
         (when side-p
           (window--paint-console-edge workbench stage layout))
         (when (getf layout :docked-p)
           (window--paint-sidebar-edge workbench stage layout))
         (destructuring-bind (x y width height) (box :header)
           (declare (ignore height))
           (header-paint workbench stage :x x :y y :width width
                                         :sidebar-toggle-p (and (not side-p) (not (getf layout :docked-p)))
                                         :band-p           (not side-p)))
         (destructuring-bind (x y width height) (box :activity)
           (when (plusp height)
             (activity-paint workbench stage :x x :y y :width width :height height)))
         (when side-p
           (destructuring-bind (x y width height) (box :console)
             (when (plusp height)
               (console-paint workbench stage :x x :y y :width width :height height))))
         (when (workbench-approval workbench)
           (destructuring-bind (x y width height) (box :approval)
             (approval-paint workbench stage :x x :y y :width width :height height)))
         (destructuring-bind (x y width height) (box :pending)
           (declare (ignore height))
           (pending-paint workbench :x x :y y :width width))
         (when (or (workbench-notice workbench) (workbench-update workbench))
           (window--paint-notice workbench stage (box :notice)))
         (destructuring-bind (x y width height) (box :composer)
           (composer-paint workbench stage :x x :y y :width width :height height)
           (when (workbench-overlay workbench)
             (window--paint-draft workbench
                                  (composer-editor-box workbench :x x :y y :width width :height height))))
         (destructuring-bind (x y width height) (box :status)
           (declare (ignore height))
           (status-paint workbench stage :x x :y y :width width))
         (destructuring-bind (x y width height) (box :completion)
           (when (plusp height)
             (completion-paint workbench stage :x x :y y :width width)))))
      (overlay-paint workbench stage)))
  nil)


;;;; -- Native Fields --

(-> window--place (t list boolean) null)
(defun window--place (widget box shown-p)
  "Show WIDGET in BOX, which is a list (X Y WIDTH HEIGHT). Hide WIDGET if SHOWN-P is false."
  (if shown-p
      (destructuring-bind (x y width height) box
        (lightfast:resize-widget widget :x x :y y :width (max 1 width) :height (max 1 height))
        (lightfast:show widget))
      (lightfast:hide widget))
  nil)

(-> window-arrange (workbench) null)
(defun window-arrange (workbench)
  "Put the native fields at the places of the current layout. Hide the fields that are covered by the drawer or an overlay."
  (let* ((stage    (workbench-stage workbench))
         (width    (stage-width stage))
         (height   (stage-height stage))
         (layout   (window--layout workbench width height))
         (overlay  (workbench-overlay workbench))
         (drawer-p (getf layout :drawer-p))
         (natives  (stage-natives stage)))
    (destructuring-bind (editor filter query sheet-editor) natives
      (window--place editor
                     (destructuring-bind (x y box-width box-height) (getf layout :composer)
                       (composer-editor-box workbench :x x :y y :width box-width :height box-height))
                     (not (or overlay drawer-p)))
      (window--place filter
                     (destructuring-bind (x y box-width box-height) (getf layout :sidebar)
                       (declare (ignore box-height))
                       (list (+ x 17) (+ y 60) (- box-width 34) 30))
                     (and (not overlay) (or drawer-p (getf layout :docked-p))))
      (let ((box       (and overlay (overlay-input-box overlay width height)))
            (editing-p (and overlay (eq (overlay-kind overlay) ':editor))))
        (window--place query (or box (list 0 0 1 1)) (and box (not editing-p)))
        (window--place sheet-editor (or box (list 0 0 1 1)) (and box editing-p)))))
  nil)

(-> window-focus-composer (workbench) null)
(defun window-focus-composer (workbench)
  "Give the keyboard focus to the composer."
  (let ((editor (workbench-editor workbench)))
    (when editor
      (lightfast:take-focus editor)))
  nil)

(-> window-focus-filter (workbench) null)
(defun window-focus-filter (workbench)
  "Show the channel list and give the keyboard focus to the filter field."
  (window-show-sidebar workbench t)
  (lightfast:take-focus (second (stage-natives (workbench-stage workbench))))
  nil)


;;;; -- Keys --

(-> window--shortcut (workbench key-event) boolean)
(defun window--shortcut (workbench event)
  "Handle the key EVENT if it is a shortcut of the window. Return T if the key was used."
  (let ((key       (key-event-key event))
        (command-p (key-event-command-p event)))
    (cond
      ((and command-p (eql key #\k))
       (workbench-show-overlay workbench (if (workbench-overlay workbench) nil ':commands))
       t)
      ((and command-p (eql key #\,))
       (workbench-show-overlay workbench ':settings)
       t)
      ((and command-p (eql key #\s))
       (window-toggle-sidebar workbench)
       t)
      ((and command-p (eql key #\n))
       (workbench-new-channel workbench)
       t)
      ((and command-p (eql key #\o))
       (window-focus-filter workbench)
       t)
      ;; If the drawer fills the window, scroll the channel list by a page.
      ((and (member key '(:page-up :page-down)) (window-drawer-p workbench))
       (let ((page (* *sidebar-row-height*
                      (max 1 (1- (floor (- (stage-height (workbench-stage workbench))
                                           *sidebar-list-top*
                                           *sidebar-footer-height*)
                                        *sidebar-row-height*))))))
         (setf (workbench-sidebar-scroll workbench)
               (max 0 (+ (workbench-sidebar-scroll workbench) (if (eq key ':page-up) (- page) page)))))
       (workbench-redraw workbench)
       t)
      ((and (workbench-approval workbench)
            (not (window-drawer-p workbench))
            (member key '(:page-up :page-down :home :end)))
       (approval-scroll-by
        workbench
        (case key
          (:home
           (- (workbench-approval-scroll workbench)))
          (:end
           (workbench-approval-scroll-limit workbench))
          (:page-up
           (- (max 1 (- (workbench-approval-viewport-height workbench) 20))))
          (:page-down
           (max 1 (- (workbench-approval-viewport-height workbench) 20)))))
       t)
      ((eq key ':page-up)
       (document-scroll-by (workbench-document workbench)
                           (- (max 80 (- (fourth (document--viewport (workbench-document workbench))) 60))))
       (workbench-redraw workbench)
       t)
      ((eq key ':page-down)
       (document-scroll-by (workbench-document workbench)
                           (max 80 (- (fourth (document--viewport (workbench-document workbench))) 60)))
       (workbench-redraw workbench)
       t)
      ((and command-p (eq key ':end))
       (document-scroll-to-end (workbench-document workbench))
       (workbench-redraw workbench)
       t)
      ((and command-p (eq key ':home))
       (setf (document-following-p (workbench-document workbench)) nil
             (document-scroll (workbench-document workbench))      0)
       (workbench-redraw workbench)
       t)
      (t
       nil))))

(-> window--approval-key (workbench key-event) boolean)
(defun window--approval-key (workbench event)
  "Answer the waiting approval if EVENT is the digit of one of the choices. Return T if the approval was answered."
  (let* ((approval (workbench-approval workbench))
         (key      (key-event-key event))
         (digit    (and (characterp key) (digit-char-p key)))
         (option   (and approval digit (plusp digit) (nth (1- digit) (getf approval :options)))))
    (when option
      (workbench-answer workbench option)
      t)))

(-> window--editor-key (workbench key-event) boolean)
(defun window--editor-key (workbench event)
  "Handle the key EVENT pressed in the composer. Return T if the key was used and must not reach the editor."
  (let* ((key     (key-event-key event))
         (empty-p (zerop (length (string-trim '(#\Space #\Newline) (composer-text workbench))))))
    (cond
      ((and (key-event-command-p event) (member key '(#\a #\c #\v #\x)))
       (case key
         (#\v
          (composer-paste-image workbench))
         (otherwise
          nil)))
      ((completion-key workbench event)
       t)
      ;; Handle editing keys before window shortcuts.
      ((composer-edit-key workbench event)
       t)
      ((window--shortcut workbench event)
       t)
      ;; Recall sent messages with the arrows, from an empty composer or during a recall.
      ((and (eq key ':up) (or empty-p (workbench-history-index workbench))
            (composer-recall workbench 1))
       t)
      ((and (eq key ':down) (workbench-history-index workbench)
            (composer-recall workbench -1))
       t)
      ((and (member key '(:enter :keypad-enter))
            (not (key-event-shift-p event))
            (not (key-event-alt-p event)))
       (composer-send workbench)
       t)
      ((eq key ':tab)
       (when (workbench-working-p workbench)
         (composer-send workbench :steer-p nil :queue-p t))
       t)
      ((eq key ':escape)
       (cond
         ((workbench-working-p workbench)
          (workbench-stop workbench)))
       (workbench-redraw workbench)
       t)
      ((and empty-p (window--approval-key workbench event))
       t)
      (t
       ;; Draw again, because typed text can change the height of the composer.
       (workbench-redraw workbench)
       nil))))

(-> window--stage-key (workbench key-event) boolean)
(defun window--stage-key (workbench event)
  "Handle the key EVENT pressed while the stage has the keyboard focus."
  (cond
    ((workbench-overlay workbench)
     (overlay-key workbench event))
    ((and (key-event-command-p event) (eql (key-event-key event) #\v) (composer-paste-image workbench))
     (window-focus-composer workbench)
     t)
    ((window--shortcut workbench event)
     t)
    ((eq (key-event-key event) ':escape)
     (cond
       ((window-drawer-p workbench)
        (window-toggle-sidebar workbench))
       ((workbench-working-p workbench)
        (workbench-stop workbench)))
     t)
    ;; If the drawer fills the window, give the keyboard focus to the filter field.
    ((window-drawer-p workbench)
     (lightfast:take-focus (second (stage-natives (workbench-stage workbench))))
     nil)
    ((window--approval-key workbench event)
     t)
    ((and (key-event-command-p event) (eql (key-event-key event) #\c))
     (let ((text (document-selected-text (workbench-document workbench))))
       (when text
         (lightfast:copy-text text)))
     t)
    (t
     ;; Treat other keys as the start of a message, and give the focus to the composer.
     (window-focus-composer workbench)
     nil)))


;;;; -- Drops --

(defparameter *image-types* '("png" "jpg" "jpeg" "gif" "webp")
  "The file types that are attached as images.")

(-> window--drop (workbench string) null)
(defun window--drop (workbench dropped)
  "Handle the text DROPPED on the window. Image files are attached to the next message. Other lines are added to the composer as text."
  (let ((images nil)
        (others nil))
    (dolist (line (markdown-lines dropped))
      (let* ((trimmed (string-trim '(#\Space #\Return) line))
             ;; Decode the URLs of dropped files, which contain percent escapes.
             (path    (if (and (> (length trimmed) 7) (string= "file://" trimmed :end2 7))
                          (quri:url-decode (subseq trimmed 7) :lenient t)
                          trimmed)))
        (cond
          ((zerop (length trimmed))
           nil)
          ((and (member (pathname-type path) *image-types* :test #'string-equal)
                (probe-file path))
           (push path images))
          (t
           (push trimmed others)))))
    (when images
      (setf (workbench-attachments workbench)
            (remove-duplicates (append (workbench-attachments workbench) (nreverse images))
                               :test #'string=)))
    (when others
      (setf (composer-text workbench)
            (format nil "~A~{~A~^ ~}" (composer-text workbench) (nreverse others))))
    (workbench-redraw workbench))
  nil)


;;;; -- Construction --

(-> window--make-natives (workbench t) list)
(defun window--make-natives (workbench window)
  "Create the native composer, channel filter, overlay field and multiline overlay editor in WINDOW. Return them in this order."
  (let ((editor       (lightfast:make-text-editor :parent window :x 0 :y 0 :width 200 :height 30))
        (filter       (lightfast:make-input :parent window :x 0 :y 0 :width 200 :height 30))
        (query        (lightfast:make-input :parent window :x 0 :y 0 :width 200 :height 30))
        (sheet-editor (lightfast:make-text-editor :parent window :x 0 :y 0 :width 200 :height 30)))
    (lightfast:set-box editor lightfast:+box-flat-box+)
    (lightfast:set-text-font editor (theme-font ':serif))
    (lightfast:set-text-size editor 19)
    (lightfast:text-set-wrap editor ':bounds)
    (lightfast:text-set-scrollbars editor ':none)
    (lightfast:set-placeholder editor "Write to the agent" :font (theme-font ':serif-italic))
    (lightfast:on-input editor
                        (lambda (widget event key)
                          (declare (ignore widget event))
                          (when (with-stage-guard ("A key in the composer")
                                  (window--editor-key workbench key))
                            (lightfast:consume-event))))
    (lightfast:on editor
                  (lambda (widget event value)
                    (declare (ignore widget event value))
                    (workbench-redraw workbench))
                  :event lightfast:+event-change+)
    (dolist (field (list filter query))
      (lightfast:set-box field lightfast:+box-flat-box+)
      (lightfast:set-text-font field (theme-font ':serif))
      (lightfast:set-text-size field 17)
      (lightfast:set-when field ':changed))
    (lightfast:set-placeholder filter "Find a channel" :font (theme-font ':serif-italic))
    (lightfast:set-placeholder query "Type to search" :font (theme-font ':serif-italic))
    (lightfast:on filter
                  (lambda (widget event value)
                    (declare (ignore widget event value))
                    (setf (workbench-filter workbench)         (lightfast:value filter)
                          (workbench-sidebar-scroll workbench) 0)
                    (workbench-redraw workbench))
                  :event lightfast:+event-change+)
    (lightfast:on-input filter
                        (lambda (widget event key-event)
                          (declare (ignore widget event))
                          (with-stage-guard ("A key in the channel filter")
                            (let ((key (key-event-key key-event)))
                              (cond
                                ;; Empty the filter on Escape. If the filter is empty, close the drawer.
                                ((eq key ':escape)
                                 (if (plusp (length (workbench-filter workbench)))
                                     (setf (lightfast:value filter)     ""
                                           (workbench-filter workbench) "")
                                     (sidebar--close-drawer workbench))
                                 (window-arrange workbench)
                                 (unless (window-drawer-p workbench)
                                   (window-focus-composer workbench))
                                 (workbench-redraw workbench)
                                 (lightfast:consume-event))
                                ((member key '(:enter :keypad-enter))
                                 (let ((first (find ':channel (sidebar--visible-entries workbench)
                                                    :key (lambda (entry) (getf entry :kind)))))
                                   (when first
                                     (setf (lightfast:value filter)     ""
                                           (workbench-filter workbench) "")
                                     (sidebar--open workbench (getf first :id))))
                                 (lightfast:consume-event))
                                ((window--shortcut workbench key-event)
                                 (lightfast:consume-event)))))))
    (lightfast:on query
                  (lambda (widget event value)
                    (declare (ignore widget event value))
                    (let ((overlay (workbench-overlay workbench)))
                      (when overlay
                        (setf (overlay-query overlay)     (lightfast:value query)
                              (overlay-selection overlay) 0
                              (overlay-scroll overlay)    0)
                        (workbench-redraw workbench))))
                  :event lightfast:+event-change+)
    (lightfast:on-input query
                        (lambda (widget event key)
                          (declare (ignore widget event))
                          (when (and (workbench-overlay workbench)
                                     (with-stage-guard ("A key in the list")
                                       (overlay-key workbench key)))
                            (lightfast:consume-event))))
    (lightfast:set-box sheet-editor lightfast:+box-flat-box+)
    (lightfast:set-text-font sheet-editor (theme-font ':mono))
    (lightfast:set-text-size sheet-editor 16)
    (lightfast:text-set-wrap sheet-editor ':bounds)
    (lightfast:on sheet-editor
                  (lambda (widget event value)
                    (declare (ignore widget event value))
                    (with-stage-guard ("Editing a setting")
                      (let ((overlay (workbench-overlay workbench)))
                        (when (and overlay (eq (overlay-kind overlay) ':editor))
                         (setf (overlay-query overlay) (lightfast:value sheet-editor))
                         (workbench-redraw workbench)))))
                  :event lightfast:+event-change+)
    (lightfast:on-input sheet-editor
                        (lambda (widget event key)
                          (declare (ignore widget event))
                          (when (and (workbench-overlay workbench)
                                     (with-stage-guard ("A key in the setting editor")
                                       (overlay-key workbench key)))
                            (lightfast:consume-event))))
    (list editor filter query sheet-editor)))

(-> window-toggle-theme (workbench) null)
(defun window-toggle-theme (workbench)
  "Switch between light and dark colors and save the preference."
  (theme-apply (not *theme-dark-p*))
  (setf (preference ':dark-theme) *theme-dark-p*)
  (lightfast:redraw (workbench-window workbench))
  (workbench-redraw workbench)
  nil)

(-> window--make-system-menu (workbench t) null)
(defun window--make-system-menu (workbench window)
  "Add the menus of the application to the menu bar of the system. Only macOS has such a menu bar. On other systems, the menu bar is hidden."
  (let ((menu (lightfast:make-menu-bar :parent window :x 0 :y 0 :width 1 :height 1 :system t)))
    (if (lightfast:menu-bar-system-p menu)
        (flet ((item (path shortcut function)
                 (lightfast:add-menu-item menu path
                                          (lambda (widget value)
                                            (declare (ignore widget value))
                                            (with-stage-guard ("A menu command")
                                              (funcall function)))
                                          :shortcut shortcut))
               (command (character)
                 (logior lightfast:+modifier-command+ (char-code character))))
          (item "Channel/New channel" (command #\n)
                (lambda () (workbench-new-channel workbench)))
          (item "Channel/New channel in another folder…" 0
                (lambda () (workbench-new-channel-elsewhere workbench)))
          (item "Channel/Find a channel…" (command #\o)
                (lambda () (window-focus-filter workbench)))
          (item "Channel/Stop the agent" 0
                (lambda () (workbench-stop workbench)))
          (item "View/Channels" (command #\s)
                (lambda () (window-toggle-sidebar workbench)))
          (item "View/Commands" (command #\k)
                (lambda () (workbench-show-overlay workbench ':commands)))
          (item "View/Settings…" (command #\,)
                (lambda () (workbench-show-overlay workbench ':settings)))
          (item "View/Toggle dark theme" 0
                (lambda () (window-toggle-theme workbench)))
          (item "View/Newest output" 0
                (lambda ()
                  (document-scroll-to-end (workbench-document workbench))
                  (workbench-redraw workbench))))
        (lightfast:hide menu)))
  nil)

(-> window-build (workbench) null)
(defun window-build (workbench)
  "Create the window of WORKBENCH, the stage and the native fields."
  (let* ((launch (workbench-launch workbench))
         (size   (or (launch-size launch) *window-default-size*))
         (window (lightfast:make-window :width  (first size)
                                        :height (rest size)
                                        :label  "Autolith"
                                        :app-id "aui"))
         (stage  (make-stage window
                             :painter      (lambda (stage) (window--paint workbench stage))
                             :key-handler  (lambda (event) (window--stage-key workbench event))
                             :drop-handler (lambda (dropped) (window--drop workbench dropped)))))
    (setf (workbench-window workbench) window
          (workbench-stage workbench)  stage
          *link-handler*               (lambda (link)
                                         (workbench-open-link workbench link))
          *prose-mention-opener*       (lambda (identifier)
                                         (let ((world (workbench-world workbench)))
                                           (workbench-run-aside workbench ':mention
                                                                (lambda ()
                                                                  (world-participant-channel world identifier)))))
          *notice-insert-handler*      (lambda (text)
                                        (composer--insert workbench (composer--caret workbench) text)
                                        (window-focus-composer workbench))
          *entry-image-preview*        (lambda (image)
                                         (workbench-image-preview workbench image))
          *entry-channel-opener*       (lambda (identifier)
                                         (workbench-open workbench :channel identifier))
          *entry-channel-labeler*      (lambda (identifier)
                                         (world-channel-label (workbench-world workbench) identifier)))
    ;; Fix the size given on the command line, so that a tiling compositor
    ;; floats the window at that size. This is used to look at other layouts.
    (if (launch-size launch)
        (lightfast:set-size-range window
                                  :min-width  (first size)
                                  :min-height (rest size)
                                  :max-width  (first size)
                                  :max-height (rest size))
        (lightfast:set-size-range window
                                  :min-width  (first *window-minimum-size*)
                                  :min-height (rest *window-minimum-size*)))
    (lightfast:window-escape-closes window nil)
    (when (uiop:os-macosx-p)
      (with-stage-guard ("Making the menus")
        (window--make-system-menu workbench window)))
    (let ((natives (window--make-natives workbench window)))
      (setf (stage-natives stage)       natives
            (workbench-editor workbench) (first natives)))
    (lightfast:on-resize window
                         (lambda (resized)
                           (with-stage-guard ("Resizing the window")
                             (lightfast:refresh-geometry resized)
                             (stage-resize stage (lightfast:widget-width resized) (lightfast:widget-height resized))
                             ;; Close the drawer in a wide window, so that it is
                             ;; closed if the window becomes narrow again.
                             (unless (window--narrow-p workbench)
                               (setf (workbench-drawer-open-p workbench) nil))
                             (window-arrange workbench))))
    (lightfast:on window
                  (lambda (widget event value)
                    (declare (ignore widget event value))
                    (with-stage-guard ("Closing the window")
                      (workbench-close workbench)))
                  :event lightfast:+event-close+))
  nil)

(-> window-show (workbench) null)
(defun window-show (workbench)
  "Show the window of WORKBENCH at the size given by the window system, and give the keyboard focus to the composer.

If a picture is taken at a given size, the window is not shown. It is drawn
offscreen at that size."
  (let* ((window   (workbench-window workbench))
         (stage    (workbench-stage workbench))
         (launch   (workbench-launch workbench))
         (unseen-p (and (launch-shot launch) (launch-size launch))))
    (unless unseen-p
      (lightfast:show window)
      (lightfast:wait 0.05))
    (lightfast:refresh-geometry window)
    (stage-resize stage (lightfast:widget-width window) (lightfast:widget-height window))
    (window-arrange workbench)
    (if (window-drawer-p workbench)
        (lightfast:take-focus (second (stage-natives stage)))
        (window-focus-composer workbench)))
  nil)
