(in-package #:aui)

;;;; -- Client Command Views --

(-> command-view--read-form (string) list)
(defun command-view--read-form (text)
  "Read one literal client command from TEXT without evaluating reader forms."
  (multiple-value-bind (name arguments-p) (command-text-name text)
    (declare (ignore arguments-p))
    (when (member name '("open" "rename" "tell" "auth" "onboard") :test #'equal)
      (handler-case
          (with-standard-io-syntax
            (let ((*read-eval* nil)
                  (*package*   (find-package '#:aui)))
              (with-input-from-string (stream text)
                (let* ((end  (gensym "END"))
                       (form (read stream nil end)))
                  (when (and (consp form) (alexandria:proper-list-p form)
                             (symbolp (first form))
                             (eq (read stream nil end) end))
                    form)))))
        (error () nil)))))

(-> command-view--resolve (workbench string function) null)
(defun command-view--resolve (workbench designator show)
  "Resolve DESIGNATOR on the server and call SHOW with its exact channel ID."
  (let ((world      (workbench-world workbench))
        (generation (workbench-generation workbench))
        (source     (workbench-channel workbench)))
    (panel--show-read
     workbench (format nil "Find ~A" designator)
     :read (lambda ()
             (world-connect world)
             (getf (world-request world ':resolve :designator designator
                                 :channel-id                  source)
                   :channel-id))
     :show (lambda (identifier)
             (when (= generation (workbench-generation workbench))
               (if (stringp identifier)
                   (progn
                     (workbench-show-overlay workbench nil)
                     (funcall show identifier))
                   (setf (workbench-notice workbench) "no channel for this target"))))))
  nil)

(-> command-view--rename (workbench) null)
(defun command-view--rename (workbench)
  "Pick an agent and ask for its new name, keeping the rename on the server."
  (let ((world      (workbench-world workbench))
        (generation (workbench-generation workbench))
        (current    (workbench-channel workbench)))
    (panel--show-read
     workbench "Rename an agent"
     :read (lambda ()
             (world-connect world)
             (remove-if-not (lambda (participant) (eq (getf participant :kind) ':agent))
                            (world-participants world)))
     :show (lambda (participants)
             (when (= generation (workbench-generation workbench))
               (when (and current
                          (not (find current participants :test #'equal
                                     :key                       (lambda (participant) (getf participant :residence)))))
                 (push (list :name "" :residence current) participants))
               (if participants
                   (workbench-pick
                    workbench
                    (mapcar (lambda (participant)
                              (make-choice :label  (if (getf participant :identifier)
                                                       (getf participant :name)
                                                       "This channel's agent")
                                           :detail (getf participant :residence)
                                           :value  participant))
                            participants)
                    (lambda (participant)
                      (workbench-ask
                       workbench "Rename the agent"
                       (lambda (name)
                         (unless (zerop (length (string-trim '(#\Space #\Tab #\Newline) name)))
                           (workbench-submit
                            workbench
                            (if (getf participant :identifier)
                                (format nil "(rename ~S ~S)" (getf participant :identifier) name)
                                (format nil "(rename ~S)" name)))))
                       :initial (getf participant :name)
                       :note    "the name of the agent in @mentions"))
                    :title "Rename an agent")
                   (workbench-show-panel workbench "Rename an agent"
                                         (panel--empty "No agents yet.")))))))
  nil)

(-> command-view--tell-to (workbench string) null)
(defun command-view--tell-to (workbench identifier)
  "Ask for a message and send it as the person to the exact channel IDENTIFIER."
  (workbench-ask workbench (format nil "Message to ~A" (channel-display-name identifier))
                 (lambda (text)
                   (unless (zerop (length (string-trim '(#\Space #\Tab #\Newline) text)))
                     (workbench-tell workbench identifier text))))
  nil)

(-> command-view--tell (workbench) null)
(defun command-view--tell (workbench)
  "Pick a channel from a complete server catalogue, then ask for the message."
  (let ((world      (workbench-world workbench))
        (generation (workbench-generation workbench)))
    (panel--show-read
     workbench "Send a message"
     :read (lambda ()
             (world-connect world)
             (remove-if-not
              (lambda (record) (member (getf record :kind) '(:home :channel)))
              (catalogue-snapshot-topology
               (catalogue--read (lambda (fields) (apply #'world-request world ':catalogue fields)) nil))))
     :show (lambda (channels)
             (when (= generation (workbench-generation workbench))
               (if channels
                   (workbench-pick
                    workbench
                    (mapcar (lambda (channel)
                              (make-choice :label  (if (eq (getf channel :kind) ':home)
                                                       "Home"
                                                       (or (getf channel :name)
                                                           (getf channel :display-id)
                                                           (getf channel :channel-id)))
                                           :detail (getf channel :title)
                                           :value  (getf channel :channel-id)))
                            channels)
                    (lambda (identifier) (command-view--tell-to workbench identifier))
                    :title "Send a message")
                   (workbench-show-panel workbench "Send a message"
                                         (panel--empty "No channels yet.")))))))
  nil)

(-> command-view--lesson-spans (list) list)
(defun command-view--lesson-spans (body)
  "Convert authored lesson BODY to AUI spans, preserving styles and URL links."
  (mapcar
   (lambda (part)
     (let* ((kind   (getf part :style))
            (action (getf part :action))
            (style  (case kind
                      ((:code :lisp-prompt)
                       (text-style ':code))
                      ((:strong :brand :user)
                       (text-style ':small :face ':serif-bold))
                      (:dim
                       (text-style ':meta))
                      (:success
                       (text-style ':small :color *green*))
                      (t
                       (text-style ':small)))))
       (make-span (getf part :text) style
                  :link (when (eq (first action) ':open-url) (second action)))))
   body))

(-> command-view--lesson (workbench list integer) null)
(defun command-view--lesson (workbench pages index)
  "Show lesson INDEX of authored PAGES with local navigation and linked body text."
  (let ((page (nth index pages)))
    (workbench-show-panel
     workbench (format nil "~D/~D: ~A" (1+ index) (length pages) (getf page :title))
     (append
      (list (make-text-block (command-view--lesson-spans (getf page :body))
                             :style (text-style ':small) :margin-bottom 16))
      (when (plusp index)
        (list (make-instance 'button-block
                             :identifier ':lesson-previous :label "Previous lesson"
                             :action        (lambda () (command-view--lesson workbench pages (1- index)))
                             :margin-bottom 8)))
      (when (< (1+ index) (length pages))
        (list (make-instance 'button-block
                             :identifier ':lesson-next :label "Next lesson"
                             :action        (lambda () (command-view--lesson workbench pages (1+ index)))
                             :margin-bottom 8)))
      (list (make-instance 'button-block
                           :identifier ':lesson-picker :label "Choose a lesson"
                           :action (lambda () (command-view--lessons workbench pages)))))))
  nil)

(-> command-view--lessons (workbench list) null)
(defun command-view--lessons (workbench pages)
  "Pick a lesson from PAGES without changing completion records or exercise state."
  (workbench-pick workbench
                  (loop for page in pages for index from 0
                        collect (make-choice :label  (getf page :title)
                                             :detail (format nil "Lesson ~D" (1+ index))
                                             :value  index))
                  (lambda (index) (command-view--lesson workbench pages index))
                  :title "Onboarding")
  nil)

(-> command-view--onboard (workbench) null)
(defun command-view--onboard (workbench)
  "Read the shared authored onboarding lessons and open the AUI lesson picker."
  (let ((configuration (world-configuration (workbench-world workbench))))
    (panel--show-read workbench "Onboarding"
                      :read (lambda () (autolith::onboarding-pages configuration))
                      :show (lambda (pages) (command-view--lessons workbench pages))))
  nil)

(-> workbench-run-client-command (workbench string) boolean)
(defun workbench-run-client-command (workbench text)
  "Handle literal client interactions in TEXT. Return NIL for server commands."
  (let* ((form      (command-view--read-form text))
         (name      (and form (string-downcase (symbol-name (first form)))))
         (arguments (rest form)))
    (cond
      ((and (equal name "onboard") (null arguments))
       (command-view--onboard workbench)
       t)
      ((and (equal name "rename") (null arguments))
       (command-view--rename workbench)
       t)
      ((and (equal name "tell") (null arguments))
       (command-view--tell workbench)
       t)
      ((and (equal name "tell") (= (length arguments) 1) (stringp (first arguments)))
       (command-view--resolve workbench (first arguments)
                              (lambda (identifier) (command-view--tell-to workbench identifier)))
       t)
      ((and (equal name "auth") (null arguments))
       (chrome--sign-in workbench)
       t)
      ((and (equal name "auth") (= (length arguments) 1) (stringp (first arguments)))
       (chrome--sign-in-to workbench (first arguments))
       t)
      ((and (equal name "open") (= (length arguments) 1) (stringp (first arguments)))
       (command-view--resolve workbench (first arguments)
                              (lambda (identifier) (workbench-open workbench :channel identifier)))
       t)
      (t
       nil))))
