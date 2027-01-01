(in-package #:aui)

;;;; -- Launch --

;;; Delegate windowless commands to the Autolith executable so they can use
;;; the user's private definitions.

(defclass launch ()
  ((world
    :initarg       :world
    :reader        launch-world
    :type          world
    :documentation "The world to which the window attaches.")
   (channel
    :initarg       :channel
    :initform      nil
    :reader        launch-channel
    :type          (or null string)
    :documentation "The full identifier of the channel to open, or NIL.
If it is NIL, the channel is chosen by directory.")
   (or-new-p
    :initarg       :or-new-p
    :initform      nil
    :reader        launch-or-new-p
    :type          boolean
    :documentation "Open a fresh channel in the launch directory if the requested channel no longer exists.")
   (pick-p
    :initarg       :pick-p
    :initform      nil
    :reader        launch-pick-p
    :type          boolean
    :documentation "True if the person asked to pick a channel instead of opening one, as with aui open without an identifier.")
   (demo-p
    :initarg       :demo-p
    :initform      nil
    :reader        launch-demo-p
    :type          boolean
    :documentation "True if the scripted demonstration is shown instead of attaching to a server.")
   (client-p
    :initarg       :client-p
    :initform      nil
    :reader        launch-client-p
    :type          boolean
    :documentation "True when the Autolith launcher supplies the endpoint on standard input.")
   (shot
    :initarg       :shot
    :initform      nil
    :reader        launch-shot
    :type          (or null string)
    :documentation "The file to which a picture of the window is written before exit, or NIL.")
   (shot-after
    :initarg       :shot-after
    :initform      2
    :reader        launch-shot-after
    :type          real
    :documentation "The number of seconds to wait before the picture is taken.")
   (size
    :initarg       :size
    :initform      nil
    :reader        launch-size
    :type          (or null cons)
    :documentation "The initial size of the window as (WIDTH . HEIGHT), or NIL for the default size.")
   (view
    :initarg       :view
    :initform      nil
    :reader        launch-view
    :type          (or null keyword)
    :documentation "The view to show at start, or NIL. The view is one of `*launch-views*'.")
   (draft
    :initarg       :draft
    :initform      nil
    :reader        launch-draft
    :type          (or null string)
    :documentation "The text to put in the composer at start, or NIL.")
   (prompt
    :initarg       :prompt
    :initform      nil
    :accessor      launch-prompt
    :type          (or null string)
    :documentation "The text to send when a channel is attached, or NIL.
It is NIL if no text was given or after the text was sent."))
  (:documentation "The options of one invocation of aui, after they were read."))

(defclass launch-command-line (clingon:command) ()
  (:documentation "The AUI root command. A free argument begins a terminal invocation."))

(defmethod clingon:parse-option :around (kind (command launch-command-line))
  "Collect the terminal tail once Clingon encounters a free argument or unknown root option."
  (let ((pending (clingon:command-args-to-parse command)))
    (flet ((collect-tail ()
             (setf (clingon:command-args-to-parse command) (cons "--" pending))
             (clingon:parse-option ':consume-all-arguments command)))
      (block nil
        (handler-bind ((clingon:unknown-option (lambda (condition)
                                                (declare (ignore condition))
                                                (return (collect-tail)))))
          (if (eq kind ':free-argument)
              (collect-tail)
              (call-next-method)))))))

(defmethod clingon:finalize-command ((command launch-command-line))
  "Finalize a graphical command or leave all terminal option interpretation to Autolith."
  (if (clingon:command-arguments command)
      (setf (clingon:command-arguments command) (nreverse (clingon:command-arguments command)))
      (call-next-method)))

(-> launch--window-options () list)
(defun launch--window-options ()
  "Return the graphical options that are added to the AUI command."
  (list
   (clingon:make-option ':string
                        :short-name  #\C
                        :long-name   "directory"
                        :key         ':directory
                        :parameter   "DIRECTORY"
                        :persistent  t
                        :description "work in DIRECTORY instead of the current directory")
   (clingon:make-option ':flag
                        :long-name   "demo"
                        :key         ':demo
                        :persistent  t
                        :description "show a scripted conversation without contacting a server")
   (clingon:make-option ':flag
                        :long-name   "client"
                        :key         ':client
                        :persistent  t
                        :description "read the framed endpoint from autolith client on standard input")
   (clingon:make-option ':string
                        :long-name   "shot"
                        :key         ':shot
                        :parameter   "FILE"
                        :persistent  t
                        :description "write a picture of the window to FILE and exit")
   (clingon:make-option ':string
                        :long-name   "shot-after"
                        :key         ':shot-after
                        :parameter   "SECONDS"
                        :persistent  t
                        :description "wait SECONDS before taking the picture")
   (clingon:make-option ':string
                        :long-name   "size"
                        :key         ':size
                        :parameter   "WIDTHxHEIGHT"
                        :persistent  t
                        :description "start with a window of this size")
   (clingon:make-option ':string
                        :long-name   "view"
                        :key         ':view
                        :parameter   "NAME"
                        :persistent  t
                        :description "show a view at start: commands, settings or channels")
   (clingon:make-option ':string
                        :long-name   "draft"
                        :key         ':draft
                        :parameter   "TEXT"
                        :persistent  t
                        :description "put TEXT in the composer at start")
   (clingon:make-option ':string
                        :long-name   "prompt"
                        :key         ':prompt
                        :parameter   "TEXT"
                        :persistent  t
                        :description "send TEXT as soon as the channel is attached")))

(-> launch--startup-options () list)
(defun launch--startup-options ()
  "Return the Autolith startup options that affect a graphical window."
  (list
   (clingon:make-option ':string
                        :long-name   "model"
                        :key         ':model
                        :parameter   "MODEL"
                        :persistent  t
                        :description "select a model for this launch without saving preferences")
   (clingon:make-option ':string
                        :long-name   "provider"
                        :key         ':provider
                        :parameter   "PROVIDER"
                        :persistent  t
                        :description "select the registered provider for --model")
   (clingon:make-option ':flag
                        :long-name   "immutable"
                        :key         ':immutable
                        :persistent  t
                        :description "disable source and configuration mutation")
   (clingon:make-option ':string
                        :long-name   "site-config-root"
                        :key         ':site-config-root
                        :parameter   "DIRECTORY"
                        :persistent  t
                        :description "load site configuration before user configuration")
   (clingon:make-option ':enum
                        :long-name   "permissions"
                        :key         ':permissions
                        :parameter   "MODE"
                        :persistent  t
                        :items       '(("ask" . :ask)
                                       ("auto" . :auto)
                                       ("sandbox" . :sandboxed)
                                       ("full" . :full-access))
                        :description "initial command authorization mode")))

(-> launch--open-command () clingon:command)
(defun launch--open-command ()
  "Return the open command for selecting a channel in the window."
  (clingon:make-command
   :name        "open"
   :description "open a channel in a window, or pick one"
   :usage       "[TARGET]"
   :options     (list (clingon:make-option ':flag
                                           :long-name   "or-new"
                                           :key         ':or-new
                                           :description "start a new channel if the target is missing"))
   :handler     #'identity))

(-> launch-command () clingon:command)
(defun launch-command ()
  "Return the graphical AUI command without importing Autolith's terminal commands."
  (make-instance 'launch-command-line
   :name             "aui"
   :description      "a graphical client for Autolith"
   :long-description "Open a channel in a window. Run other Autolith commands in the terminal."
   :version          (world-autolith-version)
   :options          (append (launch--startup-options) (launch--window-options))
   :sub-commands     (list (launch--open-command))
   :handler          #'identity))

(-> launch--parse-size ((or null string)) (or null cons))
(defun launch--parse-size (text)
  "Return the size written as WIDTHxHEIGHT in TEXT as (WIDTH . HEIGHT).
Return NIL if TEXT does not contain a valid size."
  (let ((cross (and text (position #\x text))))
    (when cross
      (let ((width  (parse-integer text :end cross :junk-allowed t))
            (height (parse-integer text :start (1+ cross) :junk-allowed t)))
        (and width height (plusp width) (plusp height)
             (cons width height))))))

(-> launch--windowless-p (clingon:command) boolean)
(defun launch--windowless-p (command)
  "Return T when COMMAND is handed to the Autolith terminal executable."
  (and (typep command 'launch-command-line)
       (not (null (clingon:command-arguments command)))))

(-> launch--exec (string list) null)
(defun launch--exec (program arguments)
  "Replace this process with PROGRAM and ARGUMENTS, or signal a CLIENT-ERROR."
  (let* ((words  (cons program arguments))
         (count  (length words))
         (vector (sb-alien:make-alien sb-alien:c-string (1+ count))))
    (finish-output)
    (finish-output *error-output*)
    (loop for word in words
          for index from 0
          do (setf (sb-alien:deref vector index) word))
    (setf (sb-alien:deref vector count) nil)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "execv" (function sb-alien:int sb-alien:c-string (* sb-alien:c-string)))
     program vector)
    (error 'client-error
           :message (format nil "~A could not be started: ~A." program (sb-int:strerror)))))

(-> launch--become-autolith (list) null)
(defun launch--become-autolith (arguments)
  "Replace this process with the installed Autolith command and ARGUMENTS."
  (launch--exec (installation-program) arguments))

(-> launch-restart (string world string &key (:channel (or null string))) null)
(defun launch-restart (program world directory &key channel)
  "Reopen CHANNEL or the picker in DIRECTORY with the updated AUI PROGRAM."
  (let* ((site      (autolith::config :site-config-root (world-configuration world)))
         (arguments (append (list "-C" directory)
                            (when site (list "--site-config-root" (uiop:native-namestring site)))
                            (when (world-immutable-p world) (list "--immutable"))
                            (list "open")
                            ;; An empty channel only exists on the old server until its first message.
                            (when channel (list "--or-new" channel)))))
    ;; Let the new release adopt its own native highlighter.
    (sb-posix:unsetenv "COLORLISP_NATIVE_LIBRARY")
    (launch--exec program arguments)))

(-> launch--single-selection (clingon:command string) (or null string))
(defun launch--single-selection (command description)
  "Return COMMAND's optional single positional argument named by DESCRIPTION."
  (let ((arguments (clingon:command-arguments command)))
    (when (rest arguments)
      (error 'autolith::configuration-error
             :message (format nil "~A accepts at most one ~A."
                              (clingon:command-name command) description)))
    (let ((candidate (first arguments)))
      (and (autolith::non-empty-string-p candidate) candidate))))

(-> launch--site-root-arguments (clingon:command) list)
(defun launch--site-root-arguments (command)
  "Return the explicit site configuration root in COMMAND, when supplied."
  (let ((value (clingon:getopt* command ':site-config-root)))
    (when (autolith::non-empty-string-p value)
      (list :site-config-root (pathname value)))))

(-> launch--model-arguments (clingon:command) list)
(defun launch--model-arguments (command)
  "Return the transient model overrides in COMMAND."
  (let ((model    (clingon:getopt* command ':model))
        (provider (clingon:getopt* command ':provider)))
    (when (and provider (not model))
      (error 'autolith::configuration-error
             :message "--provider requires --model MODEL."))
    (dolist (entry (list (cons "--model" model) (cons "--provider" provider)))
      (when (and (rest entry)
                 (or (not (autolith::non-empty-string-p
                           (string-trim '(#\Space #\Tab #\Newline) (rest entry))))
                     (uiop:string-prefix-p "--" (rest entry))))
        (error 'autolith::configuration-error
               :message (format nil "~A requires a nonempty value." (first entry)))))
    (when model
      (list :model model :model-provider (or provider "")
            :model-selection-override-p t))))

(-> launch--launch-options (clingon:command (or null keyword)) list)
(defun launch--launch-options (command permission-mode)
  "Return explicit world launch options from COMMAND."
  (append (let ((model (clingon:getopt* command ':model)))
            (when model (list :model model)))
          (let ((provider (clingon:getopt* command ':provider)))
            (when provider (list :provider provider)))
          (when (and permission-mode (clingon:getopt* command ':permissions))
            (list :permission-mode permission-mode))
          (when (clingon:getopt* command ':immutable)
            (list :immutable-p t))))

(-> launch--window (clingon:command) (values launch &rest t))
(defun launch--window (command)
  "Return the window launch described by COMMAND."
  (let* ((open-p          (string= (clingon:command-name command) "open"))
         (open-id         (and open-p
                               (launch--single-selection command "conversation ID")))
         (immutable-p     (and (clingon:getopt* command ':immutable) t))
         (directory       (clingon:getopt* command ':directory))
         (configuration   (apply #'autolith::configuration-create
                                 :immutable-p                 immutable-p
                                 :defer-provider-validation-p t
                                 (append
                                  (when (bundle-root)
                                    (list :source-root
                                          (merge-pathnames "libexec/autolith/"
                                                           (bundle-root))))
                                  (when directory
                                    (list :working-directory
                                          (autolith::platform-truename
                                           autolith::*platform*
                                           (uiop:ensure-directory-pathname directory))))
                                  (launch--site-root-arguments command)
                                  (launch--model-arguments command))))
         (permission-mode (or (clingon:getopt* command ':permissions)
                              (autolith::config :permission-mode configuration)
                              ':ask))
         (demo-p          (and (clingon:getopt* command ':demo) t))
         (shot-after      (let ((text (clingon:getopt* command ':shot-after)))
                            (or (and text (parse-integer text :junk-allowed t)) 2))))
    (when (and (not open-p) (clingon:command-arguments command))
      (error 'autolith::configuration-error
             :message (format nil "Unknown command ~S."
                              (first (clingon:command-arguments command)))))
    (make-instance
     'launch
     :world      (make-instance 'world
                                :configuration   configuration
                                :permission-mode permission-mode
                                :immutable-p     immutable-p
                                :launch          (launch--launch-options command permission-mode))
     :channel    (and (not demo-p) open-id)
     :or-new-p   (and open-id (clingon:getopt* command ':or-new) t)
     :client-p   (and (clingon:getopt* command ':client) t)
     :pick-p     (and open-p (null open-id))
     :demo-p     demo-p
     :shot       (clingon:getopt* command ':shot)
     :shot-after shot-after
     :size       (launch--parse-size (clingon:getopt* command ':size))
     :view       (launch--parse-view (clingon:getopt* command ':view))
     :draft      (clingon:getopt* command ':draft)
     :prompt     (clingon:getopt* command ':prompt))))

(defparameter *launch-views*
  '(:commands :settings :channels :agenda :memories :plan :model :permissions :menu :choice :prompt :top
    :approval :welcome)
  "The views that can be shown at start.")

(-> launch--parse-view ((or null string)) (or null keyword))
(defun launch--parse-view (name)
  "Return the view named by the option value NAME, or NIL if NAME is NIL.
Signal a `client-error' if NAME is not the name of a view."
  (and name
       (or (find name *launch-views* :test #'string-equal)
           (error 'client-error
                  :message (format nil "There is no view ~A. Choose one of ~{~(~A~)~^, ~}."
                                   name *launch-views*)))))

(-> launch--read (list) clingon:command)
(defun launch--read (arguments)
  "Parse AUI ARGUMENTS with the canonical graphical command parser.

Clingon consumes graphical options and identifies a graphical subcommand. If
it finds a terminal invocation, return the root command with a terminal tail."
  (handler-case
      (clingon:parse-command-line (launch-command) arguments)
    (clingon:exit-error (condition)
      (uiop:quit (clingon:exit-error-code condition)))
    (error (condition)
      (format *error-output* "~&~A~%" condition)
      (uiop:quit 64))))

(-> launch-parse (list) (or null launch))
(defun launch-parse (arguments)
  "Read the command line ARGUMENTS and return the window launch.

If ARGUMENTS request a command without a window, this process becomes
autolith, and the call does not return."
  (let ((command (launch--read arguments)))
    (if (launch--windowless-p command)
        (launch--become-autolith arguments)
        (launch--window command))))
