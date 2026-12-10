(defpackage #:aui
  (:documentation "A native graphical client for Autolith.")
  (:use #:cl)
  (:import-from #:serapeum
                #:->
                #:partial)
  (:import-from #:lightfast
                #:key-event
                #:key-event-alt-p
                #:key-event-character
                #:key-event-command-p
                #:key-event-control-p
                #:key-event-key
                #:key-event-shift-p
                #:make-key-event)
  (:export #:main
           #:run-tests))
