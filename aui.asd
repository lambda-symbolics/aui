;;;; -- AUI Systems --

(asdf:defsystem #:aui/toolkit
  :description "Shared drawing and input controls for AUI and Unslop."
  :author      "Lambda Symbolics"
  :license     "COLL-Attribution"
  :depends-on  (#:lightfast
                #:serapeum)
  :serial      t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")
     (:module "model"
      :serial t
      :components
      ((:file "preferences")))
     (:module "ui"
      :serial t
      :components
       ((:file "bundle")
        (:file "theme")
        (:file "paint")
        (:file "picture")
        (:file "stage")
        (:file "paragraph")
        (:file "blocks")
        (:file "controls")))))))

(asdf:defsystem #:aui
  :description "A native graphical client for Autolith."
  :author      "Lambda Symbolics"
  :license     "COLL-Attribution"
  :depends-on  (#:aui/toolkit
                #:alexandria
                #:autolith
                #:babel
                (:feature :linux #:cffi)
                #:cl-base64
                #:ironclad
                #:clinedi
                #:clingon
                #:colorlisp
                #:colordiff
                #:parenchek
                #:lisp-layout
                #:sito
                (:feature :linux #:sb-concurrency)
                #:sb-posix
                #:bordeaux-threads)
  :serial      t
  :components
  ((:module "src"
    :serial t
    :components
    ((:module "model"
      :serial t
      :components
      ((:file "transcript")
       (:file "events")
       (:file "markdown")))
     (:module "client"
      :serial t
      :components
      ((:file "portable")
       (:file "installation")
       (:file "catalogue")
       (:file "world")
       (:file "endpoint")
       (:file "edit-history")
       (:file "records")
       (:file "native-transcript")
       (:file "workspace")
       (:file "highlight")
       (:file "session")
       (:file "images")
       (:file "facts")
       (:file "launch")))
     (:module "view"
      :serial t
      :components
      ((:file "prose")
       (:file "lisp-source")
       (:file "notice-document")
       (:file "entries")
       (:file "tool-evaluation")
       (:file "tool-files")
       (:file "tool-jobs")
       (:file "tool-mcp")
       (:file "document")
       (:file "workbench")
       (:file "images")
       (:file "files")
       (:file "digest")
       (:file "overlay")
       (:file "sidebar")
       (:file "composer")
       (:file "completion")
       (:file "chrome")
       (:file "activity")
       (:file "catalogs")
       (:file "sheets")
       (:file "panels")
       (:file "facts")
       (:file "command-views")
       (:file "console")
       (:file "window")
       (:file "demo")))
     (:file "launcher" :if-feature :linux)
     (:file "main"))))
  :in-order-to ((asdf:test-op (asdf:test-op #:aui/tests))))

(asdf:defsystem #:aui/unslop
  :description "An editor for prose in Common Lisp source files."
  :author      "Lambda Symbolics"
  :license     "COLL-Attribution"
  :depends-on  (#:aui/toolkit
                #:sb-posix)
  :serial      t
  :components
  ((:module "src"
    :serial t
    :components
    ((:module "unslop"
      :serial t
      :components
      ((:file "lexer")
       (:file "proof")
       (:file "checkout")
       (:file "ledger")
       (:file "desk")
       (:file "shelf")
       (:file "page")
       (:file "unslop")))))))

(asdf:defsystem #:aui/test-support
  :description "FiveAM suites and test runner for AUI and Unslop."
  :depends-on  (#:aui/toolkit
                #:fiveam)
  :serial      t
  :components
  ((:module "tests"
    :serial t
    :components
    ((:file "suite")))))

(asdf:defsystem #:aui/unslop/tests
  :description "Tests for unslop"
  :depends-on  (#:aui/unslop
                #:aui/test-support)
  :serial      t
  :components
  ((:module "tests"
    :serial t
    :components
    ((:module "unslop"
      :serial t
      :components
      ((:file "lexer-tests")
       (:file "proof-tests")
       (:file "checkout-tests")))))))

(asdf:defsystem #:aui/tests
  :description "Tests for AUI"
  :depends-on  (#:aui
                #:aui/test-support
                #:aui/unslop/tests)
  :serial      t
  :components
  ((:module "tests"
    :serial t
    :components
    ((:file "transcript-tests")
     (:file "preview-tests")
     (:file "markdown-tests")
     (:file "records-tests")
     (:file "history-tests")
     (:file "catalogue-tests")
     (:file "session-tests")
     (:file "document-tests")
     (:file "workbench-tests")
     (:file "tool-evaluation-tests")
     (:file "tool-files-tests")
     (:file "tool-jobs-tests")
     (:file "tool-mcp-tests")
     (:file "links-tests")
     (:file "composer-tests")
     (:file "completion-tests")
     (:file "launcher-tests" :if-feature :linux)
     (:file "launch-tests"))))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (unless (uiop:symbol-call '#:aui '#:run-tests)
                   (error "AUI tests failed."))))
