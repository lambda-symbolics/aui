(in-package #:aui)

;;;; -- Semantic Notices --

(defvar *notice-insert-handler* nil
  "The function called with text to insert into the composer, or NIL.")

(-> notice-document--style (keyword (or null list)) (or null text-style))
(defun notice-document--style (kind color)
  "Return a local style for the semantic KIND, with COLOR as the default ink."
  (case kind
    ((:failure)
     (text-style ':label :color *red*))
    ((:success)
     (text-style ':label :color *green*))
    ((:notice :warning :tool :command-tool :annealing-notice :compaction-label)
     (text-style ':label :color *amber*))
    ((:code :agent-name :child-name)
     (text-style ':label-bold :color *blue*))
    ((:path)
     (text-style ':meta :color *blue*))
    ((:command :identifier :model :effort :channel :agent :snippet :keyword :string :escape :number :reference :link :plan-active)
     (text-style ':label :color *blue*))
    ((:function :type)
     (text-style ':label :color *plum*))
    ((:label :heading :title :emphasis :product :command-id)
     (text-style ':label-bold :color color))
    (otherwise
     nil)))

(-> notice-document--valid-range-p (list integer) boolean)
(defun notice-document--valid-range-p (range length)
  "Return true if RANGE selects characters within LENGTH."
  (let ((start (getf range :start))
        (end   (getf range :end)))
    (and (integerp start) (integerp end) (<= 0 start) (< start end) (<= end length))))

(-> notice-document--link (list) t)
(defun notice-document--link (link)
  "Return a local click target for the semantic LINK."
  (cond
    ((and (stringp (getf link :participant-id)) *prose-mention-opener*)
     (let ((participant (getf link :participant-id))
           (handler     *prose-mention-opener*))
       (lambda () (funcall handler participant))))
    ((stringp (getf link :copy-text))
     (let ((text (getf link :copy-text)))
       (lambda () (lightfast:copy-text text))))
    ((and (stringp (getf link :insert-text)) *notice-insert-handler*)
     (let ((text    (getf link :insert-text))
           (handler *notice-insert-handler*))
       (lambda () (funcall handler text))))
    ((stringp (getf link :url))
     (getf link :url))))

(-> notice-document-spans (notice-entry &key (:color (or null list)) (:end (or null integer))) list)
(defun notice-document-spans (entry &key color end)
  "Return styled spans of ENTRY without interpreting its plain text as Markdown."
  (let* ((text   (notice-entry-text entry))
         (length (length text))
         (ranges (remove-if-not (lambda (range) (notice-document--valid-range-p range length))
                                (notice-entry-ranges entry)))
         (links  (remove-if-not (lambda (range) (notice-document--valid-range-p range length))
                                (notice-entry-links entry)))
         (limit  (min length (or end length)))
         (bounds (sort (remove-duplicates
                        (append (list 0 limit)
                                (loop for range in (append ranges links)
                                      append (remove-if (lambda (bound) (> bound limit))
                                                        (list (getf range :start) (getf range :end))))))
                       #'<)))
    (loop for (start end) on bounds while end
          for range = (find-if (lambda (range) (<= (getf range :start) start (1- (getf range :end)))) ranges :from-end t)
          for link = (find-if (lambda (range) (<= (getf range :start) start (1- (getf range :end)))) links)
          for target = (when link (notice-document--link link))
          collect (make-span (subseq text start end)
                             (or (when target (text-style ':label :color *blue*))
                                 (when range (notice-document--style (getf range :kind) color))
                                 (text-style ':label :color color))
                             :link target))))

(defparameter *notice-document-color* nil
  "The default ink of the document being converted to display blocks.")

(defparameter *notice-document-indent* 0
  "The left offset of text blocks in the document being converted.")

(-> notice-document--command-spans (string t) list)
(defun notice-document--command-spans (text link)
  "Return Lisp syntax spans for command TEXT at notice size, retaining LINK on every span."
  (loop for span in (code-spans text "lisp")
        for syntax = (span-style span)
        collect (make-span (span-text span)
                           (text-style ':label
                                       :face  (and syntax (text-style-face syntax))
                                       :color (and syntax (text-style-color syntax)))
                           :link link)))

(-> notice-document--inline (t &key (:style text-style)) list)
(defun notice-document--inline (text &key (style (text-style ':label :color *notice-document-color*)))
  "Return spans for structured inline TEXT, including its semantic actions."
  (loop for part in (autolith::document-inline-parts text)
        append (if (stringp part)
                   (list (make-span part style))
                   (let* ((action (getf part :action))
                          (key    (case (first action)
                                    (:copy
                                     ':copy-text)
                                    (:insert
                                     ':insert-text)
                                    (:open-url
                                     ':url)))
                          (link   (when key (notice-document--link (list key (second action)))))
                          (value  (getf part :text "")))
                     (if (and (eq (getf part :kind) ':command) (plusp (length value)) (char= (char value 0) #\())
                         (notice-document--command-spans value link)
                         (list (make-span value
                                          (or (when link (text-style ':label :color *blue*))
                                              (notice-document--style (getf part :kind) *notice-document-color*)
                                              style)
                                          :link link)))))))

(-> notice-document--text-block (t &key (:heading-p boolean) (:marker (or null string))) text-block)
(defun notice-document--text-block (text &key heading-p marker)
  "Return a wrapped block of inline TEXT, optionally with a heading face or MARKER."
  (let ((style (text-style (if heading-p ':heading-2 ':label) :color *notice-document-color*)))
    (make-text-block (notice-document--inline text :style style)
                     :style style :marker marker :indent (+ *notice-document-indent* (if marker 18 0))
                     :margin-top (if heading-p 12 4) :margin-bottom 4)))

(-> notice-document--table (list list) table-block)
(defun notice-document--table (columns rows)
  "Return a table with inline COLUMNS and ROWS."
  (make-instance 'table-block
                 :rows (cons (mapcar (lambda (cell)
                                       (let ((style (text-style ':label-bold)))
                                         (make-paragraph (notice-document--inline cell :style style) :style style)))
                                     columns)
                             (mapcar (lambda (row)
                                       (mapcar (lambda (cell)
                                                 (let ((style (text-style ':label)))
                                                   (make-paragraph (notice-document--inline cell :style style) :style style)))
                                               row))
                                     rows))
                 :margin-top 6 :margin-bottom 6))

(-> notice-document--block (list) list)
(defun notice-document--block (block)
  "Return display blocks for one semantic document BLOCK."
  (case (first block)
    (:heading
     (list (notice-document--text-block (second block) :heading-p t)))
    (:paragraph
     (list (notice-document--text-block (second block))))
    (:fields
     (loop for (label value) in (second block)
           collect (make-text-block
                    (append (notice-document--inline label :style (text-style ':label-bold))
                            (list (make-span ": " (text-style ':label)))
                            (notice-document--inline value))
                    :style (text-style ':label) :margin-top 3 :margin-bottom 3)))
    (:table
     (list (notice-document--table (getf (rest block) :columns) (getf (rest block) :rows))))
    (:list
     (loop for item in (second block)
           append (append
                   (list (notice-document--text-block
                          (append (when (getf item :state)
                                    (list (format nil "[~(~A~)] " (getf item :state))))
                                  (autolith::document-inline-parts (getf item :text)))
                          :marker "·"))
                   (when (getf item :detail)
                      (list (make-instance 'box-block :frame-p nil :padding-x 18 :padding-y 2
                                           :children (list (make-text-block (notice-document--inline (getf item :detail)
                                                                                                     :style (text-style ':small))
                                                                            :style (text-style ':small) :margin-bottom 8))))))))
    (:code
     (let* ((fields   (rest block))
            (language (string-downcase (getf fields :language ':plain)))
            (text     (getf fields :text "")))
       (list (make-code-block text :label language :spans (code-spans text language) :margin-top 6 :margin-bottom 6))))
    (:markdown
     (prose-blocks (second block) :style (text-style ':label)))
    (:meter
     (let ((fields (rest block)))
       (list (notice-document--text-block
              (append (autolith::document-inline-parts (getf fields :label))
                      (list (format nil ": ~A of ~A" (getf fields :value) (getf fields :maximum)))
                      (when (getf fields :note)
                        (append (list " (") (autolith::document-inline-parts (getf fields :note)) (list ")"))))))))))

(-> notice-document-blocks (notice-entry) list)
(defun notice-document-blocks (entry)
  "Return the structured blocks of the document in ENTRY."
  (let* ((document                 (notice-entry-document entry))
         (*notice-document-color*  (case (notice-entry-tone entry)
                                     (:failure
                                      *red*)
                                     (:warning
                                      *amber*)
                                     (:success
                                      *green*)))
         (*notice-document-indent* (if (eq (getf document :subject) ':related-facts) 6 0)))
    (loop for block in (getf document :blocks)
          append (notice-document--block block))))
