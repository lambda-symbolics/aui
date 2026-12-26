(in-package #:aui)

;;;; -- Image Previews --

(-> workbench--image-changed (workbench string) null)
(defun workbench--image-changed (workbench identifier)
  "Invalidate the layout of messages containing the image IDENTIFIER."
  (let ((transcript (workbench-transcript workbench)))
    (loop for entry across (transcript-entries transcript)
          when (and (typep entry 'user-entry)
                    (find identifier (user-entry-image-attachments entry)
                          :key (lambda (image) (getf image :id)) :test #'equal))
            do (transcript-touch transcript entry)))
  nil)

(-> workbench-image-preview (workbench list &key (:refresh-p boolean)) list)
(defun workbench-image-preview (workbench image &key refresh-p)
  "Return the preview state of IMAGE. Queue missing downloads and include a retry action for failures."
  (let* ((identifier (getf image :id))
         (previews   (workbench--image-previews workbench))
         (generation (workbench-generation workbench))
         (known      (gethash identifier previews)))
    (unless known
      (setf known (list :loading-p t)
            (gethash identifier previews) known)
      (handler-case
          (let ((session (workbench-session workbench)))
            (unless session
              (error 'client-error :message "the channel is not attached"))
            (session-image session image :refresh-p refresh-p))
        (error (condition)
          (setf known (list :report (condition-report condition))
                (gethash identifier previews) known))))
    (if (getf known :report)
        (list :report (getf known :report)
              :retry  (lambda ()
                        (when (= generation (workbench-generation workbench))
                          (images-forget)
                          (remhash identifier previews)
                          (workbench-image-preview workbench image :refresh-p t)
                          (workbench--image-changed workbench identifier)
                          (workbench-redraw workbench))))
        known)))

(-> workbench--image-result (workbench result-event) null)
(defun workbench--image-result (workbench event)
  "Apply an image download result and invalidate the affected message layouts."
  (let* ((identifier (second (result-event-request event)))
         (pathname   (result-event-value event))
         (state      (handler-case
                         (if (and (eq (result-event-outcome event) ':ok)
                                  (stringp pathname) (image-handle pathname))
                             (list :pathname pathname)
                             (list :report (or (result-event-report event) "could not decode the image")))
                       (error (condition)
                         (list :report (condition-report condition))))))
    (setf (gethash identifier (workbench--image-previews workbench)) state)
    (workbench--image-changed workbench identifier))
  nil)
