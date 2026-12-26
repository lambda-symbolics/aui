(in-package #:aui)

;;;; -- Retained Images --

(defparameter *image-chunk-bytes* 65536
  "The largest number of decoded bytes requested in one image chunk.")

(-> session--image-pathname (session list) pathname)
(defun session--image-pathname (session image)
  "Return the cache pathname for IMAGE in the server and channel of SESSION."
  (let* ((extension (rest (assoc (getf image :mime)
                              '(("image/png" . "png") ("image/jpeg" . "jpg")
                                ("image/gif" . "gif") ("image/webp" . "webp"))
                              :test #'equal)))
         (key       (with-standard-io-syntax
                      (prin1-to-string (list (session--identity session) image)))))
    (unless (and extension (stringp (getf image :id)) (plusp (length (getf image :id))))
      (error 'client-error :message "invalid image descriptor"))
    (uiop:xdg-cache-home
     "aui" "images"
     (format nil "~A.~A"
             (ironclad:byte-array-to-hex-string
              (ironclad:digest-sequence ':sha256 (babel:string-to-octets key :encoding ':utf-8)))
             extension))))

(-> session--image-chunk (session list integer &key (:size (or null integer)))
    (values (vector (unsigned-byte 8)) integer boolean integer))
(defun session--image-chunk (session image offset &key size)
  "Read and validate the chunk of IMAGE at OFFSET. Return bytes, the next offset, EOF and total size."
  (let* ((reply   (session--call session ':image-content
                                 (list :image-id (getf image :id) :offset offset :limit *image-chunk-bytes*)))
         (total   (getf reply :size))
         (next    (getf reply :next-offset))
         (eof-p   (getf reply :eof-p))
         (content (getf reply :content)))
    (flet ((invalid ()
             (error 'client-error :message "invalid image content received from the server")))
      (unless (and (equal (getf image :id) (getf reply :image-id))
                   (equal (getf image :mime) (getf reply :mime))
                   (typep total '(integer 1 1073741824))
                   (or (null size) (= size total))
                   (eql offset (getf reply :offset))
                   (integerp next) (<= offset next total)
                   (member eof-p '(nil t))
                   (eq eof-p (= next total))
                   (stringp content)
                   (<= (length content) (* 4 (ceiling *image-chunk-bytes* 3))))
        (invalid))
      (let ((bytes (handler-case (cl-base64:base64-string-to-usb8-array content)
                     (error () (invalid)))))
        (unless (and (<= (length bytes) *image-chunk-bytes*)
                     (= (+ offset (length bytes)) next)
                     (or eof-p (> next offset))
                     (equal content (cl-base64:usb8-array-to-base64-string bytes)))
          (invalid))
        (values bytes next eof-p total)))))

(-> session--image-file (session list &key (:refresh-p boolean)) string)
(defun session--image-file (session image &key refresh-p)
  "Download IMAGE into an atomic cache file and return its namestring. Reuse an existing file unless REFRESH-P."
  (let ((pathname (session--image-pathname session image)))
    (when (and (not refresh-p) (probe-file pathname))
      (return-from session--image-file (namestring pathname)))
    (ensure-directories-exist pathname)
    (uiop:with-temporary-file (:stream output :pathname temporary
                               :directory (uiop:pathname-directory-pathname pathname)
                               :prefix "image-" :type "part" :element-type '(unsigned-byte 8))
      (loop with offset = 0
            with size = nil
            do (multiple-value-bind (bytes next eof-p total)
                   (session--image-chunk session image offset :size size)
                 (write-sequence bytes output)
                 (setf offset next size total)
                 (when eof-p (return))))
      :close-stream
      (uiop:rename-file-overwriting-target temporary pathname))
    (namestring pathname)))

(-> session-image (session list &key (:refresh-p boolean)) null)
(defun session-image (session image &key refresh-p)
  "Queue the download of IMAGE and post its cached pathname as an image-preview result."
  (session--enqueue
   session
   (lambda ()
     (session--report session (list ':image-preview (getf image :id))
                      (lambda ()
                        (values ':ok (session--image-file session image :refresh-p refresh-p) nil)))))
  nil)
