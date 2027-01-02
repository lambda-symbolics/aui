(in-package #:aui)

;;;; -- Linux Desktop Badge Tests --

(fiveam:def-suite launcher
  :description "Tests for unread messages on Linux desktops."
  :in          aui)

(fiveam:in-suite launcher)

(fiveam:test replace-and-clear-the-gnome-notification
  (let ((calls      nil)
        (identifier 0))
    (flet ((send (count previous)
             (push (list count previous) calls)
             (and (plusp count) (+ count 10))))
      (dolist (update '((0 nil) (1 nil) (3 nil) (0 nil) (2 t) (5 nil) (6 t)))
        (setf identifier (launcher--update-notification :count     (first update)
                                                       :identifier identifier
                                                       :dock-p     (second update)
                                                       :send       #'send))))
    (fiveam:is (equal '((1 0) (3 11) (0 13) (5 0) (0 15)) (reverse calls)))
    (fiveam:is (zerop identifier))))

(fiveam:test discard-superseded-badge-updates
  (let ((mailbox (sb-concurrency:make-mailbox :initial-contents '(1 2 4))))
    (fiveam:is (= 4 (launcher--next-update mailbox)))
    (sb-concurrency:send-message mailbox 7)
    (sb-concurrency:send-message mailbox ':close)
    (fiveam:is (eq ':close (launcher--next-update mailbox)))))
