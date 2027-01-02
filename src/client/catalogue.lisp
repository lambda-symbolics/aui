(in-package #:aui)

;;;; -- Catalogue Pages --

(defstruct catalogue-snapshot
  "One complete server revision. Topology is in server display order."
  (revision nil :type (or null integer))
  (topology-revision nil :type (or null integer))
  (topology nil :type list)
  (statuses nil :type list))

(-> catalogue--read (function (or null catalogue-snapshot)) (or null catalogue-snapshot))
(defun catalogue--read (request previous)
  "Read a complete catalogue through REQUEST. Return PREVIOUS if unchanged.
Reuse its topology when the server returns only status rows. Restart an expired
continuation from the beginning."
  (loop for base in (list previous nil)
        do (loop with revision = (and base (catalogue-snapshot-revision base))
                 with topology = (and base (catalogue-snapshot-topology-revision base))
                 with kind = nil
                 with records = nil
                 for offset = 0 then next
                 for page = (funcall request (list :revision          revision
                                                   :topology-revision topology
                                                   :status-only-p     (if (zerop offset) (not (null base)) (eq kind ':status))
                                                   :offset            offset))
                 for next = (getf page :next-offset)
                 do (when (getf page :stale-p)
                      (return))
                    (when (and (zerop offset) base (getf page :unchanged-p))
                      (return-from catalogue--read base))
                    (when (zerop offset)
                      (setf revision (getf page :revision)
                            topology (getf page :topology-revision)
                            kind (getf page :kind)))
                    (unless (and (typep revision '(integer 1)) (typep topology '(integer 1))
                                 (member kind '(:full :status))
                                 (eql offset (getf page :offset))
                                 (eql revision (getf page :revision))
                                 (eql topology (getf page :topology-revision))
                                 (eq kind (getf page :kind))
                                 (or (null next) (and (getf page :records)
                                                      (eql next (+ offset (length (getf page :records))))))
                                 (or (eq kind ':full)
                                     (and base (eql topology (catalogue-snapshot-topology-revision base)))))
                      (error 'client-error :message "The server returned an invalid catalogue page."))
                    (dolist (record (getf page :records))
                      (push record records))
                 unless next
                   do (setf records (nreverse records))
                      (return-from catalogue--read
                        (make-catalogue-snapshot
                         :revision revision :topology-revision topology
                         :topology (if (eq kind ':status)
                                       (catalogue-snapshot-topology base)
                                       (remove-if-not (lambda (record) (member (getf record :kind)
                                                                               '(:home :workspace :channel)))
                                                      records))
                         :statuses (remove-if-not (lambda (record) (eq (getf record :kind) ':status))
                                                  records)))))
  (error 'client-error :message "The catalogue changed while reading its pages."))


;;;; -- AUI Projection --

(defstruct catalogue-view
  "AUI state for catalogue rows. Access this state on the interface thread."
  (current nil :type (or null string))
  (focused-p t :type boolean)
  (unread-count 0 :type (integer 0))
  (folds (make-hash-table :test #'equal) :type hash-table)
  (seen (make-hash-table :test #'equal) :type hash-table)
  (entries nil :type list)
  (channels nil :type list))

(defstruct catalogue-row
  "One display row and its nested rows in the graphical sidebar."
  (fields nil :type list)
  (children nil :type list)
  (nested 0 :type (integer 0))
  (unread 0 :type (integer 0))
  (mentions 0 :type (integer 0))
  (contains-current-p nil :type boolean))

(-> catalogue--unread (catalogue-view string &key (:status list) (:reading-p boolean)) (values integer integer))
(defun catalogue--unread (view identifier &key status reading-p)
  "Return the unread messages and mentions in IDENTIFIER since its local read baseline."
  (let* ((seen     (catalogue-view-seen view))
         (baseline (gethash identifier seen))
         (messages (or (getf status :message-count) (first baseline) 0))
         (mentions (or (getf status :mention-count) (second baseline) 0)))
    (when (or reading-p (not baseline) (< messages (first baseline)) (< mentions (second baseline)))
      (setf baseline (list messages mentions)
            (gethash identifier seen) baseline))
    (values (- messages (first baseline)) (- mentions (second baseline)))))

(-> catalogue--fields (catalogue-view list list &key (:online-p boolean)) list)
(defun catalogue--fields (view record status &key online-p)
  "Project one server RECORD and its STATUS into graphical row fields."
  (let* ((identifier (getf record :channel-id))
         (current-p  (equal identifier (catalogue-view-current view))))
    (ecase (getf record :kind)
      (:home
       (list :kind ':inbox :id identifier :current-p current-p :unread (getf status :pending 0)))
      (:workspace
       (list :kind ':workspace :key (getf record :key) :name (getf record :name)
             :path (getf record :path) :indent 2))
      (:channel
       (multiple-value-bind (unread mentions)
           (catalogue--unread view identifier :status status :reading-p (and current-p (catalogue-view-focused-p view)))
         (list :kind ':channel :id identifier :parent (getf record :parent)
               :name (getf record :name) :display-id (getf record :display-id)
               :title (getf record :title) :path (getf record :path) :depth (getf record :depth)
               :indent 2 :current-p current-p :unread unread :mentions mentions
               :state                (if online-p (or (getf status :state) ':absent) ':unknown)
               :waiting-for-jobs-p   (and online-p (getf status :waiting-for-input-p) (getf status :waiting-for-jobs-p))
               :waiting-for-agents-p (and online-p (getf status :waiting-for-input-p) (getf status :waiting-for-agents-p))
               :attached-p           (and online-p (getf status :terminal-attached-p))))))))

(-> catalogue--rows (catalogue-view catalogue-snapshot boolean) (values list list))
(defun catalogue--rows (view snapshot online-p)
  "Return home and workspace trees and flat channel fields from SNAPSHOT.
The server provides display depth and durable parentage independently."
  (let ((statuses  (make-hash-table :test #'equal))
        (roots     nil)
        (channels  nil)
        (ancestors nil)
        (level     0))
    (dolist (status (catalogue-snapshot-statuses snapshot))
      (setf (gethash (getf status :channel-id) statuses) status))
    (dolist (record (catalogue-snapshot-topology snapshot))
      (let* ((fields (catalogue--fields view record (gethash (getf record :channel-id) statuses) :online-p online-p))
             (row    (make-catalogue-row :fields fields)))
        (case (getf fields :kind)
          (:inbox
           (push row roots))
          (:workspace
           (push row roots)
           (setf ancestors (list row)
                 level 0))
          (:channel
           (let ((depth (getf record :depth)))
             (unless (typep depth '(integer 0))
               (error 'client-error :message "The server returned an invalid catalogue depth."))
             (loop while (> level depth) do (pop ancestors) (decf level))
             (unless (and ancestors (= level depth))
               (error 'client-error :message "The server returned an invalid catalogue order."))
             (push row (catalogue-row-children (first ancestors)))
             (push row ancestors)
             (incf level)
             (push fields channels))))))
    (values (nreverse roots) (nreverse channels))))

(-> catalogue--finish (catalogue-row) catalogue-row)
(defun catalogue--finish (row)
  "Restore display order and count the channels beneath ROW. The unread messages and
mentions of those channels are added to ROW."
  (setf (catalogue-row-children row) (nreverse (catalogue-row-children row)))
  (dolist (child (catalogue-row-children row))
    (catalogue--finish child)
    (incf (catalogue-row-nested row) (1+ (catalogue-row-nested child)))
    (incf (catalogue-row-unread row)
          (+ (catalogue-row-unread child) (or (getf (catalogue-row-fields child) :unread) 0)))
    (incf (catalogue-row-mentions row)
          (+ (catalogue-row-mentions child) (or (getf (catalogue-row-fields child) :mentions) 0)))
    (when (or (getf (catalogue-row-fields child) :current-p) (catalogue-row-contains-current-p child))
      (setf (catalogue-row-contains-current-p row) t)))
  row)

(-> catalogue--visible (catalogue-view list) list)
(defun catalogue--visible (view roots)
  "Return visible rows according to the fold choices of VIEW."
  (let ((current-group (find-if #'catalogue-row-contains-current-p roots))
        (entries       nil))
    (labels ((visit (row first-workspace-p)
               "Add ROW and visit its visible children."
               (let* ((fields   (catalogue-row-fields row))
                      (children (catalogue-row-children row))
                      (key      (or (getf fields :key) (getf fields :id)))
                      (open-p   (and children
                                     (gethash key (catalogue-view-folds view)
                                              (if (eq (getf fields :kind) ':workspace)
                                                  first-workspace-p
                                                  (catalogue-row-contains-current-p row))))))
                  (push (if children
                            (list* :children-p t :open-p open-p
                                   :nested   (catalogue-row-nested row)
                                   :unread   (catalogue-row-unread row)
                                   :mentions (catalogue-row-mentions row)
                                   fields)
                            fields)
                        entries)
                 (when open-p
                   (dolist (child children)
                     (visit child nil))))))
      (let ((home (find ':inbox roots :key (lambda (row) (getf (catalogue-row-fields row) :kind)))))
        (when home
          (push (catalogue-row-fields home) entries))
        (loop for row in (if current-group (cons current-group (remove current-group roots)) roots)
              with first-workspace-p = t
              unless (eq row home)
                do (visit row first-workspace-p) (setf first-workspace-p nil))))
    (nreverse entries)))

(-> catalogue--unread-count (list catalogue-snapshot) (integer 0))
(defun catalogue--unread-count (channels snapshot)
  "Count unread messages in top-level CHANNELS without descendant counts.
A child in another workspace has display depth zero but a parent other than the inbox."
  (let* ((home  (find ':home (catalogue-snapshot-topology snapshot) :key (lambda (row) (getf row :kind))))
         (inbox (getf home :channel-id)))
    (loop for row in channels
          for parent = (getf row :parent)
          when (and (zerop (getf row :depth)) (or (null parent) (equal parent inbox)))
            sum (getf row :unread))))

(-> catalogue-project (catalogue-view (or null catalogue-snapshot) boolean) boolean)
(defun catalogue-project (view snapshot online-p)
  "Replace the rows of VIEW with a projection of SNAPSHOT. Return true if its display changed."
  (when snapshot
    (multiple-value-bind (roots channels) (catalogue--rows view snapshot online-p)
      (let* ((entries   (catalogue--visible view (mapcar #'catalogue--finish roots)))
             (changed-p (not (and (equal entries (catalogue-view-entries view))
                                  (equal channels (catalogue-view-channels view))))))
        (when changed-p
          (setf (catalogue-view-entries view) entries
                (catalogue-view-channels view) channels
                (catalogue-view-unread-count view) (catalogue--unread-count channels snapshot)))
        changed-p))))
