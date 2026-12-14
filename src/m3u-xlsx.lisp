(eval-when (:load-toplevel :compile-toplevel :execute)
  (ql:quickload '(:cl-excel)))

(defpackage :m3u-xlsx
  (:use :cl)
  (:export :read-xlsx-items
           :write-xlsx-items
           :list-sheet-names))

(in-package :m3u-xlsx)

;; ============== Hot Patch Section ==============
;; Ensure the cxml-stp package is loaded to patch the bug
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-method #'cxml-stp:data '() '(null) nil)
    (defmethod cxml-stp:data ((object null))
      "Hot-patch: Allow calling data on NIL, returning an empty string"
      "")))
;; ===============================================

(defun clean-missing-value (val)
  "Convert cl-excel's #<MISSING> token or nil to an empty string."
  (if (or (null val)
          (equal (format nil "~a" val) "#<MISSING>"))
      ""
      (format nil "~a" val)))

(defun read-xlsx-items (input-path &key sheet-name)
  "Read playlist items from a worksheet and validate reserved channel IDs."
  (let* ((rows (if sheet-name
                   (cl-excel:read-file input-path sheet-name)
                   (cl-excel:read-file input-path))))
    (unless rows (error "Excel file is empty or cannot be read: ~a" input-path))

    (let* ((headers (mapcar #'clean-missing-value (first rows)))
           (normalized-headers
             (mapcar (lambda (header)
                       (string-downcase
                        (string-trim '(#\Space #\Tab #\Return #\Newline) header)))
                     headers))
           (channel-id-indices
             (loop for header in normalized-headers
                   for index from 0
                   when (string= header "channel-id") collect index))
           (channel-id-index (first channel-id-indices))
           (effective-sheet-name (or sheet-name
                                     (first (cl-excel:list-sheets input-path))
                                     "first worksheet"))
           (seen-channel-ids (make-hash-table :test 'equal))
           (data-rows (rest rows))
           (items '()))
      (when (> (length channel-id-indices) 1)
        (error "Multiple channel-id columns in ~a (sheet ~a)"
               input-path effective-sheet-name))

      (loop for row in data-rows
            for row-number from 2
            do (let ((clean-row (mapcar #'clean-missing-value row)))
                 (when (>= (length clean-row) 3)
                   (when channel-id-index
                     (let ((id (nth channel-id-index clean-row)))
                       (unless (m3u-data:channel-id-valid-p id)
                         (error "Invalid channel-id in ~a (sheet ~a, row ~d): ~s"
                                input-path effective-sheet-name row-number id))
                       (let ((normalized-id (string-downcase id)))
                         (when (gethash normalized-id seen-channel-ids)
                           (error "Duplicate channel-id in ~a (sheet ~a, row ~d): ~a"
                                  input-path effective-sheet-name row-number id))
                         (setf (gethash normalized-id seen-channel-ids) t))))
                   (push (m3u-data:flexible-csv-row-to-item clean-row headers) items))))

      (format t "[INFO] Loaded ~a records from ~a.~%" (length items) input-path)
      (nreverse items))))

(defun gather-all-headers (items)
  "Collect user attribute columns after the fixed database columns."
  (let ((dynamic-headers nil))
    (dolist (item items)
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (unless (and (stringp key) (string-equal key "channel-id"))
                   (pushnew key dynamic-headers :test #'equal)))
               (m3u-data:item-attributes item)))
    (append (list "Duration" "Title" "URI" "channel-id")
            (nreverse dynamic-headers))))

(defun replace-string-once (source old new)
  (let ((start (search old source)))
    (unless start
      (error "Expected XLSX XML fragment was not found: ~a" old))
    (concatenate 'string
                 (subseq source 0 start)
                 new
                 (subseq source (+ start (length old))))))

(defun xlsx-cell-column-index (cell-tag)
  (or (cl-ppcre:register-groups-bind (letters)
          ("\\br=\"([A-Z]+)[0-9]+\"" cell-tag)
        (loop with column-index = 0
              for letter across letters
              do (setf column-index
                       (+ (* column-index 26)
                          (1+ (- (char-code letter) (char-code #\A)))))
              finally (return column-index)))
      (error "XLSX cell has no reference: ~a" cell-tag)))

(defun unlock-xlsx-cell-tag (cell-tag)
  (if (cl-ppcre:scan "\\ss=\"[0-9]+\"" cell-tag)
      (cl-ppcre:regex-replace "\\ss=\"[0-9]+\"" cell-tag " s=\"1\"")
      (concatenate 'string "<c s=\"1\"" (subseq cell-tag 2))))

(defun unlock-non-channel-id-cells (worksheet-xml channel-id-column)
  (with-output-to-string (output)
    (let ((position 0))
      (loop for cell-start = (search "<c " worksheet-xml :start2 position)
            while cell-start
            do (let ((cell-end (position #\> worksheet-xml :start cell-start)))
                 (unless cell-end (error "Malformed XLSX cell tag"))
                 (write-string (subseq worksheet-xml position cell-start) output)
                 (let ((cell-tag (subseq worksheet-xml cell-start (1+ cell-end))))
                   (write-string (if (= (xlsx-cell-column-index cell-tag)
                                        channel-id-column)
                                     cell-tag
                                     (unlock-xlsx-cell-tag cell-tag))
                                 output))
                 (setf position (1+ cell-end)))
            finally (write-string (subseq worksheet-xml position) output)))))

(defun protect-xlsx-worksheet-xml (worksheet-xml channel-id-column)
  (let ((styled-xml (unlock-non-channel-id-cells worksheet-xml channel-id-column)))
    (replace-string-once
     styled-xml
     "</sheetData>"
     "</sheetData><sheetProtection sheet=\"1\" objects=\"0\" scenarios=\"0\" selectLockedCells=\"0\" selectUnlockedCells=\"0\"/>")))

(defun add-unlocked-xlsx-cell-style (styles-xml)
  (let ((styles-xml
          (replace-string-once styles-xml
                               "<cellXfs count=\"1\">"
                               "<cellXfs count=\"2\">")))
    (replace-string-once
     styles-xml
     "</cellXfs>"
     "<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyProtection=\"1\"><protection locked=\"0\"/></xf></cellXfs>")))


(defun xlsx-xml-child (node local-name)
  (when node
    (stp:find-child-if (lambda (child)
                        (and (typep child 'stp:element)
                             (string= (stp:local-name child) local-name)))
                      node)))

(defun xlsx-xml-children (node local-name)
  (if node
      (stp:filter-children (lambda (child)
                             (and (typep child 'stp:element)
                                  (string= (stp:local-name child) local-name)))
                           node)
      nil))

(defun xlsx-xml-entry-dom (archive entry-name)
  (let ((entry (gethash entry-name (zip:zipfile-entries archive))))
    (unless entry
      (error "Missing XLSX archive entry: ~a" entry-name))
    (cxml:parse-stream
     (flexi-streams:make-in-memory-input-stream (zip:zipfile-entry-contents entry))
     (stp:make-builder))))

(defun worksheet-entry-for-name (archive sheet-name)
  (let* ((workbook-dom (xlsx-xml-entry-dom archive "xl/workbook.xml"))
         (sheets-node (xlsx-xml-child (stp:document-element workbook-dom) "sheets"))
         (sheet-node (find-if (lambda (node)
                                (string= sheet-name (stp:attribute-value node "name")))
                              (xlsx-xml-children sheets-node "sheet"))))
    (unless sheet-node
      (error "Worksheet not found in workbook: ~a" sheet-name))
    (let* ((relationship-id (stp:attribute-value sheet-node "r:id"))
           (relationships-dom (xlsx-xml-entry-dom archive "xl/_rels/workbook.xml.rels"))
           (relationship-node
             (find-if (lambda (node)
                        (string= relationship-id (stp:attribute-value node "Id")))
                      (xlsx-xml-children
                       (stp:document-element relationships-dom)
                       "Relationship")))
           (target (and relationship-node
                        (stp:attribute-value relationship-node "Target"))))
      (unless target
        (error "Worksheet relationship not found for: ~a" sheet-name))
      (cond ((uiop:string-prefix-p "/xl/" target) (subseq target 1))
            ((uiop:string-prefix-p "xl/" target) target)
            ((uiop:string-prefix-p "/" target) (subseq target 1))
            (t (concatenate 'string "xl/" target))))))


(defun worksheet-channel-id-column (worksheet)
  (let* ((max-column
           (loop for coordinate being the hash-keys of (cl-excel:sheet-cells worksheet)
                 when (= (car coordinate) 1)
                   maximize (cdr coordinate) into column
                 finally (return (or column 0))))
         (channel-id-columns
           (loop for column from 1 to max-column
                 for header = (string-downcase
                               (string-trim '(#\Space #\Tab #\Return #\Newline)
                                            (clean-missing-value
                                             (cl-excel:cell worksheet (cons 1 column)))))
                 when (string= header "channel-id") collect column)))
    (when (> (length channel-id-columns) 1)
      (error "Multiple channel-id columns in worksheet ~a"
             (cl-excel:sheet-name worksheet)))
    (first channel-id-columns)))

(defun workbook-channel-id-columns (output-path)
  (let* ((workbook (cl-excel:read-xlsx output-path))
         (source-open-p t))
    (unwind-protect
         (let ((sheet-columns
                 (loop for sheet-name in (cl-excel:sheet-names workbook)
                       for worksheet = (cl-excel:sheet workbook sheet-name)
                       for column = (worksheet-channel-id-column worksheet)
                       when column collect (cons sheet-name column))))
           (cl-excel:close-xlsx workbook)
           (setf source-open-p nil)
           sheet-columns)
      (when source-open-p
        (cl-excel:close-xlsx workbook)))))
 
(defun protect-xlsx-channel-id-columns (output-path sheet-columns)
  "Protect the ID column on every worksheet listed in SHEET-COLUMNS."
  (when sheet-columns
    (let* ((target-path (pathname output-path))
           (temporary-path nil)
           (source-zip (zip:open-zipfile target-path))
           (source-open-p t)
           (styles-found nil)
           (protected-count 0))
      (unwind-protect
           (progn
             (setf temporary-path
                   (uiop:tmpize-pathname
                    (make-pathname :name (format nil "~a-channel-id"
                                                 (pathname-name target-path))
                                   :defaults target-path)))
             (let ((worksheet-entries
                   (mapcar (lambda (sheet-column)
                             (cons (worksheet-entry-for-name source-zip (car sheet-column))
                                   (cdr sheet-column)))
                           sheet-columns)))
             (zip:with-output-to-zipfile (target-zip temporary-path :if-exists :supersede)
               (maphash
                (lambda (entry-name entry)
                  (let* ((contents (zip:zipfile-entry-contents entry))
                         (channel-id-column
                           (cdr (assoc entry-name worksheet-entries :test #'string=))))
                    (cond
                      (channel-id-column
                       (incf protected-count)
                       (setf contents
                             (flexi-streams:string-to-octets
                              (protect-xlsx-worksheet-xml
                               (flexi-streams:octets-to-string contents :external-format :utf-8)
                               channel-id-column)
                              :external-format :utf-8)))
                      ((string= entry-name "xl/styles.xml")
                       (setf styles-found t
                             contents
                             (flexi-streams:string-to-octets
                              (add-unlocked-xlsx-cell-style
                               (flexi-streams:octets-to-string contents :external-format :utf-8))
                              :external-format :utf-8))))
                    (zip:write-zipentry target-zip entry-name
                                        (flexi-streams:make-in-memory-input-stream contents)
                                        :file-write-date (get-universal-time))))
                (zip:zipfile-entries source-zip)))
             (unless (= protected-count (length sheet-columns))
               (error "Could not protect all XLSX channel-id columns in ~a" output-path))
             (unless styles-found
               (error "Could not add XLSX unlocked cell style in ~a" output-path))
             (zip:close-zipfile source-zip)
             (setf source-open-p nil)
             (uiop:rename-file-overwriting-target temporary-path target-path)))
        (when source-open-p
          (zip:close-zipfile source-zip))
        (when (and temporary-path (probe-file temporary-path))
          (delete-file temporary-path)))))
  output-path)




(defun replace-named-worksheet (table-data output-path sheet-name)
  (let* ((workbook (cl-excel:read-xlsx output-path))
         (worksheet (cl-excel:sheet workbook sheet-name))
         (source-open-p t))
    (unwind-protect
         (progn
           (clrhash (cl-excel:sheet-cells worksheet))
           (loop for row in table-data
                 for row-index from 1
                 do (loop for value in row
                          for column-index from 1
                          do (setf (cl-excel:cell worksheet (cons row-index column-index))
                                   value)))
           (cl-excel:close-xlsx workbook)
           (setf source-open-p nil)
           (cl-excel:write-xlsx workbook output-path))
      (when source-open-p
        (cl-excel:close-xlsx workbook)))))

(defun write-named-worksheet (table-data output-path sheet-name)
  (cond
    ((not (probe-file output-path))
     (cl-excel:write-xlsx table-data output-path :sheet sheet-name))
    ((member sheet-name (cl-excel:list-sheets output-path) :test #'string=)
     (replace-named-worksheet table-data output-path sheet-name))
    (t
     (cl-excel:write-xlsx table-data output-path :sheet sheet-name :overwrite-p nil)))
  output-path)

(defun write-xlsx-items (items output-path &key sheet-name)
  "Write playlist items to XLSX with a protected channel-id column."
  (m3u-data:ensure-channel-ids items)
  (let* ((headers (gather-all-headers items))
         (channel-id-column (position "channel-id" headers :test #'string=))
         (table-data nil)
         (effective-sheet-name (or sheet-name "Channel List")))
    (unless channel-id-column
      (error "Missing reserved channel-id column"))

    (push headers table-data)
    (dolist (item items)
      (let ((fixed-columns (list (m3u-data:item-duration item)
                                 (m3u-data:item-title item)
                                 (m3u-data:item-uri item)
                                 (gethash "channel-id" (m3u-data:item-attributes item))))
            (dynamic-columns nil))
        (dolist (header (nthcdr 4 headers))
          (push (gethash header (m3u-data:item-attributes item) "") dynamic-columns))
        (push (append fixed-columns (nreverse dynamic-columns)) table-data)))

    (if sheet-name
        (write-named-worksheet (nreverse table-data) output-path sheet-name)
        (cl-excel:write-xlsx (nreverse table-data) output-path :sheet effective-sheet-name))
    (protect-xlsx-channel-id-columns output-path
                                     (workbook-channel-id-columns output-path))
    (format t "[SUCCESS] Saved ~a items to ~a.~%" (length items) output-path)))


(defun list-sheet-names (path)
  "Return a list of sheet names in the XLSX file."
  (cl-excel:list-sheets path))


