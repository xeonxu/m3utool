(defpackage :m3utool/tests/main
  (:use :cl :rove))

(in-package :m3utool/tests/main)

(defun read-xlsx-test-entry (path entry-name)
  (let ((archive (zip:open-zipfile path)))
    (unwind-protect
         (let ((entry (gethash entry-name (zip:zipfile-entries archive))))
           (unless entry (error "Missing XLSX test entry: ~a" entry-name))
           (flexi-streams:octets-to-string
            (zip:zipfile-entry-contents entry)
            :external-format :utf-8))
      (zip:close-zipfile archive))))

(defun write-raw-test-xlsx (path rows)
  (when (probe-file path)
    (delete-file path))
  (cl-excel:write-xlsx rows path :sheet "Channels"))

;;; Tests for m3u-data:transform-uri
(deftest test-transform-uri-no-transformation
  (testing "transform-uri without any transformations should return original URI"
    (ok (string= "http://example.com/stream.m3u"
                 (m3u-data:transform-uri "http://example.com/stream.m3u")))))

(deftest test-transform-uri-strip-proxy-udp
  (testing "transform-uri with strip-proxy should extract IP:Port from udp URL"
    (ok (string= "udp://233.18.1.1:5000"
                 (m3u-data:transform-uri "http://proxy.example.com:8080/udp/233.18.1.1:5000"
                                         :strip-proxy t)))))

(deftest test-transform-uri-strip-proxy-rtp
  (testing "transform-uri with strip-proxy should extract IP:Port from rtp URL"
    (ok (string= "rtp://192.168.1.100:8000"
                 (m3u-data:transform-uri "http://proxy.example.com:8080/rtp/192.168.1.100:8000"
                                         :strip-proxy t)))))

(deftest test-transform-uri-server-url-only
  (testing "transform-uri with server-url should prepend server URL"
    (ok (string= "http://newserver.com/udp/233.18.1.1:5000"
                 (m3u-data:transform-uri "233.18.1.1:5000"
                                         :server-url "http://newserver.com/udp/")))))

(deftest test-transform-uri-strip-and-server
  (testing "transform-uri with both strip-proxy and server-url"
    (ok (string= "http://newserver.com/udp/233.18.1.1:5000"
                 (m3u-data:transform-uri "http://oldproxy.com:8080/udp/233.18.1.1:5000"
                                         :strip-proxy t
                                         :server-url "http://newserver.com/udp/")))))

(deftest test-transform-uri-no-match-strip
  (testing "transform-uri with strip-proxy on non-matching URL should return original"
    (ok (string= "http://example.com/stream.m3u"
                 (m3u-data:transform-uri "http://example.com/stream.m3u"
                                         :strip-proxy t)))))

(deftest test-transform-uri-empty-server-url
  (testing "transform-uri with empty server-url should not modify URI"
    (ok (string= "233.18.1.1:5000"
                 (m3u-data:transform-uri "233.18.1.1:5000"
                                         :server-url "")))))

;; --- Append this to your existing tests/main.lisp ---

;; Note: You might need to add m3u-check to your defpackage :use list at the top of the file.
;; Example: (:use :cl :rove :m3u-data :m3u-check)

(deftest test-m3u-check
  (testing "Validating HTTP URL liveliness with stream check"
    ;; httpbin.org provides reliable HTTP testing endpoints.
    ;; Since the raw-socket check ignores HTTP status codes and judges
    ;; liveness by body data, 200=alive(T), 404 with Content-Length:0=dead(NIL).
    (let ((alive-url "http://httpbin.org/status/200")
          (dead-url "http://127.0.0.1:19999/stream")
          (timeout 5))
      (ok (eq t (m3u-check:check-uri-alive-p alive-url timeout
                  :stream-check-p t))
          "Should return T for 200 OK (has body data)")
      ;; Connection refused -> no data can be read -> DEAD
      (ok (eq nil (m3u-check:check-uri-alive-p dead-url timeout
                   :stream-check-p t))
          "Should return NIL for connection refused (no data)")))

  (testing "Validating non-HTTP URL bypassing"
    (let ((rtp-url "rtp://239.1.1.1:5000")
          (timeout 3))
      ;; Non-HTTP streams should be bypassed and assumed alive by default
      (ok (eq t (m3u-check:check-uri-alive-p rtp-url timeout)) "Should return T for non-HTTP protocols")))

  (testing "Concurrent filtering logic"
    (let* ((item1 (make-instance 'm3u-data::playlist-item :uri "http://httpbin.org/status/200"))
           (item2 (make-instance 'm3u-data::playlist-item :uri "http://127.0.0.1:19999/stream"))
           (item3 (make-instance 'm3u-data::playlist-item :uri "rtp://239.1.1.2:5000"))
           (items (list item1 item2 item3))
           ;; Spin up a 2-worker pool to test concurrency
           (alive-items (m3u-check:filter-alive-items items :threads 2 :timeout 5)))

      (ok (= (length alive-items) 2) "Should filter out exactly one dead link")
      (ok (string= (m3u-data::item-uri (first alive-items)) "http://httpbin.org/status/200") "First alive should be the 200 URL")
      (ok (string= (m3u-data::item-uri (second alive-items)) "rtp://239.1.1.2:5000") "Second alive should be the bypassed RTP URL"))))

;; ==========================================
;; Test Suite for m3u-data:merge-items
;; ==========================================
(deftest test-merge-items
  (testing "Incremental merging: appending new channels, alternative URIs, and ignoring duplicates"
    (let* (;; Construct existing database (contains only CCTV-1)
           (old-items (list (make-instance 'm3u-data::playlist-item
                                           :title "CCTV-1"
                                           :uri "http://old.com/1.ts"
                                           :attributes (make-hash-table :test 'equal))))
           ;; Construct newly scanned data
           (new-items (list
                       ;; 1. Completely identical record (same title and URI), should be ignored
                       (make-instance 'm3u-data::playlist-item
                                      :title "CCTV-1"
                                      :uri "http://old.com/1.ts"
                                      :attributes (make-hash-table :test 'equal))
                       ;; 2. Same channel name, but new source. Should be appended as uri-2
                       (make-instance 'm3u-data::playlist-item
                                      :title "CCTV-1"
                                      :uri "http://new.com/1.ts"
                                      :attributes (make-hash-table :test 'equal))
                       ;; 3. Completely new channel, should be appended to the end of the list
                       (make-instance 'm3u-data::playlist-item
                                      :title "CCTV-2"
                                      :uri "http://new.com/2.ts"
                                      :attributes (make-hash-table :test 'equal))))
           ;; Execute merge
           (merged (m3u-data:merge-items old-items new-items)))

      ;; Assertion 1: Total items should be 2 (CCTV-1 and CCTV-2)
      (ok (= (length merged) 2) "Merge should result in exactly 2 distinct channels")

      (let ((cctv1 (first merged))
            (cctv2 (second merged)))

        ;; Assertion 2: The primary URI of CCTV-1 must remain unchanged
        (ok (string= (m3u-data:item-uri cctv1) "http://old.com/1.ts") "Primary URI of existing channel should not be altered")

        ;; Assertion 3: CCTV-1 should contain uri-2, matching the new scanned source
        (ok (string= (gethash "uri-2" (m3u-data:item-attributes cctv1)) "http://new.com/1.ts") "New URI should be appended as uri-2")

        ;; Assertion 4: The completely identical source should be ignored, so uri-3 should be empty
        (ok (null (gethash "uri-3" (m3u-data:item-attributes cctv1))) "Identical sources should be ignored, uri-3 must be empty")

        ;; Assertion 5: The new channel CCTV-2 must be appended correctly
        (ok (string= (m3u-data:item-title cctv2) "CCTV-2") "New channel should be appended at the end")
        (ok (string= (m3u-data:item-uri cctv2) "http://new.com/2.ts") "New channel URI should be correct")))))

;;; Tests for pure I/O in m3u-xlsx (Decoupled from transform-uri)
(deftest test-write-and-read-xlsx-items
  (let* ((test-file (format nil "~a/test-pure-io.xlsx" (uiop:temporary-directory)))
         (item1 (make-instance 'm3u-data::playlist-item
                               :duration 120
                               :title "Test Channel 1"
                               :uri "http://example.com/stream1"))
         (item2 (make-instance 'm3u-data::playlist-item
                               :duration 180
                               :title "Test Channel 2"
                               :uri "http://example.com/stream2"))
         (items (list item1 item2)))
    (unwind-protect
         (progn
           (setf (gethash "tvg-id" (m3u-data:item-attributes item1)) "channel1"
                 (gethash "uri-2" (m3u-data:item-attributes item1)) "http://backup.com/stream1"
                 (gethash "group-title" (m3u-data:item-attributes item2)) "Sports")
           (m3u-xlsx:write-xlsx-items items test-file)
           (let* ((id1 (gethash "channel-id" (m3u-data:item-attributes item1)))
                  (id2 (gethash "channel-id" (m3u-data:item-attributes item2)))
                  (header-row (first (cl-excel:read-file test-file)))
                  (worksheet-xml (read-xlsx-test-entry test-file "xl/worksheets/sheet1.xml"))
                  (styles-xml (read-xlsx-test-entry test-file "xl/styles.xml")))
             (ok (m3u-data:channel-id-valid-p id1) "The writer should assign a valid ID")
             (ok (m3u-data:channel-id-valid-p id2) "Every written row should have a valid ID")
             (ok (not (string= id1 id2)) "Written IDs should be unique")
             (ok (equal (subseq header-row 0 4)
                        '("Duration" "Title" "URI" "channel-id"))
                 "The reserved ID column should follow URI")
             (ok (search "<sheetProtection" worksheet-xml)
                 "The generated worksheet should be protected")
             (ok (search "selectLockedCells=\"0\"" worksheet-xml)
                 "The worksheet should allow selecting locked cells")
             (ok (search "selectUnlockedCells=\"0\"" worksheet-xml)
                 "The worksheet should allow selecting unlocked cells")
             (ok (search "<c s=\"1\" r=\"A1\"" worksheet-xml)
                 "Non-ID header cells should use the unlocked style")
             (ok (search "<c s=\"1\" r=\"B2\"" worksheet-xml)
                 "Non-ID data cells should use the unlocked style")
             (ok (search "<c r=\"D2\"" worksheet-xml)
                 "ID cells should keep the default locked style")
             (ok (search "<protection locked=\"0\"" styles-xml)
                 "The unlocked cell style should disable cell locking")
             (let ((loaded-items (m3u-xlsx:read-xlsx-items test-file)))
               (ok (= 2 (length loaded-items)) "The writer output should remain readable")
               (ok (string= id1
                            (gethash "channel-id"
                                     (m3u-data:item-attributes (first loaded-items))))
                   "A round trip should preserve the first ID")
               (ok (string= id2
                            (gethash "channel-id"
                                     (m3u-data:item-attributes (second loaded-items))))
                   "A round trip should preserve the second ID")
               (ok (string= "channel1"
                            (gethash "tvg-id"
                                     (m3u-data:item-attributes (first loaded-items))))
                   "Other dynamic attributes should remain unchanged")
               (ok (string= "http://backup.com/stream1"
                            (gethash "uri-2"
                                     (m3u-data:item-attributes (first loaded-items))))
                   "Alternate URI columns should remain unchanged")
               (ok (string= "Sports"
                            (gethash "group-title"
                                     (m3u-data:item-attributes (second loaded-items))))
                   "Other dynamic attributes should remain unchanged"))))
      (when (probe-file test-file)
        (delete-file test-file)))))

(deftest test-xlsx-writer-does-not-overwrite-existing-temp-path
  (let ((test-file nil)
        (collision-file nil)
        (collision-file-created-p nil)
        (sentinel "preserve this file")
        (item (make-instance 'm3u-data::playlist-item
                             :title "Temp path collision"
                             :uri "rtp://239.1.1.1:5000")))
    (unwind-protect
         (progn
           (setf test-file
                 (uiop:tmpize-pathname
                  (merge-pathnames "test-xlsx-temp-collision.xlsx"
                                   (uiop:temporary-directory))))
           (setf collision-file
                 (make-pathname :name (format nil "~a-channel-id"
                                              (pathname-name test-file))
                                :defaults test-file))
           (with-open-file (stream collision-file
                                   :direction :output
                                   :if-exists :error
                                   :if-does-not-exist :create
                                   :external-format :utf-8)
             (setf collision-file-created-p t)
             (write-line sentinel stream))
           (m3u-xlsx:write-xlsx-items (list item) test-file)
           (ok (and (probe-file collision-file)
                    (with-open-file (stream collision-file
                                            :direction :input
                                            :external-format :utf-8)
                      (string= sentinel (read-line stream))))
               "Protection should not overwrite the previous fixed temporary path")
           (ok (= 1 (length (m3u-xlsx:read-xlsx-items test-file)))
               "The output workbook should remain readable"))
      (when (and test-file (probe-file test-file))
        (delete-file test-file))
      (when (and collision-file-created-p
                 collision-file
                 (probe-file collision-file))
        (delete-file collision-file)))))

(deftest test-xlsx-rejects-invalid-channel-ids
  (let ((test-file (format nil "~a/test-invalid-channel-id.xlsx" (uiop:temporary-directory)))
        (id "11111111-1111-4111-8111-111111111111"))
    (unwind-protect
         (flet ((read-error-message (path)
                  (handler-case
                      (progn (m3u-xlsx:read-xlsx-items path :sheet-name "Channels") nil)
                    (error (condition) (format nil "~a" condition)))))
           (write-raw-test-xlsx
            test-file
            (list '("Duration" "Title" "URI" "channel-id")
                  (list "0" "Valid" "rtp://239.1.1.1:5000" id)))
           (let ((items (m3u-xlsx:read-xlsx-items test-file :sheet-name "Channels")))
             (ok (= 1 (length items)) "A valid channel ID should be accepted")
             (ok (string= id (gethash "channel-id"
                                      (m3u-data:item-attributes (first items))))
                 "The valid ID should map to the internal field"))

           (write-raw-test-xlsx
            test-file
            '( ("Duration" "Title" "URI" "channel-id")
               ("0" "Missing" "rtp://239.1.1.1:5000" "")))
           (let ((message (read-error-message test-file)))
             (ok (and message (search "Channels" message) (search "row 2" message))
                 "A missing ID should report the worksheet and row"))

           (write-raw-test-xlsx
            test-file
            '( ("Duration" "Title" "URI" "channel-id")
               ("0" "Invalid" "rtp://239.1.1.1:5000" "not-a-uuid")))
           (let ((message (read-error-message test-file)))
             (ok (and message (search "Channels" message) (search "row 2" message))
                 "A malformed ID should report the worksheet and row"))

           (write-raw-test-xlsx
            test-file
            (list '("Duration" "Title" "URI" "channel-id")
                  (list "0" "First" "rtp://239.1.1.1:5000" id)
                  (list "0" "Duplicate" "rtp://239.1.1.2:5000" id)))
           (let ((message (read-error-message test-file)))
             (ok (and message (search "Channels" message) (search "row 3" message))
                 "A duplicate ID should report the worksheet and duplicate row")))
      (when (probe-file test-file)
        (delete-file test-file)))))

(deftest test-xlsx-writer-rejects-invalid-existing-id
  (let* ((test-file (format nil "~a/test-invalid-existing-id.xlsx" (uiop:temporary-directory)))
         (attributes (make-hash-table :test 'equal))
         (item (make-instance 'm3u-data::playlist-item
                              :title "Existing"
                              :uri "rtp://239.1.1.1:5000"
                              :attributes attributes))
         (invalid-id "not-a-uuid")
         (write-failed nil))
    (setf (gethash "channel-id" attributes) invalid-id)
    (unwind-protect
         (progn
           (handler-case (m3u-xlsx:write-xlsx-items (list item) test-file)
             (error () (setf write-failed t)))
           (ok write-failed "Writing must reject a malformed existing ID")
           (ok (string= invalid-id (gethash "channel-id" attributes))
               "Writing must not silently replace an existing ID"))
      (when (probe-file test-file)
        (delete-file test-file)))))

(deftest test-legacy-xlsx-channel-id-migration
  (let ((legacy-file (format nil "~a/test-legacy-channel-id.xlsx" (uiop:temporary-directory)))
        (upgraded-file (format nil "~a/test-upgraded-channel-id.xlsx" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (write-raw-test-xlsx
            legacy-file
            '(("Duration" "Title" "URI" "tvg-id")
              ("0" "Legacy Channel" "rtp://239.1.1.1:5000" "legacy-provider")))
           (let* ((items (m3u-xlsx:read-xlsx-items legacy-file :sheet-name "Channels"))
                  (attributes (m3u-data:item-attributes (first items))))
             (ok (= 1 (length items)) "A legacy workbook without the reserved column should load")
             (ok (null (gethash "channel-id" attributes))
                 "Reading a legacy workbook should not eagerly assign an ID")
             (ok (string= "legacy-provider" (gethash "tvg-id" attributes))
                 "Legacy dynamic columns should remain unchanged")
             (m3u-xlsx:write-xlsx-items items upgraded-file)
             (let* ((upgraded-id (gethash "channel-id" attributes))
                    (headers (first (cl-excel:read-file upgraded-file)))
                    (round-tripped (m3u-xlsx:read-xlsx-items upgraded-file)))
               (ok (m3u-data:channel-id-valid-p upgraded-id)
                   "First write-back should assign a valid ID")
               (ok (equal (subseq headers 0 4)
                          '("Duration" "Title" "URI" "channel-id"))
                   "Migration should insert the ID column after URI")
               (ok (string= upgraded-id
                            (gethash "channel-id"
                                     (m3u-data:item-attributes (first round-tripped))))
                   "The migrated ID should persist across a subsequent read"))))
      (dolist (path (list legacy-file upgraded-file))
        (when (probe-file path)
          (delete-file path))))))

(deftest test-cli-update-preserves-and-assigns-channel-ids
  (let* ((input-file (format nil "~a/test-update-channel-id.m3u" (uiop:temporary-directory)))
         (database-file (format nil "~a/test-update-channel-id.xlsx" (uiop:temporary-directory)))
         (attributes (make-hash-table :test 'equal))
         (existing (make-instance 'm3u-data::playlist-item
                                  :title "CCTV-1"
                                  :uri "rtp://239.1.1.1:5000"
                                  :attributes attributes)))
    (setf (gethash "fingerprint" attributes) "stable-stream")
    (unwind-protect
         (progn
           (m3u-xlsx:write-xlsx-items (list existing) database-file)
           (let ((original-id (gethash "channel-id" attributes)))
             (with-open-file (stream input-file :direction :output :if-exists :supersede
                                     :external-format :utf-8)
               (format stream "#EXTM3U~%#EXTINF:-1 fingerprint=\"stable-stream\",Renamed CCTV-1~%rtp://239.1.1.2:5000~%#EXTINF:-1,New Channel~%rtp://239.1.1.3:5000~%"))
             (m3u-cli:main (list "update" "-i" input-file "-d" database-file))
             (let* ((merged (m3u-xlsx:read-xlsx-items database-file))
                    (matched (first merged))
                    (added (second merged))
                    (added-id (gethash "channel-id"
                                       (m3u-data:item-attributes added))))
               (ok (= 2 (length merged)) "Update should retain the match and append a new record")
               (ok (string= original-id
                            (gethash "channel-id" (m3u-data:item-attributes matched)))
                   "Update should preserve the matched database ID")
               (ok (string= "rtp://239.1.1.2:5000"
                            (gethash "uri-2" (m3u-data:item-attributes matched)))
                   "A fingerprint match should still add the new URI as an alternative")
               (ok (m3u-data:channel-id-valid-p added-id)
                   "Update should assign an ID to the appended record")
               (ok (not (string= original-id added-id))
                   "Update should not reuse the existing record ID"))))
      (dolist (path (list input-file database-file))
        (when (probe-file path)
          (delete-file path))))))

(deftest test-cli-scan-database-migrates-legacy-channel-ids
  (let ((output-file (format nil "~a/test-scan-channel-id.m3u" (uiop:temporary-directory)))
        (database-file (format nil "~a/test-scan-legacy-channel-id.xlsx" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (write-raw-test-xlsx
            database-file
            '(("Duration" "Title" "URI" "tvg-id")
              ("0" "Legacy Channel" "rtp://239.1.1.1:5000" "legacy-provider")))
           (m3u-cli:main
            (list "scan" "--start-ip" "239.1.1.2" "--port" "5000"
                  "--output" output-file "--database" database-file
                  "--no-stream-check" "--workers" "1"))
           (let* ((items (m3u-xlsx:read-xlsx-items database-file))
                  (existing-id (gethash "channel-id"
                                        (m3u-data:item-attributes (first items))))
                  (scanned-id (gethash "channel-id"
                                       (m3u-data:item-attributes (second items)))))
             (ok (probe-file output-file) "The scan command should write its requested output")
             (ok (= 2 (length items)) "Database scan should append its new channel")
             (ok (m3u-data:channel-id-valid-p existing-id)
                 "First scan write-back should migrate the legacy row")
             (ok (m3u-data:channel-id-valid-p scanned-id)
                 "The scanned row should receive an ID")
             (ok (not (string= existing-id scanned-id))
                 "Migrated and scanned rows should have distinct IDs")))
      (dolist (path (list output-file database-file))
        (when (probe-file path)
          (delete-file path))))))
(deftest test-cli-update-preserves-unselected-sheet
  (let* ((input-file (format nil "~a/test-update-multi-sheet.m3u" (uiop:temporary-directory)))
         (database-file (format nil "~a/test-update-multi-sheet.xlsx" (uiop:temporary-directory)))
         (beijing-item (make-instance 'm3u-data::playlist-item
                                      :title "Beijing Existing"
                                      :uri "rtp://239.1.1.1:5000"))
         (shanghai-item (make-instance 'm3u-data::playlist-item
                                       :title "Shanghai Existing"
                                       :uri "rtp://239.1.2.1:5000")))
    (unwind-protect
         (progn
           (m3u-xlsx:write-xlsx-items (list beijing-item) database-file :sheet-name "Beijing")
           (m3u-xlsx:write-xlsx-items (list shanghai-item) database-file :sheet-name "Shanghai")
           (with-open-file (stream input-file :direction :output :if-exists :supersede
                                   :external-format :utf-8)
             (format stream "#EXTM3U~%#EXTINF:-1,New Shanghai Channel~%rtp://239.1.2.2:5000~%"))
           (m3u-cli:main (list "update" "-i" input-file "-d" database-file "-s" "Shanghai"))
           (let* ((sheet-names (m3u-xlsx:list-sheet-names database-file))
                  (beijing-items (m3u-xlsx:read-xlsx-items database-file :sheet-name "Beijing"))
                  (shanghai-items (m3u-xlsx:read-xlsx-items database-file :sheet-name "Shanghai"))
                  (beijing-xml (read-xlsx-test-entry database-file "xl/worksheets/sheet1.xml"))
                  (shanghai-xml (read-xlsx-test-entry database-file "xl/worksheets/sheet2.xml"))
                  (beijing-id-cell
                    (cl-ppcre:register-groups-bind (cell-tag)
                        ("(<c\\b[^>]*\\br=\"D2\"[^>]*>)" beijing-xml)
                      cell-tag))
                  (shanghai-id-cell
                    (cl-ppcre:register-groups-bind (cell-tag)
                        ("(<c\\b[^>]*\\br=\"D2\"[^>]*>)" shanghai-xml)
                      cell-tag))
                  (beijing-data-cell
                    (cl-ppcre:register-groups-bind (cell-tag)
                        ("(<c\\b[^>]*\\br=\"A2\"[^>]*>)" beijing-xml)
                      cell-tag))
                  (shanghai-data-cell
                    (cl-ppcre:register-groups-bind (cell-tag)
                        ("(<c\\b[^>]*\\br=\"A2\"[^>]*>)" shanghai-xml)
                      cell-tag))
                  (shanghai-titles (mapcar #'m3u-data:item-title shanghai-items)))
             (ok (member "Beijing" sheet-names :test #'string=)
                 "The unselected Beijing sheet should remain in the workbook")
             (ok (member "Shanghai" sheet-names :test #'string=)
                 "The selected Shanghai sheet should remain in the workbook")
             (ok (= 1 (length beijing-items))
                 "Update should not alter the unselected sheet's records")
             (ok (string= "Beijing Existing" (m3u-data:item-title (first beijing-items)))
                 "The unselected sheet's record should remain unchanged")
             (ok (= 2 (length shanghai-items))
                 "Update should append the new channel to the selected sheet")
             (ok (member "Shanghai Existing" shanghai-titles :test #'string=)
                 "Update should retain existing records in the selected sheet")
             (ok (member "New Shanghai Channel" shanghai-titles :test #'string=)
                 "Update should write incoming records to the selected sheet")
             (ok (search "sheetProtection" beijing-xml)
                 "The unselected database sheet should remain protected")
             (ok (search "sheetProtection" shanghai-xml)
                 "The selected non-first database sheet should be protected")
             (ok (and (search "selectLockedCells=\"0\"" beijing-xml)
                      (search "selectUnlockedCells=\"0\"" beijing-xml))
                 "The unselected sheet should allow selecting locked and unlocked cells")
             (ok (and (search "selectLockedCells=\"0\"" shanghai-xml)
                      (search "selectUnlockedCells=\"0\"" shanghai-xml))
                 "The selected sheet should allow selecting locked and unlocked cells")
             (ok (and beijing-id-cell
                      (not (cl-ppcre:scan "\\ss=\"1\"" beijing-id-cell)))
                 "The unselected sheet's channel ID cell should remain locked")
             (ok (and shanghai-id-cell
                      (not (cl-ppcre:scan "\\ss=\"1\"" shanghai-id-cell)))
                 "The selected sheet's channel ID cell should remain locked")
             (ok (and beijing-data-cell (cl-ppcre:scan "\\ss=\"1\"" beijing-data-cell))
                 "Other data cells on the unselected sheet should be editable")
             (ok (and shanghai-data-cell (cl-ppcre:scan "\\ss=\"1\"" shanghai-data-cell))
                 "Other data cells on the selected sheet should be editable")))
      (dolist (path (list input-file database-file))
        (when (probe-file path)
          (delete-file path))))))



(deftest test-write-xlsx-items-preserves-other-sheets-and-replaces-target
  (let* ((test-file (format nil "~a/test-write-multi-sheet.xlsx" (uiop:temporary-directory)))
         (beijing-old (list (make-instance 'm3u-data::playlist-item
                                           :title "Beijing Old One"
                                           :uri "rtp://239.1.1.1:5000")
                            (make-instance 'm3u-data::playlist-item
                                           :title "Beijing Old Two"
                                           :uri "rtp://239.1.1.2:5000")))
         (shanghai (list (make-instance 'm3u-data::playlist-item
                                        :title "Shanghai Existing"
                                        :uri "rtp://239.1.2.1:5000")))
         (beijing-replacement (list (make-instance 'm3u-data::playlist-item
                                                   :title "Beijing Replacement"
                                                   :uri "rtp://239.1.1.3:5000"))))
    (unwind-protect
         (progn
           (m3u-xlsx:write-xlsx-items beijing-old test-file :sheet-name "Beijing")
           (m3u-xlsx:write-xlsx-items shanghai test-file :sheet-name "Shanghai")
           (m3u-xlsx:write-xlsx-items beijing-replacement test-file :sheet-name "Beijing")
           (let* ((sheet-names (m3u-xlsx:list-sheet-names test-file))
                  (beijing (m3u-xlsx:read-xlsx-items test-file :sheet-name "Beijing"))
                  (shanghai-items (m3u-xlsx:read-xlsx-items test-file :sheet-name "Shanghai")))
             (ok (member "Beijing" sheet-names :test #'string=)
                 "The selected sheet should remain in the workbook")
             (ok (member "Shanghai" sheet-names :test #'string=)
                 "The other sheet should remain in the workbook")
             (ok (= 1 (length beijing))
                 "Writing a shorter target dataset should remove stale target rows")
             (ok (string= "Beijing Replacement" (m3u-data:item-title (first beijing)))
                 "The target sheet should contain the replacement data")
             (ok (= 1 (length shanghai-items))
                 "The non-target sheet should retain its rows")
             (ok (string= "Shanghai Existing"
                          (m3u-data:item-title (first shanghai-items)))
                 "The non-target sheet's data should remain unchanged")))
      (when (probe-file test-file)
        (delete-file test-file)))))
;;; ==========================================
;;; Tests for P0: Multi-Sheet XLSX Support
;;; ==========================================

(deftest test-multi-sheet-write-and-read
  (testing "write-xlsx-items with named sheet and read-xlsx-items from that sheet"
    (let* ((test-file (format nil "~a/test-multi-sheet.xlsx" (uiop:temporary-directory)))
           (sheet-name "TestSheet")
           (item1 (make-instance 'm3u-data::playlist-item
                                 :duration 60
                                 :title "Sheet Test Channel"
                                 :uri "http://example.com/sheet-test"))
           (items (list item1)))

      (setf (gethash "tvg-id" (m3u-data::item-attributes item1)) "sheet-chan-1")
      (setf (gethash "group-title" (m3u-data::item-attributes item1)) "Testing")

      (m3u-xlsx:write-xlsx-items items test-file :sheet-name sheet-name)

      (let ((loaded (m3u-xlsx:read-xlsx-items test-file :sheet-name sheet-name)))
        (ok (= 1 (length loaded)) "Should load exactly 1 item from named sheet")
        (let ((li (first loaded)))
          (ok (string= "Sheet Test Channel" (m3u-data::item-title li))
              "Title should be preserved")
          (ok (string= "http://example.com/sheet-test" (m3u-data::item-uri li))
              "URI should be preserved")
          (ok (string= "sheet-chan-1" (gethash "tvg-id" (m3u-data::item-attributes li)))
              "tvg-id attribute should be preserved")
          (ok (string= "Testing" (gethash "group-title" (m3u-data::item-attributes li)))
              "group-title attribute should be preserved")))

      (when (probe-file test-file)
        (delete-file test-file))))

(deftest test-multi-sheet-backward-compatibility
  (testing "read-xlsx-items and write-xlsx-items without sheet-name should use defaults"
    (let* ((test-file (format nil "~a/test-default-sheet.xlsx" (uiop:temporary-directory)))
           (item1 (make-instance 'm3u-data::playlist-item
                                 :duration 0
                                 :title "Default Sheet Item"
                                 :uri "http://default.com/stream"))
           (items (list item1)))

      (m3u-xlsx:write-xlsx-items items test-file)

      (let ((loaded (m3u-xlsx:read-xlsx-items test-file)))
        (ok (= 1 (length loaded)) "Should load exactly 1 item from default sheet")
        (ok (string= "Default Sheet Item" (m3u-data::item-title (first loaded)))
            "Default sheet read should work")))

      (when (probe-file test-file)
        (delete-file test-file))))

(deftest test-list-sheet-names
  (testing "list-sheet-names should return all sheet names in the XLSX"
    (let* ((test-file (format nil "~a/test-list-sheets.xlsx" (uiop:temporary-directory)))
           (items (list (make-instance 'm3u-data::playlist-item
                                       :title "Sheet1Item"
                                       :uri "http://s1.com"))))

      (m3u-xlsx:write-xlsx-items items test-file :sheet-name "Beijing")
      (m3u-xlsx:write-xlsx-items items test-file :sheet-name "Shanghai")

      (let ((sheet-names (m3u-xlsx:list-sheet-names test-file)))
        (ok (>= (length sheet-names) 1) "Should have at least 1 sheet")
        (ok (member "Beijing" sheet-names :test #'string=)
            "Should contain Beijing sheet")
        (ok (member "Shanghai" sheet-names :test #'string=)
            "Should contain Shanghai sheet")))

      (when (probe-file test-file)
        (delete-file test-file))))


;;; ==========================================
;;; Tests for P1: IP Range Parsing and Scan
;;; ==========================================

(deftest test-ip-string-to-integer
  (testing "ip-string-to-integer should correctly convert IP addresses"
    (ok (= #xEF010101 (m3u-scan:ip-string-to-integer "239.1.1.1"))
        "239.1.1.1 should convert to correct integer")
    (ok (= #xC0A80101 (m3u-scan:ip-string-to-integer "192.168.1.1"))
        "192.168.1.1 should convert to correct integer")
    (ok (= 0 (m3u-scan:ip-string-to-integer "0.0.0.0"))
        "0.0.0.0 should be 0")
    (ok (= #xFFFFFFFF (m3u-scan:ip-string-to-integer "255.255.255.255"))
        "255.255.255.255 should be max 32-bit integer")))

(deftest test-ip-range-parsing-cidr
  (testing "parse-ip-range with CIDR notation"
    (multiple-value-bind (start end count) (m3u-scan:parse-ip-range "239.1.1.0/24")
      (ok (= start (m3u-scan:ip-string-to-integer "239.1.1.0")) "Network start should be correct")
      (ok (= end (m3u-scan:ip-string-to-integer "239.1.1.255")) "Broadcast end should be correct")
      (ok (= count 256) "/24 should contain 256 addresses"))))

(deftest test-ip-range-parsing-range
  (testing "parse-ip-range with explicit range notation"
    (multiple-value-bind (start end count) (m3u-scan:parse-ip-range "239.1.1.1-239.1.1.10")
      (ok (= start (m3u-scan:ip-string-to-integer "239.1.1.1")) "Range start should be correct")
      (ok (= end (m3u-scan:ip-string-to-integer "239.1.1.10")) "Range end should be correct")
      (ok (= count 10) "Range should contain 10 addresses"))))

(deftest test-ip-range-parsing-single
  (testing "parse-ip-range with single IP"
    (multiple-value-bind (start end count) (m3u-scan:parse-ip-range "239.1.1.100")
      (ok (= start end) "Single IP start and end should be equal")
      (ok (= count 1) "Single IP should have count 1"))))

(deftest test-generate-ip-list
  (testing "generate-ip-list should produce correct list of IP strings"
    (let ((ips (m3u-scan:generate-ip-list "239.1.1.1-239.1.1.3")))
      (ok (= 3 (length ips)) "Should generate exactly 3 IPs")
      (ok (string= "239.1.1.1" (first ips)) "First IP should match")
      (ok (string= "239.1.1.2" (second ips)) "Second IP should match")
      (ok (string= "239.1.1.3" (third ips)) "Third IP should match"))))

(deftest test-port-range-parsing
  (testing "parse-port-range with various formats"
    (let ((ports (m3u-scan:parse-port-range "5000")))
      (ok (= 1 (length ports)) "Single port should return list of 1")
      (ok (= 5000 (first ports)) "Port should be 5000"))
    (let ((ports (m3u-scan:parse-port-range "5000-5003")))
      (ok (= 4 (length ports)) "Range 5000-5003 should have 4 ports")
      (ok (equal '(5000 5001 5002 5003) ports) "Ports should be sequential"))
    (let ((ports (m3u-scan:parse-port-range "5000,5002,5008")))
      (ok (= 3 (length ports)) "Comma-separated should have 3 ports")
      (ok (member 5000 ports) "Should contain 5000")
      (ok (member 5002 ports) "Should contain 5002")
      (ok (member 5008 ports) "Should contain 5008"))
    (let ((ports (m3u-scan:parse-port-range "5000-5001,8000")))
      (ok (= 3 (length ports)) "Mixed format should produce 3 ports")
      (ok (member 5000 ports) "Should contain 5000")
      (ok (member 5001 ports) "Should contain 5001")
      (ok (member 8000 ports) "Should contain 8000"))))

(deftest test-generate-scan-uris
  (testing "generate-scan-uris should produce correct URI combinations"
    (let ((uris (m3u-scan:generate-scan-uris "239.1.1.1-239.1.1.2" "5000" :proto "rtp")))
      (ok (= 2 (length uris)) "Should generate 2 URIs (2 IPs x 1 port)")
      (ok (string= "rtp://239.1.1.1:5000" (first uris)) "First URI should match")
      (ok (string= "rtp://239.1.1.2:5000" (second uris)) "Second URI should match"))
    (let ((uris (m3u-scan:generate-scan-uris "239.1.1.1" "5000-5001" :proto "udp")))
      (ok (= 2 (length uris)) "Should generate 2 URIs (1 IP x 2 ports)")
      (ok (string= "udp://239.1.1.1:5000" (first uris)) "First port should match")
      (ok (string= "udp://239.1.1.1:5001" (second uris)) "Second port should match"))
    (let ((uris (m3u-scan:generate-scan-uris "239.1.1.1" "5000"
                                              :template "http://192.168.1.1:8080/udp/~a:~a")))
      (ok (= 1 (length uris)) "Custom template should produce 1 URI")
      (ok (string= "http://192.168.1.1:8080/udp/239.1.1.1:5000" (first uris))
          "Custom template should generate correct URI")))))

(deftest test-generate-scan-uris-with-proxy
  (testing "generate-scan-uris with proxy-url should append IP:port to proxy base URL"
    (let ((uris (m3u-scan:generate-scan-uris "239.1.1.1-239.1.1.2" "5000"
                                              :proxy-url "http://192.168.0.5:7088/udp/")))
      (ok (= 2 (length uris)) "Should generate 2 URIs (2 IPs x 1 port)")
      (ok (string= "http://192.168.0.5:7088/udp/239.1.1.1:5000" (first uris))
          "First URI should use proxy URL")
      (ok (string= "http://192.168.0.5:7088/udp/239.1.1.2:5000" (second uris))
          "Second URI should use proxy URL"))
    ;; Proxy with trailing slash already included
    (let ((uris (m3u-scan:generate-scan-uris "239.1.1.1" "5000"
                                              :proxy-url "http://10.0.0.1:8080/rtp/")))
      (ok (= 1 (length uris)) "Single IP with proxy should generate 1 URI")
      (ok (string= "http://10.0.0.1:8080/rtp/239.1.1.1:5000" (first uris))
          "Proxy URL should be prepended correctly"))))



;;; Tests for channel-id lifecycle and M3U boundary.
(deftest test-channel-id-generation-and-validation
  (let* ((items (list (make-instance 'm3u-data::playlist-item)
                      (make-instance 'm3u-data::playlist-item))))
    (m3u-data:ensure-channel-ids items)
    (let ((id1 (gethash "channel-id" (m3u-data:item-attributes (first items))))
          (id2 (gethash "channel-id" (m3u-data:item-attributes (second items)))))
      (ok (m3u-data:channel-id-valid-p id1) "Generated channel-id should be a UUID")
      (ok (m3u-data:channel-id-valid-p id2) "Each generated channel-id should be a UUID")
      (ok (not (string= id1 id2)) "Generated channel IDs should be unique")
      (ok (m3u-data:channel-id-valid-p "00000000-0000-4000-8000-000000000000")
          "A valid UUID should pass validation")
      (ok (not (m3u-data:channel-id-valid-p "")) "An empty ID should fail validation")
      (ok (not (m3u-data:channel-id-valid-p "not-a-uuid"))
          "A malformed ID should fail validation")))
  (let* ((duplicate-id "11111111-1111-4111-8111-111111111111")
         (item1 (make-instance 'm3u-data::playlist-item))
         (item2 (make-instance 'm3u-data::playlist-item))
         (items (list item1 item2))
         (failed nil))
    (setf (gethash "channel-id" (m3u-data:item-attributes item1)) duplicate-id
          (gethash "channel-id" (m3u-data:item-attributes item2)) duplicate-id)
    (handler-case (m3u-data:ensure-channel-ids items)
      (error () (setf failed t)))
    (ok failed "Duplicate channel IDs should be rejected")))

(deftest test-merge-preserves-and-assigns-channel-ids
  (let* ((original-id "11111111-1111-4111-8111-111111111111")
         (incoming-id "22222222-2222-4222-8222-222222222222")
         (existing-attributes (make-hash-table :test 'equal))
         (legacy-attributes (make-hash-table :test 'equal))
         (matched-attributes (make-hash-table :test 'equal))
         (existing (make-instance 'm3u-data::playlist-item
                                  :title "CCTV-1" :uri "rtp://239.1.1.1:5000"
                                  :attributes existing-attributes))
         (legacy (make-instance 'm3u-data::playlist-item
                                :title "CCTV-2" :uri "rtp://239.1.1.2:5000"
                                :attributes legacy-attributes))
         (matched (make-instance 'm3u-data::playlist-item
                                 :title "Renamed CCTV-1" :uri "rtp://239.1.1.3:5000"
                                 :attributes matched-attributes))
         (new-item (make-instance 'm3u-data::playlist-item
                                  :title "CCTV-3" :uri "rtp://239.1.1.4:5000")))
    (setf (gethash "channel-id" existing-attributes) original-id
          (gethash "fingerprint" existing-attributes) "same-stream"
          (gethash "channel-id" matched-attributes) incoming-id
          (gethash "fingerprint" matched-attributes) "same-stream")
    (let* ((merged (m3u-data:merge-items (list existing legacy)
                                         (list matched new-item)))
           (existing-id (gethash "channel-id" (m3u-data:item-attributes existing)))
           (legacy-id (gethash "channel-id" (m3u-data:item-attributes legacy)))
           (new-id (gethash "channel-id"
                            (m3u-data:item-attributes (third merged)))))
      (ok (= 3 (length merged)) "The merge should retain two records and append one new record")
      (ok (string= original-id existing-id)
          "A matched scan item must not overwrite the database ID")
      (ok (string= "rtp://239.1.1.3:5000"
                   (gethash "uri-2" existing-attributes))
          "A matching scan item should still add its alternate URI")
      (ok (m3u-data:channel-id-valid-p legacy-id)
          "A legacy database row should receive an ID")
      (ok (m3u-data:channel-id-valid-p new-id)
          "A new record should receive an ID")
      (ok (not (string= legacy-id new-id)) "New IDs should be unique")
      (setf (m3u-data:item-title existing) "Renamed manually"
            (gethash "tvg-logo" existing-attributes) "logo.png")
      (ok (string= original-id
                   (gethash "channel-id" (m3u-data:item-attributes existing)))
          "Metadata changes must not change the channel ID"))))

(deftest test-flexible-row-preserves-channel-id-column
  (let* ((id "11111111-1111-4111-8111-111111111111")
         (item (m3u-data:flexible-csv-row-to-item
                '("0" "Channel" "rtp://239.1.1.1:5000" "11111111-1111-4111-8111-111111111111" "provider-1")
                '("Duration" "Title" "URI" "channel-id" "tvg-id"))))
    (ok (string= id (gethash "channel-id" (m3u-data:item-attributes item)))
        "The reserved channel-id column should map to its internal field")
    (ok (string= "provider-1" (gethash "tvg-id" (m3u-data:item-attributes item)))
        "Other dynamic columns should remain unchanged")))

(deftest test-m3u-channel-id-is-internal
  (let* ((input-path (format nil "~a/channel-id-input.m3u" (uiop:temporary-directory)))
         (items-path (format nil "~a/channel-id-items.m3u" (uiop:temporary-directory)))
         (save-path (format nil "~a/channel-id-save.m3u" (uiop:temporary-directory)))
         (item-attributes (make-hash-table :test 'equal))
         (item (make-instance 'm3u-data::playlist-item
                              :title "Channel" :uri "rtp://239.1.1.1:5000"
                              :attributes item-attributes)))
    (unwind-protect
         (progn
           (with-open-file (stream input-path :direction :output :if-exists :supersede
                                   :external-format :utf-8)
             (format stream "#EXTM3U~%#EXTINF:-1 channel-id=\"external-id\" tvg-id=\"trusted\",Channel~%rtp://239.1.1.1:5000~%"))
           (let* ((parsed (first (m3u-data:parse-m3u-file input-path)))
                  (parsed-attributes (m3u-data:item-attributes parsed)))
             (ok (null (gethash "channel-id" parsed-attributes))
                 "M3U input must not supply a channel ID")
             (ok (string= "trusted" (gethash "tvg-id" parsed-attributes))
                 "M3U parsing should preserve unrelated attributes"))
           (setf (gethash "channel-id" item-attributes)
                 "11111111-1111-4111-8111-111111111111"
                 (gethash "tvg-id" item-attributes) "trusted")
           (m3u-data:items-to-m3u (list item) items-path)
           (m3u-data:save-items-to-m3u (list item) save-path)
           (dolist (path (list items-path save-path))
             (let ((content (uiop:read-file-string path)))
               (ok (not (search "channel-id" content))
                   "M3U output must not expose the internal channel ID")
               (ok (search "tvg-id=\"trusted\"" content)
                   "M3U output should preserve unrelated attributes"))))
      (dolist (path (list input-path items-path save-path))
        (when (probe-file path)
          (delete-file path))))))

(deftest test-server-m3u-excludes-channel-id
  (let* ((attributes (make-hash-table :test 'equal))
         (item (make-instance 'm3u-data::playlist-item
                              :title "Channel" :uri "rtp://239.1.1.1:5000"
                              :attributes attributes)))
    (setf (gethash "channel-id" attributes) "11111111-1111-4111-8111-111111111111"
          (gethash "tvg-id" attributes) "trusted")
    (let ((playlist (m3u-server::items-to-m3u-string (list item))))
      (ok (not (search "channel-id" playlist))
          "The server playlist must not expose the internal channel ID")
      (ok (search "tvg-id=\"trusted\"" playlist)
          "The server playlist should preserve unrelated attributes"))))
