(eval-when (:load-toplevel :compile-toplevel :execute)
  (ql:quickload '(:cl-ppcre :alexandria)))

(defpackage :m3u-data
  (:use :cl)
  (:export :transform-uri
           :playlist-item
           :item-duration
           :item-title
           :item-uri
           :item-attributes
           :parse-m3u-file
           :items-to-m3u
           :save-items-to-m3u
           :flexible-csv-row-to-item
           :merge-items
           :channel-id-valid-p
           :ensure-channel-ids))

(in-package :m3u-data)

;; Define playlist item
(defclass playlist-item ()
  ((duration
    :initarg :duration
    :initform 0
    :accessor item-duration)
   (title
    :initarg :title
    :initform ""
    :accessor item-title)
   (uri
    :initarg :uri
    :initform ""
    :accessor item-uri)
   (attributes
    :initarg :attributes
    :initform (make-hash-table :test 'equal)
    :accessor item-attributes
    :documentation "Stores all key-value pairs like tvg-id, group-title, etc.")))

(defun channel-id-valid-p (id)
  "Return true when ID is a UUID string."
  (and (stringp id)
       (= (length id) 36)
       (loop for index from 0 below 36
             always (if (member index '(8 13 18 23))
                        (char= (char id index) #\-)
                        (digit-char-p (char id index) 16)))))

(defun generate-channel-id ()
  "Generate a random version 4 UUID string."
  (let ((octets (ironclad:random-data 16)))
    (setf (aref octets 6) (logior #x40 (logand #x0f (aref octets 6)))
          (aref octets 8) (logior #x80 (logand #x3f (aref octets 8))))
    (let ((hex (format nil "~(~{~2,'0X~}~)" (coerce octets 'list))))
      (format nil "~a-~a-~a-~a-~a"
              (subseq hex 0 8)
              (subseq hex 8 12)
              (subseq hex 12 16)
              (subseq hex 16 20)
              (subseq hex 20 32)))))

(defun ensure-channel-ids (items)
  "Assign missing channel IDs and reject invalid or duplicate IDs in ITEMS."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (item items)
      (let ((id (gethash "channel-id" (item-attributes item))))
        (unless (or (null id)
                    (and (stringp id) (zerop (length id))))
          (unless (channel-id-valid-p id)
            (error "Invalid channel-id: ~s" id))
          (let ((normalized-id (string-downcase id)))
            (when (gethash normalized-id seen)
              (error "Duplicate channel-id: ~a" id))
            (setf (gethash normalized-id seen) t)))))
    (dolist (item items)
      (let* ((attributes (item-attributes item))
             (id (gethash "channel-id" attributes)))
        (when (or (null id)
                  (and (stringp id) (zerop (length id))))
          (let ((new-id (loop for candidate = (generate-channel-id)
                              for normalized-id = (string-downcase candidate)
                              unless (gethash normalized-id seen)
                                do (setf (gethash normalized-id seen) t)
                                   (return candidate))))
            (setf (gethash "channel-id" attributes) new-id)))))
    items))

(defun parse-extinf-line (line item)
  "Ultimate enhanced version: supports unquoted attributes, mixed separators, and unified lowercase Keys"

  ;; 1. Extract duration (remains unchanged)
  (cl-ppcre:register-groups-bind (dur)
      ("^#EXTINF:([-0-9\\.]+)" line)
    (setf (item-duration item) (parse-integer dur :junk-allowed t)))

  ;; 2. Extract title (remains unchanged, takes content after the last comma)
  (let ((last-comma-pos (position #\, line :from-end t)))
    (when last-comma-pos
      (setf (item-title item)
            (string-trim '(#\Space #\Tab #\Return #\Newline)
                         (subseq line (1+ last-comma-pos))))))

  ;; 3. Extract all attributes (core modification)
  ;; Regex explanation:
  ;;    ([a-zA-Z0-9\-_]+)    -> Group 1: Match Key (supports letters, numbers, hyphens, underscores)
  ;;    =                    -> Equals sign
  ;;    (?:                  -> Non-capturing group start
  ;;      "([^"]*)"          -> Group 2: Match content inside double quotes (value)
  ;;      |                  -> Or
  ;;      ([^, ]+)           -> Group 3: Match unquoted content (until space or comma is encountered)
  ;;    )
  (cl-ppcre:do-register-groups (key val-quoted val-unquoted)
      ("([a-zA-Z0-9\\-_]+)=(?:\"([^\"]*)\"|([^, ]+))" line)

    (let ((final-key (string-downcase key)) ;; Force Key to lowercase
          (final-val (or val-quoted val-unquoted))) ;; Take the matched value

      (when (and final-val (not (string= final-key "channel-id")))
        (setf (gethash final-key (item-attributes item)) final-val)))))

(defun parse-m3u-file (filepath)
  "Read M3U file and return a list of playlist-item objects"
  (let ((items '())
        (current-item nil))
    (with-open-file (stream filepath :direction :input)
      (loop for line = (read-line stream nil nil)
            while line do
              (let ((clean-line (string-trim '(#\Space #\Return #\Newline) line)))
                (cond
                  ;; Case A: It is a metadata line
                  ((uiop:string-prefix-p "#EXTINF:" clean-line)
                   (setf current-item (make-instance 'playlist-item))
                   (parse-extinf-line clean-line current-item))

                  ;; Case B: It is a URL line (and not other comments)
                  ((and current-item
                        (> (length clean-line) 0)
                        (not (uiop:string-prefix-p "#" clean-line)))
                   (setf (item-uri current-item) clean-line)
                   (push current-item items)
                   (setf current-item nil)))))) ;; Reset, prepare for the next item
    (nreverse items)))

(defun transform-uri (original-uri &key strip-proxy server-url)
  "Core URI processing function:
   1. Extracts IP:PORT and protocol from HTTP proxies or raw RTP/UDP URIs.
   2. Reconstructs the URI depending on whether a new server-url is provided."
  (let ((result original-uri)
        extracted-ip
        extracted-port
        extracted-proto)

    ;; 1. Regex parsing: match both HTTP proxy format and raw RTP/UDP format simultaneously
    ;; Group 1: Match protocol in HTTP proxy (udp|rtp)
    ;; Group 2: Match protocol in raw multicast (udp|rtp)
    ;; Group 3: IP address
    ;; Group 4: Port number
    (cl-ppcre:register-groups-bind (http-proto raw-proto ip port)
        ("^(?:https?:\\/\\/.*\\/(udp|rtp)\\/|(udp|rtp):\\/\\/)(\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}):(\\d+)$" result)
      (setf extracted-proto (or http-proto raw-proto "rtp")) ;; Fallback to rtp if extraction fails
      (setf extracted-ip ip)
      (setf extracted-port port))

    ;; 2. Determine transformation logic based on parameters
    (cond
      ;; Case A: Convert to unicast address (user provided server-url)
      ;; Whether it's rtp://239... or http://old-proxy..., if extracted successfully,
      ;; strip it and append it to the new server-url.
      ((and server-url (> (length server-url) 0))
       (if extracted-ip
           (setf result (format nil "~a~a:~a" server-url extracted-ip extracted-port))
           ;; If regex doesn't match (e.g., standard http://domain.com/1.m3u8), append directly
           (setf result (concatenate 'string server-url original-uri))))

      ;; Case B: Restore to multicast address (no server-url provided, but strip-proxy requested)
      ;; Example: http://192.168.1.1:8080/rtp/239.1.1.1:5000 -> rtp://239.1.1.1:5000
      (strip-proxy
       (if extracted-ip
           (setf result (format nil "~a://~a:~a" extracted-proto extracted-ip extracted-port))
           ;; If not matched, keep the original URI
           result))

      ;; Case C: Do nothing
      (t result))))

(defun collect-all-attribute-keys (items)
  "Scan all items, collect all attribute names that have appeared"
  (let ((keys (make-hash-table :test 'equal)))
    (dolist (item items)
      (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k keys) t))
               (item-attributes item)))
    (alexandria:hash-table-keys keys))) ;; Requires loading the alexandria library

(defun items-to-m3u (items output-path)
  "Write object list back to M3U file"
  (with-open-file (stream output-path :direction :output :if-exists :supersede)
    (format stream "#EXTM3U~%") ;; Write file header
    (dolist (item items)
      ;; Build attribute string: key="val" key2="val2"
      (let ((attr-str ""))
        (maphash (lambda (k v)
                   (unless (and (stringp k) (string-equal k "channel-id"))
                     (setf attr-str (concatenate 'string attr-str (format nil " ~a=\"~a\"" k v)))))
                 (item-attributes item))

        ;; Write #EXTINF line
        (format stream "#EXTINF:~d~a,~a~%"
                (item-duration item)
                attr-str
                (item-title item))
        ;; Write URI line
        (format stream "~a~%" (item-uri item))))))

(defun save-items-to-m3u (items output-path)
  "Write the object list to the final M3U file"
  (with-open-file (stream output-path
                          :direction :output
                          :if-exists :supersede
                          :external-format :utf-8) ;; Explicitly specify UTF-8
    (format stream "#EXTM3U~%")
    (dolist (item items)
      ;; Build attribute string: key="value"
      (let ((attr-str ""))
        (maphash (lambda (k v)
                   ;; Only write when both key and value have content
                   (when (and k v
                              (not (and (stringp k) (string-equal k "channel-id"))))
                     (setf attr-str
                           (concatenate 'string attr-str
                                        (format nil " ~a=\"~a\"" k v)))))
                 (item-attributes item))

        ;; Write #EXTINF line
        ;; Format: #EXTINF:duration [attributes...],title
        (format stream "#EXTINF:~d~a,~a~%"
                (item-duration item)
                attr-str
                (item-title item))
        ;; Write URI
        (format stream "~a~%" (item-uri item))))))

(defun flexible-csv-row-to-item (row headers)
  "Convert a row from CSV/XLSX to a playlist-item object.
   row: list of cell values
   headers: list of column names (Duration, Title, URI, ...)

   Note: Duration defaults to 0 if parsing fails (e.g., empty or non-numeric values)."
  (let ((item (make-instance 'playlist-item)))
    ;; Map headers to row values
    (loop for header in headers
          for value in row
          for i from 0
          do
            (let ((clean-value (if value (format nil "~a" value) ""))
                  (clean-header (string-trim '(#\Space)
                                             (if header (format nil "~a" header) ""))))
              (cond
                ;; Duration column
                ((string-equal clean-header "Duration")
                 (setf (item-duration item) (or (parse-integer clean-value :junk-allowed t) 0)))
                ;; Title column
                ((string-equal clean-header "Title")
                 (setf (item-title item) clean-value))
                ;; URI column
                ((string-equal clean-header "URI")
                 (setf (item-uri item) clean-value))
                ;; Reserved channel identity column
                ((string-equal clean-header "channel-id")
                 (when (> (length clean-value) 0)
                   (setf (gethash "channel-id" (item-attributes item)) clean-value)))
                ;; Everything else is an attribute
                ((> (length clean-header) 0)
                 (setf (gethash (string-downcase clean-header) (item-attributes item))
                       clean-value)))))
    item))

(defun merge-items (existing-items new-items &key by-title)
  "Merge NEW-ITEMS into EXISTING-ITEMS using fingerprint or Title as key.

   Default strategy (BY-TITLE is NIL): fingerprint-first.
     - If both items have fingerprint attributes and they match, merge.
     - Otherwise fall back to title matching.
   When BY-TITLE is T: use only title matching (original behavior).

   Existing channel IDs are preserved and new records receive IDs. If a
   channel exists but has a different URI, append it as an alternate URI."
  (let ((item-map (make-hash-table :test 'equal))
        (fp-map (make-hash-table :test 'equal))
        (result '()))
    (ensure-channel-ids existing-items)

    ;; 1. Index existing items by title; also by fingerprint if available
    (dolist (item existing-items)
      (setf (gethash (item-title item) item-map) item)
      ;; Index by fingerprint for fingerprint-first matching
      (let ((fp (gethash "fingerprint" (item-attributes item))))
        (when (and fp (not by-title))
          (setf (gethash fp fp-map) item)))
      (push item result))
    (setf result (nreverse result))

    ;; 2. Process new items for merging
    (dolist (new-item new-items)
      ;; Try fingerprint match first (unless by-title)
      (let* ((new-fp (unless by-title
                      (gethash "fingerprint" (item-attributes new-item))))
             (existing (or (when new-fp
                            (gethash new-fp fp-map))
                          (gethash (item-title new-item) item-map))))
        (if existing
            ;; Case A: Channel exists, check if URI is a new alternative source
            (let ((new-uri (item-uri new-item))
                  (is-duplicate nil))

              ;; Check if the primary URI is identical
              (when (string= (item-uri existing) new-uri)
                (setf is-duplicate t))

              ;; Check if the URI already exists in the backup slots (uri-2 to uri-20)
              (unless is-duplicate
                (loop for i from 2 to 20
                      for key = (format nil "uri-~d" i)
                      for val = (gethash key (item-attributes existing))
                      do (when (and val (string= val new-uri))
                           (setf is-duplicate t)
                           (return))))

              ;; If it's not a duplicate, find an empty slot and insert it
              (unless is-duplicate
                (loop for i from 2 to 20
                      for key = (format nil "uri-~d" i)
                      for val = (gethash key (item-attributes existing))
                      do (cond ((null val) ; Found an empty slot
                                (setf (gethash key (item-attributes existing)) new-uri)
                                (return))))))

            ;; Case B: Completely new channel, append to the end and update the index
            (progn
              (ensure-channel-ids (list new-item))
              (setf (gethash (item-title new-item) item-map) new-item)
              (setf result (append result (list new-item)))))))

    (ensure-channel-ids result)))
