(eval-when (:load-toplevel :compile-toplevel :execute)
  (ql:quickload '(:cl-json :ironclad)))

(defpackage :m3u-fingerprint
  (:use :cl)
  (:export :get-stream-info
           :fingerprint-item
           :enrich-items))

(in-package :m3u-fingerprint)

;;; ==========================================
;;; ffprobe invocation
;;; ==========================================

(defun run-ffprobe (uri &key (timeout 10))
  "Run ffprobe on URI and return the JSON output as a string, or NIL on failure.
   TIMEOUT: maximum seconds to wait for ffprobe (applied as both ffprobe's
     -timeout flag and SBCL's with-timeout for the subprocess)."
  (handler-case
      #+sbcl
      (sb-ext:with-timeout timeout
        (let* ((command (list "ffprobe"
                              "-v" "quiet"
                              "-print_format" "json"
                              "-show_programs"
                              "-show_streams"
                              "-timeout" (format nil "~d" (* timeout 1000000))  ; microseconds
                              "-analyzeduration" (format nil "~d" (* timeout 1000000))
                              "-probesize" (format nil "~d" (* timeout 1000000))
                              uri))
               (output (uiop:run-program command
                                         :output :string
                                         :ignore-error-status t)))
          (when (and output (> (length output) 0))
            output)))
      #-sbcl
      (let* ((command (list "ffprobe"
                            "-v" "quiet"
                            "-print_format" "json"
                            "-show_programs"
                            "-show_streams"
                            "-timeout" (format nil "~d" (* timeout 1000000))
                            "-analyzeduration" (format nil "~d" (* timeout 1000000))
                            "-probesize" (format nil "~d" (* timeout 1000000))
                            uri))
             (output (uiop:run-program command
                                       :output :string
                                       :ignore-error-status t)))
        (when (and output (> (length output) 0))
          output))
    (sb-ext:timeout ()
      (format t "[FINGERPRINT] ffprobe timed out after ~ds~%" timeout)
      nil)
    (error ()
      nil)))

;;; ==========================================
;;; Stream info extraction
;;; ==========================================

(defun get-stream-info (uri &key (timeout 10))
  "Extract structured stream metadata from URI using ffprobe.

   Returns a plist with keys:
     :service-id, :service-name, :provider,
     :pmt-pid, :pcr-pid, :program-num,
     :video-codec, :video-width, :video-height, :video-fps, :video-bitrate,
     :audio-codec, :audio-channels, :audio-sample-rate, :audio-bitrate,
     :raw-json (the complete ffprobe JSON output),
     :error (if ffprobe failed or returned no data)

   TIMEOUT controls ffprobe's analysis duration (default 10s)."
  (let* ((json-str (run-ffprobe uri :timeout timeout)))
    (unless json-str
      (return-from get-stream-info (list :error "ffprobe returned no data" :raw-json nil)))
    (handler-case
        (let* ((json (cl-json:decode-json-from-string json-str))
               (programs (cdr (assoc :programs json)))
               (streams (cdr (assoc :streams json)))
               (result (list :raw-json json-str)))
          ;; Extract program-level DVB metadata
          (when programs
            (let* ((prog (first programs))
                   (tags (cdr (assoc :tags prog))))
              (setf result
                    (append result
                            (list :service-id   (cdr (assoc :program--id prog))
                                  :service-name (cdr (assoc :service--name tags))
                                  :provider     (cdr (assoc :service--provider tags))
                                  :pmt-pid      (cdr (assoc :pmt--pid prog))
                                  :pcr-pid      (cdr (assoc :pcr--pid prog))
                                  :program-num  (cdr (assoc :program--num prog)))))))
          ;; Extract video stream info
          (when streams
            (let ((video-stream (find "video" streams
                                      :key (lambda (s)
                                             (cdr (assoc :codec--type s)))
                                      :test #'string=)))
              (when video-stream
                (setf result
                      (append result
                              (list :video-codec   (cdr (assoc :codec--name video-stream))
                                    :video-width   (cdr (assoc :width video-stream))
                                    :video-height  (cdr (assoc :height video-stream))
                                    :video-fps     (let ((fps (cdr (assoc :r--frame--rate video-stream))))
                                                     (when fps
                                                       (let ((s (position #\/ fps)))
                                                         (if s
                                                             (handler-case
                                                                 (/ (parse-integer (subseq fps 0 s))
                                                                    (parse-integer (subseq fps (1+ s))))
                                                               (error () nil))
                                                             (handler-case
                                                                 (parse-integer fps :junk-allowed t)
                                                               (error () nil))))))
                                    :video-bitrate (cdr (assoc :bit--rate video-stream)))))))
            ;; Extract audio stream info
            (when streams
              (let ((audio-stream (find "audio" streams
                                        :key (lambda (s)
                                               (cdr (assoc :codec--type s)))
                                        :test #'string=)))
                (when audio-stream
                  (setf result
                        (append result
                                (list :audio-codec      (cdr (assoc :codec--name audio-stream))
                                      :audio-channels   (cdr (assoc :channels audio-stream))
                                      :audio-sample-rate (cdr (assoc :sample--rate audio-stream))
                                      :audio-bitrate    (cdr (assoc :bit--rate audio-stream)))))))))
          (or result (list :error "No metadata found" :raw-json json-str)))
      (error (e)
        (list :error (format nil "JSON parse error: ~a" e) :raw-json json-str)))))

;;; ==========================================
;;; Fingerprint computation
;;; ==========================================

(defun compute-fingerprint (stream-info-plist)
  "Compute a SHA256 fingerprint from stream info.
   Uses the raw ffprobe JSON as the canonical representation,
   then SHA256-hashes it for a fixed 64-char hex fingerprint.
   The raw JSON is still preserved separately as fingerprint-raw.
   Returns (values sha256-hex-fingerprint raw-json-string)."
  (let ((raw-json (getf stream-info-plist :raw-json)))
    (if raw-json
        (values (ironclad:byte-array-to-hex-string
                 (ironclad:digest-sequence :sha256
                   (ironclad:ascii-string-to-byte-array raw-json)))
                raw-json)
        (values nil nil))))

;;; ==========================================
;;; Item enrichment
;;; ==========================================

(defun fingerprint-item (item &key (timeout 10) proxy-url skip-if-exists)
  "Run ffprobe on ITEM's URI and populate its attributes with stream metadata.

   PROXY-URL: if set, transform URI through this proxy before ffprobe.
   SKIP-IF-EXISTS: if T, skip items that already have fingerprint data.

   Stores the following attributes on the playlist-item:
     - fingerprint: base64-encoded ffprobe JSON (compact, portable)
     - fingerprint-raw: original ffprobe JSON (for debugging/comparison)
     - service-name, service-id, provider: DVB service metadata
     - program-num, pmt-pid, pcr-pid: MPEG-TS program info
     - video-codec, video-resolution, video-fps, video-bitrate: video details
     - audio-codec, audio-channels, audio-bitrate: audio details

   Returns ITEM (modified in place)."
  (let ((attrs (m3u-data:item-attributes item)))
    (when (and skip-if-exists (gethash "fingerprint" attrs))
      (return-from fingerprint-item item))
    (let* ((probe-uri (if proxy-url
                          (m3u-data:transform-uri (m3u-data:item-uri item)
                                                  :server-url proxy-url)
                          (m3u-data:item-uri item)))
           (info (get-stream-info probe-uri :timeout timeout)))
    ;; Store raw and base64 fingerprint
    (multiple-value-bind (fingerprint raw-json) (compute-fingerprint info)
      (when fingerprint
        (setf (gethash "fingerprint" attrs) fingerprint))
      (when raw-json
        (setf (gethash "fingerprint-raw" attrs) raw-json)))
    ;; Store structured fields as individual attributes for easy viewing
    (macrolet ((store (key lisp-key)
                 `(let ((val (getf info ,lisp-key)))
                    (when val
                      (setf (gethash ,key attrs) (format nil "~a" val))))))
      (store "service-name" :service-name)
      (store "service-id" :service-id)
      (store "provider" :provider)
      (store "program-num" :program-num)
      (store "pmt-pid" :pmt-pid)
      (store "pcr-pid" :pcr-pid)
      (store "video-codec" :video-codec)
      (store "video-resolution"
             (let ((w (getf info :video-width))
                   (h (getf info :video-height)))
               (when (and w h) (format nil "~ax~a" w h))
               nil))  ; not used, handled specially above
      (store "video-fps" :video-fps)
      (store "video-bitrate" :video-bitrate)
      (store "audio-codec" :audio-codec)
      (store "audio-channels" :audio-channels)
      (store "audio-bitrate" :audio-bitrate))
    ;; Handle video-resolution explicitly (needs two fields)
    (let ((w (getf info :video-width))
          (h (getf info :video-height)))
      (when (and w h)
        (setf (gethash "video-resolution" attrs)
              (format nil "~ax~a" w h))))
    ;; Store any error
    (let ((err (getf info :error)))
      (when err
        (setf (gethash "fingerprint-error" attrs) (format nil "~a" err))))
    item)))

(defun enrich-items (items &key (timeout 10) (workers 2) proxy-url skip-if-exists output-path)
  "Run fingerprint-item on a list of playlist-items concurrently.
   If OUTPUT-PATH is set, saves items after EACH fingerprint completes
   to prevent data loss on crash. Returns the items (modified in place)."
  (let ((to-process (remove-if-not
                     (lambda (item)
                       (let ((uri (if proxy-url
                                      (m3u-data:transform-uri (m3u-data:item-uri item)
                                                              :server-url proxy-url)
                                      (m3u-data:item-uri item))))
                         (or (uiop:string-prefix-p "http://" uri)
                             (uiop:string-prefix-p "https://" uri))))
                     items)))
    (when to-process
      (format t "[FINGERPRINT] Starting fingerprint extraction for ~d channel(s) (workers: ~d, timeout: ~ds)...~%"
              (length to-process) workers timeout)
      (setf lparallel:*kernel* (lparallel:make-kernel workers))
      (unwind-protect
           (let ((total (length to-process))
                 (done 0)
                 (lock (bordeaux-threads:make-lock "fp-lock")))
             (lparallel:pmap 'vector
                             (lambda (item)
                               (fingerprint-item item :timeout timeout :proxy-url proxy-url :skip-if-exists skip-if-exists)
                               (let ((my-done 0)
                                     (title (m3u-data:item-title item)))
                                 (bordeaux-threads:with-lock-held (lock)
                                   (incf done)
                                   (setf my-done done))
                                 (when output-path
                                   (let ((save-items-p (zerop (mod my-done 10))))
                                     (when save-items-p
                                       (handler-case
                                           (if (or (string= (pathname-type (pathname output-path)) "xlsx")
                                                   (string= (pathname-type (pathname output-path)) "xls"))
                                               (m3u-xlsx:write-xlsx-items items output-path)
                                               (m3u-data:save-items-to-m3u items output-path))
                                         (error ()
                                           (format t "[FINGERPRINT] Save failed, continuing...~%"))))))
                                 (format t "[FINGERPRINT] ~d/~d fingerprint for '~a'~%"
                                         my-done total title)))
                               item)
                             to-process)
             (format t "[FINGERPRINT] All ~d channel(s) fingerprinted.~%" total))
        (lparallel:end-kernel :wait t))
    ;; Final save outside the parallel block
    (when output-path
      (handler-case
          (if (or (string= (pathname-type (pathname output-path)) "xlsx")
                  (string= (pathname-type (pathname output-path)) "xls"))
              (m3u-xlsx:write-xlsx-items items output-path)
              (m3u-data:save-items-to-m3u items output-path))
        (error ()
          (format t "[FINGERPRINT] Final save failed~%"))))
    items))
