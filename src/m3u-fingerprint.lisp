(eval-when (:load-toplevel :compile-toplevel :execute)
  (ql:quickload '(:cl-json :cl-base64)))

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
   Returns NIL if ffprobe is not installed, times out, or fails."
  (handler-case
      (let* ((command (list "ffprobe"
                            "-v" "quiet"
                            "-print_format" "json"
                            "-show_programs"
                            "-show_streams"
                            "-analyzeduration" (format nil "~d" (* timeout 1000000))
                            "-probesize" (format nil "~d" (* timeout 1000000))
                            uri))
             (output (uiop:run-program command
                                       :output :string
                                       :ignore-error-status t)))
        (when (and output (> (length output) 0))
          output))
    (error ()
      ;; ffprobe not installed, timeout, or other error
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
  "Compute a base64-encoded fingerprint from stream info.
   Uses the raw ffprobe JSON as the canonical representation,
   then base64-encodes it for compact, portable storage.
   Returns (values base64-fingerprint raw-json-string)."
  (let ((raw-json (getf stream-info-plist :raw-json)))
    (if raw-json
        (values (cl-base64:string-to-base64-string raw-json) raw-json)
        (values nil nil))))

;;; ==========================================
;;; Item enrichment
;;; ==========================================

(defun fingerprint-item (item &key (timeout 10) proxy-url)
  "Run ffprobe on ITEM's URI and populate its attributes with stream metadata.

   PROXY-URL: if provided, transform the item's URI through this proxy
     before running ffprobe (e.g., strip://239.1.1.1:5000 →
     http://proxy:7088/udp/239.1.1.1:5000). The original URI stored
     in the item is NOT modified.

   Stores the following attributes on the playlist-item:
     - fingerprint: base64-encoded ffprobe JSON (compact, portable)
     - fingerprint-raw: original ffprobe JSON (for debugging/comparison)
     - service-name, service-id, provider: DVB service metadata
     - program-num, pmt-pid, pcr-pid: MPEG-TS program info
     - video-codec, video-resolution, video-fps, video-bitrate: video details
     - audio-codec, audio-channels, audio-bitrate: audio details

   Returns ITEM (modified in place)."
  (let* ((probe-uri (if proxy-url
                        (m3u-data:transform-uri (m3u-data:item-uri item)
                                                :server-url proxy-url)
                        (m3u-data:item-uri item)))
         (info (get-stream-info probe-uri :timeout timeout))
         (attrs (m3u-data:item-attributes item)))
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
    item))

(defun enrich-items (items &key (timeout 10) (workers 2) proxy-url)
  "Run fingerprint-item on a list of playlist-items concurrently.
   If PROXY-URL is set, URIs are transformed through the proxy before
   ffprobe is called (the original URI stored in the item is unchanged).
   Returns the items (modified in place). Only processes HTTP/HTTPS URIs
   (or URIs that can be transformed into HTTP via proxy-url)."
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
      (format t "[FINGERPRINT] Extracting stream info for ~d URIs (workers: ~d, timeout: ~ds)...~%"
              (length to-process) workers timeout)
      (setf lparallel:*kernel* (lparallel:make-kernel workers))
      (unwind-protect
           (let ((total (length to-process))
                 (done 0)
                 (lock (bordeaux-threads:make-lock "fingerprint-lock")))
             (lparallel:pmap 'vector
                             (lambda (item)
                               (fingerprint-item item :timeout timeout
                                                      :proxy-url proxy-url)
                               (bordeaux-threads:with-lock-held (lock)
                                 (incf done)
                                 (when (zerop (mod done (max 1 (min 20 (floor total 5)))))
                                   (format t "[FINGERPRINT] ~d/~d done~%" done total)))
                               item)
                             to-process)
             (format t "[FINGERPRINT] Complete: ~d items enriched.~%" total))
        (lparallel:end-kernel :wait t)))
    items))
