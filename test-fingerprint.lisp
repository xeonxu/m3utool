#!/usr/bin/env ros
#|
exec ros -Q -- $0 "$@"
|#
(progn
  (ros:ensure-asdf)
  (let ((qlot-setup (merge-pathnames ".qlot/setup.lisp" (uiop:getcwd))))
    (if (probe-file qlot-setup)
        (progn (format t "Using Qlot environment.~%") (load qlot-setup))
        (format t "Qlot not found, using global Quicklisp.~%")))
  (push (uiop:getcwd) asdf:*central-registry*)
  (ql:quickload :m3utool :silent t))

(format t "=== Direct test of run-ffprobe ===~%")
(finish-output)

(let ((result (m3u-fingerprint::run-ffprobe
               "http://192.168.0.5:7088/udp/233.18.204.1:5140"
               :timeout 15)))
  (format t "~%Result: ~a~%" (if result (subseq result 0 (min 80 (length result))) "NIL"))
  (format t "Length: ~a~%" (if result (length result) 0)))

(format t "~%=== Test full fingerprint-item ===~%")
(let ((item (make-instance 'm3u-data:playlist-item)))
  (setf (m3u-data:item-uri item) "http://192.168.0.5:7088/udp/233.18.204.1:5140")
  (setf (m3u-data:item-title item) "TestChannel")
  (m3u-fingerprint:fingerprint-item item :timeout 15)
  (let ((fp (gethash "fingerprint" (m3u-data:item-attributes item))))
    (format t "fingerprint: ~a~%" (if fp (subseq fp 0 32) "NIL"))
    (format t "video-codec: ~a~%" (gethash "video-codec" (m3u-data:item-attributes item)))))

(print "ALL DONE")
