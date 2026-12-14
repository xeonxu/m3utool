(defpackage :m3u-server
  (:use :cl)
  (:export :start-server))

(in-package :m3u-server)

(defun items-to-m3u-string (items)
  "Convert a list of playlist-item objects to an M3U format string in memory."
  (with-output-to-string (stream)
    (format stream "#EXTM3U~%")
    (dolist (item items)
      (let ((attr-str ""))
        ;; Reconstruct the attributes string
        (maphash (lambda (k v)
                   (when (and k v
                              (not (and (stringp k) (string-equal k "channel-id"))))
                     (setf attr-str (concatenate 'string attr-str (format nil " ~a=\"~a\"" k v)))))
                 (m3u-data:item-attributes item))
        ;; Write the EXTINF line and the URI
        (format stream "#EXTINF:~d~a,~a~%"
                (m3u-data:item-duration item)
                attr-str
                (m3u-data:item-title item))
        (format stream "~a~%" (m3u-data:item-uri item))))))

(defun generate-web-player-html (items)
  "Generate a modern HTML UI with an embedded video player, channel logos, and external player activation links."
  (with-output-to-string (s)
    (format s "<!DOCTYPE html>
<html lang='en'>
<head>
    <meta charset='UTF-8'>
    <meta name='viewport' content='width=device-width, initial-scale=1.0'>
    <title>M3U Web Player & Manager</title>
    <script src='https://cdn.jsdelivr.net/npm/hls.js@latest'></script>
    <script src='https://cdn.jsdelivr.net/npm/mpegts.js@latest/dist/mpegts.min.js'></script>
    <style>
        body { margin: 0; padding: 0; background: #121212; color: #fff; font-family: sans-serif; display: flex; height: 100vh; overflow: hidden; }
        #player-container { flex: 3; display: flex; flex-direction: column; justify-content: center; align-items: center; background: #000; padding: 20px; }
        video { width: 100%; max-height: 65vh; background: #111; border-radius: 8px; box-shadow: 0 4px 15px rgba(0,0,0,0.5); }
        .controls-area { margin-top: 20px; width: 100%; text-align: center; background: #1e1e1e; padding: 15px; border-radius: 8px; box-sizing: border-box; }
        #now-playing { font-size: 1.2rem; color: #00ff88; font-weight: bold; margin-bottom: 10px; }
        #raw-url { font-family: monospace; color: #aaa; background: #000; padding: 8px; border-radius: 4px; word-break: break-all; margin-bottom: 15px; font-size: 0.9rem; }
        .ext-btn { display: inline-block; color: white; text-decoration: none; padding: 10px 20px; border-radius: 5px; font-weight: bold; font-size: 1rem; transition: background 0.2s; margin: 0 5px; cursor: pointer; border: none; }
        .vlc-btn { background: #ff8800; } .vlc-btn:hover { background: #cc6600; }
        .pot-btn { background: #dddd00; color: #000; } .pot-btn:hover { background: #aaaa00; }
        .iina-btn { background: #007bff; } .iina-btn:hover { background: #0056b3; }
        .m3u-btn { background: #008800; } .m3u-btn:hover { background: #556600; }
        #playlist-container { flex: 1; background: #1e1e1e; border-left: 1px solid #333; display: flex; flex-direction: column; min-width: 320px; }
        .header { padding: 15px; background: #252525; font-size: 1.1rem; font-weight: bold; border-bottom: 1px solid #333; }
        #channel-list { flex: 1; overflow-y: auto; padding: 0; margin: 0; list-style: none; }
        .channel-item { display: flex; flex-direction: row; align-items: center; padding: 10px 15px; border-bottom: 1px solid #2a2a2a; cursor: pointer; transition: background 0.2s; }
        .channel-item:hover { background: #2a2d35; }
        .channel-logo { width: 60px; height: 35px; object-fit: contain; margin-right: 15px; background: #000; border-radius: 4px; }
        .channel-logo-placeholder { width: 60px; height: 35px; margin-right: 15px; background: #333; border-radius: 4px; display: flex; justify-content: center; align-items: center; font-size: 0.7rem; color: #888; text-align: center; line-height: 1.1; }
        .channel-info { display: flex; flex-direction: column; flex: 1; overflow: hidden; }
        .channel-title { font-size: 1rem; margin-bottom: 4px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
        .channel-group { font-size: 0.8rem; color: #888; }
    </style>
</head>
<body>
    <div id='player-container'>
        <video id='video-element' controls autoplay></video>
        <div class='controls-area'>
            <div id='now-playing'>Select a channel...</div>
            <div id='raw-url'>Stream URL will appear here</div>
            <a id='vlc-link' href='#' class='ext-btn vlc-btn'>VLC</a>
            <a id='pot-link' href='#' class='ext-btn pot-btn'>PotPlayer</a>
            <a id='iina-link' href='#' class='ext-btn iina-btn'>IINA (Mac)</a>
            <a id='m3u-link' href='#' class='ext-btn m3u-btn'>M3U link</a>
        </div>
    </div>
    <div id='playlist-container'>
        <div class='header'>Channel List (~a)</div>
        <ul id='channel-list'>~%" (length items))

    ;; Render playlist items
    (dolist (item items)
      (let* ((title (m3u-data:item-title item))
             (uri (m3u-data:item-uri item))
             (group (gethash "group-title" (m3u-data:item-attributes item) "Uncategorized"))
             (logo (gethash "tvg-logo" (m3u-data:item-attributes item) ""))
             (safe-uri (str:replace-all "'" "\\'" uri))
             (safe-title (str:replace-all "'" "\\'" title))
             ;; Safely handle logo HTML generation
             (logo-html (if (and (> (length logo) 0) (not (string= logo "#<MISSING>")))
                            (format nil "<img class='channel-logo' src='~a' loading='lazy' onerror=\"this.style.display='none'\">" (str:replace-all "'" "\\'" logo))
                            "<div class='channel-logo-placeholder'>No<br>Logo</div>")))
        (format s "<li class='channel-item' onclick=\"playStream('~a', '~a')\">
                      ~a
                      <div class='channel-info'>
                          <span class='channel-title'>~a</span>
                          <span class='channel-group'>~a</span>
                      </div>
                   </li>~%" safe-uri safe-title logo-html title group)))

    (format s "        </ul>
    </div>
    <script>
        var videoElement = document.getElementById('video-element');
        var mpegtsPlayer = null;

        function playStream(url, title) {
            document.getElementById('now-playing').innerText = 'Playing: ' + title;
            document.getElementById('raw-url').innerText = url;

            // Dynamically update external player activation links
            document.getElementById('vlc-link').href = 'vlc://' + url;
            document.getElementById('pot-link').href = 'potplayer://' + url;

            // IINA (Mac) - standard weblink protocol works perfectly
            document.getElementById('iina-link').setAttribute('href', 'iina://weblink?url=' + encodeURIComponent(url));

            // Generate dynamic M3U download link
            var launchUrl = '/launch.m3u?url=' + encodeURIComponent(url) + '&title=' + encodeURIComponent(title);
            document.getElementById('m3u-link').setAttribute('href', launchUrl);

            // Alert on native UDP/RTP browser limitations
            if(url.startsWith('udp://') || url.startsWith('rtp://')) {
                document.getElementById('now-playing').innerText = 'Cannot play raw multicast in browser. Please click an external player button below.';
                document.getElementById('now-playing').style.color = '#ff4444';
                return;
            } else {
                document.getElementById('now-playing').style.color = '#00ff88';
            }

            // Destroy the old mpegts player instance if it exists
            if (mpegtsPlayer != null) {
                mpegtsPlayer.destroy();
                mpegtsPlayer = null;
            }

            try {
                // Playback logic for browser
                if (url.includes('.m3u8')) {
                    if (Hls.isSupported()) {
                        var hls = new Hls();
                        hls.loadSource(url);
                        hls.attachMedia(videoElement);
                        hls.on(Hls.Events.MANIFEST_PARSED, function() { videoElement.play(); });
                    } else if (videoElement.canPlayType('application/vnd.apple.mpegurl')) {
                        videoElement.src = url;
                        videoElement.play();
                    }
                }
                else if (mpegts.getFeatureList().mseLivePlayback) {
                    mpegtsPlayer = mpegts.createPlayer({ type: 'mse', isLive: true, url: url });
                    mpegtsPlayer.attachMediaElement(videoElement);
                    mpegtsPlayer.load();
                    mpegtsPlayer.play();
                }
                else {
                    videoElement.src = url;
                    videoElement.play();
                }
            } catch (error) {
                console.error('Playback failed:', error);
            }
        }
    </script>
</body>
</html>")))

;; --- Helper function to print iOS Safari SSL guide ---
(defun print-ssl-guide (bind-address)
  (let ((display-ip (if (string= bind-address "0.0.0.0") "192.168.x.x" bind-address)))
    (format t "~%==================================================~%")
    (format t "🚀 Server Startup & iOS Safari Guide~%")
    (format t "--------------------------------------------------~%")
    (format t "To enable HTTPS (required for modern iOS Safari), run this command~%")
    (format t "in the current directory (~A) to generate a valid cert:~%~%" (uiop:getcwd))
    (format t "  openssl req -x509 -newkey rsa:2048 -keyout key.pem -out cert.pem \\~%")
    (format t "  -sha256 -days 365 -nodes -subj '/CN=~A' \\~%" display-ip)
    (format t "  -addext 'subjectAltName=IP:~A'~%~%" display-ip)
    (format t "Then AirDrop 'cert.pem' to your iPhone and fully trust it in settings.~%")
    (format t "The server will auto-detect the certs on the next startup.~%")
    (format t "==================================================~%~%")))

(defvar *acceptors* nil)

(defun stop-server ()
  "Safely stops all running Hunchentoot acceptors."
  (when *acceptors*
    (dolist (acceptor *acceptors*)
      (hunchentoot:stop acceptor))
    (setf *acceptors* nil)
    (format t "[INFO] All m3u-server instances stopped.~%")))

(defun start-server (input-xlsx bind-address port https-port server-url strip-proxy &key sheet-name)
  "Start Hunchentoot HTTP and/or HTTPS servers based on provided port arguments."

  ;; If the user wants HTTPS, print the guide in case they need to generate certs
  (when https-port
    (print-ssl-guide bind-address))

  (format t "Initializing M3U server setup...~%")
  (format t "Serving database: ~a~%" input-xlsx)
  (when sheet-name
    (format t "Using sheet: ~a~%" sheet-name))

  ;; --- Route 1: Raw M3U file download endpoint ---
  (hunchentoot:define-easy-handler (playlist :uri "/playlist.m3u") (sheet)
    (setf (hunchentoot:content-type*) "audio/x-mpegurl; charset=utf-8")
    (let ((effective-sheet (or sheet sheet-name)))
      (handler-case
          (let ((items (m3u-xlsx:read-xlsx-items input-xlsx :sheet-name effective-sheet)))
            (dolist (item items)
              (setf (m3u-data:item-uri item)
                    (m3u-data:transform-uri (m3u-data:item-uri item)
                                            :strip-proxy strip-proxy
                                            :server-url server-url)))
            (items-to-m3u-string items))
        (error (e)
          (setf (hunchentoot:return-code*) hunchentoot:+http-internal-server-error+)
          (format nil "Error generating playlist: ~a" e)))))

  ;; --- Route 2: New Web UI player endpoint ---
  (hunchentoot:define-easy-handler (web-ui :uri "/") (sheet)
    (setf (hunchentoot:content-type*) "text/html; charset=utf-8")
    (let ((effective-sheet (or sheet sheet-name)))
      (handler-case
          (let ((items (m3u-xlsx:read-xlsx-items input-xlsx :sheet-name effective-sheet)))
            (dolist (item items)
              (setf (m3u-data:item-uri item)
                    (m3u-data:transform-uri (m3u-data:item-uri item)
                                            :strip-proxy strip-proxy
                                            :server-url server-url)))
            (generate-web-player-html items))
        (error (e)
          (setf (hunchentoot:return-code*) hunchentoot:+http-internal-server-error+)
          (format nil "<h1>Error reading database: ~a</h1>" e)))))

  ;; --- Route 3: Dynamic Single-Channel M3U Launcher (For Desktop Players) ---
  (hunchentoot:define-easy-handler (launch-player :uri "/launch.m3u") (url title)
    (setf (hunchentoot:content-type*) "audio/x-mpegurl; charset=utf-8")
    ;; Trigger standard download/open-with behavior in the browser
    (setf (hunchentoot:header-out :content-disposition) "attachment; filename=\"play.m3u\"")
    (format nil "#EXTM3U~%#EXTINF:-1,~a~%~a~%"
            (or title "Live Stream")
            url))

  ;; --- Acceptor Initialization Logic ---
  ;; Ensure previous instances are stopped before starting new ones
  (stop-server)

  (let* ((current-dir (uiop:getcwd))
         (cert-path (merge-pathnames "cert.pem" current-dir))
         (key-path (merge-pathnames "key.pem" current-dir))
         (certs-exist (and (probe-file cert-path) (probe-file key-path)))
         (display-ip (if (string= bind-address "0.0.0.0") "127.0.0.1" bind-address)))

    ;; 1. Start HTTP Server (if port is provided)
    (when port
      (let ((http-acceptor (make-instance 'hunchentoot:easy-acceptor
                                          :address bind-address
                                          :port port)))
        (hunchentoot:start http-acceptor)
        (push http-acceptor *acceptors*)
        (format t "[SUCCESS] HTTP Server running at: http://~a:~d/~%" display-ip port)))

    ;; 2. Start HTTPS Server (if https-port is provided)
    (when https-port
      (if certs-exist
          (let ((https-acceptor (make-instance 'hunchentoot:easy-ssl-acceptor
                                               :address bind-address
                                               :port https-port
                                               :ssl-certificate-file cert-path
                                               :ssl-privatekey-file key-path)))
            (hunchentoot:start https-acceptor)
            (push https-acceptor *acceptors*)
            (format t "[SUCCESS] HTTPS Server running at: https://~a:~d/~%" display-ip https-port))
          (format t "[ERROR] HTTPS port ~d was specified, but cert.pem/key.pem were not found in the current directory. HTTPS server aborted.~%" https-port)))

    ;; 3. Check if any server actually started
    (if (null *acceptors*)
        (progn
          (format t "~%[FATAL] No servers were started! Please specify at least one valid port (e.g., -p 8080 and/or --https-port 8443).~%")
          (uiop:quit 1))
        (progn
          (format t "~%Press Ctrl+C to stop the server(s).~%")
          (handler-case
              (loop (sleep 60))
            #+sbcl (sb-sys:interactive-interrupt ()
                     (format t "~%Shutting down server(s)...~%")
                     (stop-server)
                     (uiop:quit 0)))))))
