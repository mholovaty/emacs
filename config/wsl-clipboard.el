;; Copy and paste between Emacs and Windows under WSL.
;;
;; One method for every Emacs: GUI, terminal and daemon.  Both directions talk
;; to Windows directly and never use the Linux clipboard:
;;
;;   copy   the text is piped to clip.exe
;;   paste  a small PowerShell process, started on the first yank and kept
;;          running, returns the Windows clipboard text
;;
;; The only condition is running under WSL.  Do not test `window-system' or
;; `display-graphic-p' here: a daemon has no frame while it loads this file.
;;
;; The Linux clipboard is avoided because WSLg's compositor (Microsoft's fork
;; of Weston 9, seen with WSLg 1.0.79) has two defects:
;;
;; 1. Dropped copies.  A second copy with no key press or click in between is
;;    silently ignored, and Emacs goes on believing it owns the clipboard and
;;    yanks its own stale text.  Described for another GTK app in
;;    https://github.com/endavis/gnome-connection-manager/issues/413
;;
;; 2. Crash.  A Linux app that reads the clipboard while Weston is fetching it
;;    from Windows aborts Weston, closing every WSLg GUI app.
;;    https://github.com/microsoft/wslg/issues/1407
;;    Fix, not merged: https://github.com/microsoft/weston-mirror/pull/166

(require 'subr-x)

(defconst my/wsl-p
  (with-temp-buffer
    (ignore-errors (insert-file-contents "/proc/sys/kernel/osrelease"))
    (let ((case-fold-search t))
      (and (search-forward "microsoft" nil t) t)))
  "Non-nil if Emacs runs under WSL.")

(defun my/wsl-clip-find (name directory)
  "Return the path of Windows program NAME, on PATH or in DIRECTORY."
  (or (executable-find name)
      (let ((file (expand-file-name name directory)))
        (and (file-executable-p file) file))))

(defvar my/wsl-clip-exe
  (and my/wsl-p (my/wsl-clip-find "clip.exe" "/mnt/c/Windows/System32"))
  "Path of clip.exe.")
(defvar my/wsl-clip-powershell
  (and my/wsl-p (my/wsl-clip-find
                 "powershell.exe"
                 "/mnt/c/Windows/System32/WindowsPowerShell/v1.0"))
  "Path of powershell.exe.")

(defvar my/wsl-clip-last nil
  "Text last copied to Windows or taken from it.
The kill ring already has it, so a yank need not add it again.")

;; %% copy

(defvar my/wsl-clip-proc nil
  "The clip.exe process delivering a copy, if one is running.")
(defvar my/wsl-clip-proc-start 0
  "When `my/wsl-clip-proc' was started, as a float time.")
(defvar my/wsl-clip-pending nil
  "Newest text waiting for `my/wsl-clip-proc' to finish.")

(defun my/wsl-clip-send (text)
  "Start a clip.exe that puts TEXT on the Windows clipboard."
  (let ((default-directory "/"))
    (setq my/wsl-clip-proc-start (float-time)
          my/wsl-clip-proc
          (make-process :name "clip.exe" :command (list my/wsl-clip-exe)
                        :connection-type 'pipe :noquery t
                        :coding 'binary
                        :sentinel #'my/wsl-clip-sentinel))
    ;; Encode here: Emacs sends a unibyte string as it is, whatever the coding
    ;; system of the process, and clip.exe would then have to guess.
    ;; It still guesses wrong for a lone Chinese character.  Do not add a byte
    ;; order mark to prevent that: it would end up in the pasted text.
    (process-send-string my/wsl-clip-proc
                         (encode-coding-string (string-to-multibyte text)
                                               'utf-16le-unix))
    (process-send-eof my/wsl-clip-proc)))

(defun my/wsl-clip-sentinel (proc _event)
  "Report a failed copy, and send the next one once clip.exe PROC is done."
  (when (and (eq proc my/wsl-clip-proc) (not (process-live-p proc)))
    (setq my/wsl-clip-proc nil)
    (unless (eq 0 (process-exit-status proc))
      (message "Copy to Windows failed: clip.exe exited with status %s"
               (process-exit-status proc)))
    (when my/wsl-clip-pending
      (my/wsl-clip-send (prog1 my/wsl-clip-pending
                          (setq my/wsl-clip-pending nil))))))

(defun my/wsl-clip-busy-p ()
  "Non-nil while a copy is on its way to Windows.
A clip.exe that hangs must not block the clipboard, so give up on it after
five seconds."
  (when (and my/wsl-clip-proc
             (> (- (float-time) my/wsl-clip-proc-start) 5.0))
    (delete-process (prog1 my/wsl-clip-proc (setq my/wsl-clip-proc nil))))
  my/wsl-clip-proc)

(defun my/wsl-clip-copy (text)
  "Put TEXT on the Windows clipboard."
  (setq text (substring-no-properties text)
        my/wsl-clip-last text)
  ;; One clip.exe at a time, so an older copy can never land after a newer.
  (if (my/wsl-clip-busy-p)
      (setq my/wsl-clip-pending text)
    (my/wsl-clip-send text)))

;; %% paste

(defconst my/wsl-clip-reader-script
  (concat
   "while ($null -ne ($id = [Console]::In.ReadLine())) {"
   " try { $t = [string](Get-Clipboard -Raw -ErrorAction Stop);"
   " $r = [Convert]::ToBase64String([Text.Encoding]::UTF8.GetBytes($t)) }"
   " catch { $r = '!' };"
   " [Console]::Out.WriteLine($id + ' ' + $r) }")
  "PowerShell loop answering each request id with the clipboard in base64.")

(defvar my/wsl-clip-reader nil
  "The PowerShell process that reads the Windows clipboard.")
(defvar my/wsl-clip-request 0
  "Id of the last request sent to `my/wsl-clip-reader'.")

(defun my/wsl-clip-start-reader ()
  "Start `my/wsl-clip-reader'."
  (let ((default-directory "/"))
    (setq my/wsl-clip-reader
          (make-process :name "wsl-clipboard-reader"
                        :buffer (get-buffer-create " *wsl-clipboard-reader*")
                        :command (list my/wsl-clip-powershell
                                       "-NoProfile" "-NonInteractive"
                                       "-Command" my/wsl-clip-reader-script)
                        :connection-type 'pipe :noquery t :coding 'binary
                        :sentinel #'ignore))
    (with-current-buffer (process-buffer my/wsl-clip-reader)
      (erase-buffer))))

(defun my/wsl-clip-ask (timeout)
  "Ask the reader for the clipboard and wait up to TIMEOUT seconds.
Return its reply, or nil if there was none."
  (let ((id (setq my/wsl-clip-request (1+ my/wsl-clip-request)))
        (deadline (+ (float-time) timeout))
        (proc my/wsl-clip-reader)
        reply)
    (process-send-string proc (format "%d\n" id))
    (with-current-buffer (process-buffer proc)
      (while (and (not reply)
                  (process-live-p proc)
                  (> deadline (float-time)))
        (accept-process-output proc (max 0.01 (- deadline (float-time))) nil t)
        (goto-char (point-max))
        ;; The id skips a late reply to an earlier, interrupted request.
        (when (and (eq (char-before) ?\n)
                   (re-search-backward (format "^%d " id) nil t))
          (setq reply (string-trim (buffer-substring-no-properties
                                    (match-end 0) (line-end-position))))
          (erase-buffer))))
    reply))

(defun my/wsl-clip-read ()
  "Return the text on the Windows clipboard, or nil if it holds none."
  (let ((tries 2) reply)
    ;; A reader that died or hangs, say after a suspend, is replaced once.
    (while (and (not reply) (> tries 0))
      (setq tries (1- tries)
            reply (ignore-errors
                    (if (process-live-p my/wsl-clip-reader)
                        (my/wsl-clip-ask 2.0)
                      (my/wsl-clip-start-reader)
                      (my/wsl-clip-ask 5.0))))
      (when (and (not reply) my/wsl-clip-reader)
        (delete-process my/wsl-clip-reader)))
    (cond
     ((or (null reply) (string= reply "!"))
      (message "Could not read the Windows clipboard")
      nil)
     ((string= reply "") nil)
     (t (string-replace
         "\r\n" "\n"
         (string-remove-prefix
          "\ufeff" (decode-coding-string (base64-decode-string reply)
                                         'utf-8-unix)))))))

(defun my/wsl-clip-paste ()
  "Return clipboard text copied in another program since the last look."
  ;; While a copy of ours is on its way, the kill ring is the newer one.
  (unless (my/wsl-clip-busy-p)
    (let ((text (my/wsl-clip-read)))
      (unless (or (null text)
                  (and my/wsl-clip-last
                       (string= text (string-replace "\r\n" "\n"
                                                     my/wsl-clip-last))))
        (setq my/wsl-clip-last text)))))

(when my/wsl-p
  (if (and my/wsl-clip-exe my/wsl-clip-powershell)
      (setq interprogram-cut-function #'my/wsl-clip-copy
            interprogram-paste-function #'my/wsl-clip-paste)
    (display-warning
     'wsl-clipboard
     "clip.exe or powershell.exe not found: no copy and paste with Windows")))
