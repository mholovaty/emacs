;; Clipboard for Wayland (pgtk) Emacs under WSLg.
;;
;; Works around two defects in WSLg's compositor (Microsoft's fork of
;; Weston 9), seen with WSLg 1.0.79, GTK 3.24.52 and Emacs 30.2.
;;
;; 1. Dropped copies.  GTK 3 stamps a clipboard claim with the serial of the
;;    last key press or click, and withdraws its old claim first.  Weston then
;;    puts its own cached copy back under the old serial and silently ignores
;;    a new claim whose serial is not newer.  So a second copy with no input in
;;    between (key auto-repeat, `kill-whole-line', copies made from Lisp) is
;;    lost.  Windows pastes nothing, and Emacs, never told, goes on believing
;;    it owns the clipboard and answers every yank from its own stale text.
;;    Not reported to WSLg; described for another GTK app in
;;    https://github.com/endavis/gnome-connection-manager/issues/413
;;
;; 2. Crash.  Weston fetches each new Windows clipboard itself.  A Linux app
;;    that reads the clipboard during that fetch aborts Weston (rdpclip.c:967,
;;    assertion `source->data_source_fd == fd'), closing every WSLg GUI app.
;;    https://github.com/microsoft/wslg/issues/1407
;;    Fix, not merged: https://github.com/microsoft/weston-mirror/pull/166
;;
;; The workaround: Emacs never claims the Wayland clipboard.  Copies go to the
;; Windows clipboard through clip.exe, and WSLg mirrors them back to Linux
;; apps.  Yanks read the Wayland clipboard, which is then always the Windows
;; one, and keep off it until a copy of ours has settled.
;;
;; This file can go once WSLg fixes both.
(when (and (eq window-system 'pgtk)
           (getenv "WSL_DISTRO_NAME")
           (executable-find "clip.exe"))

  (defvar my/wsl-clip-own nil
    "Text of the last copy Emacs sent to the Windows clipboard.")
  (defvar my/wsl-clip-foreign nil
    "Last clipboard text handed to the kill ring from another program.")
  (defvar my/wsl-clip-proc nil
    "The clip.exe process delivering a copy, if one is running.")
  (defvar my/wsl-clip-proc-start 0
    "When `my/wsl-clip-proc' was started, as a float time.")
  (defvar my/wsl-clip-pending nil
    "Newest text waiting for `my/wsl-clip-proc' to finish.")
  (defvar my/wsl-clip-settled 0
    "Float time from which the clipboard is safe to read again.")

  (defun my/wsl-clip-send (text)
    "Start a clip.exe that puts TEXT on the Windows clipboard."
    (let ((default-directory "/"))
      (setq my/wsl-clip-proc-start (float-time)
            my/wsl-clip-proc
            (make-process :name "clip.exe" :command '("clip.exe")
                          :connection-type 'pipe :noquery t
                          :coding '(undecided . utf-16le-unix)
                          :sentinel #'my/wsl-clip-sentinel))
      (process-send-string my/wsl-clip-proc text)
      (process-send-eof my/wsl-clip-proc)))

  (defun my/wsl-clip-sentinel (proc _event)
    "Send the next waiting copy once clip.exe PROC has finished."
    (when (and (eq proc my/wsl-clip-proc) (not (process-live-p proc)))
      (setq my/wsl-clip-proc nil)
      (if my/wsl-clip-pending
          (my/wsl-clip-send (prog1 my/wsl-clip-pending
                              (setq my/wsl-clip-pending nil)))
        ;; Leave WSLg time to mirror the new contents back.
        (setq my/wsl-clip-settled (+ (float-time) 0.5)))))

  (defun my/wsl-clip-copy (text)
    "Put TEXT on the Windows clipboard."
    (setq text (substring-no-properties text))
    (setq my/wsl-clip-own text
          my/wsl-clip-foreign nil)
    ;; A clip.exe that hangs must not block copying for good.
    (when (and my/wsl-clip-proc
               (> (- (float-time) my/wsl-clip-proc-start) 5.0))
      (delete-process (prog1 my/wsl-clip-proc (setq my/wsl-clip-proc nil))))
    ;; One clip.exe at a time, so an older copy can never land after a newer.
    (if my/wsl-clip-proc
        (setq my/wsl-clip-pending text)
      (my/wsl-clip-send text)))

  (defun my/wsl-clip-read-windows ()
    "Return the Windows clipboard text by asking PowerShell, or nil."
    (let ((default-directory "/")
          (coding-system-for-read 'utf-8))
      (with-temp-buffer
        (when (eq 0 (ignore-errors
                      (call-process
                       "powershell.exe" nil '(t nil) nil
                       "-NoProfile" "-NonInteractive" "-Command"
                       (concat "[Console]::OutputEncoding = "
                               "New-Object Text.UTF8Encoding $false; "
                               "[Console]::Out.Write((Get-Clipboard -Raw))"))))
          (buffer-string)))))

  (defun my/wsl-clip-read ()
    "Return the text on the system clipboard, or nil if there is none."
    ;; Emacs must not answer from a clipboard it wrongly thinks it owns.
    (when (gui-backend-selection-owner-p 'CLIPBOARD)
      (gui-backend-set-selection 'CLIPBOARD nil))
    ;; Ask only for UTF-8 text: it is the form WSLg already holds, and the
    ;; default STRING request would bring Windows text back in the ANSI codepage.
    (let* ((type 'text/plain\;charset=utf-8)
           ;; The default is to wait forever for a reply.
           (pgtk-selection-timeout 500)
           (targets (ignore-errors
                      (gui-backend-get-selection 'CLIPBOARD 'TARGETS)))
           (text (and (vectorp targets)
                      (seq-position targets type)
                      (ignore-errors (gui-get-selection 'CLIPBOARD type)))))
      ;; WSLg can offer text and then fail to deliver it, and stay that way
      ;; for a while.  Windows itself still has the text.
      (when (and (vectorp targets)
                 (seq-position targets type)
                 (not (and (stringp text) (not (string= text "")))))
        (setq text (my/wsl-clip-read-windows)))
      (when (and (stringp text) (not (string= text "")))
        (string-replace "\r\n" "\n"
                        (string-trim (substring-no-properties text)
                                     "\ufeff" "\0+")))))

  (defun my/wsl-clip-same-p (a b)
    "Non-nil if A and B are the same text, ignoring line-end style."
    (and a b (string= (string-replace "\r\n" "\n" a)
                      (string-replace "\r\n" "\n" b))))

  (defun my/wsl-clip-paste ()
    "Return clipboard text copied in another program since the last look."
    (when (and (not my/wsl-clip-proc)
               (>= (float-time) my/wsl-clip-settled)
               ;; Only a focused frame is offered the clipboard.
               (seq-some (lambda (f) (eq (frame-focus-state f) t)) (frame-list)))
      (let ((text (my/wsl-clip-read)))
        (cond
         ((null text) nil)
         ;; Our own copy, mirrored back by WSLg: the kill ring already has it.
         ((my/wsl-clip-same-p text my/wsl-clip-own) nil)
         ;; Already handed over on an earlier yank.
         ((my/wsl-clip-same-p text my/wsl-clip-foreign) nil)
         (t (setq my/wsl-clip-own nil
                  my/wsl-clip-foreign text)
            text)))))

  (setq interprogram-cut-function #'my/wsl-clip-copy
        interprogram-paste-function #'my/wsl-clip-paste))
