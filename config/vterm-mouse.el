;; Mouse wheel for programs in vterm  -*- lexical-binding: t -*-
;;
;; A program that wants the mouse (Claude Code, htop, vim with mouse=a) asks
;; the terminal for it with mode 1006 (SGR mouse reports) and drops it at exit.
;; vterm does not pass this on to Emacs, so its output is watched for it.  Such
;; a program gets the wheel; all others, and copy mode, keep the normal Emacs
;; scrolling.
;;
;; M-x my/vterm-mouse-mode turns it off and on.  To keep it off for good, remove
;; the last line of this file.

(defvar vterm--process)
(defvar vterm-mode-map)

(defvar-local my/vterm-mouse-p nil
  "Non-nil while the program in this vterm asks for the mouse.")
(defvar-local my/vterm-mouse-rest ""
  "Start of a mode code cut off at the end of the last output.")

(defun my/vterm-watch-mouse (process output)
  "Note in the buffer of PROCESS whether OUTPUT turns the mouse on or off."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((text (concat my/vterm-mouse-rest output))
            (pos 0))
        (while (string-match "\e\\[\\?\\([0-9;]+\\)\\([hl]\\)" text pos)
          (setq pos (match-end 0))
          (let ((on (equal (match-string 2 text) "h")))
            (when (member "1006" (split-string (match-string 1 text) ";"))
              (setq my/vterm-mouse-p on))))
        (setq my/vterm-mouse-rest
              (if (string-match "\e\\(?:\\[\\(?:\\?[0-9;]*\\)?\\)?\\'" text pos)
                  (match-string 0 text)
                ""))))))

(defun my/vterm-wheel (event)
  "Send the wheel EVENT to a program that asks for it, or scroll the window."
  (interactive "e")
  (let* ((start (event-start event))
         (up (string-match-p "up\\|4" (symbol-name (car event))))
         (cell (posn-col-row start)))
    (with-current-buffer (window-buffer (posn-window start))
      (if my/vterm-mouse-p
          (process-send-string vterm--process
                               (format "\e[<%d;%d;%dM" (if up 64 65)
                                       (1+ (car cell)) (1+ (cdr cell))))
        (mwheel-scroll event)))))

(define-minor-mode my/vterm-mouse-mode
  "Give the mouse wheel to programs in vterm that ask for the mouse.
Turning it off only gives the wheel back to Emacs.  The output is still
watched, so a running program is known when the mode is turned on again."
  :global t
  :group 'vterm
  (require 'vterm)
  (advice-add 'vterm--filter :before #'my/vterm-watch-mouse)
  (dolist (key '([wheel-up] [wheel-down] [mouse-4] [mouse-5]))
    (if my/vterm-mouse-mode
        (define-key vterm-mode-map key #'my/vterm-wheel)
      (define-key vterm-mode-map key nil t))))

(with-eval-after-load 'vterm (my/vterm-mouse-mode 1))
