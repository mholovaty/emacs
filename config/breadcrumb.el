;; breadcrumb.el  -*- lexical-binding: t; -*-
;; One header-line navigation bar for every language:
;;
;;   pkg > draw > draw.py > Canvas > render
;;
;; Go draws it with lsp-mode's own breadcrumb (lsp-headerline); Python and
;; C/C++ (eglot) with the `breadcrumb' package, restyled here to look and
;; click like the Go one.  On top of both, PyCharm-style popups:
;;
;;   mouse-1 on a folder/file  popup of its siblings: open a file, drill into
;;                             a folder (or ../), [Open in Dired], [Reveal in NeoTree]
;;   mouse-2 on a folder/file  that folder in Dired, other window
;;   mouse-1 on a symbol       go to it
;;   mouse-2 on a symbol       narrow to it (again: widen)
;;
;; Keyboard counterparts, via M-x: `breadcrumb-jump' (pick any symbol of
;; the file), `my/breadcrumb-browse-here' (the folder popup in the minibuffer).

;; %% faces (lsp-headerline's look)
(defface my/breadcrumb-path-face '((t :inherit font-lock-string-face))
  "Folder and file crumbs.")
(defface my/breadcrumb-symbol-face '((t :inherit font-lock-doc-face :weight bold))
  "Symbol crumbs.")
(defface my/breadcrumb-separator-face '((t :inherit shadow :height 0.8))
  "The > between crumbs.")

;; %% eglot modes: the breadcrumb package
(use-package breadcrumb
  :hook ((python-mode python-ts-mode
          c-mode c-ts-mode c++-mode c++-ts-mode) . breadcrumb-local-mode)
  :config
  (setq breadcrumb-project-max-length 0.5
        breadcrumb-imenu-max-length 0.4
        breadcrumb-project-crumb-separator " > "
        breadcrumb-imenu-crumb-separator " > "
        breadcrumb-idle-time 0.5)
  ;; The package colours separators with these two faces; crumbs get their
  ;; own faces in the advices below
  (set-face-attribute 'breadcrumb-face nil :inherit 'my/breadcrumb-separator-face)
  (set-face-attribute 'breadcrumb-project-crumbs-face nil :inherit 'my/breadcrumb-separator-face)
  (advice-add 'breadcrumb--format-project-node :around #'my/breadcrumb--project-node)
  (advice-add 'breadcrumb--format-ipath-node :around #'my/breadcrumb--symbol-node)
  (advice-add 'breadcrumb--project-crumbs-1 :filter-return #'cdr) ; no project name, as in Go
  (advice-add 'breadcrumb--header-line :override #'my/breadcrumb--header-line))

(defun my/breadcrumb--header-line ()
  "Path and symbol crumbs joined by the same > (the package uses \" : \")."
  (mapconcat #'identity
             (seq-remove #'seq-empty-p (list (breadcrumb-project-crumbs)
                                             (breadcrumb-imenu-crumbs)))
             (propertize " > " 'face 'my/breadcrumb-separator-face)))

(defun my/breadcrumb--project-node (orig p more root path)
  "Folder/file crumb P: Go's face, sibling popup on mouse-1, Dired on mouse-2."
  (let* ((crumb (funcall orig p more root path))
         (full (expand-file-name path root)))
    (add-text-properties 0 (length crumb)
                         (list 'face 'my/breadcrumb-path-face
                               'keymap (my/breadcrumb--path-keymap
                                        (file-name-parent-directory full)
                                        (file-name-directory full))
                               'help-echo (my/breadcrumb--path-help p))
                         crumb)
    crumb))

(defun my/breadcrumb--symbol-node (orig p more)
  "Symbol crumb P: Go's face; go to it on mouse-1, narrow on mouse-2."
  (let ((crumb (funcall orig p more))
        (region (breadcrumb--region p)))
    (put-text-property 0 (length crumb) 'face 'my/breadcrumb-symbol-face crumb)
    ;; Without a region (no LSP symbols yet) keep the package's click: a symbol list
    (when region
      (add-text-properties 0 (length crumb)
                           (list 'keymap (my/breadcrumb--symbol-keymap region)
                                 'help-echo (format "mouse-1: go to '%s'\nmouse-2: narrow to '%s' (again: widen)" p p))
                           crumb))
    crumb))

(defun my/breadcrumb--symbol-keymap (region)
  "Keymap: mouse-1 goes to REGION's start, mouse-2 toggles narrowing to it."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1]
      (lambda (event)
        (interactive "e")
        (select-window (posn-window (event-start event)))
        (breadcrumb--goto (selected-window) (car region))))
    (define-key map [header-line mouse-2]
      (lambda (event)
        (interactive "e")
        (select-window (posn-window (event-start event)))
        (if (and (= (point-min) (car region)) (= (point-max) (cdr region)))
            (widen)
          (narrow-to-region (car region) (cdr region)))))
    map))

;; %% Go: lsp-mode's breadcrumb, popup added
;; No red/yellow error and warning colouring of folders, file and symbols
(setq lsp-headerline-breadcrumb-enable-diagnostics nil)
(with-eval-after-load 'lsp-headerline
  (advice-add 'lsp-headerline--directory-with-action :around #'my/lsp-headerline--folder)
  (advice-add 'lsp-headerline--build-file-string :filter-return #'my/lsp-headerline--file))

(defun my/lsp-headerline--folder (orig full-path name)
  "Folder segment: sibling popup on mouse-1, Dired in other window on mouse-2."
  (let ((segment (funcall orig full-path name))
        (dir (file-name-as-directory full-path)))
    (add-text-properties 0 (length segment)
                         (list 'local-map (my/breadcrumb--path-keymap
                                           (file-name-parent-directory dir) dir)
                               'help-echo (my/breadcrumb--path-help name))
                         segment)
    segment))

(defun my/lsp-headerline--file (segment)
  "File segment (not clickable in lsp-mode): the same popup as folders."
  (when-let* ((file (buffer-file-name))
              (dir (file-name-directory file))
              ((not (string-empty-p segment))))
    (add-text-properties 0 (length segment)
                         (list 'local-map (my/breadcrumb--path-keymap dir dir)
                               'mouse-face 'header-line-highlight
                               'help-echo (my/breadcrumb--path-help (file-name-nondirectory file)))
                         segment))
  segment)

;; %% sibling popup
(defun my/breadcrumb--path-help (name)
  "Tooltip for path crumb NAME."
  (format "mouse-1: files next to '%s'\nmouse-2: Dired, other window" name))

(defun my/breadcrumb--path-keymap (dir dired-dir)
  "Keymap: mouse-1 pops up DIR's entries, mouse-2 opens DIRED-DIR in Dired."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1]
      (lambda (event) (interactive "e") (my/breadcrumb-browse dir event)))
    (define-key map [header-line mouse-2]
      (lambda (event)
        (interactive "e")
        (select-window (posn-window (event-start event)))
        (dired-other-window dired-dir)))
    map))

(defun my/breadcrumb--hidden-p (name)
  "Non-nil if directory entry NAME should stay out of the menu."
  (or (string-prefix-p "." name)
      (string-suffix-p ".pyc" name)
      (and (boundp 'neo-hidden-regexp-list)
           (seq-some (lambda (re) (string-match-p re name)) neo-hidden-regexp-list))))

(defun my/breadcrumb--items (dir current)
  "Menu items (LABEL . (KIND . PATH)) for DIR.
CURRENT, the visited file, gets a mark."
  (let ((parent (file-name-parent-directory dir))
        dirs files)
    (dolist (name (directory-files dir nil directory-files-no-dot-files-regexp))
      (unless (my/breadcrumb--hidden-p name)
        (let ((path (expand-file-name name dir)))
          (if (file-directory-p path)
              (push (cons (concat name "/") (cons 'dir (file-name-as-directory path))) dirs)
            (push (cons (if (equal path current) (concat "• " name) name)
                        (cons 'file path))
                  files)))))
    (append (and parent (list (cons "../" (cons 'dir parent))))
            (nreverse dirs)
            (nreverse files)
            (list (cons "[Open in Dired]" (cons 'dired dir))
                  (cons "[Reveal in NeoTree]" (cons 'neotree dir))))))

(defun my/breadcrumb--choose (dir current event)
  "Let the user pick an item of DIR: popup menu at EVENT, else minibuffer."
  (let ((items (my/breadcrumb--items dir current))
        (title (abbreviate-file-name dir)))
    (if event
        (x-popup-menu event (list title (cons title items)))
      (cdr (assoc (completing-read
                   (format "%s: " title)
                   (lambda (str pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity))
                       (complete-with-action action items str pred)))
                   nil t)
                  items)))))

(defun my/breadcrumb-browse (dir &optional event)
  "Browse DIR from a menu at mouse EVENT, else the minibuffer.
Picking a directory drills down into it."
  (when event
    (select-window (posn-window (event-start event))))
  (let ((current (buffer-file-name))
        choice)
    (while (eq (car (setq choice (my/breadcrumb--choose dir current event))) 'dir)
      (setq dir (cdr choice)))
    (pcase choice
      (`(file . ,file) (find-file file))
      (`(dired . ,d) (dired d))
      (`(neotree . ,d)
       (let ((root (when-let* ((proj (project-current))) (project-root proj))))
         (neotree-find (or current d) root))))))

(defun my/breadcrumb-browse-here ()
  "Browse the files of the current buffer's directory."
  (interactive)
  (my/breadcrumb-browse default-directory))
