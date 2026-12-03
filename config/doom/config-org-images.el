;;; config-org-images.el -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function w32-shell-execute "w32fns.c" (operation document &optional parameters show-flag))
(defvar md-mermaid-live--overlays)

(defvar my/org-image-resize-timer nil)
(defvar-local my/image-preview-last-window-width nil)
(defvar-local my/org-image-startup-pending nil)

(defun my/org-image-narrower-window (window other)
  "Return the narrower of WINDOW and OTHER, which may be nil."
  (if (and other (<= (window-body-width other t) (window-body-width window t)))
      other
    window))

(defun my/image-preview-width (width &optional raster)
  "Reserve margins in text area WIDTH and cap RASTER previews at 1600 pixels."
  (let ((available (max 1 (floor (* width 0.95)))))
    (if raster (min available 1600) available)))

(defun my/image-preview-window (buffer)
  "Return BUFFER's narrowest visible graphical window."
  (cl-loop with narrowest
           for window in (get-buffer-window-list buffer nil 'visible)
           when (display-graphic-p (window-frame window))
           do (setq narrowest (my/org-image-narrower-window window narrowest))
           finally return narrowest))

(defun my/image-preview-width-property (image)
  "Return the width property to use when fitting IMAGE."
  (if (or (eq (image-property image :type) 'svg)
          (when-let* ((file (image-property image :file)))
            (string-match-p "\\.svgz?\\'" (downcase file))))
      :width
    :max-width))

(defvar my/org-image-mouse-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'my/org-image-open-at-mouse)
    (define-key map [down-mouse-3] #'my/org-image-menu-at-mouse)
    (define-key map [mouse-3] #'ignore)
    map))

(defun my/image-create-native-svg-a (create file type data-p &rest properties)
  "Use native SVG for local FILE even when a caller requests ImageMagick."
  (apply create file
         (if (and (eq type 'imagemagick) (not data-p)
                  (stringp file) (not (file-remote-p file))
                  (string-match-p "\\.svgz?\\'" (downcase file))
                  (image-type-available-p 'svg))
             'svg
           type)
         data-p properties))

(defun my/org-image-preview-file-a (preview overlay path link)
  "Fit Org's file PREVIEW in OVERLAY for PATH and LINK."
  (let* ((type (org-element-property :type link))
         (file-link (member type '("file" "attachment" "download")))
         (buffer (current-buffer))
         (window (my/image-preview-window buffer)))
    (with-selected-window (or window (selected-window))
      (with-current-buffer buffer
        (let* ((window-width (window-body-width nil t))
               (org-image-max-width
                (my/image-preview-width window-width t)))
          (when (funcall preview overlay path link)
            (let* ((image (overlay-get overlay 'display))
                   (file (image-property image :file))
                   (width (image-property image :width))
                   (paragraph (org-element-lineage link 'paragraph)))
              (overlay-put overlay 'my/org-image-width-link (and width link))
              (overlay-put overlay 'my/org-image-native-width
                           (and (org-element-property :attr_org paragraph)
                                (equal (org-export-read-attribute :attr_org paragraph :width)
                                       "t")))
              (let ((property (cond (width :width)
                                    ((overlay-get overlay 'my/org-image-native-width) :max-width)
                                    (t (my/image-preview-width-property image)))))
                (overlay-put overlay 'my/image-preview-fit property)
                (when (eq property :width)
                  (setf (image-property image :max-width) nil)))
              (my/image-preview-refit-overlay overlay window-width)
              (unless (eq image (overlay-get overlay 'display))
                (image-flush (overlay-get overlay 'display) t))
              (when (and file-link file (not (file-remote-p file)))
                (set-keymap-parent my/org-image-mouse-map image-map)
                (overlay-put overlay 'my/org-image-file file)
                (overlay-put overlay 'keymap my/org-image-mouse-map)
                (overlay-put overlay 'mouse-face 'highlight)
                (overlay-put overlay 'help-echo "mouse-1: open externally, mouse-3: image actions")))
            t))))))

(defun my/image-preview-refit-overlay (overlay window-width)
  "Refit OVERLAY to WINDOW-WIDTH pixels, or recompute its explicit Org width."
  (let* ((link (overlay-get overlay 'my/org-image-width-link))
         (property (overlay-get overlay 'my/image-preview-fit))
         (old-image (overlay-get overlay 'display))
         (raster (if (or link (overlay-get overlay 'my/org-image-native-width))
                     (eq (my/image-preview-width-property old-image) :max-width)
                   (eq property :max-width)))
         (available (my/image-preview-width
                     window-width raster))
         (markdown-limit (overlay-get overlay 'my/markdown-image-max-width))
         (width (if link
                    (min available
                         (or (save-excursion
                               (goto-char (overlay-start overlay))
                               (org-display-inline-image--width link))
                             available))
                  (if markdown-limit (min available markdown-limit) available))))
    (unless (equal width (image-property old-image property))
      (let ((image (copy-tree old-image))
            (padding (overlay-get overlay 'before-string)))
        (setf (image-property image property) width)
        (overlay-put overlay 'display image)
        (when padding
          ;; Org's centering and right alignment reference the image descriptor.
          (let ((display (get-text-property 0 'display padding)))
            (overlay-put overlay 'before-string
                         (propertize padding 'display
                                     (cl-subst image old-image display :test #'eq)))))))))

(defun my/markdown-fit-inline-images-a (&rest _)
  "Fit Markdown's inline image overlays after Markdown creates them."
  (let* ((window (or (my/image-preview-window (current-buffer)) (selected-window)))
         (width (window-body-width window t)))
    (save-excursion
      (save-restriction
        (widen)
        (dolist (overlay markdown-inline-image-overlays)
          (when (overlay-buffer overlay)
            (let* ((image (overlay-get overlay 'display))
                   (property (my/image-preview-width-property image)))
              (setf (image-property image :scale) 1)
              (when (eq property :width)
                (setf (image-property image :max-width) nil))
              (overlay-put overlay 'my/image-preview-fit property)
              (overlay-put overlay 'my/markdown-image-max-width (car markdown-max-image-size))
              (goto-char (overlay-start overlay))
              (when (and (looking-back "^[ \t]*" (line-beginning-position))
                         (progn (goto-char (overlay-end overlay))
                                (looking-at-p "[ \t]*$")))
                (overlay-put overlay 'before-string
                             (propertize " " 'display
                                         `(space :align-to (- center (0.5 . ,image))))))
              (my/image-preview-refit-overlay overlay width))))))))

(defun my/mermaid-fit-preview (overlay file window-width)
  "Fit a Markdown Mermaid preview from FILE in OVERLAY to WINDOW-WIDTH."
  (let ((width (my/image-preview-width window-width t)))
    (unless (equal (list file width) (overlay-get overlay 'my/mermaid-display-size))
      (when-let* ((image (create-image file nil nil :scale 1 :max-width width)))
        (overlay-put overlay 'after-string
                     (concat "\n"
                             (propertize " " 'display
                                         `(space :align-to (- center (0.5 . ,image))))
                             (propertize " " 'display image) "\n"))
        (overlay-put overlay 'my/mermaid-display-size (list file width))))))

(defun my/org-image-refit-visible ()
  "Fit Org and Markdown previews to each buffer's narrowest visible GUI window."
  (setq my/org-image-resize-timer nil)
  (let ((windows (make-hash-table :test #'eq)))
    (dolist (frame (visible-frame-list))
      (when (display-graphic-p frame)
        (dolist (window (window-list frame 'nomini))
          (let ((buffer (window-buffer window)))
            (with-current-buffer buffer
              (when (or (and (derived-mode-p 'org-mode)
                             (or org-link-preview-overlays my/org-image-startup-pending))
                        (bound-and-true-p markdown-inline-image-overlays)
                        (bound-and-true-p md-mermaid-live-mode))
                (puthash buffer
                         (my/org-image-narrower-window window (gethash buffer windows))
                         windows)))))))
    (maphash
     (lambda (_buffer window)
       (with-selected-window window
         (when my/org-image-startup-pending
           (setq my/org-image-startup-pending nil)
           (unless org-link-preview-overlays
             (org-link-preview-region)))
         (let ((width (window-body-width window t)))
           (unless (equal width my/image-preview-last-window-width)
             (setq my/image-preview-last-window-width width)
             (save-restriction
               (widen)
               (dolist (overlay (delete-dups
                                 (append (bound-and-true-p org-link-preview-overlays)
                                         (bound-and-true-p markdown-inline-image-overlays)
                                         nil)))
                 (when (and (overlay-buffer overlay)
                            (overlay-get overlay 'my/image-preview-fit))
                   (my/image-preview-refit-overlay overlay width)))
               (when (bound-and-true-p md-mermaid-live-mode)
                 (dolist (overlay md-mermaid-live--overlays)
                   (when-let* (((overlay-buffer overlay))
                               (file (overlay-get overlay 'md-mermaid-file)))
                     (my/mermaid-fit-preview overlay file width)))))))))
     windows)))

(defun my/org-image-schedule-refit (&optional _frame)
  "Debounce preview updates while windows or frames are changing."
  (when (timerp my/org-image-resize-timer)
    (cancel-timer my/org-image-resize-timer))
  (setq my/org-image-resize-timer
        (run-with-timer 0.2 nil #'my/org-image-refit-visible)))

(defun my/org-image-defer-headless-startup ()
  "Defer startup previews until a graphical client shows this Org buffer."
  (when (and (daemonp) (not (display-graphic-p))
             org-startup-with-link-previews (not org-inhibit-startup))
    (setq my/org-image-startup-pending t)))

(defun my/org-image-refresh-after-babel ()
  "Rebuild native link previews after Babel replaces a result."
  (when (and (derived-mode-p 'org-mode)
             (not (bound-and-true-p org-export-current-backend))
             (not (string-prefix-p " *temp" (buffer-name))))
    (org-link-preview-region nil t)))

(defun my/org-image-at-mouse (event)
  "Return the local image overlay beneath mouse EVENT."
  (let* ((position (event-start event))
         (window (posn-window position))
         (point (posn-point position))
         (overlay (and (window-live-p window) (integer-or-marker-p point)
                       (cdr (get-char-property-and-overlay
                             point 'my/org-image-file window)))))
    (or overlay (user-error "No local Org image at this position"))))

(defun my/org-image-open-file (file &optional reveal)
  "Open FILE with the desktop's default application, or REVEAL it."
  (unless (file-exists-p file)
    (user-error "Image file no longer exists: %s" file))
  ;; Launch locally even when the clicked window is not selected.
  (let ((default-directory (file-name-directory file)))
    (pcase system-type
      ('darwin
       (apply #'start-process "org-image-open" nil "open"
              (if reveal (list "-R" file) (list file))))
      ('windows-nt
       (if reveal
           (w32-shell-execute "open" "explorer.exe"
                              (format "/select,\"%s\"" (subst-char-in-string ?/ ?\\ file)))
         (w32-shell-execute "open" (convert-standard-filename file))))
      (_ (start-process "org-image-open" nil "xdg-open"
                        (if reveal default-directory file))))))

(defun my/org-image-open-at-mouse (event)
  "Open the original local image beneath EVENT in the default viewer."
  (interactive "e")
  (my/org-image-open-file (overlay-get (my/org-image-at-mouse event) 'my/org-image-file)))

(defun my/org-image-menu-at-mouse (event)
  "Show actions for the local image beneath EVENT."
  (interactive "e")
  (let* ((overlay (my/org-image-at-mouse event))
         (file (overlay-get overlay 'my/org-image-file))
         (action (x-popup-menu
                  event '("Org image"
                          ("Org image"
                           ("Open externally" . open)
                           ("Copy image path" . copy)
                           ("Reveal in file manager" . reveal)
                           ("Refresh image preview" . refresh))))))
    (pcase action
      ('open (my/org-image-open-file file))
      ('copy (kill-new file) (message "Copied image path: %s" file))
      ('reveal (my/org-image-open-file file t))
      ('refresh
       (when (overlay-buffer overlay)
         (clear-image-cache file)
         (force-window-update (overlay-buffer overlay)))))))

(with-eval-after-load 'org
  (advice-add #'org-link-preview-file :around #'my/org-image-preview-file-a)
  (add-hook 'org-mode-hook #'my/org-image-defer-headless-startup)
  ;; Doom's older Babel hook uses a second preview path and adds duplicate
  ;; overlays after the native link-preview refresh.
  (remove-hook 'org-babel-after-execute-hook
               #'+org-redisplay-inline-images-in-babel-result-h)
  (remove-hook 'org-babel-after-execute-hook
               #'my/org-babel-redisplay-inline-images)
  (add-hook 'org-babel-after-execute-hook
            #'my/org-image-refresh-after-babel 100))

(with-eval-after-load 'markdown-mode
  (advice-add #'markdown-display-inline-images :after #'my/markdown-fit-inline-images-a))

(with-eval-after-load 'image
  (advice-add #'create-image :around #'my/image-create-native-svg-a))

(add-hook 'window-size-change-functions #'my/org-image-schedule-refit)
(add-hook 'window-state-change-functions #'my/org-image-schedule-refit)
(add-hook 'delete-frame-functions #'my/org-image-schedule-refit)
