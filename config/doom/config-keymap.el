;;; config-keymap.el --- personal keymap refresher + dashboard hints -*- lexical-binding: t; -*-

(require 'seq)

;; Keep one compact, human-readable inventory for the help buffer and dashboard.
;; Private layers can append machine- or profile-specific groups through
;; `my/keymap-refresher-extra-groups'.
(defconst my/keymap-refresher-groups
  '(("Hosts"
     ("SPC o h f" "Remote files through TRAMP")
     ("SPC o h t" "Persistent tmux terminal (batteries included)"))
    ("Terminals and tools"
     ("SPC o t / T" "Toggle / create Ghostel terminal")
     ("SPC o D" "Docker dashboard for the active context")
     ("SPC o p / P" "New agent session / agent session with prompt")
     ("SPC o l" "LLM and gptel commands")
     ("C-c l" "LLM map without the leader"))
    ("Projects"
     ("SPC p ?" "Project TLDR")
     ("SPC p t" "Run project tests")
     ("SPC p n" "Create a Python project"))
    ("Toggles"
     ("SPC t t" "Toggle dashboard")
     ("SPC t f / F" "Reuse / choose a font preset")
     ("SPC t r" "Switch Org-roam context"))
    ("Help"
     ("SPC h d D l" "Look up DevDocs")
     ("SPC h d D i/u/b" "Install / update / browse DevDocs")
     ("SPC h d k" "Show this refresher"))
    ("Mode-local (SPC m)"
     ("Org: m / D" "Org-roam / diagrams")
     ("Org, Markdown: M / v" "Render Mermaid / pristine view")
     ("Python: e / r / t / n" "Evaluate / REPL / tests / create")
     ("JSON: q / v / V" "jq / preview / export")))
  "Public personal-key groups shown by `my/keymap-refresher'.")

(defvar my/keymap-refresher-extra-groups nil
  "Extra key groups supplied by optional private configuration layers.")

(defun my/keymap-refresher-register-group (group)
  "Register private keymap refresher GROUP, replacing its matching title."
  (setq my/keymap-refresher-extra-groups
        (append
         (seq-remove (lambda (existing)
                       (equal (car existing) (car group)))
                     my/keymap-refresher-extra-groups)
         (list group))))

(defun my/keymap-refresher ()
  "Show a compact inventory of personal Doom keybindings."
  (interactive)
  (with-help-window "*Personal keymap*"
    (with-current-buffer standard-output
      (princ (propertize "Personal Doom keymap\n" 'face '(:weight bold :height 1.25)))
      (princ "Press a prefix and pause for Which-Key; SPC m means the current mode.\n\n")
      (dolist (group (append my/keymap-refresher-groups
                             my/keymap-refresher-extra-groups))
        (princ (propertize (car group) 'face 'bold))
        (princ "\n")
        (dolist (entry (cdr group))
          (princ (format "  %-18s %s\n" (car entry) (cadr entry))))
        (princ "\n")))))

(defun my/dashboard-widget-keymap-refresher ()
  "Show high-value personal prefixes on Doom's dashboard."
  (insert "\n")
  (+dashboard-insert
   (with-temp-buffer
     (insert-text-button
      "Personal shortcuts"
      'action (lambda (_) (my/keymap-refresher))
      'follow-link t
      'face '+dashboard-menu-title
      'help-echo "Open the personal keymap refresher")
     (insert "  " (propertize "SPC h d k" 'face '+dashboard-menu-desc))
     (buffer-string))
   (propertize
    "SPC o h  hosts    SPC o l  LLM    SPC h d D  DevDocs    SPC t t  toggles"
    'face '+dashboard-loaded)))

;; Extend Doom's help map without replacing its default SPC h bindings.
(define-key help-map (kbd "d k") '("Personal keymap" . my/keymap-refresher))
(map! :leader :desc "help" "h" help-map)

;; Insert the hint immediately after Doom's normal short menu while preserving
;; any other dashboard widgets a profile may have installed.
(when (boundp '+dashboard-functions)
  (setq +dashboard-functions
        (delq #'my/dashboard-widget-keymap-refresher +dashboard-functions))
  (let ((tail (memq #'+dashboard-widget-shortmenu +dashboard-functions)))
    (if tail
        (setcdr tail (cons #'my/dashboard-widget-keymap-refresher (cdr tail)))
      (setq +dashboard-functions
            (append +dashboard-functions
                    '(my/dashboard-widget-keymap-refresher))))))

(provide 'config-keymap)
;;; config-keymap.el ends here
