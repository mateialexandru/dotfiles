;;; doom-upgrade.el --- Safe unattended Straight reconciliation -*- lexical-binding: t; -*-

(defvar my/doom-straight-reconciliations nil)

(defun my/doom-straight-safe-popup (original prompt actions)
  "Resolve safe unattended package actions, or fail instead of retrying."
  (if (and noninteractive
           (bound-and-true-p doom-cli--context)
           (get! :suppress-prompts?))
      (let ((action
             (cl-find-if
              (lambda (action)
                (and (member (car action) '("c" "f"))
                     (stringp (nth 1 action))
                     (string-match-p
                      "\\`\\(?:Checkout \"\\|Attach HEAD to \"\\|Create pointing at \"\\|Fast-forward \"\\)"
                      (nth 1 action))))
              actions)))
        (unless action
          (user-error "Package reconciliation requires review: %s" prompt))
        (when (member prompt my/doom-straight-reconciliations)
          (user-error "Package reconciliation made no progress: %s" prompt))
        (push prompt my/doom-straight-reconciliations)
        (message "Package reconciliation: %s; %s" prompt (nth 1 action))
        (funcall (nth 2 action)))
    (funcall original prompt actions)))

(advice-add 'straight--popup-raw :around #'my/doom-straight-safe-popup)
