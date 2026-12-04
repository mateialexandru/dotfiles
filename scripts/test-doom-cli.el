;;; test-doom-cli.el --- Unattended package reconciliation -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)

(defvar doom-cli--context nil)
(defmacro get! (property) `(plist-get doom-cli--context ,property))
(load (expand-file-name "doom-upgrade.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(ert-deftest doom-cli-reconciles-safe-branch-actions ()
  (dolist (choice '(("c" "Checkout \"main\"")
                    ("c" "Attach HEAD to \"main\"")
                    ("c" "Create pointing at \"origin/main\"")
                    ("f" "Fast-forward \"main\" to \"origin/main\"")))
    (let ((doom-cli--context '(:suppress-prompts? t))
          (my/doom-straight-reconciliations nil)
          selected)
      (my/doom-straight-safe-popup
       (lambda (&rest _) (ert-fail "Unexpected interactive fallback"))
       "In repository \"dirvish\", detached HEAD has diverged from default branch \"main\""
       (list (list "x" "Reset \"main\" to \"HEAD\""
                   (lambda () (ert-fail "Destructive action selected")))
             (append choice (list (lambda () (setq selected t))))))
      (should selected))))

(ert-deftest doom-cli-rejects-destructive-or-unknown-actions ()
  (dolist (description '("Discard changes" "Abort merge" "Reset \"main\" to \"HEAD\""))
    (let ((doom-cli--context '(:suppress-prompts? t))
          (my/doom-straight-reconciliations nil))
      (should-error
       (my/doom-straight-safe-popup
        #'ignore "Package needs review"
        (list (list "c" description
                    (lambda () (ert-fail "Unsafe action selected")))))
       :type 'user-error))))

(ert-deftest doom-cli-bounds-unsuccessful-reconciliation ()
  (let* ((doom-cli--context '(:suppress-prompts? t))
         (my/doom-straight-reconciliations nil)
         (attempts 0)
         (actions (list (list "c" "Checkout \"main\"" (lambda () (cl-incf attempts))))))
    (my/doom-straight-safe-popup #'ignore "Unchanged package state" actions)
    (should-error (my/doom-straight-safe-popup #'ignore "Unchanged package state" actions)
                  :type 'user-error)
    (should (= attempts 1))))

(ert-deftest doom-cli-retains-interactive-prompt-handling ()
  (let ((doom-cli--context '(:suppress-prompts? nil))
        received)
    (my/doom-straight-safe-popup
     (lambda (prompt actions) (setq received (list prompt actions)))
     "Interactive choice" '(("x" "User choice" ignore)))
    (should (equal received '("Interactive choice" (("x" "User choice" ignore)))))))

(when noninteractive
  (ert-run-tests-batch-and-exit "^doom-cli-"))
