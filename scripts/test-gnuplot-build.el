;;; test-gnuplot-build.el --- Gnuplot build patch regressions -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'straight)

(defvar dotfiles-test-gnuplot-recipe)
(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../config/doom/packages.el"
                     (file-name-directory (or load-file-name buffer-file-name))))
  (goto-char (point-min))
  (condition-case nil
      (while t
        (let ((form (read (current-buffer))))
          (cond
           ((and (eq (car-safe form) 'defun)
                 (eq (cadr form) 'straight--build-dotfiles-gnuplot-compat))
            (eval form t))
           ((and (eq (car-safe form) 'package!) (eq (cadr form) 'gnuplot))
            (setq dotfiles-test-gnuplot-recipe
                  (append '(:package "gnuplot" :local-repo "gnuplot"
                            :files ("gnuplot-context.el"))
                          (plist-get (cddr form) :recipe)))))))
    (end-of-file nil)))

(ert-deftest gnuplot-build-patches-copies-before-compilation ()
  (dolist (variant (if (straight--symlinks-are-usable-p)
                      '(("incf" nil) ("cl-incf" nil) ("incf" t) ("cl-incf" t))
                    '(("incf" nil) ("cl-incf" nil))))
    (let* ((root (make-temp-file "gnuplot-build-" t))
           (straight-base-dir root)
           (increment (car variant))
           (straight-use-symlinks (cadr variant))
           (repo (straight--repos-dir "gnuplot"))
           (build (straight--build-dir "gnuplot"))
           (source (expand-file-name "gnuplot-context.el" repo))
           (output (expand-file-name "gnuplot-context.el" build))
           (contents (format ";;; -*- lexical-binding: t; -*-\n(require 'cl-lib)\n(defun dotfiles-test-gnuplot-increment () (let ((i 0)) (%s i)))\n"
                             increment)))
      (unwind-protect
          (progn
            (make-directory repo t)
            (with-temp-file source (insert contents))
            (straight--symlink-package dotfiles-test-gnuplot-recipe)
            (let ((steps (straight--build-steps dotfiles-test-gnuplot-recipe)))
              (should (eq (car steps) 'straight--build-dotfiles-gnuplot-compat))
              (should (memq 'straight--build-compile (cdr steps)))
              (funcall (car steps) dotfiles-test-gnuplot-recipe)
              (funcall (car steps) dotfiles-test-gnuplot-recipe))
            (should-not (file-symlink-p output))
            (should (equal (with-temp-buffer (insert-file-contents source) (buffer-string))
                           contents))
            (with-temp-buffer
              (insert-file-contents output)
              (should (search-forward "(cl-incf i)" nil t))
              (goto-char (point-min))
              (should-not (search-forward "(incf " nil t)))
            (should (byte-compile-file output))
            (load (byte-compile-dest-file output) nil t t)
            (should (= (funcall 'dotfiles-test-gnuplot-increment) 1)))
        (when (fboundp 'dotfiles-test-gnuplot-increment)
          (fmakunbound 'dotfiles-test-gnuplot-increment))
        (delete-directory root t)))))

(ert-deftest gnuplot-build-reports-missing-source ()
  (let* ((root (make-temp-file "gnuplot-missing-" t))
         (straight-base-dir root))
    (unwind-protect
        (should-error (straight--build-dotfiles-gnuplot-compat nil)
                      :type 'file-missing)
      (delete-directory root t))))

(when noninteractive
  (ert-run-tests-batch-and-exit "^gnuplot-build-"))
