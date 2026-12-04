#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
$temporary = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-doom-upgrade-$([guid]::NewGuid().ToString('N'))"
try {
    $bin = Join-Path $temporary 'bin'
    [void][IO.Directory]::CreateDirectory($bin)
    [IO.File]::WriteAllText((Join-Path $temporary 'doom-straight.el'), @'
;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defvar doom-cli--context '(:suppress-prompts? t))
(defmacro get! (property) `(plist-get doom-cli--context ,property))
(defun straight--popup-raw (&rest _)
  (error "The launcher did not install its package reconciliation policy"))
(provide 'doom-straight)
'@)
    [IO.File]::WriteAllText((Join-Path $bin 'doom'), @'
;;; -*- lexical-binding: t; -*-
(load (expand-file-name "../doom-straight.el" (file-name-directory load-file-name)) nil t)
(let (selected rejected)
  (straight--popup-raw
   "In repository \"fixture\", detached HEAD has diverged from default branch \"main\""
   (list (list "c" "Checkout \"main\"" (lambda () (setq selected t)))))
  (unless selected (error "Safe package checkout was not selected"))
  (condition-case nil
      (straight--popup-raw
       "In repository \"fixture\", has a dirty worktree:"
       (list (list "x" "Discard changes" (lambda () (error "Discarded source changes")))))
    (user-error (setq rejected t)))
  (unless rejected (error "Dirty package source was not rejected")))
(princ "PASS: launcher installs safe package reconciliation before package initialization\n")
(kill-emacs 0)
'@)
    & "$PSScriptRoot\invoke-doom.ps1" -Command doctor -DoomDirectory $temporary -Force
} finally {
    if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Recurse -Force }
}
