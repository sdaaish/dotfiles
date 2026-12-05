;;; INIT-EXEC-PATH --- Summary  -*- lexical-binding: nil; -*-
;;
;; Author: Stig Dahl
;; Created: 2025-02-05
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change log:
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

;; Load variables from shell
(use-package exec-path-from-shell
  :if
  (or (memq window-system '(mac ns x pgtk))
      (unless (memq system-type '(ms-dos windows-nt))))

  :custom (exec-path-from-shell-arguments '("-l"))

  :config
  (progn (dolist (var '("SSH_AUTH_SOCK" "SSH_AGENT_PID" "GPG_AGENT_INFO" "LANG" "LC_CTYPE" "GOPATH"))
           (add-to-list 'exec-path-from-shell-variables var))
         (exec-path-from-shell-initialize)))


(provide 'init-exec-path)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-exec-path.el ends here
