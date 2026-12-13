;; Optional: load other packages before eglot to enable eglot integrations.  -*- lexical-binding: nil; -*-

(defun eglot-format-buffer-on-save ()
  (add-hook 'before-save-hook #'eglot-format-buffer -10 t))

(use-package eglot
  :straight (:type built-in)

  :custom (eglot-ignored-server-capabilities '(:documentHighlightProvider))
  (eglot-report-progress nil)

  :config
  (setq-default eglot-workspace-configuration
                '(
                  :jedi-language-server (
                                         :jediSettings (
                                                        :autoImportModules ["numpy" "pandas"]))
                  :pylsp (
                          :configurationSources ["flake8"]
                          :plugins (
                                    :jedi_completion (:include_params t
                                                                      :fuzzy t)
                                    :pylint (:enabled :json-false)
                                    :pyflakes (:enabled :json-false)
                                    :flake8 (:enabled :json-false
                                                      :maxLineLength 88)
                                    :ruff (:enabled t
                                                    :lineLength 88)
                                    :pydocstyle (:enabled t
                                                          :convention "numpy")
                                    :yapf (:enabled :json-false)
                                    :autopep8 (:enabled :json-false)
                                    :black (:enabled t
                                                     :line_length 88
                                                     :cache_config t)))
                  :gopls (
                          :usePlaceholders t
                          :staticcheck t
                          :matcher "CaseSensitive")))

  (add-to-list 'eglot-server-programs
               '((python-base-mode :language-id python) . ("ty" "server")))
  (add-to-list 'eglot-server-programs
               '((nim-mode :language-id nim) . ("nimlangserver")))
  :hook
  (python-base-mode . superword-mode)
  (python-base-mode . hs-minor-mode)
  (python-base-mode . (lambda () (set-fill-column 88)))
  ((c-ts-mode go-ts-mode nim-mode python-base-mode zig-mode) . eglot-ensure)
  ((c-ts-mode go-ts-mode nim-mode python-base-mode zig-mode) . eglot-format-buffer-on-save))

(use-package flycheck)

(provide 'init-eglot)
