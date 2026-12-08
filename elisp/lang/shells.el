;;; shells.el --- Configuration Emacs -*- lexical-binding: t; elisp-autofmt-load-packages-local: ("use-package" "use-package-core"); -*-
;;; My personnal shell modes

(use-package
 sh-mode
 :ensure nil
 :mode (("\\.sh\\'" . sh-mode) ("\\.bash\\'" . sh-mode))
 :init
 (setq
  sh-indentation 2
  sh-basic-offset 2
  indent-tabs-mode nil)
 :hook (sh-mode . (lambda () (setq-local indent-tabs-mode nil))))
