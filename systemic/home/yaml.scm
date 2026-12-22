(define-module (systemic home yaml)
  #:use-module (gnu home services)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages tree-sitter)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (systemic home emacs-utils)
  #:use-module (rde home services emacs)
  #:export (systemic-yaml-service-type))

(define packages (list tree-sitter-yaml))

(define emacs-extension
  (emacs-configuration-extension
   (emacs-yaml-mode
    (setopt yaml-indent-offset 2))
   (emacs-apheleia
    (add-hook 'yaml-mode-hook #'apheleia-mode)
    (with-eval-after-load 'apheleia
      (setf (alist-get 'yamlfmt apheleia-formatters) '("yamlfmt" "-in"))
      (setf (alist-get 'yaml-mode apheleia-mode-alist) 'yamlfmt)
      (setf (alist-get 'yaml-ts-mode apheleia-mode-alist) 'yamlfmt)))
   (emacs-sops
    (global-sops-mode 1))))

(define systemic-yaml-service-type
  (service-type
   (name 'systemic-yaml)
   (description "YAML configuration.")
   (default-value #f)
   (extensions
    (list
     (service-extension home-emacs-service-type (const emacs-extension))
     (service-extension home-profile-service-type (const packages))))))
