(defpackage #:template-backend-jinja
  (:use #:cl)
  (:nicknames #:stack-template-jinja)
  (:import-from #:template-protocol
                #:template-syntax #:parse-template #:register-syntax
                #:template-syntax-error)
  (:export
   ;; front end (syntax.lisp)
   #:jinja-syntax #:hf-chat-syntax
   #:jinja-syntax-keyword #:jinja-syntax-trim-blocks #:jinja-syntax-lstrip-blocks
   #:jinja-syntax-keep-trailing-newline #:jinja-syntax-generation-tag
   ;; Python values (values.lisp)
   #:jinja-string #:jinja-namespace #:jinja-namespace-attributes
   #:jinja-buffer
   ;; environments and chat templates (environment.lisp)
   #:make-jinja-environment #:make-hf-chat-environment
   #:render-chat-template #:*strftime-now*))

(in-package #:template-backend-jinja)
