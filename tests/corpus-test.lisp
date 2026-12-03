(in-package #:template-backend-jinja/tests)

;;; Jinja 3.1 conformance corpus (tests/corpus/jinja/*.sexp, made once by
;;; tools/gen_corpus.py). Every case, compiled and interpreted, must give
;;; Jinja's output byte for byte, the template's raise_exception message,
;;; an undefined error naming the same undefined, or a syntax error on
;;; Jinja's line. Cases of syntax :hf-chat ran through transformers; the
;;; others through Jinja's own sandboxed environment.

(defun jinja-corpus-files ()
  (directory (merge-pathnames "jinja/*.sexp" *corpus*)))

(defun run-jinja-case (form)
  (destructuring-bind (&key ((:case name)) syntax template context
                            (expected nil expected-p) (error nil error-p)
                            (undefined-error nil undefined-error-p)
                            (syntax-error nil syntax-error-p))
      (cons :case form)
    (multiple-value-bind (kind value)
        (cond (expected-p (values :expected expected))
              (error-p (values :error error))
              (undefined-error-p (values :undefined-error undefined-error))
              (syntax-error-p (values :syntax-error syntax-error)))
      (dolist (mode +modes+)
        (let ((got (outcome (lambda ()
                              (render-in mode template (data context)
                                         :syntax (corpus-syntax syntax))))))
          (ok (same-outcome-p got kind value)
              (format nil "~A (~(~A~))~%  template ~S~%  expected ~S ~S~%  got      ~S"
                      name mode template kind value got)))))))

(deftest jinja-corpus
  (let ((files (jinja-corpus-files)))
    (ok (= (length files) 8) "eight corpus groups")
    (dolist (file files)
      (testing (pathname-name file)
        (dolist (form (read-forms file))
          (run-jinja-case (rest form)))))))
