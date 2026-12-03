(in-package #:template-backend-jinja/tests)

;;; Jinja 3.1 conformance corpus (tests/corpus/jinja/*.sexp, made once by
;;; tools/gen_corpus.py). Every case, compiled and interpreted, must give
;;; Jinja's output byte for byte, the template's raise_exception message,
;;; or a syntax error on Jinja's line.

(defun jinja-corpus-files ()
  (directory (merge-pathnames "jinja/*.sexp" *corpus*)))

(defun run-jinja-case (form)
  (destructuring-bind (&key ((:case name)) syntax template context
                            (expected nil expected-p) (error nil error-p)
                            (syntax-error nil syntax-error-p))
      (cons :case form)
    (multiple-value-bind (kind value)
        (cond (expected-p (values :expected expected))
              (error-p (values :error error))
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
