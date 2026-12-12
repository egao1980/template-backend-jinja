(in-package #:template-backend-jinja/tests)

;;; Jinja 3.1 conformance corpus (tests/corpus/jinja/*.sexp, made once by
;;; tools/gen_corpus.py). Every case, compiled and interpreted, must give
;;; Jinja's output byte for byte, the template's raise_exception message,
;;; an undefined error naming the same undefined, or a syntax error on
;;; Jinja's line (a :compile-error case, a template Python could not
;;; compile, is any syntax error). Cases of syntax :hf-chat ran through
;;; transformers; the others through Jinja's own sandboxed environment.

(defun jinja-corpus-files ()
  (directory (merge-pathnames "jinja/*.sexp" *corpus*)))

(defvar *gaps* '()
  "Names of the :gap cases met by the last JINJA-CORPUS run.")

(defun run-jinja-case (form)
  (destructuring-bind (&key ((:case name)) syntax template context templates gap
                         (expected nil expected-p) (error nil error-p)
                         (undefined-error nil undefined-error-p)
                         (not-found nil not-found-p)
                         (syntax-error nil syntax-error-p)
                         (compile-error nil compile-error-p))
      (cons :case form)
    (when gap
      (push name *gaps*)
      (skip (format nil "~A: Jinja's output needs ~A" name gap))
      (return-from run-jinja-case))
    (multiple-value-bind (kind value)
        (cond (expected-p (values :expected expected))
              (error-p (values :error error))
              (undefined-error-p (values :undefined-error undefined-error))
              (not-found-p (values :not-found not-found))
              (syntax-error-p (values :syntax-error syntax-error))
              (compile-error-p (values :compile-error compile-error)))
      (dolist (mode +modes+)
        (let ((got (outcome (lambda ()
                              (render-in mode template (data context)
                                         :syntax (corpus-syntax syntax)
                                         :templates (templates-alist templates))))))
          (ok (same-outcome-p got kind value)
              (format nil "~A (~(~A~))~%  template ~S~%  expected ~S ~S~%  got      ~S"
                      name mode template kind value got)))))))

(deftest jinja-corpus
  (let ((files (jinja-corpus-files))
        (*gaps* '()))
    (ok (= (length files) 10) "ten corpus groups")
    (dolist (file files)
      (testing (pathname-name file)
        (dolist (form (read-forms file))
          (run-jinja-case (rest form)))))
    (ok (= (length *gaps*) 6) "six known gaps (template-protocol#21-#24, #27)")))

(defun find-jinja-case (group name)
  (let ((form (find name (read-forms (merge-pathnames (format nil "jinja/~A.sexp" group) *corpus*))
                    :key #'second :test #'equal)))
    (and form (rest form))))

(deftest tojson-per-runtime
  (testing "the same tojson template renders differently under :jinja and :hf-chat"
    (let ((jc (find-jinja-case "filters" "tojson-runtime-jinja"))
          (hc (find-jinja-case "filters" "tojson-runtime-hf-chat")))
      (ok (and jc hc) "both corpus cases exist")
      (when (and jc hc)
        (ok (equal (getf (cons :case jc) :template) (getf (cons :case hc) :template))
            "same template text")
        (ok (equal (getf (cons :case jc) :context) (getf (cons :case hc) :context))
            "same context")
        (ok (eq (getf (cons :case hc) :syntax) :hf-chat))
        (ok (not (keywordp (getf (cons :case jc) :syntax))) "the other is plain Jinja")
        (ok (not (equal (getf (cons :case jc) :expected) (getf (cons :case hc) :expected)))
            "Jinja's and transformers' outputs differ")
        (dolist (mode +modes+)
          (dolist (c (list jc hc))
            (destructuring-bind (&key ((:case name)) syntax template context expected
                                 &allow-other-keys)
                (cons :case c)
              (ok (equal (outcome (lambda ()
                                    (render-in mode template (data context)
                                               :syntax (corpus-syntax syntax))))
                         (list :expected expected))
                  (format nil "~A (~(~A~))" name mode)))))))))
