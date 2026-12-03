(in-package #:template-backend-jinja/tests)

;;; Hugging Face chat-template corpus (tests/corpus/chat/<model>/: the
;;; template as published, its licence, and cases.sexp rendered by
;;; transformers' render_jinja_template, see tools/gen_corpus.py). Each case
;;; goes through RENDER-CHAT-TEMPLATE in both compile modes and must match
;;; byte for byte (or raise the template's raise_exception message).
;;;
;;; Gated templates (Llama, Gemma) are never committed. To test them, render
;;; them yourself with
;;;   uv run … python -I tools/gen_corpus.py gated DIR
;;; (needs Hugging Face access to those repos) and set
;;; TEMPLATE_JINJA_GATED_DIR=DIR; otherwise that test is skipped.

(defun chat-model-dirs (root)
  (sort (remove-if-not (lambda (d) (probe-file (merge-pathnames "cases.sexp" d)))
                       (directory (merge-pathnames "*/" root)))
        #'string< :key #'namestring))

(defun run-chat-case (template form)
  (destructuring-bind (&key ((:case name)) messages tools documents add-generation-prompt
                            extra (expected nil expected-p) (error nil error-p))
      (cons :case form)
    (declare (ignore error-p))
    (multiple-value-bind (kind value) (if expected-p
                                          (values :expected expected)
                                          (values :error error))
      (dolist (mode +modes+)
        (let ((got (outcome
                    (lambda ()
                      (let ((tp:*template-compile-mode* mode)
                            (j:*strftime-now* +fixed-now+))
                        (j:render-chat-template
                         template (data messages)
                         :tools (data tools) :documents (data documents)
                         :add-generation-prompt (data add-generation-prompt)
                         :extra (data extra)
                         :env (j:make-hf-chat-environment :cache nil)))))))
          (ok (same-outcome-p got kind value)
              (format nil "~A (~(~A~))~%  expected ~S ~S~%  got      ~S"
                      name mode kind value got)))))))

(defun run-chat-model (dir)
  (let* ((forms (read-forms (merge-pathnames "cases.sexp" dir)))
         (model (find :model forms :key #'car))
         (template (read-text (merge-pathnames "template.jinja" dir))))
    (testing (getf (rest model) :repo)
      (dolist (form forms)
        (when (eq (car form) :case)
          (run-chat-case template (rest form)))))))

(deftest chat-template-corpus
  (let ((dirs (chat-model-dirs (merge-pathnames "chat/" *corpus*))))
    (ok (= (length dirs) 15) "fifteen committed chat templates")
    (dolist (dir dirs)
      (let ((model (rest (find :model (read-forms (merge-pathnames "cases.sexp" dir))
                               :key #'car))))
        (ok (member (getf model :license) '("apache-2.0" "mit") :test #'equal)
            (format nil "~A: redistributable licence" (getf model :repo))))
      (run-chat-model dir))))

(deftest gated-chat-templates
  (let ((root (uiop:getenv "TEMPLATE_JINJA_GATED_DIR")))
    (if (or (null root) (string= root ""))
        (skip "TEMPLATE_JINJA_GATED_DIR is not set (gated Llama / Gemma templates)")
        (let ((dirs (chat-model-dirs (uiop:ensure-directory-pathname root))))
          (ok dirs "the gated directory holds rendered templates")
          (dolist (dir dirs) (run-chat-model dir))))))
