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

;;; Text positions (#19) over both corpora: every (:text ...) op of every
;;; template that parses is in the text map, and each segment's run is the
;;; source text found at its line and column.

(defun source-lines (source)
  "SOURCE's lines, \"\\r\\n\" and \"\\r\" read as line breaks (as Jinja)."
  (let ((lines '()) (line (make-string-output-stream)) (i 0) (n (length source)))
    (loop while (< i n)
          do (let ((ch (char source i)))
               (cond ((member ch '(#\Newline #\Return))
                      (push (get-output-stream-string line) lines)
                      (when (and (char= ch #\Return) (< (1+ i) n)
                                 (char= (char source (1+ i)) #\Newline))
                        (incf i)))
                     (t (write-char ch line))))
             (incf i))
    (push (get-output-stream-string line) lines)
    (coerce (nreverse lines) 'vector)))

(defun source-run (lines line column count)
  "COUNT characters of the source from LINE, COLUMN on, line breaks as #\\Newline."
  (with-output-to-string (out)
    (loop with l = (1- line) and c = (1- column)
          repeat count
          while (< l (length lines))
          do (if (< c (length (aref lines l)))
                 (progn (write-char (char (aref lines l) c) out) (incf c))
                 (progn (write-char #\Newline out) (incf l) (setf c 0))))))

(defun text-segment-problems (source syntax)
  "Text ops of SOURCE whose segments do not match the source, as strings."
  (multiple-value-bind (ir map)
      (handler-case (tp:parse-template syntax source :name "t")
        (tp:template-syntax-error () (return-from text-segment-problems nil)))
    (let ((lines (source-lines source)) (problems '()))
      (labels ((walk (x)
                 (when (consp x)
                   (if (and (eq (car x) :text) (stringp (second x)))
                       (check x)
                       (loop for tail on x while (consp tail) do (walk (car tail))))))
               (check (op)
                 (let ((text (second op)) (segments (gethash op map)))
                   (if (or (null segments) (/= 0 (first (first segments))))
                       (push (format nil "~S: no segments" text) problems)
                       (loop for (seg next) on segments
                             for start = (first seg)
                             for end = (if next (first next) (length text))
                             for want = (subseq text start end)
                             for got = (source-run lines (second seg) (third seg) (- end start))
                             unless (string= want got)
                               do (push (format nil "~S at ~A:~A is ~S" want (second seg) (third seg) got)
                                        problems))))))
        (walk ir))
      (nreverse problems))))

(deftest text-segments-corpus
  (testing "Jinja corpus"
    (let ((bad '()) (n 0))
      (dolist (file (jinja-corpus-files))
        (dolist (form (read-forms file))
          (destructuring-bind (&key ((:case name)) syntax template templates &allow-other-keys)
              (cons :case (rest form))
            (dolist (source (cons template (mapcar #'cdr (templates-alist templates))))
              (when (stringp source)
                (incf n)
                (let ((p (text-segment-problems source (corpus-syntax syntax))))
                  (when p (push (list name p) bad))))))))
      (ok (> n 100) (format nil "~D templates" n))
      (ok (null bad) (format nil "~S" bad))))
  (testing "chat corpus"
    (dolist (dir (chat-model-dirs (merge-pathnames "chat/" *corpus*)))
      (let ((p (text-segment-problems (read-text (merge-pathnames "template.jinja" dir)) :hf-chat)))
        (ok (null p) (format nil "~A: ~S" (car (last (pathname-directory dir))) p))))))
