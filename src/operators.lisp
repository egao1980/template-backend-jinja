(in-package #:template-backend-jinja)

;;; Python's operator rules on plain data (#35; template-protocol 0.13.0
;;; "operators dispatch on the syntax"). Methods on JINJA-SYNTAX (and its
;;; subclasses: hf-chat, jinja-html), so other front ends keep the core rules.
;;;
;;; - bools are ints: True is 1, False 0 next to a number or a bool, in
;;;   + - * / // % ** unary -, == != and < <= > >= (true + 1 = 2,
;;;   1 == true, false < true); True * 'ab' = 'ab'. A bool beside anything
;;;   else falls to the core rules (TypeError naming 'bool').
;;; - str % x: a tuple's items are the positional arguments (runtime.lisp),
;;;   a mapping serves %(key)s and is the one argument of a bare %s, any
;;;   other value is the one argument ('%d items' % 3).

(defun %bool-int (x)
  "X with True as 1 and False as 0."
  (cond ((eq x t) 1) ((null x) 0) (t x)))

(defun %bool-arithmetic-p (a b &optional sequences)
  "True when a bool meets a number or a bool (or, with SEQUENCES, a string or
list it repeats)."
  (flet ((partner-p (x)
           (or (numberp x) (%bool-p x)
               (and sequences (or (stringp x) (and (vectorp x) (not (stringp x))))))))
    (or (and (%bool-p a) (partner-p b))
        (and (%bool-p b) (partner-p a)))))

(defmacro %define-bool-arithmetic (generic &optional sequences)
  `(defmethod ,generic ((syntax jinja-syntax) a b)
     (if (%bool-arithmetic-p a b ,sequences)
         (,generic syntax (%bool-int a) (%bool-int b))
         (call-next-method))))

(%define-bool-arithmetic template-protocol:template-add)
(%define-bool-arithmetic template-protocol:template-subtract)
(%define-bool-arithmetic template-protocol:template-multiply t)
(%define-bool-arithmetic template-protocol:template-divide)
(%define-bool-arithmetic template-protocol:template-floor-divide)
(%define-bool-arithmetic template-protocol:template-power)
(%define-bool-arithmetic template-protocol:template-compare)

(defmethod template-protocol:template-modulo ((syntax jinja-syntax) a b)
  (if (%bool-arithmetic-p a b)
      (template-protocol:template-modulo syntax (%bool-int a) (%bool-int b))
      (call-next-method)))

(defmethod template-protocol:template-modulo ((syntax jinja-syntax) (a string) b)
  "Python's str % x for any x but a tuple (a tuple: the method on
JINJA-TUPLE): a mapping serves %(key)s, any other value is the one
positional argument."
  (if (%mapping-p b)
      (%py-percent a (list b)
                   :lookup (lambda (key) (template-protocol:template-get b key))
                   :mapping-p t)
      (%py-percent a (list b))))

(defmethod template-protocol:template-modulo ((syntax jinja-syntax) (a string) (b jinja-tuple))
  (%py-percent a (coerce (%seq b) 'list)))

(defmethod template-protocol:template-negate ((syntax jinja-syntax) x)
  (if (%bool-p x)
      (- (%bool-int x))
      (call-next-method)))

(defmethod template-protocol:template-equal ((syntax jinja-syntax) a b)
  (if (or (%bool-p a) (%bool-p b))
      (%py-eq a b)
      (call-next-method)))
