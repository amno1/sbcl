;;; A program that expands macros at run time, without EVAL
(defpackage "PROGRAM" (:use "CL"))
(in-package "PROGRAM")

(defmacro twice (x) `(list ,x ,x))

(defparameter *forms*
  '((twice 1)
    (when some-condition (first-thing))
    (unless some-condition (second-thing))))

(defun main ()
  (dolist (form *forms*)
    (print (macroexpand-1 form)))
  (print (funcall (macro-function 'twice) '(twice 2) nil))
  (terpri))
