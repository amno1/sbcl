;;; A program that prints macro forms and never expands them at run time
(defpackage "PROGRAM" (:use "CL"))
(in-package "PROGRAM")

(defmacro zero (&body body) `(progn ,@body))
(defmacro one (a &body body) `(progn ,a ,@body))
(defmacro three (a b c &body body) `(progn ,a ,b ,c ,@body))
(defmacro with-whole (&whole whole a &optional b &body body)
  (declare (ignore whole))
  `(progn ,a ,b ,@body))
(defmacro plain (a b) `(list ,a ,b))
;; Expanding in the body of a macro must not keep the expanders.
(defmacro outer (form &environment environment)
  (macroexpand-1 form environment))

(defun inner () (outer (one 1 2)))

(defparameter *forms*
  '((when some-condition (first-thing) (second-thing))
    (dotimes (index 3) (print-the-index index))
    (multiple-value-bind (quotient remainder) (floor 7 2) quotient)
    (with-output-to-string (stream) (write-something stream))
    (handler-case (do-something-risky) (error () :failed))
    (zero (first-thing-to-do) (second-thing-to-do))
    (one (the-one-argument) (first-thing) (second-thing))
    (three (first-argument) (second-argument) (third) (the-body))
    (with-whole (first-argument) (second-argument) (the-body))
    (plain (the-first-argument) (the-second-argument))
    (outer (some-form with-some-arguments) and-more)))

(defun main ()
  (dolist (form *forms*)
    (write form :pretty t :right-margin 30)
    (terpri))
  (print (inner)))
