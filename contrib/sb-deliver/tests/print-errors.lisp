;;; A program that prints errors whose classes it never names. Their printed
;;; forms read slots by a constant name, in the code of a method.
(defpackage "PROGRAM" (:use "CL"))
(in-package "PROGRAM")

;;; The argument keeps the compiler from seeing that the calls fail.
(defun show (function argument)
  (handler-case (funcall function argument)
    (error (c) (prin1 c) (terpri))))

(defun main ()
  (show (lambda (i) (aref (vector 1) i)) 5)
  (show (lambda (i) (elt (list 1 2) i)) 5)
  (show (lambda (start) (subseq "abc" start 1)) 2)
  (show (lambda (x) (ecase x (1 2))) 5)
  (show (lambda (x) (etypecase x (string 2))) 5)
  (show (lambda (x) (check-type x string) x) 5)
  (show (lambda (i) (char "abc" i)) 7))
