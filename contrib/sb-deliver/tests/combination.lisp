;;; A program whose method combination uses a macro of its own, without EVAL
(defpackage "PROGRAM" (:use "CL"))
(in-package "PROGRAM")

(defmacro tagged-list (&rest forms) `(list :tagged ,@forms))

(define-method-combination tagged ()
  ((all ()))
  `(tagged-list ,@(loop for method in all
                        collect `(call-method ,method))))

(defgeneric kind (x)
  (:method-combination tagged)
  (:method tagged ((x integer)) :integer)
  (:method tagged ((x t)) :thing))

(defun main ()
  (print (kind 1))
  (print (kind "a"))
  (terpri))
