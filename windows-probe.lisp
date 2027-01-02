;;;; Throwaway: say how far an unhandled error gets before the program ends.
(defpackage "PROGRAM" (:use "CL" "SB-EXT"))
(in-package "PROGRAM")

(defun opaque (x) x)
(declaim (notinline opaque))

(defun note (string)
  (write-line string)
  (finish-output))

(defun main ()
  (note "start")
  (write-line "stderr works" *error-output*)
  (finish-output *error-output*)
  (push (lambda () (note "exit hook ran")) *exit-hooks*)
  (handler-bind ((error (lambda (c) (note (symbol-name (type-of c))))))
    (print (car (length (opaque "type")))))
  (note "main returned"))
