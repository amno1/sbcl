;;; A program that gets into the debugger
(defpackage "PROGRAM" (:use "CL"))
(in-package "PROGRAM")

;;; Answer the debugger with the number of the first restart. The stream is
;;; there so that it doesn't read from the terminal.
(defun stop ()
  (let ((*debug-io* (make-two-way-stream (make-string-input-stream "0")
                                         *standard-output*)))
    (restart-case (error "Stop here")
      (go-on () (write-line "WENT ON")))))

(defun main ()
  (if (equal (second sb-ext:*posix-argv*) "enable")
      (progn (sb-ext:enable-debugger)
             (stop))
      (let ((sb-ext:*invoke-debugger-hook* nil))
        (stop))))
