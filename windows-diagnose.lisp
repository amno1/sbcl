;;;; Throwaway: find why a delivered program exits with 0 on a Windows error.
(require :sb-deliver)

(defparameter *all*
  '(:compiler :evaluator :names :class-definition
    :debug-info :external-formats :character-names))

(defun variants (quick)
  "Return lists of arguments for DELIVER. QUICK means only the first two."
  (list* (list :drop *all*)
         (list :keep '(:debugger) :drop *all*)
         (unless quick
           (cons '()
                 (loop for part in *all*
                       collect (list :keep (list part)
                                     :drop (remove part *all*)))))))

(defun show (program arguments process output errors)
  (format t "  ~A ~S exit ~S~%  out ~S~%  err ~S~%"
          (pathname-name program) arguments (sb-ext:process-exit-code process)
          output (subseq errors 0 (min 600 (length errors))))
  (finish-output))

(defun run (program arguments)
  (let ((output (make-string-output-stream))
        (errors (make-string-output-stream)))
    (show program arguments
          (sb-ext:run-program (sb-ext:native-namestring program) arguments
                              :input nil :output output :error errors)
          (get-output-stream-string output)
          (get-output-stream-string errors))))

(defun try (fasl file options cases)
  (format t "~&== ~A ~S~%" (pathname-name file) options)
  (handler-case
      (progn
        (apply #'sb-deliver:deliver (list fasl)
               :file file :toplevel "program::main" options)
        (loop for arguments in cases
              do (run file arguments)))
    (error (condition)
      (format t "  delivery failed: ~A~%" condition)))
  (finish-output))

(defun compiled (source name)
  (compile-file source :output-file (merge-pathnames name)))

(defun main (quick)
  (loop with probe = (compiled "windows-probe.lisp" "diag-probe.fasl")
        with fail = (compiled "contrib/sb-deliver/tests/fail.lisp"
                              "diag-fail.fasl")
        for options in (variants quick)
        for n from 0
        do (try probe (merge-pathnames (format nil "probe~D.exe" n))
                options '(()))
           (try fail (merge-pathnames (format nil "fail~D.exe" n))
                options '(("type") ("undef") ("div") ("exit")))))

(main (equal (second sb-ext:*posix-argv*) "quick"))
