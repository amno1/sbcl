;;;; DELIVER and what it runs in other processes

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-DELIVER")

;;;; In the process that has the program

;;; Is NAME a symbol of Common Lisp or of SBCL?
(defun system-name-p (name)
  (let ((package (symbol-package name)))
    (and package
         (or (eq package (find-package "COMMON-LISP"))
             (sb-impl::system-package-p package)))))

;;; The name of a method combination that the program defines, or NIL
(defun own-method-combination ()
  (loop for x across *objects*
        for name = (and (typep x 'standard-generic-function)
                        (slot-boundp x 'sb-pcl::%method-combination)
                        (sb-pcl::method-combination-type-name
                         (sb-mop:generic-function-method-combination x)))
        when (and name (not (system-name-p name)))
          return name))

;;; Return a text that says which function of the marked program calls an entry
;;; of PART, or why else the program needs it, or NIL.
(defun reason-to-keep (part)
  (when (eq part :macros)
    (let ((name (own-method-combination)))
      (when name
        (return-from reason-to-keep
          (format nil "~S is a method combination of the program" name)))))
  (let ((entries (part-entries part)))
    (loop for x across *objects*
          for callee = (and (code-component-p x) (program-code-p x)
                            ;; Libraries often expand in their macros, which
                            ;; doesn't take keeping the expanders.
                            (not (and (eq part :macros) (expander-code-p x)))
                            (code-refers-p x entries))
          when callee
          return (format nil "~S ~:[uses~;calls~] ~S"
                         (code-name x) (fboundp callee)
                         (or (cdr (assq callee *source-names*)) callee)))))

;;; The packages of SBCL and ASDF. A program isn't likely to look for its own
;;; functions there.
(defparameter *base-packages*
  '#.(remove "COMMON-LISP-USER" (mapcar #'package-name (list-all-packages)) :test #'string=))

(defun package-symbols (package)
  (let ((symbols '()))
    (do-symbols (symbol package symbols)
      (when (eq (symbol-package symbol) (find-package package)) (push symbol symbols)))))

(defun names-to-keep (without)
  (unless (memq :names without)
    (append (loop for package in (list-all-packages)
                  unless (member (package-name package) *base-packages* :test #'string=)
                  append (package-symbols package))
            (unless (memq :evaluator without) (package-symbols "COMMON-LISP")))))

(defun mark-for (toplevel objects without)
  (mark-program (list* toplevel (sb-impl::start-lisp toplevel nil)
                       (append objects (names-to-keep without)))
                without))

;;; Leave out what the program needs only if it calls certain functions, and
;;; put that back if it does. Return the parts to leave out, and a list of
;;; those put back and why. Functions that would only be there because of :NAMES
;;; don't count: with them, most libraries seem to call EVAL.
(defun choose-parts (toplevel objects keep drop)
  (let ((without (union drop (set-difference
                              '(:compiler :evaluator :names :class-definition
                                :macros :debugger)
                              keep)))
        (reasons '()))
    (flet ((add (part reason)
             (when (and (memq part without) (not (memq part drop)))
               (setq without (remove part without))
               (push (cons part reason) reasons))))
      (loop
        (loop for (part . implied) in *implied-parts*
              unless (memq part without)
              do (add implied (format nil "goes with ~S" part)))
        (let ((before without))
          (mark-for toplevel objects (cons :names without))
          (dolist (part without)
            (awhen (reason-to-keep part) (add part it)))
          (when (equal before without) (return)))))
    (values without (nreverse reasons))))

(defun megabytes (bytes) (format nil "~,1F MB" (/ bytes 1048576)))

(defun size-of-program (toplevel objects without)
  (mark-for toplevel objects without)
  (marked-size))

(defun report-parts (stream toplevel objects without reasons compression)
  (when reasons
    (format stream "Kept:~%~:{  ~18S~A~%~}"
            (loop for (part . reason) in reasons collect (list part reason))))
  (let ((size (size-of-program toplevel objects without))
        (parts (remove-if (lambda (part) (memq part without))
                          '(:debug-info :external-formats :character-names))))
    (when parts
      (format stream "Can be dropped~@[ (sizes before compression)~*~]:~%  ~:{~S ~A~:^, ~}~%"
              compression
              (loop for part in parts
                    for rest = (size-of-program toplevel objects (cons part without))
                    collect (list part (megabytes (- size rest))))))))

;;; What the program itself added to be called when it starts
(defun program-hooks ()
  (reverse (set-difference uiop:*image-restore-hook* '#.uiop:*image-restore-hook*)))

;;; This does what UIOP:RESTORE-IMAGE does as far as the program needs it.
(defun make-toplevel (name hooks)
  (let ((main (fdefinition (if (stringp name) (read-from-string name) name))))
    (lambda ()
      (disable-debugger)
      (setq uiop:*command-line-arguments* (rest *posix-argv*))
      (mapc #'funcall hooks)
      (funcall main))))

;;; PCL does this when a class is first used, which takes :CLASS-DEFINITION.
(defun finalize-classes ()
  (sb-pcl::map-all-classes
   (lambda (class)
     (unless (or (sb-mop:class-finalized-p class)
                 (sb-pcl::class-has-a-forward-referenced-superclass-p class))
       (sb-mop:finalize-inheritance class)))))

(defun save-program (file toplevel &optional compression)
  (save-lisp-and-die file :executable t :save-runtime-options t :toplevel toplevel
                          :compression compression))

(defun save-whole-program (file toplevel)
  (save-program file (make-toplevel toplevel (program-hooks))))

;;; The cells of the linkage table go after the last call of a Lisp function
;;; and before the collection that saves the core.
(defun detach-before-saving ()
  #+linkage-space
  (with-unlocked-packages ("SB-IMPL")
    (encapsulate 'sb-impl::gc-and-save 'shake
                 (lambda (save &rest arguments)
                   (detach-linkage-cells)
                   (apply save arguments)))))

;;; With immobile code, saving orders the code, which takes the disassembler.
;;; The program may not have it after pruning, so order the code before that,
;;; and not again.
(defun order-code ()
  #+(and x86-64 immobile-code)
  (with-unlocked-packages ("SB-VM")
    (sb-vm::choose-code-component-order)
    (encapsulate 'sb-vm::choose-code-component-order 'shake #'no-op)))

(defun save-shaken-program (file toplevel keep drop compression report)
  (let ((toplevel (make-toplevel toplevel (program-hooks)))
        (objects (loop for x in keep
                       when (stringp x) append (package-symbols x)
                       unless (or (stringp x) (keywordp x)) collect x))
        (keep (remove-if-not #'keywordp keep)))
    (multiple-value-bind (without reasons) (choose-parts toplevel objects keep drop)
      (with-open-file (stream report :direction :output)
        (report-parts stream toplevel objects without reasons compression))
      (when (memq :class-definition without)
        (finalize-classes))
      (when (memq :compiler without)
        (setq sb-pcl::*compiler-present-p* nil
              *evaluator-mode* :interpret))
      (with-unlocked-packages ("SB-IMPL")
        (encapsulate 'sb-impl::deinit 'shake
                     (lambda (deinit)
                       (funcall deinit)
                       (unencapsulate 'sb-impl::deinit 'shake)
                       ;; The last hooks have run, so nothing expands any more.
                       (when (memq :macros without)
                         (replace-expanders))
                       (drop-closure-docstrings)
                       (mark-for toplevel objects without)
                       (prune-all #'order-code)
                       (mapc #'makunbound *tables*))))
      (detach-before-saving)
      (save-program file toplevel compression))))

;;;; In the author's process

(defun system-loads (system)
  "Return the forms that load what SYSTEM consists of."
  (loop for component in (asdf:required-components system :other-systems t
                                                          :goal-operation 'asdf:load-op)
        append (typecase component
                 (asdf/operate:require-system
                  `((require ,(asdf:component-name component))))
                 ((or asdf:cl-source-file asdf:compiled-file)
                  `((load ,(first (asdf:input-files 'asdf:load-op component))))))))

(defun readable-form (form)
  "Return FORM as text that reads back the same in any package."
  (with-standard-io-syntax
    (let ((*package* *keyword-package*))
      (prin1-to-string form))))

;;; LOAD compiles what it loads and binds compiler variables meanwhile. Without
;;; threads those bindings are global values, and the shaker would keep all they
;;; refer to, itself included. So the last form, which saves, is not loaded.
(defun run-lisp (what core directory &rest forms)
  "Evaluate FORMS in a new Lisp that starts from CORE."
  (let ((script (merge-pathnames "script.lisp" directory))
        (megabyte (expt 2 20)))
    (with-open-file (stream script :direction :output :if-exists :supersede)
      (dolist (form (butlast forms))
        (write-line (readable-form form) stream)))
    (let* ((output (make-string-output-stream))
           (process
             (run-program
              *runtime-pathname*
              (list "--core" (native-namestring core) "--noinform"
                    "--dynamic-space-size"
                    (format nil "~DMB" (floor (dynamic-space-size) megabyte))
                    "--control-stack-size"
                    (format nil "~DMB" (ceiling (sb-alien:extern-alien "thread_control_stack_size"
                                                                       sb-alien:unsigned)
                                                megabyte))
                    "--no-sysinit" "--no-userinit" "--disable-debugger"
                    "--load" (native-namestring script)
                    "--eval" (readable-form (car (last forms))))
              :environment (cons (format nil "SBCL_HOME=~A"
                                         (native-namestring (sbcl-homedir-pathname)))
                                 (remove "SBCL_HOME=" (posix-environ)
                                         :test (lambda (x y) (eql (mismatch x y) (length x)))))
              :input nil :output output :error :output)))
      (unless (eql (process-exit-code process) 0)
        (let ((output (get-output-stream-string output)))
          (error "~A failed:~%~A" what
                 (subseq output 0 (search "Backtrace for:" output))))))))

;;; Most of the C runtime is debugging information for C. Without a strip program,
;;; it stays.
(defun stripped-runtime (file)
  "Copy the C runtime to FILE without debugging information. Return the runtime to use."
  (if (ignore-errors
       (eql 0 (process-exit-code
               (run-program "strip" (list "-S" "-o" (native-namestring file)
                                          (native-namestring *runtime-pathname*))
                            :search t))))
      file
      *runtime-pathname*))

(defun run-test (program arguments)
  "Return the output, the exit code and the error output."
  (let* ((output (make-string-output-stream))
         (errors (make-string-output-stream))
         (process (run-program program arguments :input nil :output output :error errors
                                                 :external-format :latin-1)))
    (values (get-output-stream-string output) (process-exit-code process)
            (get-output-stream-string errors))))

(defun compare-programs (whole shaken arguments)
  (multiple-value-bind (output code) (run-test whole arguments)
    (multiple-value-bind (new-output new-code new-errors) (run-test shaken arguments)
      (unless (and (equal output new-output) (eql code new-code))
        (let ((difference (with-input-from-string (old output)
                            (with-input-from-string (new new-output)
                              (loop for a = (read-line old nil) for b = (read-line new nil)
                                    while (or a b)
                                    unless (equal a b) return (list b a))))))
          (error "~A behaves differently with the arguments ~S.~@
                  ~@[It prints~%  ~{~A~%instead of~%  ~A~%~}~]~
                  The exit code is ~D~:[ instead of ~D~;~*~].~@
                  ~A"
                 (native-namestring shaken) arguments difference
                 new-code (eql code new-code) code new-errors))))))

(defun deliver (system &key file toplevel keep drop compression test)
  "Make an executable without the parts of SBCL that the program can't reach, and
return its name. SYSTEM is the name of an ASDF system or a list of compiled files.

- FILE: the executable. Default: the system's :BUILD-PATHNAME.
- TOPLEVEL: the function to start with, a symbol or a string. Default: the
  system's :ENTRY-POINT.
- KEEP, DROP: lists of parts to keep or to leave out. :COMPILER, :EVALUATOR,
  :NAMES (functions, variables and classes that are only found by name),
  :CLASS-DEFINITION (making and changing classes, generic functions and methods)
  and :MACROS (expanding macros at run time) are kept if the program calls
  something that needs them. :DEBUG-INFO,
  :EXTERNAL-FORMATS and :CHARACTER-NAMES are kept unless they are in DROP. KEEP can
  also have symbols, and names of packages as strings.
- COMPRESSION: as for SAVE-LISP-AND-DIE. A compressed program starts more slowly.
- TEST: a list of lists of command line arguments. The program must do the same
  with each as before parts were left out."
  (let ((parts (mapcar #'car *parts*))
        (keep (mapcar (lambda (x) (if (packagep x) (package-name x) x)) keep))
        (loads '()))
    (check-type compression (or boolean (integer -7 22)))
    #-sb-core-compression
    (when compression
      (error "COMPRESSION needs an SBCL that was built with zstd:~@
              make.sh --with-sb-core-compression"))
    (dolist (part (append drop (remove-if-not #'keywordp keep)))
      (unless (memq part parts)
        (error "~S isn't a part of the system that can be left out. These are:~{ ~S~}"
               part parts)))
    (cond ((listp system)
           (unless (and file toplevel)
             (error "FILE and TOPLEVEL are required with a list of files."))
           (setq loads (loop for file in system collect `(load ,(truename file)))))
          (t
           (asdf:load-system system)
           (setq system (asdf:find-system system)
                 loads (system-loads system)
                 toplevel (or toplevel (asdf/system:component-entry-point system)
                              (error "~A has no :ENTRY-POINT, so TOPLEVEL is required." system))
                 file (or file
                          (asdf:system-relative-pathname
                           system (or (asdf/system:component-build-pathname system)
                                      (substitute #\- #\/ (asdf:component-name system))))))))
    (let* ((file (merge-pathnames file))
           (directory (ensure-directories-exist
                       (format nil "~Asb-deliver-~D-~36R/" (uiop:temporary-directory)
                               (sb-unix:unix-getpid)
                               (random (expt 36 6) (make-random-state t)))))
           (core (merge-pathnames "whole.core" directory))
           (whole (merge-pathnames "whole" directory))
           (runtime (merge-pathnames "runtime" directory))
           (report (merge-pathnames "report" directory)))
      (flet ((size (file)
               (with-open-file (stream file :element-type '(unsigned-byte 8))
                 (file-length stream))))
        (unwind-protect
             (progn
               (apply #'run-lisp "Loading the program" *core-pathname* directory
                      ;; Libraries refer to ASDF while they are loaded. It isn't part of
                      ;; the program, so REQUIRE shouldn't refer to it.
                      `((let ((list *module-provider-functions*))
                          (require :asdf)
                          (setq *module-provider-functions* list))
                        ,@loads
                        (save-lisp-and-die ,core)))
               (run-lisp "Saving the program" core directory
                         '(require :sb-deliver)
                         `(setq *runtime-pathname* ,(stripped-runtime runtime))
                         `(save-shaken-program ,file ',toplevel ',keep ',drop
                                               ,compression ,report))
               (format t "~&~A: ~A (~A before)~%" (native-namestring file)
                       (megabytes (size file))
                       (megabytes (+ (size core) (size *runtime-pathname*))))
               (with-open-file (stream report)
                 (loop for line = (read-line stream nil) while line do (write-line line)))
               (when test
                 (run-lisp "Saving the whole program" core directory
                           '(require :sb-deliver)
                           `(save-whole-program ,whole ',toplevel))
                 (dolist (arguments test) (compare-programs whole file arguments))))
          (delete-directory directory :recursive t))))
    file))
