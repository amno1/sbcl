#!/bin/sh
# save-lisp-and-die :NATIVE-CPU keeps the routines chosen for this CPU.

. ./subr.sh

run_sbcl --eval '(exit :code (if sb-vm::*previous-cpu-routines* 0 2))' \
    || skip_file "no CPU specific routines"

use_test_subdirectory

native=$TEST_FILESTEM.native.core
portable=$TEST_FILESTEM.portable.core

set -e

# Putting the plain routines back empties *PREVIOUS-CPU-ROUTINES*, so an entry
# added here survives only when that is skipped.
run_sbcl <<EOF
  (push (cons (gensym) #'car) sb-vm::*previous-cpu-routines*)
  (save-lisp-and-die "$native" :native-cpu t)
EOF

run_sbcl_with_core "$native" --no-sysinit --no-userinit <<EOF
  (assert sb-vm::*native-cpu*)
  (assert (find-if-not #'symbol-package sb-vm::*previous-cpu-routines*
                       :key #'car))
  ;; The chosen routines are still installed, and they work.
  (assert (loop for (name . plain) in sb-vm::*previous-cpu-routines*
                thereis (and (symbol-package name)
                             (not (eq (symbol-function name) plain)))))
  (let ((string (make-string 200 :initial-element #\a
                                 :element-type 'base-char)))
    (setf (char string 150) #\z)
    (assert (eql (position #\z string) 150)))
  ;; Without the option the core is portable again.
  (save-lisp-and-die "$portable")
EOF

run_sbcl_with_core "$portable" --no-sysinit --no-userinit <<EOF
  (assert (not sb-vm::*native-cpu*))
  (assert sb-vm::*previous-cpu-routines*)
  (assert (every #'symbol-package
                 (mapcar #'car sb-vm::*previous-cpu-routines*)))
  (exit)
EOF

exit $EXIT_TEST_WIN
