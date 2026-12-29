#!/bin/sh
# save-lisp-and-die places the code and symbols of :ROOT-STRUCTURES first.

. ./subr.sh

# :IMMOBILE-CODE is not in *FEATURES* after the build.
run_sbcl --eval '(exit :code
  (if (and (member :x86-64 *features*)
           (member :immobile-code sb-impl::+internal-features+))
      0 2))' || skip_file "no immobile code"

use_test_subdirectory

core=$TEST_FILESTEM.core

set -e

# Two functions which are far from the start of the code by default, one
# given by name and one as a function, among names which have no code.
run_sbcl <<EOF
  (save-lisp-and-die "$core"
                     :root-structures (list 'no-such-function "not a name"
                                            'apropos #'describe
                                            '*print-circle*))
EOF

run_sbcl_with_core "$core" --no-sysinit --no-userinit <<EOF
  ;; SBCL's own startup functions are placed early without being listed.
  (assert (< (- (sb-kernel:get-lisp-obj-address
                 (sb-kernel:fun-code-header #'sb-impl::%make-fd-stream))
                sb-vm:text-space-start)
             (* 512 1024)))
  (defun code-offset (name)
    (- (sb-kernel:get-lisp-obj-address
        (sb-kernel:fun-code-header (fdefinition name)))
       sb-vm:text-space-start))
  ;; The code of all of SBCL is over 10 MB, and only the assembler routines
  ;; and what they call come before the listed functions.
  (assert (< (code-offset 'apropos) (code-offset 'describe) (* 128 1024)))
  ;; The listed symbols and those SBCL uses to start lie together.
  (defun distance (a b)
    (abs (- (sb-kernel:get-lisp-obj-address a)
            (sb-kernel:get-lisp-obj-address b))))
  (assert (< (distance 'apropos '*print-circle*) 4096))
  (assert (< (distance 'apropos 'sb-ext:*posix-argv*) (* 32 1024)))
  (exit)
EOF

exit $EXIT_TEST_WIN
