#!/bin/sh
# libm is loaded when something in it is first called, not at startup.

. ./subr.sh

run_sbcl --eval '#+(and linux x86-64 (not android)) (exit :code 0)' \
         --eval '(exit :code 2)' \
    || skip_file "libm is linked into the runtime here"

use_test_subdirectory

core=$TEST_FILESTEM.core

set -e

cat > check.lisp <<EOF
  (defun libm-mapped-p ()
    (with-open-file (maps "/proc/self/maps")
      (loop for line = (read-line maps nil)
            while line
            thereis (search "/libm.so" line))))
  ;; The word of a linkage table entry lies 128 bytes below its code.
  (defun linked-directly-p (name)
    (= (sb-sys:sap-ref-word (sb-sys:foreign-symbol-sap name) -128)
       (sb-sys:find-dynamic-foreign-symbol-address name)))
  ;; Keep the compiler from computing the results in advance.
  (declaim (notinline opaque))
  (defun opaque (x) x)
  (defun check ()
    (assert (< (abs (- (sin (opaque 1d0)) 0.8414709848078965d0)) 1d-12))
    (assert (libm-mapped-p))
    (assert (< (abs (- (atan (opaque 1d0) 1d0) 0.7853981633974483d0)) 1d-12))
    (assert (eql (ffloor (opaque 2.5d0)) 2d0))
    (assert (eql (fceiling (opaque 2.5)) 3.0))
    (assert (< (abs (- (expt (opaque 2d0) 0.5d0) (sqrt 2d0))) 1d-12))
    ;; Calls don't keep going through the stubs which load libm.
    (assert (linked-directly-p "atan2"))
    (assert (linked-directly-p "pow")))
EOF

run_sbcl <<EOF
  (load "check.lisp")
  (save-lisp-and-die "$core")
EOF

# Nothing loads libm until it is used.
run_sbcl_with_core "$core" --no-sysinit --no-userinit <<EOF
  (assert (not (libm-mapped-p)))
  (check)
  (exit)
EOF

# A function which SBCL doesn't refer to itself loads libm too.
run_sbcl_with_core "$core" --no-sysinit --no-userinit <<EOF
  (assert (not (libm-mapped-p)))
  (assert (sb-sys:find-dynamic-foreign-symbol-address "erf"))
  (assert (libm-mapped-p))
  (assert (not (sb-sys:find-dynamic-foreign-symbol-address "no_such_thing")))
  (check)
  (exit)
EOF

# Saving after libm was loaded gives a core which starts without it.
run_sbcl_with_core "$core" --no-sysinit --no-userinit <<EOF
  (check)
  (save-lisp-and-die "$core.2")
EOF

run_sbcl_with_core "$core.2" --no-sysinit --no-userinit <<EOF
  (assert (not (libm-mapped-p)))
  (check)
  (exit)
EOF

# A symbol which isn't found at startup gets libm loaded while the runtime is
# still linking.
run_sbcl <<EOF
  (load "check.lisp")
  (defun never-called ()
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "no_such_function" (function sb-alien:void))))
  (compile 'never-called)
  (save-lisp-and-die "$core.3")
EOF

run_sbcl_with_core "$core.3" --no-sysinit --no-userinit <<EOF
  (check)
  (exit)
EOF

exit $EXIT_TEST_WIN
