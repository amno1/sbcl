#!/bin/sh

# A saved core can do without the finalizer thread.

# This software is part of the SBCL system. See the README file for
# more information.
#
# While most of SBCL is derived from the CMU CL system, the test
# files (like this one) were written from scratch after the fork
# from CMU CL.
#
# This software is in the public domain and is provided with
# absolutely no warranty. See the COPYING and CREDITS files for
# more information.

. ./subr.sh

# Without threads there is no finalizer thread, and the variable that turns it
# off is removed from the core because nothing uses it.
skip_file_on "(not :sb-thread)"

use_test_subdirectory

tmpcore="finalizer-thread-test.core"
tmpcore2="finalizer-thread-test-2.core"

run_sbcl <<EOF
  (setf sb-impl::*start-finalizer-thread* nil)
  (save-lisp-and-die "$tmpcore")
EOF
check_status_maybe_lose "save without a finalizer thread" $? 0 "saved"

# No thread is started, collecting still works, and the core can be saved
# again although there is no thread to stop.
run_sbcl_with_core "$tmpcore" --noinform --no-userinit --no-sysinit \
  --disable-debugger <<EOF
  (assert (not sb-impl::*finalizer-thread*))
  (gc :full t)
  (assert (not sb-impl::*finalizer-thread*))
  (save-lisp-and-die "$tmpcore2")
EOF
check_status_maybe_lose "collect and save again" $? 0 "saved"

run_sbcl_with_core "$tmpcore2" --noinform --disable-debugger \
  --eval '(exit :code (if sb-impl::*finalizer-thread* 1 0))'
check_status_maybe_lose "the setting is kept" $? 0 "(passed)"

exit $EXIT_TEST_WIN
