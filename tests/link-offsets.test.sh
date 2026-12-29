#!/bin/sh
# A saved core's foreign symbol offsets are used, but only when they fit.

. ./subr.sh

skip_file_on "(not (and linux x86-64))"
# Without build IDs the runtime records no offsets.
readelf -n "$SBCL_RUNTIME" 2>/dev/null | grep -q NT_GNU_BUILD_ID \
    || skip_file "no build ID in the runtime"

use_test_subdirectory
# Setting this turns the offsets off, which is one of the cases below.
unset GLIBC_TUNABLES

core=$TEST_FILESTEM.core

set -e

# Save a core with two functions from libc, and with the code which makes
# altered copies of it.
run_sbcl <<EOF
  ;; Interpreted alien routines are only linked when first called, and
  ;; ALTER needs both of these in the linkage table.
  (setf sb-ext:*evaluator-mode* :compile)
  (define-alien-routine "toupper" int (c int))
  (define-alien-routine "tolower" int (c int))

  (defun probe ()
    ;; 65 when toupper is right, 97 when it was linked to tolower.
    (sb-ext:exit :code (toupper 97)))

  (defun read-bytes (file)
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in)
                               :element-type '(unsigned-byte 8))))
        (read-sequence bytes in)
        bytes)))

  ;; struct link_table in link-offsets.c is the magic number, the symbol and
  ;; object counts, 8 words of CPU features and 16 object IDs of 32 bytes.
  ;; One 8-byte entry per symbol follows it.
  (defun alter (from to damaged)
    "Copy the core FROM to TO, giving toupper the offset of tolower. Also
invert the byte at DAMAGED in the table, unless it is NIL."
    (let* ((bytes (read-bytes from))
           (table (search (sb-ext:string-to-octets "LINKOFS1") bytes)))
      ;; It has to be in the core header, which is the first page.
      (assert (< table sb-c:+backend-page-bytes+))
      (flet ((entry (name)
               (+ table 568
                  (* 8 (gethash name (car sb-sys:*linkage-info*))))))
        (replace bytes bytes :start1 (entry "toupper")
                             :end1 (+ (entry "toupper") 8)
                             :start2 (entry "tolower")))
      (when damaged
        (setf (aref bytes (+ table damaged))
              (logxor 255 (aref bytes (+ table damaged)))))
      (with-open-file (out to :direction :output
                              :element-type '(unsigned-byte 8))
        (write-sequence bytes out))))

  (save-lisp-and-die "$core")
EOF

run_core () {
    run_sbcl_with_core "$1" --noinform --no-sysinit --no-userinit \
        --disable-debugger --eval "$2" --quit
}

# Run PROBE in the core $2 and expect the exit status $1.
expect () {
    status=0
    run_core "$2" "(probe)" || status=$?
    if [ $status != $1 ]; then
        echo "test $3 failed: $status"
        exit $EXIT_LOSE
    fi
    echo "test $3 ok"
}

# Make the copy $1 of the core, with the table byte $2 damaged.
altered_core () {
    run_core "$core" "(alter \"$core\" \"$TEST_FILESTEM.$1.core\" $2)"
}

expect 65 "$core" "unaltered core"

altered_core swapped nil
expect 97 "$TEST_FILESTEM.swapped.core" "the offsets are used"
(export GLIBC_TUNABLES=glibc.pthread.rseq=1
 expect 65 "$TEST_FILESTEM.swapped.core" "GLIBC_TUNABLES is set")

for case in symbol-count:8 object-count:16 cpu:24 build-id:57; do
    name=${case%:*}
    altered_core $name ${case#*:}
    expect 65 "$TEST_FILESTEM.$name.core" "different $name"
done

exit $EXIT_TEST_WIN
