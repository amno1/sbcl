;;;; Tables and hex float reading for sin and cos in Lisp

;;; The tables are from AOCL-LibM, src/optimized/sincos_tbl.h and
;;; src/optimized/remainder_piby32.h, under this license:
;;;
;;; Copyright (C) 2008-2026 Advanced Micro Devices, Inc. All rights reserved.
;;;
;;; Redistribution and use in source and binary forms, with or without
;;; modification, are permitted provided that the following conditions are
;;; met:
;;; 1. Redistributions of source code must retain the above copyright
;;;    notice, this list of conditions and the following disclaimer.
;;; 2. Redistributions in binary form must reproduce the above copyright
;;;    notice, this list of conditions and the following disclaimer in the
;;;    documentation and/or other materials provided with the distribution.
;;; 3. Neither the name of the copyright holder nor the names of its
;;;    contributors may be used to endorse or promote products derived from
;;;    this software without specific prior written permission.
;;;
;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;;; ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
;;; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;;; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
;;; SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
;;; INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
;;; CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;;; ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;;; POSSIBILITY OF SUCH DAMAGE.

(in-package "SB-LIBM")

;; DEFGLOBAL works out its value when the file is compiled too, so these have
;; to be defined by then.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun parse-hex-double (string)
    "Return the double written in STRING as C writes hex floats, such as
\"-0x1.8p+3\"."
    (let* ((start (1+ (position #\x string)))
           (p (position #\p string))
           (dot (position #\. string :end p))
           (digits (remove #\. (subseq string start p)))
           (scale (- (parse-integer string :start (1+ p))
                     (if dot (* 4 (- p dot 1)) 0)))
           (value (float (* (parse-integer digits :radix 16) (expt 2 scale))
                         1d0)))
      (if (char= (char string 0) #\-) (- value) value)))

  (defun hex-doubles (&rest strings)
    "Return a vector of the doubles written in STRINGS."
    (let ((doubles (make-array (length strings) :element-type 'double-float)))
      (map-into doubles #'parse-hex-double strings)))

  (defun doublings (first)
    "Return a vector of FIRST times one, two, four and so on up to 128."
    (let ((doubles (make-array 8 :element-type 'double-float)))
      (dotimes (i 8 doubles)
        (setf (aref doubles i) (scale-float first i))))))

(defmacro hexf (string)
  "Stand for the double written in STRING as a C hex float."
  (parse-hex-double string))
