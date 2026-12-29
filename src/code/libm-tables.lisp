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

;;; cos and sin of m*pi/32 for m from 0 to 63.  Each entry is four doubles:
;;; the cosine, what the cosine lacks, the sine and what the sine lacks.
(sb-ext:defglobal **sincos**
  (hex-doubles
    "0x1.0000000000000p+0" "0x0.0p+0"
    "0x0.0p+0" "0x0.0p+0"
    "0x1.fd88da3d12526p-1" "-0x1.87df6378811c7p-55"
    "0x1.917a6bc29b42cp-4" "-0x1.e2718d26ed688p-60"
    "0x1.f6297cff75cb0p-1" "0x1.562172a361fd3p-56"
    "0x1.8f8b83c69a60bp-3" "-0x1.26d19b9ff8d82p-57"
    "0x1.e9f4156c62ddap-1" "0x1.760b1e2e3f81ep-55"
    "0x1.294062ed59f06p-2" "-0x1.5d28da2c4612dp-56"
    "0x1.d906bcf328d46p-1" "0x1.457e610231ac2p-56"
    "0x1.87de2a6aea963p-2" "-0x1.72cedd3d5a610p-57"
    "0x1.c38b2f180bdb1p-1" "-0x1.6e0b1757c8d07p-56"
    "0x1.e2b5d3806f63bp-2" "0x1.e0d891d3c6841p-58"
    "0x1.a9b66290ea1a3p-1" "0x1.9f630e8b6dac8p-60"
    "0x1.1c73b39ae68c8p-1" "0x1.b25dd267f6600p-55"
    "0x1.8bc806b151741p-1" "-0x1.2c5e12ed1336dp-55"
    "0x1.44cf325091dd6p-1" "0x1.8076a2cfdc6b3p-57"
    "0x1.6a09e667f3bcdp-1" "-0x1.bdd3413b26456p-55"
    "0x1.6a09e667f3bcdp-1" "-0x1.bdd3413b26456p-55"
    "0x1.44cf325091dd6p-1" "0x1.8076a2cfdc6b3p-57"
    "0x1.8bc806b151741p-1" "-0x1.2c5e12ed1336dp-55"
    "0x1.1c73b39ae68c8p-1" "0x1.b25dd267f6600p-55"
    "0x1.a9b66290ea1a3p-1" "0x1.9f630e8b6dac8p-60"
    "0x1.e2b5d3806f63bp-2" "0x1.e0d891d3c6841p-58"
    "0x1.c38b2f180bdb1p-1" "-0x1.6e0b1757c8d07p-56"
    "0x1.87de2a6aea963p-2" "-0x1.72cedd3d5a610p-57"
    "0x1.d906bcf328d46p-1" "0x1.457e610231ac2p-56"
    "0x1.294062ed59f06p-2" "-0x1.5d28da2c4612dp-56"
    "0x1.e9f4156c62ddap-1" "0x1.760b1e2e3f81ep-55"
    "0x1.8f8b83c69a60bp-3" "-0x1.26d19b9ff8d82p-57"
    "0x1.f6297cff75cb0p-1" "0x1.562172a361fd3p-56"
    "0x1.917a6bc29b42cp-4" "-0x1.e2718d26ed688p-60"
    "0x1.fd88da3d12526p-1" "-0x1.87df6378811c7p-55"
    "0x0.0p+0" "0x0.0p+0"
    "0x1.0000000000000p+0" "0x0.0p+0"
    "-0x1.917a6bc29b42cp-4" "0x1.e2718d26ed688p-60"
    "0x1.fd88da3d12526p-1" "-0x1.87df6378811c7p-55"
    "-0x1.8f8b83c69a60bp-3" "0x1.26d19b9ff8d82p-57"
    "0x1.f6297cff75cb0p-1" "0x1.562172a361fd3p-56"
    "-0x1.294062ed59f06p-2" "0x1.5d28da2c4612dp-56"
    "0x1.e9f4156c62ddap-1" "0x1.760b1e2e3f81ep-55"
    "-0x1.87de2a6aea963p-2" "0x1.72cedd3d5a610p-57"
    "0x1.d906bcf328d46p-1" "0x1.457e610231ac2p-56"
    "-0x1.e2b5d3806f63bp-2" "-0x1.e0d891d3c6841p-58"
    "0x1.c38b2f180bdb1p-1" "-0x1.6e0b1757c8d07p-56"
    "-0x1.1c73b39ae68c8p-1" "-0x1.b25dd267f6600p-55"
    "0x1.a9b66290ea1a3p-1" "0x1.9f630e8b6dac8p-60"
    "-0x1.44cf325091dd6p-1" "-0x1.8076a2cfdc6b3p-57"
    "0x1.8bc806b151741p-1" "-0x1.2c5e12ed1336dp-55"
    "-0x1.6a09e667f3bcdp-1" "0x1.bdd3413b26456p-55"
    "0x1.6a09e667f3bcdp-1" "-0x1.bdd3413b26456p-55"
    "-0x1.8bc806b151741p-1" "0x1.2c5e12ed1336dp-55"
    "0x1.44cf325091dd6p-1" "0x1.8076a2cfdc6b3p-57"
    "-0x1.a9b66290ea1a3p-1" "-0x1.9f630e8b6dac8p-60"
    "0x1.1c73b39ae68c8p-1" "0x1.b25dd267f6600p-55"
    "-0x1.c38b2f180bdb1p-1" "0x1.6e0b1757c8d07p-56"
    "0x1.e2b5d3806f63bp-2" "0x1.e0d891d3c6841p-58"
    "-0x1.d906bcf328d46p-1" "-0x1.457e610231ac2p-56"
    "0x1.87de2a6aea963p-2" "-0x1.72cedd3d5a610p-57"
    "-0x1.e9f4156c62ddap-1" "-0x1.760b1e2e3f81ep-55"
    "0x1.294062ed59f06p-2" "-0x1.5d28da2c4612dp-56"
    "-0x1.f6297cff75cb0p-1" "-0x1.562172a361fd3p-56"
    "0x1.8f8b83c69a60bp-3" "-0x1.26d19b9ff8d82p-57"
    "-0x1.fd88da3d12526p-1" "0x1.87df6378811c7p-55"
    "0x1.917a6bc29b42cp-4" "-0x1.e2718d26ed688p-60"
    "-0x1.0000000000000p+0" "0x0.0p+0"
    "0x0.0p+0" "0x0.0p+0"
    "-0x1.fd88da3d12526p-1" "0x1.87df6378811c7p-55"
    "-0x1.917a6bc29b42cp-4" "0x1.e2718d26ed688p-60"
    "-0x1.f6297cff75cb0p-1" "-0x1.562172a361fd3p-56"
    "-0x1.8f8b83c69a60bp-3" "0x1.26d19b9ff8d82p-57"
    "-0x1.e9f4156c62ddap-1" "-0x1.760b1e2e3f81ep-55"
    "-0x1.294062ed59f06p-2" "0x1.5d28da2c4612dp-56"
    "-0x1.d906bcf328d46p-1" "-0x1.457e610231ac2p-56"
    "-0x1.87de2a6aea963p-2" "0x1.72cedd3d5a610p-57"
    "-0x1.c38b2f180bdb1p-1" "0x1.6e0b1757c8d07p-56"
    "-0x1.e2b5d3806f63bp-2" "-0x1.e0d891d3c6841p-58"
    "-0x1.a9b66290ea1a3p-1" "-0x1.9f630e8b6dac8p-60"
    "-0x1.1c73b39ae68c8p-1" "-0x1.b25dd267f6600p-55"
    "-0x1.8bc806b151741p-1" "0x1.2c5e12ed1336dp-55"
    "-0x1.44cf325091dd6p-1" "-0x1.8076a2cfdc6b3p-57"
    "-0x1.6a09e667f3bcdp-1" "0x1.bdd3413b26456p-55"
    "-0x1.6a09e667f3bcdp-1" "0x1.bdd3413b26456p-55"
    "-0x1.44cf325091dd6p-1" "-0x1.8076a2cfdc6b3p-57"
    "-0x1.8bc806b151741p-1" "0x1.2c5e12ed1336dp-55"
    "-0x1.1c73b39ae68c8p-1" "-0x1.b25dd267f6600p-55"
    "-0x1.a9b66290ea1a3p-1" "-0x1.9f630e8b6dac8p-60"
    "-0x1.e2b5d3806f63bp-2" "-0x1.e0d891d3c6841p-58"
    "-0x1.c38b2f180bdb1p-1" "0x1.6e0b1757c8d07p-56"
    "-0x1.87de2a6aea963p-2" "0x1.72cedd3d5a610p-57"
    "-0x1.d906bcf328d46p-1" "-0x1.457e610231ac2p-56"
    "-0x1.294062ed59f06p-2" "0x1.5d28da2c4612dp-56"
    "-0x1.e9f4156c62ddap-1" "-0x1.760b1e2e3f81ep-55"
    "-0x1.8f8b83c69a60bp-3" "0x1.26d19b9ff8d82p-57"
    "-0x1.f6297cff75cb0p-1" "-0x1.562172a361fd3p-56"
    "-0x1.917a6bc29b42cp-4" "0x1.e2718d26ed688p-60"
    "-0x1.fd88da3d12526p-1" "0x1.87df6378811c7p-55"
    "0x0.0p+0" "0x0.0p+0"
    "-0x1.0000000000000p+0" "0x0.0p+0"
    "0x1.917a6bc29b42cp-4" "-0x1.e2718d26ed688p-60"
    "-0x1.fd88da3d12526p-1" "0x1.87df6378811c7p-55"
    "0x1.8f8b83c69a60bp-3" "-0x1.26d19b9ff8d82p-57"
    "-0x1.f6297cff75cb0p-1" "-0x1.562172a361fd3p-56"
    "0x1.294062ed59f06p-2" "-0x1.5d28da2c4612dp-56"
    "-0x1.e9f4156c62ddap-1" "-0x1.760b1e2e3f81ep-55"
    "0x1.87de2a6aea963p-2" "-0x1.72cedd3d5a610p-57"
    "-0x1.d906bcf328d46p-1" "-0x1.457e610231ac2p-56"
    "0x1.e2b5d3806f63bp-2" "0x1.e0d891d3c6841p-58"
    "-0x1.c38b2f180bdb1p-1" "0x1.6e0b1757c8d07p-56"
    "0x1.1c73b39ae68c8p-1" "0x1.b25dd267f6600p-55"
    "-0x1.a9b66290ea1a3p-1" "-0x1.9f630e8b6dac8p-60"
    "0x1.44cf325091dd6p-1" "0x1.8076a2cfdc6b3p-57"
    "-0x1.8bc806b151741p-1" "0x1.2c5e12ed1336dp-55"
    "0x1.6a09e667f3bcdp-1" "-0x1.bdd3413b26456p-55"
    "-0x1.6a09e667f3bcdp-1" "0x1.bdd3413b26456p-55"
    "0x1.8bc806b151741p-1" "-0x1.2c5e12ed1336dp-55"
    "-0x1.44cf325091dd6p-1" "-0x1.8076a2cfdc6b3p-57"
    "0x1.a9b66290ea1a3p-1" "0x1.9f630e8b6dac8p-60"
    "-0x1.1c73b39ae68c8p-1" "-0x1.b25dd267f6600p-55"
    "0x1.c38b2f180bdb1p-1" "-0x1.6e0b1757c8d07p-56"
    "-0x1.e2b5d3806f63bp-2" "-0x1.e0d891d3c6841p-58"
    "0x1.d906bcf328d46p-1" "0x1.457e610231ac2p-56"
    "-0x1.87de2a6aea963p-2" "0x1.72cedd3d5a610p-57"
    "0x1.e9f4156c62ddap-1" "0x1.760b1e2e3f81ep-55"
    "-0x1.294062ed59f06p-2" "0x1.5d28da2c4612dp-56"
    "0x1.f6297cff75cb0p-1" "0x1.562172a361fd3p-56"
    "-0x1.8f8b83c69a60bp-3" "0x1.26d19b9ff8d82p-57"
    "0x1.fd88da3d12526p-1" "-0x1.87df6378811c7p-55"
    "-0x1.917a6bc29b42cp-4" "0x1.e2718d26ed688p-60"))
(declaim (type (simple-array double-float (256)) **sincos**))

;;; The bits of 2/pi, the most significant byte first.
(sb-ext:defglobal **two-by-pi**
  (coerce
   #(
    224 241 27 193 12 88 33 116 53 126 196 126 237 175 169 75
    74 41 222 231 28 244 236 197 151 175 31 235 158 212 181 168
    127 121 154 253 24 61 221 38 44 159 60 251 217 180 125 180
    41 104 45 70 188 188 63 96 22 120 255 95 226 127 236 160
    228 247 46 126 17 114 210 231 76 13 230 88 71 230 4 249
    125 209 154 192 113 166 19 18 237 186 212 215 8 162 251 156
    166 196 114 172 119 248 115 72 70 39 168 187 36 25 128 75
    55 9 233 184 145 220 134 21 239 122 175 142 69 249 7 65
    14 241 100 86 138 109 3 119 211 212 71 95 157 240 167 84
    16 57 185 13 230 139 2 0 0 0 0 0 0 0)
   '(simple-array (unsigned-byte 8) (*))))
(declaim (type (simple-array (unsigned-byte 8) (158)) **two-by-pi**))

;;; pi/2 times 2^(i-54), 2^(i-108) and 2^(i-118) for i from 0 to 7.
(sb-ext:defglobal **pi2-high** (doublings (hexf "0x1.921fb54442d18p-54")))
(sb-ext:defglobal **pi2-low** (doublings (hexf "0x1.1a62633145c07p-108")))
(sb-ext:defglobal **pi2-next** (doublings (hexf "0x1.921fb54442d18p-118")))
(declaim (type (simple-array double-float (8)) **pi2-high**))
(declaim (type (simple-array double-float (8)) **pi2-low**))
(declaim (type (simple-array double-float (8)) **pi2-next**))
