;;;; sin and cos in Lisp in place of libm's, ported from AMD's libm

;;; The algorithms and constants are from AOCL-LibM, src/optimized/sin.c, cos.c
;;; and remainder_piby32.h, under this license:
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

;;; The order of every operation is the C's, so that the results are the same
;;; bits as the C gives when the compiler isn't allowed to fuse on its own.
;;; The fused multiply-adds are the ones the C asks for by name, so the CPU
;;; must have FMA.

;;; The out-of-line calls pass a double as the two halves of its bits, because
;;; a full call would box a double argument and a double result.

(in-package "SB-LIBM")

(declaim (optimize (speed 3) (safety 1)))

(defconstant +inv-piby32+ (hexf "0x1.45f306dc9c883p+3"))
(defconstant +shift+ (hexf "0x1.8p52"))   ; adding it rounds to an integer
(defconstant +pi2-hi+ (hexf "0x1.921fb54442d18p+0"))
(defconstant +pi2-lo+ (hexf "0x1.1a62633145c07p-54"))
(defconstant +pi32-1+ (hexf "0x1.921fb54400000p-4"))
(defconstant +pi32-1tail+ (hexf "0x1.0b4611a626331p-38"))
(defconstant +pi32-2+ (hexf "0x1.0b4611a600000p-38"))
(defconstant +pi32-2tail+ (hexf "0x1.3198a2e037073p-73"))
(defconstant +one-by-six+ 0.16666666666666666d0)

;;; sin and cos on [0, pi/4]
(defconstant +s1+ (hexf "-0x1.5555555555555p-3"))
(defconstant +s2+ (hexf "0x1.1111111110bb3p-7"))
(defconstant +s3+ (hexf "-0x1.a01a019e83e5cp-13"))
(defconstant +s4+ (hexf "0x1.71de3796cde01p-19"))
(defconstant +s5+ (hexf "-0x1.ae600b42fdfa7p-26"))
(defconstant +s6+ (hexf "0x1.5e0b2f9a43bb8p-33"))
(defconstant +c1+ (hexf "0x1.5555555555555p-5"))
(defconstant +c2+ (hexf "-0x1.6c16c16c16967p-10"))
(defconstant +c3+ (hexf "0x1.A01A019F4EC91p-16"))
(defconstant +c4+ (hexf "-0x1.27E4FA17F667Bp-22"))
(defconstant +c5+ (hexf "0x1.1EEB690382EECp-29"))
(defconstant +c6+ (hexf "-0x1.907DB47258AA7p-37"))

;;; sin and cos on [-pi/64, pi/64], used with the table
(defconstant +ms1+ (hexf "-0x1.5555555555451p-3"))
(defconstant +ms2+ (hexf "0x1.111111072c563p-7"))
(defconstant +ms3+ (hexf "-0x1.a01321c02ff64p-13"))
(defconstant +mc1+ (hexf "-0x1.fffffffffff3dp-2"))
(defconstant +mc2+ (hexf "0x1.5555554a3495ap-5"))
(defconstant +mc3+ (hexf "-0x1.6c10bd9b0d3bp-10"))

;;; pi/32 as one double and as a head and a tail
(defconstant +lead+ (hexf "0x1.921fb54442d18p-4"))
(defconstant +part1+ (hexf "0x1.921fb50000000p-4"))
(defconstant +part2+ (hexf "0x1.110b460000000p-30"))

;;; Bit patterns of the bounds, to compare with those of an absolute value
(defconstant +piby4-bits+ #x3fe921fb54442d18)
(defconstant +piby2-bits+ #x3ff921fb54442d18)
(defconstant +small-bits+ #x3f20000000000000)     ; 2^-13
(defconstant +smaller-bits+ #x3e40000000000000)   ; 2^-27
(defconstant +huge-bits+ #x4110000000000000)      ; 2^18
(defconstant +inf-bits+ #x7ff0000000000000)
(defconstant +near-zero-bits+ #x3ce0000000000000) ; 2^-49
(defconstant +escalate+ 25)

;;;; Small operations

(declaim (inline fma fnma fms))

(defun fma (a b c)
  "Return A times B plus C, rounded once."
  (declare (type double-float a)
           (type double-float b)
           (type double-float c))
  (%fmadd a b c))

(defun fnma (a b c)
  "Return C minus A times B, rounded once."
  (declare (type double-float a)
           (type double-float b)
           (type double-float c))
  (%fnmadd a b c))

(defun fms (a b c)
  "Return A times B minus C, rounded once."
  (declare (type double-float a)
           (type double-float b)
           (type double-float c))
  (%fmsub a b c))

(declaim (inline abs-bits u64 u64-double))

(defun abs-bits (x)
  "Return the bits of the double X without its sign."
  (declare (type double-float x))
  (logand (sb-kernel:double-float-bits x) #x7fffffffffffffff))

(defun u64 (n)
  "Return the low 64 bits of the integer N."
  (ldb (byte 64 0) n))

(defun u64-double (bits)
  "Return the double whose 64 bits are BITS."
  (declare (type (unsigned-byte 64) bits))
  (sb-kernel:%make-double-float (sb-c::mask-signed-field 64 bits)))

;;;; Polynomials, with the coefficient of the lowest power first

(declaim (inline poly3 poly5 poly6))

(defun poly3 (x c0 c1 c2)
  "Return the polynomial in X with the three coefficients C0 to C2."
  (declare (type double-float x c0 c1 c2))
  (+ (+ c0 (* c1 x))
     (* (* x x) c2)))

(defun poly5 (x c0 c1 c2 c3 c4)
  "Return the polynomial in X with the five coefficients C0 to C4."
  (declare (type double-float x c0 c1 c2 c3 c4))
  (let ((x2 (* x x)))
    (+ (+ (+ c0 (* c1 x))
          (* x2 (+ c2 (* c3 x))))
       (* (* x2 x2) c4))))

(defun poly6 (x c0 c1 c2 c3 c4 c5)
  "Return the polynomial in X with the six coefficients C0 to C5."
  (declare (type double-float x c0 c1 c2 c3 c4 c5))
  (let ((x2 (* x x)))
    (+ (+ (+ c0 (* c1 x))
          (* x2 (+ c2 (* c3 x))))
       (* (* x2 x2) (+ c4 (* c5 x))))))

;;;; Arguments under pi/2, which need no reduction

(declaim (inline sin-quarter sin-direct cos-quarter cos-direct))

(defun sin-quarter (x)
  "Return sin of X, whose magnitude is from pi/4 to pi/2."
  (declare (type double-float x))
  (let* ((r (- +pi2-hi+ (abs x)))
         (q (* r r))
         (s (* 0.5d0 q))
         (w (- s 1d0))
         (p (* (poly6 q +c1+ +c2+ +c3+ +c4+ +c5+ +c6+) (* q q))))
    (float-sign x (- (+ (fnma r +pi2-lo+ (- (+ 1d0 w) s)) p) w))))

(defun sin-direct (x ax)
  "Return sin of X, whose magnitude is under pi/2. AX is the bits of the
magnitude."
  (declare (type double-float x)
           (type (unsigned-byte 63) ax))
  (cond ((> ax +piby4-bits+) (sin-quarter x))
        ((>= ax +small-bits+)
         (let ((x2 (* x x)))
           (fma (* x x2) (poly6 x2 +s1+ +s2+ +s3+ +s4+ +s5+ +s6+) x)))
        ((> ax +smaller-bits+)
         (fma (* (* (- x) x) x) +one-by-six+ x))
        (t x)))

(defun cos-quarter (x)
  "Return cos of X, whose magnitude is from pi/4 to pi/2."
  (declare (type double-float x))
  (let* ((r (- +pi2-hi+ (abs x)))
         (q (* r r))
         (cube (* q r))
         (p (poly5 q +s2+ +s3+ +s4+ +s5+ +s6+))
         (w (fms q (fnma cube p (* 0.5d0 +pi2-lo+)) +pi2-lo+)))
    (- r (fnma +s1+ cube w))))

(defun cos-direct (x ax)
  "Return cos of X, whose magnitude is under pi/2. AX is the bits of the
magnitude."
  (declare (type double-float x)
           (type (unsigned-byte 63) ax))
  (cond ((> ax +piby4-bits+) (cos-quarter x))
        ((>= ax +small-bits+)
         (let ((x2 (* x x)))
           (fma x2
                (fma x2 (poly6 x2 +c1+ +c2+ +c3+ +c4+ +c5+ +c6+) -0.5d0)
                1d0)))
        ((>= ax +smaller-bits+) (fma (* -0.5d0 x) x 1d0))
        (t 1d0)))

;;;; Reduction modulo pi/32 of arguments under 2^18

;;; The reductions return M, R and RR: the argument is M*pi/32 + R + RR, plus
;;; a multiple of 2 pi, where M is from 0 to 63 and RR is what R lacks.

(declaim (inline reduce-further reduce-medium))

(defun reduce-further (rh dn)
  "Return R and RR, using more bits of pi/32. RH is what is left after the
first part of DN times pi/32 has been taken away."
  (declare (type double-float rh)
           (type double-float dn))
  (let* ((part (* dn +pi32-2+))
         (high (- rh part))
         (tail (fms dn +pi32-2tail+ (- (- rh high) part)))
         (r (- high tail)))
    (values r (- (- high r) tail))))

(defun reduce-medium (x ax)
  "Return M, R and RR for X, whose magnitude is under 2^18. AX is the bits of
the magnitude."
  (declare (type double-float x)
           (type (unsigned-byte 63) ax))
  (let* ((shifted (fma x +inv-piby32+ +shift+))
         (m (ldb (byte 6 0) (sb-kernel:double-float-low-bits shifted)))
         (dn (- shifted +shift+))
         (rh (fnma dn +pi32-1+ x))
         (tail (* dn +pi32-1tail+))
         (r (- rh tail)))
    ;; A big drop in the exponent means that bits have cancelled.
    (if (> (- (ash ax -52) (ash (abs-bits r) -52)) +escalate+)
        (multiple-value-bind (r rr) (reduce-further rh dn)
          (values m r rr))
        (values m r (- (- rh r) tail)))))

;;;; Reduction modulo pi/32 of arguments from 2^18, after Payne and Hanek

(declaim (inline two-by-pi-word two-by-pi-product))

(defun two-by-pi-word (start)
  "Return the eight bytes of 2/pi from START as one integer, the byte at START
lowest."
  (declare (type (integer 0 150) start))
  (let ((bytes **two-by-pi**))
    (sb-sys:with-pinned-objects (bytes)
      (sb-sys:sap-ref-64 (sb-sys:vector-sap bytes) start))))

(defun two-by-pi-product (ax)
  "Return three words, the highest first, of the mantissa of the double with
the bits AX times the part of 2/pi which matters for its exponent."
  (declare (type (unsigned-byte 63) ax))
  (let ((mantissa (logior (ldb (byte 52 0) ax) (ash 1 52)))
        (start (max 0 (- 134 (ash (- (ash ax -52) 1023) -3)))))
    (declare (type (integer 0 134) start))
    (sb-int:binding*
        (((high0 low0) (sb-bignum:%multiply-and-add
                        mantissa (two-by-pi-word start) 0))
         ((high1 low1) (sb-bignum:%multiply-and-add
                        mantissa (two-by-pi-word (+ start 8)) high0))
         ((nil low2) (sb-bignum:%multiply-and-add
                      mantissa (two-by-pi-word (+ start 16)) high1)))
      (values low2 low1 low0))))

;;; The rest of the huge reduction is for arguments so close to a multiple of
;;; pi/32 that one word of the product doesn't hold enough bits.

(declaim (inline align-words top-bit low-part times-piby32))

(defun top-bit (word)
  "Return the position of the highest set bit of WORD, or 0 if none is set."
  (declare (type (unsigned-byte 64) word))
  (max 0 (1- (integer-length word))))

(defun align-words (w0 w1 w2 shift)
  "Return the two highest words of W0, W1 and W2 shifted right by SHIFT bits,
or left if SHIFT is negative."
  (declare (type (unsigned-byte 64) w0 w1 w2)
           (type (integer -52 11) shift))
  (cond ((plusp shift)
         (values (ash w0 (- shift))
                 (logior (ash w1 (- shift)) (u64 (ash w0 (- 64 shift))))))
        ((minusp shift)
         (values (logior (u64 (ash w0 (- shift))) (ash w1 (- -64 shift)))
                 (logior (u64 (ash w1 (- shift))) (ash w2 (- -64 shift)))))
        (t (values w0 w1))))

(defun low-part (word exponent sign)
  "Return the double which holds the bits of WORD below the high part, which
has the biased EXPONENT. SIGN is the sign bit of both."
  (declare (type (unsigned-byte 64) word)
           (type (integer 0 2047) exponent)
           (type (unsigned-byte 64) sign))
  (let* ((count (- 64 (top-bit word)))
         (rest (if (< count 64) (u64 (ash word count)) 0)))
    (u64-double (logior (ash (ldb (byte 11 0) (- exponent count 52)) 52)
                        (ash rest -12)
                        sign))))

(defun times-piby32 (high low)
  "Return HIGH plus LOW times pi/32, as a double and what it lacks."
  (declare (type double-float high)
           (type double-float low))
  (let* ((head (sb-kernel:%make-double-float
                (logand (sb-kernel:double-float-bits high) -134217728)))
         (c (* +lead+ high))
         (cc (+ (+ (+ (- (* +part1+ head) c)
                      (* +part1+ (- high head)))
                   (* +part2+ high))
                (* +lead+ low)))
         (r (+ c cc)))
    (values r (+ (- c r) cc))))

;; The C keeps this out of line. It is inline here because the values of a full
;; call are boxed, and then so are the ones they join on the usual path.
(declaim (inline residual-near-zero))

(defun residual-near-zero (ax low-exponent)
  "Return R and RR for the argument with the bits AX, keeping every bit of the
fraction. LOW-EXPONENT is the low three bits of the argument's exponent."
  (declare (type (unsigned-byte 63) ax)
           (type (integer 0 7) low-exponent))
  (multiple-value-bind (w0 w1 w2) (two-by-pi-product ax)
    (let* ((shift (- 50 low-exponent))
           (flip (if (logbitp (1- shift) w0) (u64 -1) 0))
           (sign (logand flip (ash 1 63)))
           (exponent (- low-exponent 50)))
      (setf w0 (logand (logxor w0 flip) (1- (ash 1 shift)))
            w1 (logxor w1 flip)
            w2 (logxor w2 flip))
      (when (zerop w0)
        (setf w0 w1
              w1 w2
              w2 0)
        (decf exponent 64))
      (incf exponent (top-bit w0))
      (multiple-value-bind (high low)
          (align-words w0 w1 w2 (- (top-bit w0) 52))
        (times-piby32
         (u64-double (logior (ash (+ exponent 1023) 52)
                             (logandc2 high (ash 1 52))
                             sign))
         (low-part low (+ exponent 1023) sign))))))

(declaim (inline word-double residual reduce-huge))

(defun word-double (word)
  "Return the double nearest to the integer WORD, which has up to 64 bits."
  (declare (type (unsigned-byte 64) word))
  ;; FLOAT is a full call which boxes WORD when the top bit can be set.
  (if (< word (ash 1 63))
      (float word 1d0)
      ;; Halve it, keeping the bit which drops out so that rounding sees it.
      (* 2d0 (float (logior (ash word -1) (logand word 1)) 1d0))))

(defun residual (w0 w1 negate low-exponent)
  "Return R and RR from the two highest words W0 and W1 of the fraction,
negated if NEGATE is true. LOW-EXPONENT is the low three bits of the
argument's exponent."
  (declare (type (unsigned-byte 50) w0)
           (type (unsigned-byte 64) w1)
           (type (integer 0 7) low-exponent))
  (let* ((d0 (if negate (- (float w0 1d0)) (float w0 1d0)))
         (d1 (if negate (- (word-double w1)) (word-double w1)))
         (scale (aref **pi2-high** low-exponent))
         (high (* d0 scale))
         (low (+ (+ (fms d0 scale high)
                    (* d0 (aref **pi2-low** low-exponent)))
                 (* d1 (aref **pi2-next** low-exponent))))
         (r (+ high low)))
    (values r (+ (- high r) low))))

(defun reduce-huge (ax)
  "Return M, R and RR for the magnitude with the bits AX, which is 2^18 or
more."
  (declare (type (unsigned-byte 63) ax))
  (let* ((low-exponent (logand (- (ash ax -52) 1023) 7))
         (shift (- 50 low-exponent)))
    (multiple-value-bind (w0 w1) (two-by-pi-product ax)
      (let* ((half (ldb (byte 1 (1- shift)) w0))
             (flip (if (= half 1) (u64 -1) 0))
             (m (ldb (byte 6 0) (+ (ash w0 (- shift)) half))))
        (multiple-value-bind (r rr)
            (residual (logand (logxor w0 flip) (1- (ash 1 shift)))
                      (logxor w1 flip)
                      (= half 1)
                      low-exponent)
          (if (< (abs-bits r) +near-zero-bits+)
              (multiple-value-bind (r rr)
                  (residual-near-zero ax low-exponent)
                (values m r rr))
              (values m r rr)))))))

;;;; The functions

(declaim (inline sin-compose cos-compose))

(defun sin-compose (m r rr)
  "Return sin of M*pi/32 + R + RR, from the table entry M."
  (declare (type (unsigned-byte 6) m)
           (type double-float r)
           (type double-float rr))
  (let* ((i (* 4 m))
         (tc (aref **sincos** i))
         (ts (aref **sincos** (+ i 2)))
         (r2 (* r r))
         (cp (poly3 r2 +mc1+ +mc2+ +mc3+))
         (sp (poly3 r2 +ms1+ +ms2+ +ms3+))
         (big (fma r tc ts))
         (poly (fma tc (* r sp) (* ts cp)))
         (tail (fma r (aref **sincos** (+ i 1)) (aref **sincos** (+ i 3))))
         (cor (fma rr (fnma r ts tc) (fma r tc (- ts big)))))
    (+ big (fma r2 poly (+ tail cor)))))

(defun cos-compose (m r rr)
  "Return cos of M*pi/32 + R + RR, from the table entry M."
  (declare (type (unsigned-byte 6) m)
           (type double-float r)
           (type double-float rr))
  (let* ((i (* 4 m))
         (tc (aref **sincos** i))
         (ts (aref **sincos** (+ i 2)))
         (r2 (* r r))
         (cp (poly3 r2 +mc1+ +mc2+ +mc3+))
         (sp (poly3 r2 +ms1+ +ms2+ +ms3+))
         (big (fnma r ts tc))
         (poly (fnma ts (* r sp) (* tc cp)))
         (tail (fnma r (aref **sincos** (+ i 3)) (aref **sincos** (+ i 1))))
         (cor (fma rr (fnma r tc (- ts)) (fnma r ts (- tc big)))))
    (+ big (fma r2 poly (+ tail cor)))))

;;;; Arguments from pi/2 on, which are reduced out of line

(declaim (inline sin-reduced cos-reduced))

(defun sin-reduced (x)
  "Return the sine of X, whose magnitude is pi/2 or more."
  (declare (type double-float x))
  (let ((ax (abs-bits x)))
    (cond ((>= ax +inf-bits+) (- x x))
          ((< ax +huge-bits+)
           (multiple-value-bind (m r rr) (reduce-medium x ax)
             (sin-compose m r rr)))
          (t
           (multiple-value-bind (m r rr) (reduce-huge ax)
             ;; sin is odd, and the reduction was of the magnitude.
             (if (minusp (sb-kernel:double-float-high-bits x))
                 (sin-compose (ldb (byte 6 0) (- 64 m)) (- r) (- rr))
                 (sin-compose m r rr)))))))

(defun cos-reduced (x)
  "Return the cosine of X, whose magnitude is pi/2 or more."
  (declare (type double-float x))
  (let ((ax (abs-bits x)))
    (cond ((>= ax +inf-bits+) (- x x))
          ((< ax +huge-bits+)
           (multiple-value-bind (m r rr) (reduce-medium (abs x) ax)
             (cos-compose m r rr)))
          (t
           (multiple-value-bind (m r rr) (reduce-huge ax)
             (cos-compose m r rr))))))

(defmacro def-out-of-line (name halves reduced)
  `(progn
     (defun ,halves (high low)
       "Return the two halves of the bits of the result for the double whose
bits have the halves HIGH and LOW."
       (declare (type (signed-byte 32) high)
                (type (unsigned-byte 32) low))
       (let ((result (,reduced (sb-kernel:make-double-float high low))))
         (values (sb-kernel:double-float-high-bits result)
                 (sb-kernel:double-float-low-bits result))))
     (declaim (inline ,name))
     (defun ,name (x)
       "Return the result for X, whose magnitude is pi/2 or more, without
boxing it."
       (declare (type double-float x))
       (multiple-value-bind (high low)
           (,halves (sb-kernel:double-float-high-bits x)
                    (sb-kernel:double-float-low-bits x))
         (sb-kernel:make-double-float high low)))))

(def-out-of-line sin-call sin-halves sin-reduced)
(def-out-of-line cos-call cos-halves cos-reduced)

;;;; The replacements for the calls to libm

(declaim (inline sb-kernel:%sin sb-kernel:%cos))

(defun sb-kernel:%sin (x)
  "Return the sine of X."
  (declare (type double-float x))
  (sb-ext:truly-the
   (double-float -1d0 1d0)
   (let ((ax (abs-bits x)))
     (if (< ax +piby2-bits+)
         (sin-direct x ax)
         (sin-call x)))))

(defun sb-kernel:%cos (x)
  "Return the cosine of X."
  (declare (type double-float x))
  (sb-ext:truly-the
   (double-float -1d0 1d0)
   (let ((ax (abs-bits x)))
     (if (< ax +piby2-bits+)
         (cos-direct x ax)
         (cos-call x)))))
