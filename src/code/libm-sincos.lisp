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
