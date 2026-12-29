;;;; Scalar fused multiply-add for the libm functions written in Lisp

;;; These are VFMADD213SD and its relatives with no check of the CPU, so a core
;;; built with :SB-LISP-LIBM needs a CPU with FMA. The VOPs are in a file of
;;; their own because they have to be loaded before anything uses them.

(defpackage "SB-LIBM"
  (:use "CL"))

(in-package "SB-LIBM")

(macrolet
    ((def (name instruction)
       `(progn
          (sb-c:defknown ,name (double-float double-float double-float)
              double-float
              (sb-c::movable sb-c::flushable)
            :overwrite-fndb-silently t)
          (sb-c:define-vop (,name)
            (:translate ,name)
            (:policy :fast-safe)
            (:args (a :scs (sb-vm::double-reg) :target r)
                   (b :scs (sb-vm::double-reg) :to :save)
                   (c :scs (sb-vm::double-reg) :to :save))
            (:arg-types sb-vm::double-float
                        sb-vm::double-float
                        sb-vm::double-float)
            (:results (r :scs (sb-vm::double-reg) :from (:argument 0)))
            (:result-types sb-vm::double-float)
            (:generator 4
              (unless (sb-c::location= a r)
                (sb-assem:inst sb-x86-64-asm::movaps r a))
              (sb-assem:inst ,instruction r b c))))))
  (def %fmadd sb-x86-64-asm::vfmadd213sd)    ; a*b + c
  (def %fnmadd sb-x86-64-asm::vfnmadd213sd)  ; c - a*b
  (def %fmsub sb-x86-64-asm::vfmsub213sd))   ; a*b - c
