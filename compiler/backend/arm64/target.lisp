;;;; Target definitions for the ARM64 backend

(in-package :mezzano.compiler.backend.arm64)

(defmethod ra:callee-saved-value-registers ((target c:arm64-target))
  '(:x13 :x14))

(defmethod ra:target-argument-registers ((target c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4))

(defmethod ra:target-return-register ((target c:arm64-target))
  :x0)

(defmethod ra:target-funcall-register ((target c:arm64-target))
  :x6)

(defmethod ra:target-count-register ((target c:arm64-target))
  :x5)

(defmethod ra:valid-physical-registers-for-kind ((kind (eql :value)) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x6 :x7 :x13 :x14))

(defmethod ra:valid-physical-registers-for-kind ((kind (eql :integer)) (architecture c:arm64-target))
  ;; x12 not used here. Reserved for memory indexes.
  '(:x5 :x9 :x10 :x11))

(defmethod ra:valid-physical-registers-for-kind ((kind (eql :single-float)) (architecture c:arm64-target))
  '(:q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:valid-physical-registers-for-kind ((kind (eql :double-float)) (architecture c:arm64-target))
  '(:q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:valid-physical-registers-for-kind ((kind (eql :advsimd)) (architecture c:arm64-target))
  '(:q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir::base-call-instruction) (architecture c:arm64-target))
  (if (ir::call-involved-in-nlx instruction)
      '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
        :x8 :x9 :x10 :x11 :x12 :x13 :x14 :x15
        :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
        :x24 :x25
        :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
        :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
        :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
        :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31)
      '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
        :x8 :x9 :x10 :x11 :x12 :x15
        :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
        :x24 :x25
        :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
        :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
        :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
        :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31)))

(defmethod ra:instruction-clobbers ((instruction ir:argument-setup-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:save-multiple-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:restore-multiple-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:forget-multiple-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:begin-nlx-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:nlx-entry-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x13 :x14 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:nlx-entry-multiple-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x13 :x14 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:values-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:multiple-value-bind-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:switch-instruction) (architecture c:arm64-target))
  '(:x9 :x10))

(defmethod ra:instruction-clobbers ((instruction ir:push-special-stack-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:flush-binding-cache-entry-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:unbind-instruction) (architecture c:arm64-target))
  '(:x6 :x7 :x9 :x10))

(defmethod ra:instruction-clobbers ((instruction ir:disestablish-block-or-tagbody-instruction) (architecture c:arm64-target))
  '(:x9 :x6 :x7))

(defmethod ra:instruction-clobbers ((instruction ir:disestablish-unwind-protect-instruction) (architecture c:arm64-target))
  '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
    :x8 :x9 :x10 :x11 :x12 :x15
    :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
    :x24 :x25
    :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
    :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
    :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
    :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31))

(defmethod ra:instruction-clobbers ((instruction ir:make-dx-simple-vector-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:make-dx-typed-vector-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:make-dx-cons-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:make-dx-closure-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:box-single-float-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:instruction-clobbers ((instruction ir:unbox-single-float-instruction) (architecture c:arm64-target))
  '(:x9))

(defmethod ra:adjust-register-for-vreg-width ((kind (eql :single-float)) physical (architecture c:arm64-target))
  (ecase physical
    (:q0 :s0)
    (:q1 :s1)
    (:q2 :s2)
    (:q3 :s3)
    (:q4 :s4)
    (:q5 :s5)
    (:q6 :s6)
    (:q7 :s7)
    (:q8 :s8)
    (:q9 :s9)
    (:q10 :s10)
    (:q11 :s11)
    (:q12 :s12)
    (:q13 :s13)
    (:q14 :s14)
    (:q15 :s15)
    (:q16 :s16)
    (:q17 :s17)
    (:q18 :s18)
    (:q19 :s19)
    (:q20 :s20)
    (:q21 :s21)
    (:q22 :s22)
    (:q23 :s23)
    (:q24 :s24)
    (:q25 :s25)
    (:q26 :s26)
    (:q27 :s27)
    (:q28 :s28)
    (:q29 :s29)
    (:q30 :s30)
    (:q31 :s31)))

(defmethod ra:adjust-register-for-vreg-width ((kind (eql :double-float)) physical (architecture c:arm64-target))
  (ecase physical
    (:q0 :d0)
    (:q1 :d1)
    (:q2 :d2)
    (:q3 :d3)
    (:q4 :d4)
    (:q5 :d5)
    (:q6 :d6)
    (:q7 :d7)
    (:q8 :d8)
    (:q9 :d9)
    (:q10 :d10)
    (:q11 :d11)
    (:q12 :d12)
    (:q13 :d13)
    (:q14 :d14)
    (:q15 :d15)
    (:q16 :d16)
    (:q17 :d17)
    (:q18 :d18)
    (:q19 :d19)
    (:q20 :d20)
    (:q21 :d21)
    (:q22 :d22)
    (:q23 :d23)
    (:q24 :d24)
    (:q25 :d25)
    (:q26 :d26)
    (:q27 :d27)
    (:q28 :d28)
    (:q29 :d29)
    (:q30 :d30)
    (:q31 :d31)))

(defmethod ra:register-unit (register (target c:arm64-target))
  (case (lap::register-class register)
    ((:fp-8 :fp-16 :fp-32 :fp-64)
     (lap::convert-width register 128))
    (:gpr-32 (lap::convert-width register 64))
    (t register)))

(defmethod ra:scalar-save-kind ((target c:arm64-target))
  :advsimd)
