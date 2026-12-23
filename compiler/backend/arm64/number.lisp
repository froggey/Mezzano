;;;; Number related ARM64 builtin operations

(in-package :mezzano.compiler.backend.arm64)

(define-builtin sys.int::fixnump ((object) :eq)
  (emit (make-instance 'arm64-instruction
                       :opcode 'lap:ands
                       :operands (list :xzr object sys.int::+fixnum-tag-mask+)
                       :inputs (list object)
                       :outputs (list))))

(define-builtin mezzano.runtime::%fixnum-+ ((lhs rhs) result)
  (let ((out (make-instance 'ir:label :phis (list result)))
        (overflow (make-instance 'ir:label :name :+-overflow))
        (no-overflow (make-instance 'ir:label :name :+-no-overflow))
        (fixnum-result (make-instance 'ir:virtual-register))
        (bignum-result (make-instance 'ir:virtual-register)))
    (cond ((and (constant-value-p rhs 'integer)
                (<= 0 (ash (fetch-constant-value rhs) sys.int::+n-fixnum-bits+) 4095))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:adds
                                :operands (list fixnum-result
                                                lhs
                                                (ash (fetch-constant-value rhs)
                                                     sys.int::+n-fixnum-bits+))
                                :inputs (list lhs)
                                :outputs (list fixnum-result))))
          ((and (constant-value-p rhs 'integer)
                (<= 0 (ash (- (fetch-constant-value rhs)) sys.int::+n-fixnum-bits+) 4095))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs
                                :operands (list fixnum-result
                                                lhs
                                                (ash (- (fetch-constant-value rhs))
                                                     sys.int::+n-fixnum-bits+))
                                :inputs (list lhs)
                                :outputs (list fixnum-result))))
          (t
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:adds
                                :operands (list fixnum-result lhs rhs)
                                :inputs (list lhs rhs)
                                :outputs (list fixnum-result)))))
    (emit (make-instance 'arm64-branch-instruction
                         :opcode 'lap:b.vs
                         :true-target overflow
                         :false-target no-overflow))
    (emit no-overflow)
    (emit (make-instance 'ir:jump-instruction
                         :target out
                         :values (list fixnum-result)))
    ;; Build a bignum on overflow.
    ;; Recover the full value using the carry bit.
    (emit overflow)
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:adc
                         :operands (list :x9 :xzr :xzr)
                         :inputs (list)
                         :outputs (list :x9)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:add
                         :operands (list :x9 :xzr :x9 :lsl 63)
                         :inputs (list :x9)
                         :outputs (list :x9)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:add
                         :operands (list :x10 :x9 fixnum-result :lsr 1)
                         :inputs (list :x9 fixnum-result)
                         :outputs (list :x10)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:named-call
                         :operands '(sys.int::%%make-bignum-64-x10)
                         :inputs '(:x10)
                         :outputs (list :x0)
                         :clobbers '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
                                     :x8 :x9 :x10 :x11 :x12 :x15
                                     :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
                                     :x24 :x25
                                     :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
                                     :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
                                     :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
                                     :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31)))
    (emit (make-instance 'ir:move-instruction
                         :destination bignum-result
                         :source :x0))
    (emit (make-instance 'ir:jump-instruction :target out :values (list bignum-result)))
    (emit out)))

(define-builtin mezzano.compiler::%fast-fixnum-+ ((lhs rhs) result)
  (cond ((and (constant-value-p rhs 'integer)
              (<= 0 (ash (fetch-constant-value rhs) sys.int::+n-fixnum-bits+) 4095))
         (emit (make-instance 'arm64-instruction
                              :opcode 'lap:add
                              :operands (list result
                                              lhs
                                              (ash (fetch-constant-value rhs)
                                                   sys.int::+n-fixnum-bits+))
                              :inputs (list lhs)
                              :outputs (list result))))
        ((and (constant-value-p rhs 'integer)
              (<= 0 (ash (- (fetch-constant-value rhs)) sys.int::+n-fixnum-bits+) 4095))
         (emit (make-instance 'arm64-instruction
                              :opcode 'lap:sub
                              :operands (list result
                                              lhs
                                              (ash (- (fetch-constant-value rhs))
                                                   sys.int::+n-fixnum-bits+))
                              :inputs (list lhs)
                              :outputs (list result))))
          (t
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:add
                                :operands (list result lhs rhs)
                                :inputs (list lhs rhs)
                                :outputs (list result))))))

(define-builtin mezzano.runtime::%fixnum-- ((lhs rhs) result)
  (let ((out (make-instance 'ir:label :phis (list result)))
        (overflow (make-instance 'ir:label :name :--overflow))
        (no-overflow (make-instance 'ir:label :name :--no-overflow))
        (fixnum-result (make-instance 'ir:virtual-register))
        (bignum-result (make-instance 'ir:virtual-register)))
    (cond ((and (constant-value-p rhs 'integer)
                (<= 0 (ash (fetch-constant-value rhs) sys.int::+n-fixnum-bits+) 4095))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs
                                :operands (list fixnum-result
                                                lhs
                                                (ash (fetch-constant-value rhs)
                                                     sys.int::+n-fixnum-bits+))
                                :inputs (list lhs)
                                :outputs (list fixnum-result))))
          ((and (constant-value-p rhs 'integer)
                (<= 0 (ash (- (fetch-constant-value rhs)) sys.int::+n-fixnum-bits+) 4095))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:adds
                                :operands (list fixnum-result
                                                lhs
                                                (ash (- (fetch-constant-value rhs))
                                                     sys.int::+n-fixnum-bits+))
                                :inputs (list lhs)
                                :outputs (list fixnum-result))))
          (t
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs
                                :operands (list fixnum-result lhs rhs)
                                :inputs (list lhs rhs)
                                :outputs (list fixnum-result)))))
    (emit (make-instance 'arm64-branch-instruction
                         :opcode 'lap:b.vs
                         :true-target overflow
                         :false-target no-overflow))
    (emit no-overflow)
    (emit (make-instance 'ir:jump-instruction
                         :target out
                         :values (list fixnum-result)))
    ;; Build a bignum on overflow.
    ;; Recover the full value using the carry bit.
    (emit overflow)
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:adc
                         :operands (list :x9 :xzr :xzr)
                         :inputs (list)
                         :outputs (list :x9)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:add
                         :operands (list :x9 :xzr :x9 :lsl 63)
                         :inputs (list :x9)
                         :outputs (list :x9)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:add
                         :operands (list :x10 :x9 fixnum-result :lsr 1)
                         :inputs (list :x9 fixnum-result)
                         :outputs (list :x10)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:named-call
                         :operands '(sys.int::%%make-bignum-64-x10)
                         :inputs '(:x10)
                         :outputs (list :x0)
                         :clobbers '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
                                     :x8 :x9 :x10 :x11 :x12 :x15
                                     :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
                                     :x24 :x25
                                     :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
                                     :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
                                     :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
                                     :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31)))
    (emit (make-instance 'ir:move-instruction
                         :destination bignum-result
                         :source :x0))
    (emit (make-instance 'ir:jump-instruction :target out :values (list bignum-result)))
    (emit out)))

(define-builtin mezzano.compiler::%fast-fixnum-- ((lhs rhs) result)
  (cond ((and (constant-value-p rhs 'integer)
              (<= 0 (ash (fetch-constant-value rhs) sys.int::+n-fixnum-bits+) 4095))
         (emit (make-instance 'arm64-instruction
                              :opcode 'lap:sub
                              :operands (list result
                                              lhs
                                              (ash (fetch-constant-value rhs)
                                                   sys.int::+n-fixnum-bits+))
                              :inputs (list lhs)
                              :outputs (list result))))
        ((and (constant-value-p rhs 'integer)
              (<= 0 (ash (- (fetch-constant-value rhs)) sys.int::+n-fixnum-bits+) 4095))
         (emit (make-instance 'arm64-instruction
                              :opcode 'lap:add
                              :operands (list result
                                              lhs
                                              (ash (- (fetch-constant-value rhs))
                                                   sys.int::+n-fixnum-bits+))
                              :inputs (list lhs)
                              :outputs (list result))))
        (t
         (emit (make-instance 'arm64-instruction
                              :opcode 'lap:sub
                              :operands (list result lhs rhs)
                              :inputs (list lhs rhs)
                              :outputs (list result))))))

;; Bitwise ops
(macrolet ((def (name inst)
             `(define-builtin ,name ((lhs rhs) result)
                (cond ((and (constant-value-p rhs 'integer)
                            (lap:encodable-bit-mask-p (ash (fetch-constant-value rhs)
                                                           sys.int::+n-fixnum-bits+)
                                                      64))
                       (emit (make-instance 'arm64-instruction
                                            :opcode ',inst
                                            :operands (list result lhs (ash (fetch-constant-value rhs)
                                                                            sys.int::+n-fixnum-bits+))
                                            :inputs (list lhs)
                                            :outputs (list result))))
                      (t
                       (emit (make-instance 'arm64-instruction
                                            :opcode ',inst
                                            :operands (list result lhs rhs)
                                            :inputs (list lhs rhs)
                                            :outputs (list result))))))))
  (def mezzano.runtime::%fixnum-logand lap:and)
  (def mezzano.compiler::%fast-fixnum-logand lap:and)
  (def mezzano.runtime::%fixnum-logior lap:orr)
  (def mezzano.compiler::%fast-fixnum-logior lap:orr)
  (def mezzano.runtime::%fixnum-logxor lap:eor)
  (def mezzano.compiler::%fast-fixnum-logxor lap:eor))

(define-builtin mezzano.runtime::%fixnum-< ((lhs rhs) :lt)
  (emit (make-instance 'arm64-instruction
                       :opcode 'lap:subs
                       :operands (list :xzr lhs rhs)
                       :inputs (list lhs rhs)
                       :outputs '())))

(define-builtin mezzano.runtime::%fixnum-<-unsigned ((lhs rhs) :cc)
  (emit (make-instance 'arm64-instruction
                       :opcode 'lap:subs
                       :operands (list :xzr lhs rhs)
                       :inputs (list lhs rhs)
                       :outputs '())))

(define-builtin mezzano.compiler::%fast-fixnum-left-shift ((integer count) result)
  (cond ((constant-value-p count '(integer 0))
         (let ((count-value (fetch-constant-value count)))
           (cond ((>= count-value (- 64 sys.int::+n-fixnum-bits+))
                  ;; All bits shifted out.
                  ;; Turn INTEGER into 0.
                  (emit (make-instance 'ir:constant-instruction
                                       :destination result
                                       :value 0)))
                 ((zerop count-value)
                  (emit (make-instance 'ir:move-instruction
                                       :destination result
                                       :source integer)))
                 (t
                  (emit (make-instance 'arm64-instruction
                                       :opcode 'lap:lsl
                                       :operands (list result integer count-value)
                                       :inputs (list integer)
                                       :outputs (list result)))))))
        (t
         ;; No need to test for overlong shift counts here. The result must fit
         ;; in a fixnum, so obviously the count is within range or the input
         ;; is 0.
         (let ((count-value (make-instance 'ir:virtual-register :kind :integer)))
           (emit (make-instance 'ir:unbox-fixnum-instruction
                                :source count
                                :destination count-value))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:lsl
                                :operands (list result integer count-value)
                                :inputs (list integer count-value)
                                :outputs (list result)))))))

(define-builtin mezzano.compiler::%fast-ub32-left-shift ((integer count) result)
  (cond ((constant-value-p count '(integer 0))
         (let ((count-value (fetch-constant-value count)))
           (cond ((>= count-value 32)
                  ;; All bits shifted out.
                  ;; Turn INTEGER into 0.
                  (emit (make-instance 'ir:constant-instruction
                                       :destination result
                                       :value 0)))
                 ((zerop count-value)
                  (emit (make-instance 'ir:move-instruction
                                       :destination result
                                       :source integer)))
                 ((eql count-value 31)
                  ;; this is the only constant case where a
                  ;; full 63-bit result can be generated.
                  (let ((result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
                    (emit (make-instance 'arm64-instruction
                                         :opcode 'lap:lsl
                                         ;; we subtract one here to account for the
                                         ;; preexisting fixnum shift, effectively
                                         ;; unboxing it in the same operation.
                                         :operands (list result-unboxed integer (1- count-value))
                                         :inputs (list integer)
                                         :outputs (list result-unboxed)))
                    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                                         :source result-unboxed
                                         :destination result))))
                 (t
                  (emit (make-instance 'arm64-instruction
                                       :opcode 'lap:lsl
                                       :operands (list result integer count-value)
                                       :inputs (list integer)
                                       :outputs (list result)))))))
          (t
           ;; No need to test for overlong shift counts here. The result must fit
           ;; in a ub64, so obviously the count is within range or the input
           ;; is 0.
           (let ((result-unboxed (make-instance 'ir:virtual-register :kind :integer))
                 (value-unboxed (make-instance 'ir:virtual-register :kind :integer))
                 (count-value (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-fixnum-instruction
                                  :source count
                                  :destination count-value))
             (emit (make-instance 'ir:unbox-fixnum-instruction
                                  :source integer
                                  :destination value-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:lsl
                                  :operands (list result-unboxed value-unboxed count-value)
                                  :inputs (list value-unboxed count-value)
                                  :outputs (list result-unboxed)))
             (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                                  :source result-unboxed
                                  :destination result))))))

(define-builtin mezzano.runtime::%fixnum-right-shift ((integer count) result)
  ;; INTEGER and COUNT must both be fixnums.
  (cond ((constant-value-p count '(integer 0))
         (let ((count-value (fetch-constant-value count))
               (temp (make-instance 'ir:virtual-register :kind :integer)))
           (cond ((>= count-value (- 64 sys.int::+n-fixnum-bits+))
                  ;; All bits shifted out.
                  (emit (make-instance 'arm64-instruction
                                       :opcode 'lap:add
                                       :operands (list temp :xzr integer :asr 63)
                                       :inputs (list integer)
                                       :outputs (list temp))))
                 (t
                  (emit (make-instance 'arm64-instruction
                                       :opcode 'lap:add
                                       :operands (list temp :xzr integer :asr count-value)
                                       :inputs (list integer)
                                       :outputs (list temp)))))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:and
                                :operands (list result temp (- (ash 1 sys.int::+n-fixnum-bits+)))
                                :inputs (list temp)
                                :outputs (list result)))))
        (t
         ;; Shift right by arbitrary count.
         (let ((done-label (make-instance 'ir:label :name :fixnum-right-shift-done :phis (list result)))
               (sign-extend (make-instance 'ir:label :name :fixnum-right-shift-sign-extend))
               (no-extend (make-instance 'ir:label :name :fixnum-right-shift-no-extend))
               (extend-temp (make-instance 'ir:virtual-register :kind :integer))
               (extend-result (make-instance 'ir:virtual-register))
               (unboxed-shift-count (make-instance 'ir:virtual-register :kind :integer))
               (shift-temp (make-instance 'ir:virtual-register :kind :integer))
               (shift-result (make-instance 'ir:virtual-register)))
           ;; A64 masks the shift count to 6 bits, test if all the bits were shifted out.
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs
                                :operands (list :xzr count (c::fixnum-to-raw 64))
                                :inputs (list count)
                                :outputs (list)))
           (emit (make-instance 'arm64-branch-instruction
                                :opcode 'lap:b.cs
                                :true-target sign-extend
                                :false-target no-extend))
           (emit sign-extend)
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:add
                                :operands (list extend-temp :xzr integer :asr 63)
                                :inputs (list integer)
                                :outputs (list extend-temp)))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:and
                                :operands (list extend-result extend-temp (- (ash 1 sys.int::+n-fixnum-bits+)))
                                :inputs (list extend-temp)
                                :outputs (list extend-result)))
           (emit (make-instance 'ir:jump-instruction
                                :target done-label
                                :values (list extend-result)))
           (emit no-extend)
           ;; Unbox count.
           (emit (make-instance 'ir:unbox-fixnum-instruction
                                :source count
                                :destination unboxed-shift-count))
           ;; Shift, mask & produce result.
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:asrv
                                :operands (list shift-temp integer unboxed-shift-count)
                                :inputs (list integer unboxed-shift-count)
                                :outputs (list shift-temp)))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:and
                                :operands (list shift-result shift-temp (- (ash 1 sys.int::+n-fixnum-bits+)))
                                :inputs (list shift-temp)
                                :outputs (list shift-result)))
           (emit (make-instance 'ir:jump-instruction
                                :target done-label
                                :values (list shift-result)))
           (emit done-label)))))

(define-builtin mezzano.runtime::%ub64-right-shift-in-limits ((integer count) result)
  (when (constant-value-p count '(eql 0))
    ;; Not shifting by anything.
    (emit (make-instance 'ir:move-instruction
                         :source integer
                         :destination result))
    (finish))
  (let ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source integer
                         :destination integer-unboxed))
    (cond ((constant-value-p count '(unsigned-byte 6))
           ;; The perfect size to use as a shift constant.
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:add
                                :operands (list result-unboxed :xzr integer-unboxed :lsr (fetch-constant-value count))
                                :inputs (list integer-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((count-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-fixnum-instruction
                                  :source count
                                  :destination count-unboxed))
             ;; Shift, mask & produce result.
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:asrv
                                  :operands (list result-unboxed integer-unboxed count-unboxed)
                                  :inputs (list integer-unboxed count-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

;; overflow occurs if bits 127-63 of a signed 64*64=128bit multiply are not all
;; ones or all zeros.
(define-builtin mezzano.runtime::%fixnum-* ((x y) result)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (low-half (make-instance 'ir:virtual-register :kind :integer))
        (high-half (make-instance 'ir:virtual-register :kind :integer))
        (sign-word (make-instance 'ir:virtual-register :kind :integer))
        (bignum-result (make-instance 'ir:virtual-register))
        (overflow (make-instance 'ir:label :name :fixnum-*-overflow))
        (no-overflow (make-instance 'ir:label :name :fixnum-*-no-overflow))
        (out-label (make-instance 'ir:label :name :fixnum-*-done :phis (list result))))
    ;; Unbox one operand, this will produce a boxed result.
    (emit (make-instance 'ir:unbox-fixnum-instruction
                         :source x
                         :destination x-unboxed))
    ;; Produce the high bits. This must match the sign-extended low bits.
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:smulh
                         :operands (list high-half x-unboxed y)
                         :inputs (list x-unboxed y)
                         :outputs (list high-half)))
    ;; Produce the low bits.
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:madd
                         :operands (list low-half :xzr x-unboxed y)
                         :inputs (list x-unboxed y)
                         :outputs (list low-half)))
    ;; Sign extend the low 64-bits so we can check it against the high 64-bits
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:add
                         :operands (list sign-word :xzr low-half :asr 63)
                         :inputs (list low-half)
                         :outputs (list sign-word)))
    ;; Compare the two
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:subs
                         :operands (list :xzr sign-word high-half)
                         :inputs (list sign-word high-half)
                         :outputs (list)))
    (emit (make-instance 'arm64-branch-instruction
                         :opcode 'lap:b.eq
                         :true-target no-overflow
                         :false-target overflow))
    (emit no-overflow)
    (emit (make-instance 'ir:jump-instruction
                         :target out-label
                         :values (list low-half)))
    (emit overflow)
    ;; Overflow occured, we have the full result in the hi/lo registers.
    ;; Punt to the helper function.
    (emit (make-instance 'ir:move-instruction
                         :source low-half
                         :destination :x10))
    (emit (make-instance 'ir:move-instruction
                         :source high-half
                         :destination :x11))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:named-call
                         :operands '(sys.int::%%fixnum-multiply-overflow)
                         :inputs '(:x10 :x11)
                         :outputs (list :x0)
                         :clobbers '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7
                                     :x8 :x9 :x10 :x11 :x12 :x15
                                     :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23
                                     :x24 :x25
                                     :q0 :q1 :q2 :q3 :q4 :q5 :q6 :q7
                                     :q8 :q9 :q10 :q11 :q12 :q13 :q14 :q15
                                     :q16 :q17 :q18 :q19 :q20 :q21 :q22 :q23
                                     :q24 :q25 :q26 :q27 :q28 :q29 :q30 :q31)))
    (emit (make-instance 'ir:move-instruction
                         :destination bignum-result
                         :source :x0))
    (emit (make-instance 'ir:jump-instruction
                         :target out-label
                         :values (list bignum-result)))
    (emit out-label)))

(define-builtin mezzano.compiler::%fast-fixnum-* ((lhs rhs) result)
  (cond ((or (constant-value-p lhs '(eql 0))
             (constant-value-p rhs '(eql 0)))
         (emit (make-instance 'ir:constant-instruction
                              :value 0
                              :destination result))
         (finish))
        ((constant-value-p rhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source lhs
                              :destination result))
         (finish))
        ((constant-value-p lhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source rhs
                              :destination result))
         (finish)))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Unbox one operand, this will produce a boxed result.
    (emit (make-instance 'ir:unbox-fixnum-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:madd
                         :operands (list result :xzr lhs-unboxed rhs)
                         :inputs (list lhs-unboxed rhs)
                         :outputs (list result)))))

(define-builtin mezzano.runtime::%fixnum-truncate ((number divisor) (quotient remainder))
  (let ((quotient-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sdiv
                         :operands (list quotient-unboxed number divisor)
                         :inputs (list number divisor)
                         :outputs (list quotient-unboxed)))
    ;; Compute the remainder.
    ;; remainder = numerator - (quotient * denominator)
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:msub
                         :operands (list remainder number quotient-unboxed divisor)
                         :inputs (list number quotient-unboxed divisor)
                         :outputs (list remainder)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source quotient-unboxed
                         :destination quotient))))

;;; Single-Floats!

(define-builtin mezzano.runtime::%%coerce-fixnum-to-single-float ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (value-float (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-fixnum-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:scvtf
                         :operands (list `(:fp-32 ,value-float) value-unboxed)
                         :inputs (list value-unboxed)
                         :outputs (list value-float)))
    (emit (make-instance 'ir:box-single-float-instruction
                         :source value-float
                         :destination result))))

(define-builtin sys.int::%single-float-as-integer ((single-float) result)
  (let ((unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source single-float
                         :destination unboxed))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source unboxed
                         :destination result))))

(define-builtin sys.int::%integer-as-single-float ((integer) result)
  (let ((unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-fixnum-instruction
                         :source integer
                         :destination unboxed))
    (emit (make-instance 'ir:box-single-float-instruction
                         :source unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%%coerce-double-float-to-single-float ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvt
                         :operands (list result-unboxed value-unboxed)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-single-float-instruction
                         :source result-unboxed
                         :destination result))))

(macrolet ((def (name op)
             `(define-builtin ,name ((x y) result)
                (let ((x-unboxed (make-instance 'ir:virtual-register :kind :single-float))
                      (y-unboxed (make-instance 'ir:virtual-register :kind :single-float))
                      (result-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
                  (emit (make-instance 'ir:unbox-single-float-instruction
                                       :source x
                                       :destination x-unboxed))
                  (emit (make-instance 'ir:unbox-single-float-instruction
                                       :source y
                                       :destination y-unboxed))
                  (emit (make-instance 'arm64-instruction
                                       :opcode ',op
                                       :operands (list result-unboxed x-unboxed y-unboxed)
                                       :inputs (list x-unboxed y-unboxed)
                                       :outputs (list result-unboxed)))
                  (emit (make-instance 'ir:box-single-float-instruction
                                       :source result-unboxed
                                       :destination result))))))
  (def sys.int::%%single-float-+ lap:fadd)
  (def sys.int::%%single-float-- lap:fsub)
  (def sys.int::%%single-float-* lap:fmul)
  (def sys.int::%%single-float-/ lap:fdiv))

(define-builtin sys.int::%%truncate-single-float ((single-float) result)
  (let ((float-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source single-float
                         :destination float-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvtzs
                         :operands (list result-unboxed float-unboxed)
                         :inputs (list float-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%round-single-float ((single-float) result)
  (let ((float-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source single-float
                         :destination float-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvtns
                         :operands (list result-unboxed float-unboxed)
                         :inputs (list float-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%single-float-< ((x y) :cc)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (y-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source y
                         :destination y-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcmp
                         :operands (list x-unboxed y-unboxed)
                         :inputs (list x-unboxed y-unboxed)
                         :outputs (list)))))

(define-builtin sys.int::%%single-float-= ((x y) :eq)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (y-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source y
                         :destination y-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcmp
                         :operands (list x-unboxed y-unboxed)
                         :inputs (list x-unboxed y-unboxed)
                         :outputs (list)))))

(define-builtin sys.int::%%single-float-sqrt ((x) result)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fsqrt
                         :operands (list result-unboxed x-unboxed)
                         :inputs (list x-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-single-float-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%single-float-abs ((x) result)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :single-float)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fabs
                         :operands (list result-unboxed x-unboxed)
                         :inputs (list x-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-single-float-instruction
                         :source result-unboxed
                         :destination result))))

;;; Double-Floats!

(define-builtin mezzano.runtime::%%coerce-fixnum-to-double-float ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (value-float (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-fixnum-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:scvtf
                         :operands (list `(:fp-64 ,value-float) value-unboxed)
                         :inputs (list value-unboxed)
                         :outputs (list value-float)))
    (emit (make-instance 'ir:box-double-float-instruction
                         :source value-float
                         :destination result))))

(define-builtin sys.int::%double-float-as-integer ((double-float) result)
  (let ((unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source double-float
                         :destination unboxed))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source unboxed
                         :destination result))))

(define-builtin sys.int::%integer-as-double-float ((integer) result)
  (let ((unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source integer
                         :destination unboxed))
    (emit (make-instance 'ir:box-double-float-instruction
                         :source unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%%coerce-single-float-to-double-float ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :single-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-single-float-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvt
                         :operands (list result-unboxed value-unboxed)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-double-float-instruction
                         :source result-unboxed
                         :destination result))))

(macrolet ((def (name op)
             `(define-builtin ,name ((x y) result)
                (let ((x-unboxed (make-instance 'ir:virtual-register :kind :double-float))
                      (y-unboxed (make-instance 'ir:virtual-register :kind :double-float))
                      (result-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
                  (emit (make-instance 'ir:unbox-double-float-instruction
                                       :source x
                                       :destination x-unboxed))
                  (emit (make-instance 'ir:unbox-double-float-instruction
                                       :source y
                                       :destination y-unboxed))
                  (emit (make-instance 'arm64-instruction
                                       :opcode ',op
                                       :operands (list result-unboxed x-unboxed y-unboxed)
                                       :inputs (list x-unboxed y-unboxed)
                                       :outputs (list result-unboxed)))
                  (emit (make-instance 'ir:box-double-float-instruction
                                       :source result-unboxed
                                       :destination result))))))
  (def sys.int::%%double-float-+ lap:fadd)
  (def sys.int::%%double-float-- lap:fsub)
  (def sys.int::%%double-float-* lap:fmul)
  (def sys.int::%%double-float-/ lap:fdiv))

(define-builtin sys.int::%%truncate-double-float ((double-float) result)
  (let ((float-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source double-float
                         :destination float-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvtzs
                         :operands (list result-unboxed float-unboxed)
                         :inputs (list float-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%round-double-float ((double-float) result)
  (let ((float-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source double-float
                         :destination float-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcvtns
                         :operands (list result-unboxed float-unboxed)
                         :inputs (list float-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%double-float-< ((x y) :cc)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (y-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source y
                         :destination y-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcmp
                         :operands (list x-unboxed y-unboxed)
                         :inputs (list x-unboxed y-unboxed)
                         :outputs (list)))))

(define-builtin sys.int::%%double-float-= ((x y) :eq)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (y-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source y
                         :destination y-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fcmp
                         :operands (list x-unboxed y-unboxed)
                         :inputs (list x-unboxed y-unboxed)
                         :outputs (list)))))

(define-builtin sys.int::%%double-float-sqrt ((x) result)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fsqrt
                         :operands (list result-unboxed x-unboxed)
                         :inputs (list x-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-double-float-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin sys.int::%%double-float-abs ((x) result)
  (let ((x-unboxed (make-instance 'ir:virtual-register :kind :double-float))
        (result-unboxed (make-instance 'ir:virtual-register :kind :double-float)))
    (emit (make-instance 'ir:unbox-double-float-instruction
                         :source x
                         :destination x-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:fabs
                         :operands (list result-unboxed x-unboxed)
                         :inputs (list x-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-double-float-instruction
                         :source result-unboxed
                         :destination result))))

;;; Unsigned-byte 64 arithmetic

(define-builtin mezzano.runtime::%fast-ub64-+ ((lhs rhs) result)
  (cond ((constant-value-p rhs '(eql 0))
         (emit (make-instance 'ir:move-instruction
                              :source lhs
                              :destination result))
         (finish))
        ((constant-value-p lhs '(eql 0))
         (emit (make-instance 'ir:move-instruction
                              :source rhs
                              :destination result))
         (finish)))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:add-imm
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:add
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-ub64-- ((lhs rhs) result)
  (when (constant-value-p rhs '(eql 0))
    (emit (make-instance 'ir:move-instruction
                         :source lhs
                         :destination result))
    (finish))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:sub-imm
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:sub
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-ub64-* ((lhs rhs) result)
  (cond ((or (constant-value-p lhs '(eql 0))
             (constant-value-p rhs '(eql 0)))
         (emit (make-instance 'ir:constant-instruction
                              :value 0
                              :destination result))
         (finish))
        ((constant-value-p rhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source lhs
                              :destination result))
         (finish))
        ((constant-value-p lhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source rhs
                              :destination result))
         (finish)))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source rhs
                         :destination rhs-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:madd
                         :operands (list result-unboxed :xzr lhs-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed rhs-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-ub64-truncate ((lhs rhs) (quot rem))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (quot-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rem-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source rhs
                         :destination rhs-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:udiv
                         :operands (list quot-unboxed lhs-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed rhs-unboxed)
                         :outputs (list quot-unboxed)))
    ;; Compute the remainder.
    ;; remainder = numerator - (quotient * denominator)
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:msub
                         :operands (list rem-unboxed lhs-unboxed quot-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed quot-unboxed rhs-unboxed)
                         :outputs (list rem-unboxed)))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source quot-unboxed
                         :destination quot))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source rem-unboxed
                         :destination rem))))

(define-builtin mezzano.runtime::%fast-ub64-logior ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:orr
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:orr
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-ub64-logxor ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:eor
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:eor
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-ub64-logand ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:and
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:and
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%ub64-right-shift-in-limits ((integer count) result)
  (when (constant-value-p count '(eql 0))
    ;; Not shifting by anything.
    (emit (make-instance 'ir:move-instruction
                         :source integer
                         :destination result))
    (finish))
  (let ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source integer
                         :destination integer-unboxed))
    (cond ((constant-value-p count '(unsigned-byte 6))
           ;; The perfect size to use as a shift constant.
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:lsr
                                :operands (list result-unboxed
                                                integer-unboxed
                                                (fetch-constant-value count))
                                :inputs (list integer-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((count-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-fixnum-instruction
                                  :source count
                                  :destination count-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:lsr
                                  :operands (list result-unboxed
                                                  integer-unboxed
                                                  count-unboxed)
                                  :inputs (list integer-unboxed count-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%ub64-= ((lhs rhs) :eq)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs-imm
                                :operands (list :xzr lhs-unboxed (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs '())))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:subs
                                  :operands (list :xzr lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs '())))))))

(define-builtin mezzano.runtime::%ub64-< ((lhs rhs) :cc)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs-imm
                                :operands (list :xzr lhs-unboxed (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs '())))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:subs
                                  :operands (list :xzr lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs '())))))))

;; Shift left, producing a wrapped ub64 result. integer is an arbitrary integers, count must be in range
(define-builtin mezzano.compiler::%ub64-left-shift-in-limits ((integer count) result)
  (cond ((constant-value-p count '(integer 0))
         (let ((count-value (fetch-constant-value count)))
           (cond ((>= count-value 64)
                  ;; All bits shifted out.
                  ;; Turn INTEGER into 0.
                  (emit (make-instance 'ir:constant-instruction
                                       :destination result
                                       :value 0)))
                 (t
                  (let ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
                        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
                    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                         :source integer
                                         :destination integer-unboxed))
                    (if (zerop count-value)
                        (emit (make-instance 'arm64-instruction
                                             :opcode 'lap:mov
                                             :operands (list result-unboxed integer-unboxed)
                                             :inputs (list integer-unboxed)
                                             :outputs (list result-unboxed)))
                        (emit (make-instance 'arm64-instruction
                                             :opcode 'lap:lsl
                                             :operands (list result-unboxed integer-unboxed count-value)
                                             :inputs (list integer-unboxed)
                                             :outputs (list result-unboxed))))
                    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                                         :source result-unboxed
                                         :destination result)))))))
        (t
         (let* ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
                (count-unboxed (make-instance 'ir:virtual-register :kind :integer))
                (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
           (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                :source integer
                                :destination integer-unboxed))
           (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                                :source count
                                :destination count-unboxed))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:lsl
                                :operands (list result-unboxed integer-unboxed count-unboxed)
                                :inputs (list integer-unboxed count-unboxed)
                                :outputs (list result-unboxed)))
           (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                                :source result-unboxed
                                :destination result))))))

(define-builtin mezzano.runtime::%fast-ub64-integer-length ((integer) result)
  (let ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (zeros (make-instance 'ir:virtual-register :kind :integer))
        (width (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source integer
                         :destination integer-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:clz
                         :operands (list zeros integer-unboxed)
                         :inputs (list integer-unboxed)
                         :outputs (list zeros)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:movz
                         :operands (list width 64)
                         :inputs nil
                         :outputs (list width)))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sub
                         :operands (list result-unboxed width zeros)
                         :inputs (list width zeros)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

;;; Signed-byte 64 arithmetic

(define-builtin mezzano.runtime::%fast-sb64-+ ((lhs rhs) result)
  (cond ((constant-value-p rhs '(eql 0))
         (emit (make-instance 'ir:move-instruction
                              :source lhs
                              :destination result))
         (finish))
        ((constant-value-p lhs '(eql 0))
         (emit (make-instance 'ir:move-instruction
                              :source rhs
                              :destination result))
         (finish)))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:add-imm
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:add
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-sb64-- ((lhs rhs) result)
  (when (constant-value-p rhs '(eql 0))
    (emit (make-instance 'ir:move-instruction
                         :source lhs
                         :destination result))
    (finish))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:sub-imm
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:sub
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-sb64-* ((lhs rhs) result)
  (cond ((or (constant-value-p lhs '(eql 0))
             (constant-value-p rhs '(eql 0)))
         (emit (make-instance 'ir:constant-instruction
                              :value 0
                              :destination result))
         (finish))
        ((constant-value-p rhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source lhs
                              :destination result))
         (finish))
        ((constant-value-p lhs '(eql 1))
         (emit (make-instance 'ir:move-instruction
                              :source rhs
                              :destination result))
         (finish)))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source rhs
                         :destination rhs-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:madd
                         :operands (list result-unboxed :xzr lhs-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed rhs-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-sb64-truncate ((lhs rhs) (quot rem))
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (quot-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (rem-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source rhs
                         :destination rhs-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sdiv
                         :operands (list quot-unboxed lhs-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed rhs-unboxed)
                         :outputs (list quot-unboxed)))
    ;; Compute the remainder.
    ;; remainder = numerator - (quotient * denominator)
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:msub
                         :operands (list rem-unboxed lhs-unboxed quot-unboxed rhs-unboxed)
                         :inputs (list lhs-unboxed quot-unboxed rhs-unboxed)
                         :outputs (list rem-unboxed)))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source quot-unboxed
                         :destination quot))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source rem-unboxed
                         :destination rem))))

(define-builtin mezzano.runtime::%fast-sb64-logior ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:orr
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:orr
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-sb64-logxor ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:eor
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:eor
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%fast-sb64-logand ((lhs rhs) result)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((and (constant-value-p rhs '(signed-byte 64))
                (lap:encodable-bit-mask-p (fetch-constant-value rhs) 64))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:and
                                :operands (list result-unboxed
                                                lhs-unboxed
                                                (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:and
                                  :operands (list result-unboxed lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%sb64-right-shift-in-limits ((integer count) result)
  (when (constant-value-p count '(eql 0))
    ;; Not shifting by anything.
    (emit (make-instance 'ir:move-instruction
                         :source integer
                         :destination result))
    (finish))
  (let ((integer-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source integer
                         :destination integer-unboxed))
    (cond ((constant-value-p count '(unsigned-byte 6))
           ;; The perfect size to use as a shift constant.
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:asr
                                :operands (list result-unboxed
                                                integer-unboxed
                                                (fetch-constant-value count))
                                :inputs (list integer-unboxed)
                                :outputs (list result-unboxed))))
          (t
           (let ((count-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-fixnum-instruction
                                  :source count
                                  :destination count-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:asr
                                  :operands (list result-unboxed
                                                  integer-unboxed
                                                  count-unboxed)
                                  :inputs (list integer-unboxed count-unboxed)
                                  :outputs (list result-unboxed))))))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.runtime::%sb64-= ((lhs rhs) :eq)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs-imm
                                :operands (list :xzr lhs-unboxed (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs '())))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:subs
                                  :operands (list :xzr lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs '())))))))

(define-builtin mezzano.runtime::%sb64-< ((lhs rhs) :lt)
  (let ((lhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                         :source lhs
                         :destination lhs-unboxed))
    (cond ((constant-value-p rhs '(signed-byte 12))
           (emit (make-instance 'arm64-instruction
                                :opcode 'lap:subs-imm
                                :operands (list :xzr lhs-unboxed (fetch-constant-value rhs))
                                :inputs (list lhs-unboxed)
                                :outputs '())))
          (t
           (let ((rhs-unboxed (make-instance 'ir:virtual-register :kind :integer)))
             (emit (make-instance 'ir:unbox-signed-byte-64-instruction
                                  :source rhs
                                  :destination rhs-unboxed))
             (emit (make-instance 'arm64-instruction
                                  :opcode 'lap:subs
                                  :operands (list :xzr lhs-unboxed rhs-unboxed)
                                  :inputs (list lhs-unboxed rhs-unboxed)
                                  :outputs '())))))))

;;; Sign-/zero-extension

(define-builtin mezzano.compiler::%sign-extend-64 ((value) result)
  (let ((temp (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination temp))
    (emit (make-instance 'ir:box-signed-byte-64-instruction
                         :source temp
                         :destination result))))

(define-builtin mezzano.compiler::%sign-extend-32 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sbfm
                         :operands (list result-unboxed value-unboxed 0 31)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%sign-extend-16 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sbfm
                         :operands (list result-unboxed value-unboxed 0 15)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%sign-extend-8 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:sbfm
                         :operands (list result-unboxed value-unboxed 0 7)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%zero-extend-64 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    ;; Annoyingly we need to keep a noop instruction here to stop
    ;; the representation analysis from eating the unbox/box pair.
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:orr
                         :operands (list result-unboxed
                                         value-unboxed
                                         :xzr)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-unsigned-byte-64-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%zero-extend-32 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:orr
                         :operands (list `(:gp-32 ,result-unboxed)
                                         `(:gp-32 ,value-unboxed)
                                         :wzr)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%zero-extend-16 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:ubfm
                         :operands (list result-unboxed value-unboxed 0 15)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))

(define-builtin mezzano.compiler::%zero-extend-8 ((value) result)
  (let ((value-unboxed (make-instance 'ir:virtual-register :kind :integer))
        (result-unboxed (make-instance 'ir:virtual-register :kind :integer)))
    ;; Always unbox as a ub-64, the value is an arbitrary integer not a fixnum
    (emit (make-instance 'ir:unbox-unsigned-byte-64-instruction
                         :source value
                         :destination value-unboxed))
    (emit (make-instance 'arm64-instruction
                         :opcode 'lap:ubfm
                         :operands (list result-unboxed value-unboxed 0 7)
                         :inputs (list value-unboxed)
                         :outputs (list result-unboxed)))
    (emit (make-instance 'ir:box-fixnum-instruction
                         :source result-unboxed
                         :destination result))))
