;;;; x86-64 compiler backend.

(in-package :mezzano.compiler.backend.x86-64)

;;; Wrapper around an arbitrary x86 instruction.
(defclass x86-instruction (ir:backend-instruction)
  ((%inputs :initarg :inputs :reader ir:instruction-inputs)
   (%outputs :initarg :outputs :reader ir:instruction-outputs)
   (%opcode :initarg :opcode :reader x86-instruction-opcode)
   (%operands :initarg :operands :reader x86-instruction-operands)
   (%clobbers :initarg :clobbers :accessor x86-instruction-clobbers)
   (%early-clobber :initarg :early-clobber :reader x86-instruction-early-clobber)
   (%prefix :initarg :prefix :reader x86-instruction-prefix))
  (:default-initargs :clobbers '() :early-clobber nil :prefix nil))

(defmethod ra:instruction-clobbers ((instruction x86-instruction) (architecture c:x86-64-target))
  (x86-instruction-clobbers instruction))

(defmethod ra:instruction-inputs-read-before-outputs-written-p ((instruction x86-instruction) (architecture c:x86-64-target))
  (not (x86-instruction-early-clobber instruction)))

(defmethod ir:replace-all-registers ((instruction x86-instruction) substitution-function)
  (setf (slot-value instruction '%inputs) (mapcar substitution-function (slot-value instruction '%inputs)))
  (setf (slot-value instruction '%outputs) (mapcar substitution-function (slot-value instruction '%outputs)))
  (setf (slot-value instruction '%operands)
        (loop
           for operand in (slot-value instruction '%operands)
           collect (cond ((typep operand 'ir:virtual-register)
                          (funcall substitution-function operand))
                         ((and (consp operand)
                               (not (member (first operand) '(:constant :function))))
                          ;; Replace 2 levels to catch indexed memory accesses.
                          (loop
                             for thing in operand
                             collect (if (consp thing)
                                         (mapcar substitution-function thing)
                                         (funcall substitution-function thing))))
                         (t operand)))))

(defmethod ir:print-instruction ((instruction x86-instruction))
  (format t "   ~S~%"
          `(:x86 ,(x86-instruction-opcode instruction) ,(x86-instruction-operands instruction))))

;;; Similar to x86-instruction, it presents a three operand (dest, src1, src2) representation
;;; for two operand (dest/src1, src2) instructions.
;;; Used to preserve SSA form, gets lowered to a move & x86-instruction just before register allocation.
(defclass x86-fake-three-operand-instruction (ir:backend-instruction)
  ((%opcode :initarg :opcode :reader x86-instruction-opcode)
   (%result :initarg :result :accessor x86-fake-three-operand-result)
   (%lhs :initarg :lhs :accessor x86-fake-three-operand-lhs)
   (%rhs :initarg :rhs :accessor x86-fake-three-operand-rhs)
   (%imm :initarg :imm :accessor x86-fake-three-operand-imm)
   (%clobbers :initarg :clobbers :reader x86-instruction-clobbers)
   (%early-clobber :initarg :early-clobber :reader x86-instruction-early-clobber))
  (:default-initargs :clobbers '() :early-clobber nil :imm nil))

(defmethod ra:instruction-clobbers ((instruction x86-fake-three-operand-instruction) (architecture c:x86-64-target))
  (x86-instruction-clobbers instruction))

(defmethod ra:instruction-inputs-read-before-outputs-written-p ((instruction x86-fake-three-operand-instruction) (architecture c:x86-64-target))
  (not (x86-instruction-early-clobber instruction)))

(defmethod ir:instruction-inputs ((instruction x86-fake-three-operand-instruction))
  (list (x86-fake-three-operand-lhs instruction)
        (x86-fake-three-operand-rhs instruction)))

(defmethod ir:instruction-outputs ((instruction x86-fake-three-operand-instruction))
  (list (x86-fake-three-operand-result instruction)))

(defmethod ir:replace-all-registers ((instruction x86-fake-three-operand-instruction) substitution-function)
  (setf (x86-fake-three-operand-result instruction) (funcall substitution-function (x86-fake-three-operand-result instruction)))
  (setf (x86-fake-three-operand-lhs instruction) (funcall substitution-function (x86-fake-three-operand-lhs instruction)))
  (setf (x86-fake-three-operand-rhs instruction) (funcall substitution-function (x86-fake-three-operand-rhs instruction))))

(defmethod ir:print-instruction ((instruction x86-fake-three-operand-instruction))
  (format t "   ~S~%"
          `(:x86-fake-three-operand ,(x86-instruction-opcode instruction)
                                    ,(x86-fake-three-operand-result instruction)
                                    ,(x86-fake-three-operand-lhs instruction)
                                    ,(x86-fake-three-operand-rhs instruction)
                                    ,@(when (x86-fake-three-operand-imm instruction)
                                        (list (x86-fake-three-operand-imm instruction))))))

;;; Like x86-fake-three-operand-instruction, but for atomic ops.
(defclass x86-atomic-instruction (ir:backend-instruction)
  ((%opcode :initarg :opcode :reader x86-instruction-opcode)
   (%result :initarg :result :accessor x86-atomic-result)
   (%object :initarg :object :accessor x86-atomic-object)
   (%displacement :initarg :displacement :accessor x86-atomic-displacement)
   (%index :initarg :index :accessor x86-atomic-index)
   (%rhs :initarg :rhs :accessor x86-atomic-rhs)
   (%prefix :initarg :prefix :accessor x86-instruction-prefix))
  (:default-initargs :prefix nil :displacement nil))

(defmethod ra:instruction-clobbers ((instruction x86-atomic-instruction) (architecture c:x86-64-target))
  '())

(defmethod ra:instruction-inputs-read-before-outputs-written-p ((instruction x86-atomic-instruction) (architecture c:x86-64-target))
  t)

(defmethod ir:instruction-inputs ((instruction x86-atomic-instruction))
  (if (integerp (x86-atomic-index instruction))
      (list (x86-atomic-object instruction)
            (x86-atomic-rhs instruction))
      (list (x86-atomic-object instruction)
            (x86-atomic-index instruction)
            (x86-atomic-rhs instruction))))

(defmethod ir:instruction-outputs ((instruction x86-atomic-instruction))
  (list (x86-atomic-result instruction)))

(defmethod ir:replace-all-registers ((instruction x86-atomic-instruction) substitution-function)
  (setf (x86-atomic-result instruction) (funcall substitution-function (x86-atomic-result instruction)))
  (setf (x86-atomic-object instruction) (funcall substitution-function (x86-atomic-object instruction)))
  (setf (x86-atomic-index instruction) (funcall substitution-function (x86-atomic-index instruction)))
  (setf (x86-atomic-rhs instruction) (funcall substitution-function (x86-atomic-rhs instruction))))

(defmethod ir:print-instruction ((instruction x86-atomic-instruction))
  (format t "   ~S~%"
          `(:x86-atomic ,(x86-instruction-prefix instruction)
                        ,(x86-instruction-opcode instruction)
                        ,(x86-atomic-result instruction)
                        ,(x86-atomic-object instruction)
                        ,(x86-atomic-index instruction)
                        ,(x86-atomic-rhs instruction)
                        ,(x86-atomic-displacement instruction))))

;;; Dedicated CMPXCHG instruction, it interacts oddly with the GC.
;;; Only needed when doing CMPXCHG with objects.
;;; Not atomic by default.
(defclass x86-cmpxchg-instruction (ir:backend-instruction)
  ((%result :initarg :result :accessor x86-cmpxchg-result)
   (%object :initarg :object :accessor x86-cmpxchg-object)
   (%displacement :initarg :displacement :accessor x86-cmpxchg-displacement)
   (%index :initarg :index :accessor x86-cmpxchg-index)
   (%old :initarg :old :accessor x86-cmpxchg-old)
   (%new :initarg :new :accessor x86-cmpxchg-new)
   (%prefix :initarg :prefix :accessor x86-instruction-prefix))
  (:default-initargs :prefix nil :displacement nil))

(defmethod ra:instruction-clobbers ((instruction x86-cmpxchg-instruction) (architecture c:x86-64-target))
  '(:rax))

(defmethod ra:instruction-inputs-read-before-outputs-written-p ((instruction x86-cmpxchg-instruction) (architecture c:x86-64-target))
  t)

(defmethod ir:instruction-inputs ((instruction x86-cmpxchg-instruction))
  (if (integerp (x86-cmpxchg-index instruction))
      (list (x86-cmpxchg-object instruction)
            (x86-cmpxchg-old instruction)
            (x86-cmpxchg-new instruction))
      (list (x86-cmpxchg-object instruction)
            (x86-cmpxchg-index instruction)
            (x86-cmpxchg-old instruction)
            (x86-cmpxchg-new instruction))))

(defmethod ir:instruction-outputs ((instruction x86-cmpxchg-instruction))
  (list (x86-cmpxchg-result instruction)))

(defmethod ir:replace-all-registers ((instruction x86-cmpxchg-instruction) substitution-function)
  (setf (x86-cmpxchg-result instruction) (funcall substitution-function (x86-cmpxchg-result instruction)))
  (setf (x86-cmpxchg-object instruction) (funcall substitution-function (x86-cmpxchg-object instruction)))
  (setf (x86-cmpxchg-index instruction) (funcall substitution-function (x86-cmpxchg-index instruction)))
  (setf (x86-cmpxchg-old instruction) (funcall substitution-function (x86-cmpxchg-old instruction)))
  (setf (x86-cmpxchg-new instruction) (funcall substitution-function (x86-cmpxchg-new instruction))))

(defmethod ir:print-instruction ((instruction x86-cmpxchg-instruction))
  (format t "   ~S~%"
          `(:x86-cmpxchg ,(x86-instruction-prefix instruction)
                         ,(x86-instruction-opcode instruction)
                         ,(x86-cmpxchg-result instruction)
                         ,(x86-cmpxchg-object instruction)
                         ,(x86-cmpxchg-index instruction)
                         ,(x86-cmpxchg-old instruction)
                         ,(x86-cmpxchg-new instruction)
                         ,(x86-cmpxchg-displacement instruction))))

(defclass x86-cmpxchg16b-instruction (ir:backend-instruction)
  ((%result-1 :initarg :result-1 :accessor x86-cmpxchg16b-result-1)
   (%result-2 :initarg :result-2 :accessor x86-cmpxchg16b-result-2)
   (%object :initarg :object :accessor x86-cmpxchg16b-object)
   (%displacement :initarg :displacement :accessor x86-cmpxchg16b-displacement)
   (%index :initarg :index :accessor x86-cmpxchg16b-index)
   (%old-1 :initarg :old-1 :accessor x86-cmpxchg16b-old-1)
   (%old-2 :initarg :old-2 :accessor x86-cmpxchg16b-old-2)
   (%new-1 :initarg :new-1 :accessor x86-cmpxchg16b-new-1)
   (%new-2 :initarg :new-2 :accessor x86-cmpxchg16b-new-2)
   (%prefix :initarg :prefix :accessor x86-instruction-prefix))
  (:default-initargs :prefix nil :displacement nil))

(defmethod ra:instruction-clobbers ((instruction x86-cmpxchg16b-instruction) (architecture c:x86-64-target))
  '(:rax :rcx :rdx :rbx))

(defmethod ra:instruction-inputs-read-before-outputs-written-p ((instruction x86-cmpxchg16b-instruction) (architecture c:x86-64-target))
  t)

(defmethod ir:instruction-inputs ((instruction x86-cmpxchg16b-instruction))
  (if (integerp (x86-cmpxchg16b-index instruction))
      (list (x86-cmpxchg16b-object instruction)
            (x86-cmpxchg16b-old-1 instruction)
            (x86-cmpxchg16b-old-2 instruction)
            (x86-cmpxchg16b-new-1 instruction)
            (x86-cmpxchg16b-new-2 instruction))
      (list (x86-cmpxchg16b-object instruction)
            (x86-cmpxchg16b-index instruction)
            (x86-cmpxchg16b-old-1 instruction)
            (x86-cmpxchg16b-old-2 instruction)
            (x86-cmpxchg16b-new-1 instruction)
            (x86-cmpxchg16b-new-2 instruction))))

(defmethod ir:instruction-outputs ((instruction x86-cmpxchg16b-instruction))
  (list (x86-cmpxchg16b-result-1 instruction)
        (x86-cmpxchg16b-result-2 instruction)))

(defmethod ir:replace-all-registers ((instruction x86-cmpxchg16b-instruction) substitution-function)
  (setf (x86-cmpxchg16b-result-1 instruction) (funcall substitution-function (x86-cmpxchg16b-result-1 instruction)))
  (setf (x86-cmpxchg16b-result-2 instruction) (funcall substitution-function (x86-cmpxchg16b-result-2 instruction)))
  (setf (x86-cmpxchg16b-object instruction) (funcall substitution-function (x86-cmpxchg16b-object instruction)))
  (setf (x86-cmpxchg16b-index instruction) (funcall substitution-function (x86-cmpxchg16b-index instruction)))
  (setf (x86-cmpxchg16b-old-1 instruction) (funcall substitution-function (x86-cmpxchg16b-old-1 instruction)))
  (setf (x86-cmpxchg16b-old-2 instruction) (funcall substitution-function (x86-cmpxchg16b-old-2 instruction)))
  (setf (x86-cmpxchg16b-new-1 instruction) (funcall substitution-function (x86-cmpxchg16b-new-1 instruction)))
  (setf (x86-cmpxchg16b-new-2 instruction) (funcall substitution-function (x86-cmpxchg16b-new-2 instruction))))

(defmethod ra:allow-memory-operand-p ((instruction x86-cmpxchg16b-instruction) operand (architecture c:x86-64-target))
  (not (or (eql operand (x86-cmpxchg16b-object instruction))
           (eql operand (x86-cmpxchg16b-index instruction)))))

(defmethod ir:print-instruction ((instruction x86-cmpxchg16b-instruction))
  (format t "   ~S~%"
          `(:x86-cmpxchg16b ,(x86-instruction-prefix instruction)
                            ,(x86-instruction-opcode instruction)
                            ,(x86-cmpxchg16b-result-1 instruction)
                            ,(x86-cmpxchg16b-result-2 instruction)
                            ,(x86-cmpxchg16b-object instruction)
                            ,(x86-cmpxchg16b-index instruction)
                            ,(x86-cmpxchg16b-old-1 instruction)
                            ,(x86-cmpxchg16b-old-2 instruction)
                            ,(x86-cmpxchg16b-new-1 instruction)
                            ,(x86-cmpxchg16b-new-2 instruction)
                            ,(x86-cmpxchg16b-displacement instruction))))

;;; Wrapper around x86 branch instructions.
(defclass x86-branch-instruction (ir:terminator-instruction)
  ((%opcode :initarg :opcode :accessor x86-instruction-opcode)
   (%true-target :initarg :true-target :accessor x86-branch-true-target)
   (%false-target :initarg :false-target :accessor x86-branch-false-target)))

(defmethod ir:successors (function (instruction x86-branch-instruction))
  (list (x86-branch-true-target instruction)
        (x86-branch-false-target instruction)))

(defmethod ir:instruction-inputs ((instruction x86-branch-instruction))
  '())

(defmethod ir:instruction-outputs ((instruction x86-branch-instruction))
  '())

(defmethod ir:replace-all-registers ((instruction x86-branch-instruction) substitution-function)
  )

(defmethod ir:print-instruction ((instruction x86-branch-instruction))
  (format t "   ~S~%"
          `(:x86-branch ,(x86-instruction-opcode instruction) ,(x86-branch-true-target instruction) ,(x86-branch-false-target instruction))))

;;; SSE/MMX (un)boxing instructions.

(defclass box-mmx-vector-instruction (ir:box-instruction)
  ())

(defmethod ir:box-type ((instruction box-mmx-vector-instruction))
  'simd:mmx-vector)

(defmethod ir:print-instruction ((instruction box-mmx-vector-instruction))
  (format t "   ~S~%"
          `(:box-mmx-vector
            ,(ir:box-destination instruction)
            ,(ir:box-source instruction))))

(defclass unbox-mmx-vector-instruction (ir:unbox-instruction)
  ())

(defmethod ir:box-type ((instruction unbox-mmx-vector-instruction))
  'simd:mmx-vector)

(defmethod ir:print-instruction ((instruction unbox-mmx-vector-instruction))
  (format t "   ~S~%"
          `(:unbox-mmx-vector
            ,(ir:unbox-destination instruction)
            ,(ir:unbox-source instruction))))

(defclass box-sse-vector-instruction (ir:box-instruction)
  ())

(defmethod ir:box-type ((instruction box-sse-vector-instruction))
  'simd:sse-vector)

(defmethod ir:print-instruction ((instruction box-sse-vector-instruction))
  (format t "   ~S~%"
          `(:box-sse-vector
            ,(ir:box-destination instruction)
            ,(ir:box-source instruction))))

(defclass unbox-sse-vector-instruction (ir:unbox-instruction)
  ())

(defmethod ir:box-type ((instruction unbox-sse-vector-instruction))
  'simd:sse-vector)

(defmethod ir:print-instruction ((instruction unbox-sse-vector-instruction))
  (format t "   ~S~%"
          `(:unbox-sse-vector
            ,(ir:unbox-destination instruction)
            ,(ir:unbox-source instruction))))

(defun lower-complicated-box-instructions (backend-function)
  (do* ((inst (ir:first-instruction backend-function) next-inst)
        (next-inst (ir:next-instruction backend-function inst) (if inst (ir:next-instruction backend-function inst))))
       ((null inst))
    (multiple-value-bind (box-function box-register)
        (typecase inst
          (ir:box-unsigned-byte-64-instruction
           (values 'mezzano.runtime::%%make-unsigned-byte-64-rax :rax))
          (ir:box-signed-byte-64-instruction
           (values 'mezzano.runtime::%%make-signed-byte-64-rax :rax))
          (ir:box-double-float-instruction
           (values 'sys.int::%%make-double-float-rax :rax))
          (box-mmx-vector-instruction
           (values 'simd::%%make-mmx-vector-rax :rax))
          (box-sse-vector-instruction
           (values 'simd::%%make-sse-vector-xmm0 :xmm0)))
      (when box-function
        (let* ((value (ir:box-source inst))
               (result (ir:box-destination inst)))
          (ir:insert-before
           backend-function inst
           (make-instance 'ir:move-instruction
                          :destination box-register
                          :source value))
          (ir:insert-before
           backend-function inst
           (make-instance 'x86-instruction
                          :opcode 'lap:call
                          :operands (list `(:named-call ,box-function))
                          :inputs (list box-register)
                          :outputs (list :r8)
                          :clobbers '(:rax :rcx :rdx :rsi :rdi :rbx :r8 :r9 :r10 :r11 :r12 :r13 :r14
                                      :mm0 :mm1 :mm2 :mm3 :mm4 :mm5 :mm6 :mm7
                                      :xmm0 :xmm1 :xmm2 :xmm3 :xmm4 :xmm5 :xmm6 :xmm7 :xmm8
                                      :xmm9 :xmm10 :xmm11 :xmm12 :xmm13 :xmm14 :xmm15)))
          (ir:insert-before
           backend-function inst
           (make-instance 'ir:move-instruction
                          :destination result
                          :source :r8))
          (ir:remove-instruction backend-function inst))))))

(defun lower-fake-three-operand-instructions (backend-function)
  "Lower x86-fake-three-operand-instructions to a move & x86-instruction.
The resulting code is not in SSA form so this pass must be late in the compiler."
  (ir:do-instructions (inst backend-function)
    (when (typep inst 'x86-fake-three-operand-instruction)
      (ir:insert-before backend-function inst
                        (make-instance 'ir:move-instruction
                                       :destination (x86-fake-three-operand-result inst)
                                       :source (x86-fake-three-operand-lhs inst)))
      (change-class inst 'x86-instruction
                    :operands (if (x86-fake-three-operand-imm inst)
                                  (list (x86-fake-three-operand-result inst) (x86-fake-three-operand-rhs inst) (x86-fake-three-operand-imm inst))
                                  (list (x86-fake-three-operand-result inst) (x86-fake-three-operand-rhs inst)))
                    :inputs (list (x86-fake-three-operand-result inst) (x86-fake-three-operand-rhs inst))
                    :outputs (list (x86-fake-three-operand-result inst))
                    :prefix nil))
    (when (typep inst 'x86-atomic-instruction)
      (let ((output-reg (or (x86-atomic-result inst)
                            (make-instance 'ir:virtual-register))))
        (ir:insert-before backend-function inst
                          (make-instance 'ir:move-instruction
                                         :destination output-reg
                                         :source (x86-atomic-rhs inst)))
        (multiple-value-bind (ea ea-inputs)
            (cond ((x86-atomic-displacement inst)
                   (if (integerp (x86-atomic-index inst))
                       (values `(,(x86-atomic-object inst) ,(+ (* (x86-atomic-index inst) 8) (x86-atomic-displacement inst)))
                               (list (x86-atomic-object inst)))
                       (values `(,(x86-atomic-object inst) ,(x86-atomic-displacement inst) (,(x86-atomic-index inst) 4))
                               (list (x86-atomic-object inst) (x86-atomic-index inst)))))
                  (t
                   (if (integerp (x86-atomic-index inst))
                       (values `(:object ,(x86-atomic-object inst) ,(x86-atomic-index inst))
                               (list (x86-atomic-object inst)))
                       (values `(:object ,(x86-atomic-object inst) 0 ,(x86-atomic-index inst) 4)
                               (list (x86-atomic-object inst) (x86-atomic-index inst))))))
          (change-class inst 'x86-instruction
                        :operands (list ea output-reg)
                        :inputs (list* output-reg ea-inputs)
                        :outputs (list output-reg)
                        :prefix (x86-instruction-prefix inst)
                        :clobbers '()
                        :early-clobber nil))))))

(defun lower-constant-unboxes (backend-function)
  "Fold unboxing of single-definition constants into direct constant loads."
  (multiple-value-bind (uses defs)
      (ir::build-use/def-maps backend-function)
    (flet ((single-constant-def (vreg)
             ;; Runs post-SSA, so only fold when every step has a unique definition.
             (loop for seen = nil then (cons inst seen)
                   for d = (gethash vreg defs)
                   for inst = (and d (endp (rest d)) (first d))
                   do (cond ((typep inst 'ir:constant-instruction)
                             (return inst))
                            ((and (typep inst 'ir:move-instruction)
                                  (typep (ir:move-source inst) 'ir:virtual-register)
                                  (not (member inst seen)))
                             (setf vreg (ir:move-source inst)))
                            (t
                             (return nil)))))
           (load-int (dest val)
             (let ((u64 (ldb (byte 64 0) val)))
               (multiple-value-bind (opcode operands)
                   (cond ((zerop u64)
                          (values 'lap:xor32 (list `(:gp-32 ,dest) `(:gp-32 ,dest))))
                         ((typep u64 '(unsigned-byte 32))
                          (values 'lap:mov32 (list `(:gp-32 ,dest) u64)))
                         (t
                          (values 'lap:mov64 (list dest u64))))
                 (make-instance 'x86-instruction
                                :opcode opcode
                                :operands operands
                                :inputs '()
                                :outputs (list dest)))))
           (load-vector (dest load-op literal-tag bits)
             (make-instance 'x86-instruction
                            :opcode (if (zerop bits) 'lap:pxor load-op)
                            :operands (if (zerop bits)
                                          (list dest dest)
                                          (list dest (list literal-tag bits)))
                            :inputs '()
                            :outputs (list dest))))
      (do* ((inst (ir:first-instruction backend-function) next-inst)
            (next-inst (ir:next-instruction backend-function inst)
                       (when inst (ir:next-instruction backend-function inst))))
           ((null inst))
        (when (typep inst 'ir:unbox-instruction)
          (let ((dest (ir:unbox-destination inst)))
            (when (gethash dest uses)
              (let* ((def (single-constant-def (ir:unbox-source inst)))
                     (val (and def (ir:constant-value def)))
                     (kind (ir:virtual-register-kind dest))
                     (replacement
                       (when def
                         (typecase inst
                           (ir:unbox-fixnum-instruction
                            (when (and (eql kind :integer) (typep val '(signed-byte 63)))
                              (load-int dest val)))
                           (ir:unbox-unsigned-byte-64-instruction
                            (when (and (eql kind :integer) (typep val '(unsigned-byte 64)))
                              (load-int dest val)))
                           (ir:unbox-signed-byte-64-instruction
                            (when (and (eql kind :integer) (typep val '(signed-byte 64)))
                              (load-int dest val)))
                           (ir:unbox-double-float-instruction
                            (when (typep val 'double-float)
                              (let ((bits (sys.int::%double-float-as-integer val)))
                                (case kind
                                  (:integer (load-int dest bits))
                                  (:double-float (load-vector dest 'lap:movq :literal bits))))))
                           (ir:unbox-single-float-instruction
                            (when (typep val 'single-float)
                              (let ((bits (sys.int::%single-float-as-integer val)))
                                (case kind
                                  (:integer (load-int dest bits))
                                  (:single-float (load-vector dest 'lap:movd :literal bits))))))
                           (unbox-mmx-vector-instruction
                            (when (typep val 'simd:mmx-vector)
                              (let ((bits (simd:mmx-vector-value val)))
                                (case kind
                                  (:integer (load-int dest bits))
                                  (:mmx (load-vector dest 'lap:movq :literal bits))))))
                           (unbox-sse-vector-instruction
                            (when (and (eql kind :sse) (typep val 'simd:sse-vector))
                              (load-vector dest 'lap:movdqa :literal/128
                                           (simd:sse-vector-value val))))))))
                (when replacement
                  (ir:insert-before backend-function inst replacement)
                  (ir:remove-instruction backend-function inst))))))))))

(defmethod ir:perform-target-lowering (backend-function (target c:x86-64-target))
  (lower-builtins backend-function))

(defun mark-nlx-involved-x86-calls (backend-function)
  ;; MARK-NLX-INVOLVED-CALLS misses the raw LAP:CALLs emitted for boxing and bignum overflow.
  (let ((in-nlx-region nil))
    (ir:do-instructions (inst backend-function)
      (when (typep inst 'ir:begin-nlx-instruction)
        (setf in-nlx-region t)
        (return)))
    (when in-nlx-region
      (ir:do-instructions (inst backend-function)
        (when (and (typep inst 'x86-instruction)
                   (eql (x86-instruction-opcode inst) 'lap:call))
          (pushnew :r15 (x86-instruction-clobbers inst)))))))

(defmethod ir:perform-target-lowering-post-ssa (backend-function (target c:x86-64-target))
  (lower-constant-unboxes backend-function)
  (lower-complicated-box-instructions backend-function)
  (mark-nlx-involved-x86-calls backend-function)
  (lower-fake-three-operand-instructions backend-function))
