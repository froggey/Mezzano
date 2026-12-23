;;;; General optimization passes.

(in-package :mezzano.compiler.backend)

(defun remove-unused-local-variables (backend-function)
  "Remove all locals that are not loaded."
  (let ((loaded-variables (make-hash-table :test 'eq))
        (stores '())
        (binds '())
        (unbinds '()))
    (do-instructions (inst backend-function)
      (typecase inst
        (load-local-instruction
         (setf (gethash (load-local-local inst) loaded-variables) t))
        (store-local-instruction
         (push inst stores))
        (bind-local-instruction
         (push inst binds))
        (unbind-local-instruction
         (push inst unbinds))))
    (dolist (inst stores)
      (when (not (gethash (store-local-local inst) loaded-variables))
        (remove-instruction backend-function inst)))
    (dolist (inst binds)
      (when (not (gethash inst loaded-variables))
        (remove-instruction backend-function inst)))
    (dolist (inst unbinds)
      (when (not (gethash (unbind-local-local inst) loaded-variables))
        (remove-instruction backend-function inst)))
    (length binds)))

(defun replace-all-uses (old-vreg new-vreg uses)
  (dolist (u (gethash old-vreg uses))
    (replace-all-registers u
                           (lambda (reg)
                             (cond ((eql reg old-vreg)
                                    new-vreg)
                                   (t reg))))))

(defun eliminate-redundant-boxing (backend-function)
  "Eliminate nested box/unbox instructions."
  (multiple-value-bind (uses defs)
      (build-use/def-maps backend-function)
    (let ((n 0)
          (remove-me '()))
      (do-instructions (inst backend-function)
        (flet ((frob (dst src)
                 (cond ((eql (virtual-register-kind dst)
                             (virtual-register-kind src))
                        ;; Same kind, replace dst with src.
                        (replace-all-uses dst src uses))
                       (t
                        ;; Different kind. Replace with a move.
                        (let ((move (make-instance 'move-instruction
                                                   :destination dst
                                                   :source src)))
                          (insert-before backend-function inst move)
                          (pushnew move (gethash src uses '()))
                          (pushnew move (gethash dst defs '())))))
                 (push inst remove-me)
                 (incf n)))
          (typecase inst
            (unbox-instruction
             (let ((def (first (gethash (unbox-source inst) defs))))
               (loop
                  while (typep def 'move-instruction)
                  do (setf def (first (gethash (move-source def) defs))))
               (when (or (and (typep def 'box-instruction)
                              (eql (box-type inst) (box-type def)))
                         ;; Special case boxing various integer pairs.
                         (and (typep inst 'unbox-unsigned-byte-64-instruction)
                              (or (typep def 'box-fixnum-instruction)
                                  (typep def 'box-signed-byte-64-instruction))))
                 (frob (unbox-destination inst) (box-source def)))))
            (box-instruction
             (let ((def (first (gethash (box-source inst) defs))))
               (loop
                  while (typep def 'move-instruction)
                  do (setf def (first (gethash (move-source def) defs))))
               (when (and (typep def 'unbox-instruction)
                          (eql (box-type inst) (box-type def))
                          ;; Make sure we keep this value around if the box
                          ;; result becomes visible.
                          ;; FIXME: This is only relevant for pairs that have
                          ;; different layouts (f32.4 vs f64.2, etc).
                          (or (not (eql (box-type inst) 'mezzano.simd:simd-pack))
                              (notany (lambda (use)
                                        (typep use '(or base-call-instruction
                                                     return-instruction
                                                     invoke-nlx-instruction
                                                     values-instruction)))
                                      (gethash (box-destination inst) uses))))
                 (frob (box-destination inst)
                       (unbox-source def))))))))
      (dolist (inst remove-me)
        (remove-instruction backend-function inst))
      n)))

(defun basic-block-terminator (backend-function basic-block)
  (loop
     until (typep basic-block 'terminator-instruction)
     do (setf basic-block (next-instruction backend-function basic-block)))
  basic-block)

(defun instruction-in-basic-block-p (backend-function basic-block instruction)
  (do ((inst (next-instruction backend-function basic-block)
             (next-instruction backend-function inst)))
      ((or (not inst)
           (typep inst 'label))
       nil)
    (when (eql inst instruction)
      (return t))))

(defun collect-phi-inputs (backend-function)
  "Walk BACKEND-FUNCTION, gathering up all phi nodes and their inputs.
Returns:
1. A map from PHIs to a list of their direct inputs, which are always jumps.
  Inputs in the list are also paired with the jump-value cons representing
  that phi's definition, to allow for fast updates.
2. A list of all relevant unbox instructions.
3. A list of all phi vregs.
4. A boolean indicating a float box or constant was seen."
  (let ((inputs (make-hash-table :test 'eq))
        (phis '())
        (unboxes '())
        (floats nil))
    (do-instructions (inst backend-function)
      (typecase inst
        (jump-instruction
         (loop for phi in (label-phis (jump-target inst))
               ;; Keep the actual slots in JUMP-VALUES so we can change an edge
               ;; without finding the terminator and phi index again.
               for slot on (jump-values inst)
               when (eql (virtual-register-kind phi) :value)
                 do (unless (gethash phi inputs)
                      (push phi phis))
                    (push (cons inst slot) (gethash phi inputs))))
        ((or unbox-unsigned-byte-64-instruction
             unbox-signed-byte-64-instruction
             unbox-single-float-instruction
             unbox-double-float-instruction)
         (push inst unboxes))
        ((or box-single-float-instruction
             box-double-float-instruction)
         (setf floats t))
        (constant-instruction
         (when (floatp (constant-value inst))
           (setf floats t)))))
    (values inputs unboxes phis floats)))

(defun resolve-phi-input (value defs)
  "Chase VALUE through moves to find the original definition."
  (loop for (inst) = (gethash value defs)
        while (typep inst 'move-instruction)
        do (setf value (move-source inst))
        finally (return (values value inst))))

(defun phi-input-types (inst)
  "Return compatible box types for this instruction."
  ;; A fixnum only fits in an sb64, not a ub64 due to negatives.
  (typecase inst
    (box-single-float-instruction '(single-float))
    (box-double-float-instruction '(double-float))
    (box-unsigned-byte-64-instruction '(:unsigned-byte-64))
    (box-signed-byte-64-instruction '(:signed-byte-64))
    (box-fixnum-instruction '(fixnum :signed-byte-64))
    (constant-instruction
     (typecase (constant-value inst)
       (single-float '(single-float))
       (double-float '(double-float))
       ((and fixnum (integer 0)) '(fixnum :unsigned-byte-64 :signed-byte-64))
       (fixnum '(fixnum :signed-byte-64))
       ((unsigned-byte 63) '(:unsigned-byte-64 :signed-byte-64))
       ((unsigned-byte 64) '(:unsigned-byte-64))
       ((signed-byte 64) '(:signed-byte-64))))))

(defun collect-phi-web (seed types inputs defs)
  "Collect every phi and move connected to SEED that is compatible with TYPES.
A web is compatible if every non-phi/move definition is a box or constant
with a compatible representation.
Returns 4 values:
1. A list containing each phi in the web.
2. The final resolved representation.
3. A list of copies in the web, where a phi is indirectly present (via move) in a jump.
4. A list of edges in the web, an edge is the predecessor jump,
the slot in the jump sourcing the value, and a bool indicating if a
fixnum representation is possible at that point.

Degenerate (no producer) webs are ignored, as are webs that can be
represented uniformly as fixnums, as there is no win from unboxing them."
  (let ((pending (list seed))
        (web '())
        (copies '())
        (edges '()))
    (loop while pending
          for phi = (pop pending)
          unless (member phi web)
            do (push phi web)
               (loop for (jump . slot) in (gethash phi inputs)
                     do (multiple-value-bind (value def)
                            (resolve-phi-input (car slot) defs)
                          (cond ((and (typep def 'label)
                                      (eql (virtual-register-kind value) :value)
                                      (gethash value inputs))
                                 (push value pending)
                                 (unless (eql value (car slot))
                                   (push (cons slot value) copies)))
                                (t
                                 (let ((possible (phi-input-types def)))
                                   (setf types (intersection types possible))
                                   (unless types
                                     (return-from collect-phi-web nil))
                                   (push (list jump slot (member 'fixnum possible)) edges)))))))
    ;; Ignore producer-free cycles and phis that only carry fixnums.
    (unless (every #'third edges)
      (assert (endp (rest types)))
      (values web (first types) copies edges))))

(defun multiple-values-live-on-entry-p (backend-function bb architecture)
  "Return true if multiple values are live on entry to BB."
  ;; All predecessors must agree on MV liveness, so we can follow instructions
  ;; and jumps until we reach a consumer or instruction that requires a
  ;; single-value context. Jumps are the only MV safe terminator, so
  ;; it's likely we'll reach a non-safe instruction quickly.
  (loop with seen = '()
        for inst = (next-instruction backend-function bb)
          then (next-instruction backend-function inst)
        when (consumes-multiple-p inst)
          return t
        unless (multiple-value-safe-p inst architecture)
          return nil
        when (typep inst 'jump-instruction)
          do (when (member inst seen)
               (return t))
             (push inst seen)
             (setf inst (jump-target inst))))

(defun phi-box-positions (backend-function users)
  "Determine the best point where we can insert a box instruction.
Returns a list of user/insertion positions."
  (let ((positions '()))
    ;; Ideally we'd put boxes as close to each use as possible, to keep
    ;; live ranges of the new boxed values as small as possible.
    ;; However, within a block there may be fixed physical registers live
    ;; and it's not safe to insert a box where there's a live physical register.
    ;; Some box instructions end up making arbitrary calls and clobbering
    ;; random pregs. Multiple values have a similar issue (they use a bunch of
    ;; values registers). The IR disallows live physical registers from
    ;; crossing a basic block boundary, so we can do local analysis to detect
    ;; live pregs. Start from the terminator, and walk backwards, effectively
    ;; doing a local liveness analysis pass. Doesn't apply to multiple values,
    ;; but we can pick this up using MULTIPLE-VALUES-LIVE-ON-ENTRY-P instead.
    ;;
    ;; Note: For performance (not correctness!) relies on
    ;; BUILD-USE/DEF-MAPS lists uses in reverse instruction order, which is not
    ;; technically guaranteed.
    (loop while users
          do (loop with live = '()
                   with pending = '()
                   with multiple = nil
                   for inst = (basic-block-terminator backend-function (first users))
                     then (prev-instruction backend-function inst)
                   while (or users pending)
                   until (typep inst '(or label argument-setup-instruction))
                   do (when live
                        (setf live (set-difference live (instruction-outputs inst))))
                      (dolist (reg (instruction-inputs inst))
                        (when (keywordp reg)
                          (pushnew reg live)))
                      (cond ((typep inst 'jump-instruction)
                             (setf multiple (multiple-values-live-on-entry-p backend-function (jump-target inst) nil)))
                            ((consumes-multiple-p inst)
                             (setf multiple t))
                            ((not (multiple-value-safe-p inst nil))
                             (setf multiple nil)))
                      (when (eql inst (first users))
                        (push (pop users) pending))
                      (when (and pending
                                 (not live)
                                 (not multiple))
                        (dolist (user pending)
                          (push (cons user inst) positions))
                        (setf pending '()))
                   finally (when pending
                             (return-from phi-box-positions nil))))
    positions))

(defun phi-external-users (phi web uses)
  "Return a list of all external users (outside the WEB) of PHI.
Returns a list of normal instructions, and of debug instructions."
  (loop for user in (gethash phi uses)
        if (typep user '(or debug-bind-variable-instruction
                            debug-update-variable-instruction))
          collect user into debug
        ;; Only include jumps that include targets outside the web.
        else when (not (and (typep user 'jump-instruction)
                            (loop for value in (jump-values user)
                                  for target in (label-phis (jump-target user))
                                  always (or (not (eql value phi))
                                             (member target web)))))
               collect user into tagged
        finally (return (values tagged debug))))

(defun unbox-phi-web (backend-function web type copies edges uses defs)
  ;; Unbox instructions will be inserted just before each jump,
  ;; check to make sure it's safe to do so before we do.
  (loop for (jump) in edges
        when (multiple-values-live-on-entry-p backend-function (jump-target jump) nil)
          do (return-from unbox-phi-web 0))
  (let ((boxes '()))
    ;; Determine locations of box instructions, and bail if the transform is unsafe.
    (dolist (phi web)
      (multiple-value-bind (users debug)
          (phi-external-users phi web uses)
        (let ((positions (phi-box-positions backend-function users)))
          (when (and users (endp positions))
            (return-from unbox-phi-web 0))
          (push (list phi positions debug) boxes))))
    (multiple-value-bind (kind unbox-class box-class)
        (ecase type
          (single-float
           (values :single-float 'unbox-single-float-instruction 'box-single-float-instruction))
          (double-float
           (values :double-float 'unbox-double-float-instruction 'box-double-float-instruction))
          (:unsigned-byte-64
           (values :integer 'unbox-unsigned-byte-64-instruction 'box-unsigned-byte-64-instruction))
          (:signed-byte-64
           (values :integer 'unbox-signed-byte-64-instruction 'box-signed-byte-64-instruction)))
      (loop for (slot . value) in copies
            do (setf (car slot) value))
      ;; For a known fixnum, always unbox as a fixnum (not the more expensive ub64/sb64 unbox).
      (loop for (jump slot fixnump) in edges
            for temp = (make-instance 'virtual-register :kind kind)
            do (insert-before backend-function jump
                              (make-instance (if fixnump 'unbox-fixnum-instruction unbox-class)
                                             :source (car slot)
                                             :destination temp))
               (setf (car slot) temp))
      (loop for (phi positions debug) in boxes
            do (setf (slot-value phi '%kind) kind)
               ;; As in UNBOX-DEBUG-VALUES, describe the raw value directly.
               ;; A debug update can precede a multiple-value consumer.
               (dolist (user debug)
                 (setf (debug-representation user) type))
               (loop for (user . position) in positions
                     for temp = (make-instance 'virtual-register)
                     for box = (make-instance box-class
                                              :source phi
                                              :destination temp)
                     do (insert-before backend-function position box)
                        ;; A later web may use this box, possibly through
                        ;; a move.
                        (setf (gethash temp defs) (list box))
                        (cond ((typep user 'jump-instruction)
                               (loop for slot on (jump-values user)
                                     for target in (label-phis (jump-target user))
                                     when (and (eql (car slot) phi)
                                               (not (member target web)))
                                       do (setf (car slot) temp)))
                              (t
                               (replace-all-registers user
                                                      (lambda (reg)
                                                        (if (eql reg phi) temp reg))))))))
    (length web)))

(defun unbox-phis (backend-function)
  "Represent connected SSA phis unboxed when their inputs agree."
  (multiple-value-bind (inputs unboxes phis floatp)
      (collect-phi-inputs backend-function)
    (when (or (zerop (hash-table-count inputs))
              (endp phis)
              (and (not floatp)
                   (endp unboxes)))
      (return-from unbox-phis 0))
    (multiple-value-bind (uses defs)
        (build-use/def-maps backend-function)
      (let ((total 0))
        (flet ((try-phi (phi types)
                 (when (and (gethash phi inputs)
                            (eql (virtual-register-kind phi) :value))
                   (multiple-value-bind (web type copies edges)
                       (collect-phi-web phi types inputs defs)
                     (when web
                       (incf total (unbox-phi-web backend-function web type copies edges uses defs)))))))
          ;; Start with unbox instructions, but ensure we keep a
          ;; uniform type instead of trying to juggle mixed type webs.
          ;; This is only a problem for integers, where we have
          ;; 3 possible representations (fixnum, ub64, and sb64).
          (dolist (inst unboxes)
            (try-phi (resolve-phi-input (unbox-source inst) defs)
                     (list (box-type inst))))
          ;; Float phis have a 1:1 type:representation mapping.
          (when floatp
            (dolist (phi phis)
              (try-phi phi '(single-float double-float)))))
        total))))

(defun lower-one-local-variable (backend-function binding)
  (let* ((var (bind-local-ast binding))
         (vreg (make-instance 'virtual-register :name var))
         (to-remove '()))
    ;; Replace loads & stores with move instructions.
    (do-instructions (inst backend-function)
      (typecase inst
        (load-local-instruction
         (when (eql (load-local-local inst) binding)
           (insert-before backend-function inst
                          (make-instance 'move-instruction
                                         :source vreg
                                         :destination (load-local-destination inst)))
           (push inst to-remove)))
        (store-local-instruction
         (when (eql (store-local-local inst) binding)
           (insert-before backend-function inst
                          (make-instance 'move-instruction
                                         :source (store-local-value inst)
                                         :destination vreg))
           (push inst to-remove)))
        (unbind-local-instruction
         (when (eql (unbind-local-local inst) binding)
           (insert-before backend-function inst
                          (make-instance 'debug-unbind-variable-instruction
                                         :variable var))
           (push inst to-remove)))))
    ;; Initial value.
    (insert-before backend-function binding
                   (make-instance 'move-instruction
                                  :source (bind-local-value binding)
                                  :destination vreg))
    (insert-before backend-function binding
                   (make-instance 'debug-bind-variable-instruction
                                  :variable var
                                  :value vreg))
    (remove-instruction backend-function binding)
    (dolist (inst to-remove)
      (remove-instruction backend-function inst))))

(defun lower-local-variables (backend-function)
  "Convert remaining local variables to virtual registers.
Must be performed after SSA conversion."
  (let ((to-convert '()))
    (do-instructions (inst backend-function)
      (when (typep inst 'bind-local-instruction)
        (push inst to-convert)))
    (dolist (binding to-convert)
      (lower-one-local-variable backend-function binding))))

(defun rest-arg-safe-to-make-dx-p (backend-function uses)
  "Return true if the rest arg or it's spine is never captured by something with effectively non-dynamic extent and if the spine is never modified."
  (let ((worklist (list (argument-setup-rest (first-instruction backend-function))))
        (visited '())
        (failed nil))
    (loop until (endp worklist) do
         (let ((value (pop worklist)))
           (when (not (member value visited))
             (push value visited)
             (dolist (use (gethash value uses))
               (typecase use
                 ((or call-instruction call-multiple-instruction)
                  (case (call-function use)
                    ((copy-list)
                     ;; Must be first argument, result must meet checks.
                     (cond ((or (not (eql (length (call-arguments use)) 1))
                                (typep use 'call-multiple-instruction))
                            (setf failed t))
                           (t
                            (push (call-result use) worklist))))
                    ((cons)
                     ;; Must be second argument, result must meet checks.
                     (cond ((or (not (eql (length (call-arguments use)) 2))
                                (eql (first (call-arguments use)) value)
                                (typep use 'call-multiple-instruction))
                            (setf failed t))
                           (t
                            (push (call-result use) worklist))))
                    ((mezzano.runtime::%apply)
                     ;; Must be second argument.
                     (when (or (not (eql (length (call-arguments use)) 2))
                               (eql (first (call-arguments use)) value))
                       (setf failed t)))
                    ((get-properties)
                     ;; Must be first argument.
                     (when (or (not (eql (length (call-arguments use)) 2))
                               (eql (second (call-arguments use)) value))
                       (setf failed t)))
                    (t
                     (setf failed t))))
                 (debug-instruction)
                 (branch-instruction)
                 (t
                  (setf failed t)))))))
    (not failed)))

(defvar *rest-args-converted* 0)
(defvar *rest-args-not-converted* 0)

(defun convert-rest-arg-to-dx (backend-function)
  (let ((rest (argument-setup-rest (first-instruction backend-function))))
    (when rest
      (let ((uses (build-use/def-maps backend-function)))
        (cond ((rest-arg-safe-to-make-dx-p backend-function uses)
               (incf *rest-args-converted*)
               ;; Replace all calls to COPY-LIST involving the rest arg with the rest arg itself.
               (dolist (use (gethash rest uses))
                 (when (and (typep use 'call-instruction)
                            (eql (call-function use) 'copy-list))
                   (replace-all-uses (call-result use) rest uses)
                   (remove-instruction backend-function use))))
              (t
               (incf *rest-args-not-converted*)))))))

(defun remove-unused-instructions-1 (backend-function uses)
  (do* ((n-removed 0)
        (inst (first-instruction backend-function) next-inst)
        (next-inst (next-instruction backend-function inst) (if inst (next-instruction backend-function inst))))
       ((null inst)
        n-removed)
    (when (and (instruction-pure-p inst)
               (every (lambda (out)
                        (and (typep out 'virtual-register)
                             (endp (gethash out uses))))
                      (instruction-outputs inst)))
      (incf n-removed)
      (remove-instruction backend-function inst))))

(defun remove-unused-instructions (backend-function)
  (loop
     with total = 0
     do (multiple-value-bind (uses defs)
            (build-use/def-maps backend-function)
          (declare (ignore defs))
          (let ((n (remove-unused-instructions-1 backend-function uses)))
            (incf total n)
            (when (zerop n)
              (return total))))))

(defun localize-constants (backend-function)
  "Copy constants to their point of use."
  (let ((uses (build-use/def-maps backend-function))
        (constants '()))
    (do-instructions (inst backend-function)
      (when (and (typep inst 'constant-instruction)
                 (not (typep (constant-value inst) 'backend-function)))
        (push inst constants)))
    (dolist (inst constants)
      (let ((old-constant (constant-destination inst)))
        (dolist (use (gethash old-constant uses))
          (let ((new-constant (make-instance 'virtual-register)))
            (insert-before backend-function
                           use
                           (make-instance 'constant-instruction
                                          :value (constant-value inst)
                                          :destination new-constant))
            (replace-all-registers use
                                   (lambda (reg)
                                     (cond ((eql reg old-constant)
                                            new-constant)
                                           (t reg)))))))
      (remove-instruction backend-function inst))))

(defparameter *enable-dominance-type-flow* t)

(defgeneric dominance-aware-type-flow-update (function instruction info)
  (:method (f i info) info))

(defparameter *branch-instruction-converted* 0)
(defmethod dominance-aware-type-flow-update (function (instruction branch-instruction) info)
  (loop with value = (branch-value instruction)
        for (known-value data) in info
        when (and (eql value known-value)
                  (member data '(:truthy :falsey)))
          do (incf *branch-instruction-converted*)
             (cond ((eql data :truthy)
                    ;; Branch is true. Change to a jump to the true branch.
                    (change-class instruction
                                  'jump-instruction
                                  :values '()
                                  :target (branch-true-target instruction))
                    (return))
                   ((eql data :falsey)
                    ;; Branch is false. Change to a jump to the false branch.
                    (change-class instruction
                                  'jump-instruction
                                  :values '()
                                  :target (branch-false-target instruction))
                    (return))))
  info)

(defparameter *value-has-tag-p-converted* 0)
(defmethod dominance-aware-type-flow-update (function (instruction value-has-tag-p-instruction) info)
  (loop with value = (predicate-value instruction)
        with tag = (value-has-tag-p-tag instruction)
        for (known-value data other-predicate) in info
        when (and (eql value known-value)
                  (member data '(:known-true-predicate :known-false-predicate))
                  (typep other-predicate 'value-has-tag-p-instruction)
                  (eql (value-has-tag-p-tag other-predicate) tag))
          do
             ;; Then this instruction is known to be true or false.
             (incf *value-has-tag-p-converted*)
             (cond ((eql data :known-true-predicate)
                    (push (list (predicate-result instruction) :truthy) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 't
                                  :destination (predicate-result instruction)))
                   (t ; false
                    (push (list (predicate-result instruction) :falsey) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 'nil
                                  :destination (predicate-result instruction))))
             (return)
        when (and (eql value known-value)
                  (eql data :known-true-predicate)
                  (or (typep other-predicate 'fixnump-instruction)
                      (and (typep other-predicate 'value-has-tag-p-instruction)
                           (not (eql (value-has-tag-p-tag other-predicate) tag)))
                      (and (not (eql tag sys.int::+tag-immediate+))
                           (typep other-predicate 'value-has-immediate-tag-p-instruction))))
          ;; Other instruction refutes this instruction
          do
             (incf *value-has-tag-p-converted*)
             (push (list (predicate-result instruction) :falsey) info)
             (change-class instruction
                           'constant-instruction
                           :value 'nil
                           :destination (predicate-result instruction))
             (return))
  info)

(defparameter *fixnump-converted* 0)
(defmethod dominance-aware-type-flow-update (function (instruction fixnump-instruction) info)
  (loop with value = (predicate-value instruction)
        for (known-value data other-predicate) in info
        when (and (eql value known-value)
                  (member data '(:known-true-predicate :known-false-predicate))
                  (typep other-predicate 'fixnump-instruction))
          do
             ;; Then this instruction is known to be true or false.
             (incf *fixnump-converted*)
             (cond ((eql data :known-true-predicate)
                    (push (list (predicate-result instruction) :truthy) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 't
                                  :destination (predicate-result instruction)))
                   (t ; false
                    (push (list (predicate-result instruction) :falsey) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 'nil
                                  :destination (predicate-result instruction))))
             (return)
        when (and (eql value known-value)
                  (eql data :known-true-predicate)
                  (or (typep other-predicate 'value-has-tag-p-instruction)
                      (typep other-predicate 'value-has-immediate-tag-p-instruction)))
          ;; Other instruction refutes this instruction
          do
             (incf *fixnump-converted*)
             (push (list (predicate-result instruction) :falsey) info)
             (change-class instruction
                           'constant-instruction
                           :value 'nil
                           :destination (predicate-result instruction))
             (return))
  info)

(defparameter *value-has-immediate-tag-p-converted* 0)
(defmethod dominance-aware-type-flow-update (function (instruction value-has-immediate-tag-p-instruction) info)
  (loop with value = (predicate-value instruction)
        with tag = (value-has-immediate-tag-p-tag instruction)
        for (known-value data other-predicate) in info
        when (and (eql value known-value)
                  (member data '(:known-true-predicate :known-false-predicate))
                  (typep other-predicate 'value-has-immediate-tag-p-instruction)
                  (eql (value-has-immediate-tag-p-tag other-predicate) tag))
          do
             ;; Then this instruction is known to be true or false.
             (incf *value-has-immediate-tag-p-converted*)
             (cond ((eql data :known-true-predicate)
                    (push (list (predicate-result instruction) :truthy) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 't
                                  :destination (predicate-result instruction)))
                   (t ; false
                    (push (list (predicate-result instruction) :falsey) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 'nil
                                  :destination (predicate-result instruction))))
             (return)
        when (and (eql value known-value)
                  (or (and (eql data :known-true-predicate)
                           (or (typep other-predicate 'fixnump-instruction)
                               (and (typep other-predicate 'value-has-tag-p-instruction)
                                    (not (eql (value-has-tag-p-tag other-predicate) sys.int::+tag-immediate+)))
                               (and (typep other-predicate 'value-has-immediate-tag-p-instruction)
                                    (not (eql (value-has-immediate-tag-p-tag other-predicate) tag)))))
                      (and (eql data :known-false-predicate)
                           (typep other-predicate 'value-has-tag-p-instruction)
                           (eql (value-has-tag-p-tag other-predicate) sys.int::+tag-immediate+))))
          ;; Other instruction refutes this instruction
          do
             (incf *value-has-immediate-tag-p-converted*)
             (push (list (predicate-result instruction) :falsey) info)
             (change-class instruction
                           'constant-instruction
                           :value 'nil
                           :destination (predicate-result instruction))
             (return))
  info)

(defparameter *object-of-type-range-p-converted* 0)
(defmethod dominance-aware-type-flow-update (function (instruction object-of-type-range-p-instruction) info)
  (loop with value = (predicate-value instruction)
        with lo-tag = (object-of-type-range-p-lo-tag instruction)
        with hi-tag = (object-of-type-range-p-hi-tag instruction)
        for (known-value data other-predicate) in info
        when (and (eql value known-value)
                  (member data '(:known-true-predicate :known-false-predicate))
                  (typep other-predicate 'object-of-type-range-p-instruction)
                  (eql (object-of-type-range-p-lo-tag other-predicate) lo-tag)
                  (eql (object-of-type-range-p-hi-tag other-predicate) hi-tag))
          do
             ;; Then this instruction is known to be true or false.
             (incf *object-of-type-range-p-converted*)
             (cond ((eql data :known-true-predicate)
                    (push (list (predicate-result instruction) :truthy) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 't
                                  :destination (predicate-result instruction)))
                   (t ; false
                    (push (list (predicate-result instruction) :falsey) info)
                    (change-class instruction
                                  'constant-instruction
                                  :value 'nil
                                  :destination (predicate-result instruction))))
             (return))
  info)

(defun dominance-aware-type-flow (function)
  (let ((dom (mezzano.compiler.backend.dominance:compute-dominance function)))
    (multiple-value-bind (uses defs)
        (build-use/def-maps function)
      (declare (ignore uses))
      (labels ((doit (bb info)
                 #++(format t "Visit ~S ~:S~%" bb info)
                 ;; Update instructions based on available information.
                 (loop
                   for inst = bb then (next-instruction function inst)
                   do
                      (setf info (dominance-aware-type-flow-update function inst info))
                      (when (typep inst 'terminator-instruction)
                        (return)))
                 ;; Traverse the dominator tree, adding new information
                 ;; whenever we reach a branch instruction.
                 (let* ((children (mezzano.compiler.backend.dominance:dominator-tree-children
                                   dom bb))
                        (terminator (basic-block-terminator function bb)))
                   #++(when (typep terminator 'branch-instruction)
                     (format t " terminator is ~S ~S ~S ~:S~%" terminator
                             (branch-true-target terminator)
                             (branch-false-target terminator)
                             children))
                   (cond ((and (typep terminator 'branch-instruction)
                               (not (eql (branch-true-target terminator)
                                         (branch-false-target terminator)))
                               (member (branch-true-target terminator) children)
                               (member (branch-false-target terminator) children))
                          (let* ((value (branch-value terminator))
                                 ;; If the source of the value was a predicate value,
                                 ;; we now know something about that.
                                 (value-def (first (gethash value defs)))
                                 (predicate-value (and (typep value-def 'predicate-instruction)
                                                       (predicate-value value-def))))
                            (dolist (child children)
                              (doit child
                                    (cond ((eql child (branch-true-target terminator))
                                           `(,@(when predicate-value
                                                 `((,predicate-value
                                                    :known-true-predicate
                                                    ,value-def)))
                                             (,value :truthy)
                                             ,@info))
                                          ((eql child (branch-false-target terminator))
                                           `(,@(when predicate-value
                                                 `((,predicate-value
                                                    :known-false-predicate
                                                    ,value-def)))
                                             (,value :falsey)
                                             ,@info))
                                          (t
                                           info))))))
                         (t
                          (dolist (child children)
                            (doit child info)))))))
        (doit (first-instruction function) '())))))

;; A values instruction followed immediately by a m-v-b instruction can be
;; turned directly into a set of move instructions, no values needed.
(defun scalarize-values (backend-function)
  (do* ((n-removed 0)
        (inst (first-instruction backend-function) next-inst)
        (next-inst (next-instruction backend-function inst)
                   (if inst (next-instruction backend-function inst))))
       ((null inst)
        n-removed)
    (when (and (typep inst 'multiple-value-bind-instruction)
               (typep (prev-instruction backend-function inst) 'values-instruction))
      (loop with values = (values-values (prev-instruction backend-function inst))
            for var in (multiple-value-bind-values inst)
            do
               (cond (values
                      (insert-after backend-function inst
                                    (make-instance 'move-instruction
                                                   :source (pop values)
                                                   :destination var)))
                     (t
                      (insert-after backend-function inst
                                    (make-instance 'constant-instruction
                                                   :value nil
                                                   :destination var)))))
      (incf n-removed)
      (remove-instruction backend-function (prev-instruction backend-function inst))
      (remove-instruction backend-function inst))))
