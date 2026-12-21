;;;; SSA-related functions.

(in-package :mezzano.compiler.backend)

(defun check-definitions-dominate-uses (backend-function)
  "Check that all virtual-register uses are dominated by their definitions.
This only works on functions in SSA form."
  (let ((dom (mezzano.compiler.backend.dominance:compute-dominance backend-function))
        (stack (make-array 100 :fill-pointer 0 :adjustable t)))
    (vector-push-extend '() stack)
    (vector-push-extend (first-instruction backend-function) stack)
    (loop
       (when (eql (length stack) 0)
         (return))
       (let ((bb (vector-pop stack))
             (def-stack (vector-pop stack)))
         (do ((inst bb (next-instruction backend-function inst)))
             ((null inst))
           (dolist (input (instruction-inputs inst))
             (when (typep input 'virtual-register)
               (assert (member input def-stack) (inst def-stack)
                       "Instruction ~S uses ~S before definition."
                       inst input)))
           (dolist (output (instruction-outputs inst))
             (when (typep output 'virtual-register)
               (push output def-stack)))
           (when (typep inst 'terminator-instruction)
             (return)))
         (dolist (child (mezzano.compiler.backend.dominance:dominator-tree-children dom bb))
           (vector-push-extend def-stack stack)
           (vector-push-extend child stack))))))

(defun check-ssa (backend-function)
  "Verify that BACKEND-FUNCTION is in SSA form.
Virtual registers must be defined exactly once."
  (multiple-value-bind (uses defs)
      (build-use/def-maps backend-function)
    (declare (ignore uses))
    (maphash (lambda (def insts)
               (assert (not (endp insts)) (def)
                       "Virtual register ~S has no definitions?" def)
               (assert (endp (rest insts)) (def insts)
                       "Virtual register ~S defined by multiple instructions ~S"
                       def insts))
             defs))
  (check-definitions-dominate-uses backend-function))

(defun deconstruct-ssa (backend-function)
  "Deconstruct SSA form, replacing phi nodes with moves."
  (check-ssa backend-function)
  (let ((n-moves-inserted 0)
        (n-phis-converted 0)
        (uses (build-use/def-maps backend-function))
        (contours (dynamic-contours backend-function)))
    (do-instructions (inst backend-function)
      (when (typep inst 'jump-instruction)
        ;; Phi nodes have parallel assignment semantics.
        ;; Try to reduce the number of moves inserted.
        ;; Before:
        ;;   jump foo (a c b x)
        ;;   label foo (a b c d)
        ;; After:
        ;;   move t1 b [temporaries generated for parallel assignment]
        ;;   move t2 c
        ;;   [move from a to a elided]
        ;;   move b t2
        ;;   move c t1
        ;;   move d x
        ;;   jump foo ()
        ;;   label foo ()
        (labels ((need-debug-update (phi use)
                   ;; HACK!
                   ;; Walk backward over update instructions looking for the
                   ;; label. If this label defines the phi, then a debug
                   ;; update should be inserted.
                   ;; This should track debug info instead...
                   (let ((label use))
                     (loop
                        (when (not (typep label 'debug-update-variable-instruction))
                          (return))
                        (setf label (prev-instruction backend-function label)))
                     (and (typep label 'label)
                          (member phi (label-phis label)))))
                 (debug-update (phi value)
                   (let ((inserted-variables '()))
                     (dolist (use (gethash phi uses))
                       (when (and (typep use 'debug-update-variable-instruction)
                                  (member (debug-variable use) (gethash inst contours))
                                  (not (member (debug-variable use) inserted-variables)))
                         (push (debug-variable use) inserted-variables)
                         (when (need-debug-update phi use)
                           (insert-before backend-function inst
                                          (make-instance 'debug-update-variable-instruction
                                                         :variable (debug-variable use)
                                                         :value value)))))))
                 (insert-move (phi source dest)
                   ;; Insert a move related to the eventual value of PHI,
                   ;; updating debug info along the way.
                   (insert-before backend-function inst
                                  (make-instance 'move-instruction
                                                 :source source
                                                 :destination dest))
                   (debug-update phi dest)))
          (let* ((conflicts (loop
                               for phi in (label-phis (jump-target inst))
                               for value in (jump-values inst)
                               ;; A phi conflicts if it is used as a source or
                               ;; destination by another value in this jump/label.
                               when (loop
                                       for other-phi in (label-phis (jump-target inst))
                                       for other-value in (jump-values inst)
                                       when (and (not (eql phi other-phi))
                                                 (or (eql other-phi value)
                                                     (eql other-value phi)))
                                       do (return t)
                                       finally (return nil))
                               collect phi))
                 (real-values (loop
                                 for phi in (label-phis (jump-target inst))
                                 for value in (jump-values inst)
                                 collect (cond ((member value conflicts)
                                                (let ((new-reg (make-instance 'virtual-register :kind (virtual-register-kind phi))))
                                                  (incf n-moves-inserted)
                                                  (insert-move phi value new-reg)
                                                  new-reg))
                                               (t
                                                value)))))
            (loop
               for phi in (label-phis (jump-target inst))
               for value in real-values
               do
                 (cond ((eql phi value)
                        ;; No change, but insert a debug update anyway.
                        (debug-update phi value))
                       (t
                        (incf n-moves-inserted)
                        (insert-move phi value phi))))
            (setf (jump-values inst) '())))))
    (do-instructions (inst backend-function)
      (when (typep inst 'label)
        (incf n-phis-converted (length (label-phis inst)))
        (setf (label-phis inst) '())))
    (when (not *shut-up*)
      (format t "Deconstructed ~D phi variables, inserted ~D moves.~%"
              n-phis-converted n-moves-inserted))))

(defun test-deconstruct-function ()
  (let* ((x (make-instance 'virtual-register :name :x))
         (a (make-instance 'virtual-register :name :a))
         (b (make-instance 'virtual-register :name :b))
         (c (make-instance 'virtual-register :name :c))
         (d (make-instance 'virtual-register :name :d))
         (label (make-instance 'label :name :label :phis (list a b c d)))
         (fn (make-instance 'backend-function)))
    (append-instruction fn (make-instance 'argument-setup-instruction
                                          :count (make-instance 'virtual-register)
                                          :closure (make-instance 'virtual-register)
                                          :required (list x)
                                          :optional ()
                                          :rest nil))
    (append-instruction fn (make-instance 'jump-instruction
                                          :target label
                                          :values (list x x x x)))
    (append-instruction fn label)
    (append-instruction fn (make-instance 'jump-instruction
                                          :target label
                                          :values (list a c b x)))
    fn))

(defun discover-ssa-conversion-candidates (backend-function)
  (let ((simple-transforms '())
        (full-transforms '())
        (rejected-transforms '()))
    ;; Locals that are not stored into can be trivially converted by replacing
    ;; loads with the original binding.
    ;; Locals that are stored into must undergo the full SSA conversion
    ;; algorithm. Additionally, these locals will not be transformed if
    ;; they are live over an NLX region. Phi nodes are not permitted i
    ;; NLX thunks.
    (do-instructions (inst backend-function)
      (when (typep inst 'bind-local-instruction)
        (push inst simple-transforms))
      (when (and (typep inst 'store-local-instruction)
                 (member (store-local-local inst) simple-transforms))
        (setf simple-transforms (remove (store-local-local inst)
                                        simple-transforms))
        (push (store-local-local inst) full-transforms)))
    (when (not (endp full-transforms))
      ;; Bail if there are any NLX regions in the function at all.
      (do-instructions (inst backend-function)
        (when (typep inst 'begin-nlx-instruction)
          (setf rejected-transforms full-transforms
                full-transforms '())
          (return)))
      ;; Build dynamic contours and eliminate variables live during NLX regions.
      ;; FIXME: The CFG doesn't quite represent NLX regions correctly, with
      ;; nlx-begin instructions being treated as branches to NLX targets.
      ;; Instead all call instructions within an NLX region should be treated
      ;; as branches to live NLX targets.
      #+(or)
      (let ((contours (dynamic-contours backend-function)))
        (do-instructions (inst backend-function)
          (when (typep inst 'begin-nlx-instruction)
            (let ((reject (intersection (gethash inst contours)
                                        full-transforms)))
              (setf rejected-transforms (append reject rejected-transforms)))
            (setf full-transforms (set-difference full-transforms (gethash inst contours)))))))
    (values simple-transforms
            full-transforms
            rejected-transforms)))

(defun ssa-convert-simple-locals (backend-function candidates debugp)
  "Each candidate has one definition. All loads are replaced with the bound value."
  (let ((remove-me '())
        (n-simple-loads-converted 0))
    (multiple-value-bind (uses defs)
        (build-use/def-maps backend-function)
      (declare (ignore defs))
      (do-instructions (inst backend-function)
        (cond ((and (typep inst 'load-local-instruction)
                   (member (load-local-local inst) candidates))
               (dolist (u (gethash (load-local-destination inst) uses))
                 (replace-all-registers u
                                        (lambda (reg)
                                          (cond ((eql reg (load-local-destination inst))
                                                 (bind-local-value (load-local-local inst)))
                                                (t reg)))))
               (push inst remove-me)
               (incf n-simple-loads-converted))
              ((and (typep inst 'bind-local-instruction)
                    (member inst candidates))
               (when debugp
                 (insert-before backend-function inst
                                (make-instance 'debug-bind-variable-instruction
                                               :variable (bind-local-ast inst)
                                               :value (bind-local-value inst))))
               (push inst remove-me))
              ((and (typep inst 'unbind-local-instruction)
                    (member (unbind-local-local inst) candidates))
               (when debugp
                 (insert-before backend-function inst
                                (make-instance 'debug-unbind-variable-instruction
                                               :variable (bind-local-ast (unbind-local-local inst)))))
               (push inst remove-me)))))
    (dolist (inst remove-me)
      (remove-instruction backend-function inst))
    (when (not *shut-up*)
      (format t "Converted ~D simple loads.~%" n-simple-loads-converted))
    n-simple-loads-converted))

(defun ssa-convert-locals-locate-defs (backend-function candidate-set)
  (let ((def-sites-map (make-hash-table :test 'eq))
        (visited-map (make-hash-table :test 'eq))
        (binding-bb-map (make-hash-table :test 'eq))
        (bb-terminators (make-hash-table :test 'eq)))
    (maphash (lambda (candidate value)
               (declare (ignore value))
               (setf (gethash candidate visited-map) (make-hash-table :test 'eq)))
             candidate-set)
    ;; Locate basic blocks containing bindings, stores, and block terminators.
    (do* ((inst (first-instruction backend-function)
                (next-instruction backend-function inst))
          (current-bb inst))
         ((null inst))
      (let ((local (cond ((and (typep inst 'store-local-instruction)
                               (gethash (store-local-local inst) candidate-set))
                          (store-local-local inst))
                         ((gethash inst candidate-set)
                          (setf (gethash inst binding-bb-map) current-bb)
                          inst))))
        (when local
          (let ((visited (gethash local visited-map)))
            (unless (gethash current-bb visited)
              (setf (gethash current-bb visited) t)
              (push current-bb (gethash local def-sites-map))))))
      (when (typep inst 'terminator-instruction)
        (setf (gethash current-bb bb-terminators) inst
              current-bb (next-instruction backend-function inst))))
    (values binding-bb-map def-sites-map visited-map bb-terminators)))

(defun ssa-convert-one-local-phi-sites (candidate binding-bb def-sites visited dom dynamic-contour)
  (when (not *shut-up*)
    (format t "Def sites for ~S: ~:S~%" candidate def-sites))
  (assert binding-bb)
  (let ((phi-sites '())
        (phi-site-set (make-hash-table :test 'eq)))
    (loop
       (when (endp def-sites)
         (return))
       (dolist (frontier (mezzano.compiler.backend.dominance:dominance-frontier dom (pop def-sites)))
         (when (and (not (gethash frontier phi-site-set))
                    ;; Only care about blocks dominated by the binding.
                    (mezzano.compiler.backend.dominance:dominatep dom binding-bb frontier)
                    ;; And blocks where the variable is live on entry.
                    (member candidate (gethash frontier dynamic-contour)))
           (setf (gethash frontier phi-site-set) t)
           (push frontier phi-sites)
           (when (not (gethash frontier visited))
             (setf (gethash frontier visited) t)
             (push frontier def-sites)))))
    phi-sites))

(defun ssa-convert-one-local-insert-phi-nodes (backend-function candidate bb-preds bb-terminators debugp phi-sites)
  ;; Insert phi nodes.
  (dolist (bb phi-sites)
    (let ((phi (make-instance 'virtual-register :name `(:phi ,candidate))))
      (push phi (label-phis bb))
      ;; Update each predecessor jump.
      (dolist (pred (gethash bb bb-preds))
        (let ((term (gethash pred bb-terminators))
              (tmp (make-instance 'virtual-register)))
          (insert-before backend-function term
                         (make-instance 'load-local-instruction
                                        :local candidate
                                        :destination tmp))
          (push tmp (jump-values term))))
      ;; And insert stores after each phi.
      (insert-after backend-function bb
                    (make-instance 'store-local-instruction
                                   :local candidate
                                   :value phi))
      (when debugp
        ;; Debug updates too.
        (insert-after backend-function bb
                      (make-instance 'debug-update-variable-instruction
                                     :variable (bind-local-ast candidate)
                                     :value phi))))))

(defun ssa-convert-locals-rename-values (backend-function converted-set dom debugp)
  ;; Walk the dominator tree iteratively to rename all converted locals together.
  (let ((uses (build-use/def-maps backend-function))
        (current-values (make-hash-table :test 'eq))
        (remove-me '())
        (stack (list (first-instruction backend-function))))
    (loop while stack
          for item = (pop stack)
          do (cond ((consp item)
                    ;; Restore shadowed values on exit from a basic block.
                    (dolist (entry item)
                      (setf (gethash (car entry) current-values) (cdr entry))))
                   (t
                    (let ((saved '()))
                      (do ((inst item (next-instruction backend-function inst)))
                          (nil)
                        (typecase inst
                          (bind-local-instruction
                           (when (gethash inst converted-set)
                             (when debugp
                               (insert-after backend-function inst
                                             (make-instance 'debug-bind-variable-instruction
                                                            :variable (bind-local-ast inst)
                                                            :value (bind-local-value inst))))
                             (push (cons inst (gethash inst current-values)) saved)
                             (setf (gethash inst current-values) (bind-local-value inst))
                             (push inst remove-me)))
                          (load-local-instruction
                           (let ((local (load-local-local inst)))
                             (when (gethash local converted-set)
                               (let ((new-value (gethash local current-values))
                                     (load-value (load-local-destination inst)))
                                 (dolist (u (gethash load-value uses))
                                   (replace-all-registers u
                                                          (lambda (reg)
                                                            (if (eql reg load-value)
                                                                new-value
                                                                reg))))
                                 (push inst remove-me)))))
                          (store-local-instruction
                           (let ((local (store-local-local inst)))
                             (when (gethash local converted-set)
                               (when debugp
                                 (insert-after backend-function inst
                                               (make-instance 'debug-update-variable-instruction
                                                              :variable (bind-local-ast local)
                                                              :value (store-local-value inst))))
                               (push (cons local (gethash local current-values)) saved)
                               (setf (gethash local current-values) (store-local-value inst))
                               (push inst remove-me))))
                          (unbind-local-instruction
                           (let ((local (unbind-local-local inst)))
                             (when (gethash local converted-set)
                               (when debugp
                                 (insert-after backend-function inst
                                               (make-instance 'debug-unbind-variable-instruction
                                                              :variable (bind-local-ast local))))
                               (push (cons local (gethash local current-values)) saved)
                               (remhash local current-values)
                               (push inst remove-me)))))
                        (when (typep inst 'terminator-instruction)
                          (return)))
                      (when saved
                        (push saved stack))
                      (dolist (child (mezzano.compiler.backend.dominance:dominator-tree-children dom item))
                        (push child stack))))))
    (dolist (inst remove-me)
      (remove-instruction backend-function inst))))

(defun ssa-convert-locals (backend-function candidates debugp)
  (multiple-value-bind (basic-blocks bb-preds bb-succs)
      (build-cfg backend-function)
    (declare (ignore basic-blocks bb-succs))
    (let ((dom (mezzano.compiler.backend.dominance:compute-dominance backend-function))
          (dynamic-contour (dynamic-contours backend-function))
          (candidate-set (make-hash-table :test 'eq))
          (converted-set (make-hash-table :test 'eq))
          (n-converted 0))
      (dolist (candidate candidates)
        (setf (gethash candidate candidate-set) t))
      (multiple-value-bind (binding-bb-map def-sites-map visited-map bb-terminators)
          (ssa-convert-locals-locate-defs backend-function candidate-set)
        (dolist (candidate candidates)
          (let ((phi-sites (ssa-convert-one-local-phi-sites
                            candidate
                            (gethash candidate binding-bb-map)
                            (gethash candidate def-sites-map)
                            (gethash candidate visited-map)
                            dom
                            dynamic-contour)))
            (when (not *shut-up*)
              (format t "Phi sites for ~S: ~:S~%" candidate phi-sites))
            ;; FIXME: Critical edges will prevent phi insertion, need to break them.
            ;; Work around this by bailing out whenever a phi site's predecessor is
            ;; terminated by a non-jump.
            (when (block check-phi-sites
                    (dolist (bb phi-sites t)
                      (check-type bb label)
                      (dolist (pred (gethash bb bb-preds))
                        (let ((term (gethash pred bb-terminators)))
                          (when (not (typep term 'jump-instruction))
                            (when (not *shut-up*)
                              (format t "Bailing out of conversion for ~S due to non-jump ~S.~%"
                                      candidate term))
                            (return-from check-phi-sites nil))))))
              (ssa-convert-one-local-insert-phi-nodes
               backend-function candidate bb-preds bb-terminators debugp phi-sites)
              (setf (gethash candidate converted-set) t)
              (incf n-converted)))))
      (when (plusp n-converted)
        (ssa-convert-locals-rename-values backend-function converted-set dom debugp)
        ;; Walk through and remove any remaining load instructions associated
        ;; with converted bindings (e.g. in unreachable blocks).
        (let ((remove-me '()))
          (do-instructions (inst backend-function)
            (when (and (typep inst 'load-local-instruction)
                       (gethash (load-local-local inst) converted-set))
              (push inst remove-me)))
          (dolist (inst remove-me)
            (remove-instruction backend-function inst))))
      n-converted)))

(defun construct-ssa (backend-function)
  "Convert locals to SSA registers."
  (multiple-value-bind (simple-transforms full-transforms rejected-transforms)
      (discover-ssa-conversion-candidates backend-function)
    (when (not *shut-up*)
      (format t "Directly converting ~:S~%" simple-transforms)
      (format t "Fully converting ~:S~%" full-transforms)
      (format t "Rejected converting ~:S~%" rejected-transforms))
    (let ((debugp (/= (mezzano.compiler::optimize-quality (ast backend-function) 'debug) 0)))
      (when (not (endp simple-transforms))
        (ssa-convert-simple-locals backend-function simple-transforms debugp))
      (when (not (endp full-transforms))
        (ssa-convert-locals backend-function full-transforms debugp)))))

(defun remove-unused-phis (backend-function)
  (multiple-value-bind (uses defs)
      (build-use/def-maps backend-function)
    (declare (ignore defs))
    (multiple-value-bind (basic-blocks bb-preds bb-succs)
        (build-cfg backend-function)
      (declare (ignore basic-blocks bb-succs))
      (let ((n-removed 0))
        (do-instructions (inst backend-function)
          (when (typep inst 'label)
            ;; Loop until there are no more unused phis to be removed.
            (let ((did-something nil))
              (loop
                 (loop
                    for index from 0
                    for phi in (label-phis inst)
                    when (endp (gethash phi uses))
                    do
                     ;; Remove this one and start over.
                      (dolist (pred (gethash inst bb-preds))
                        (let ((term (basic-block-terminator backend-function pred)))
                          (cond ((zerop index)
                                 (setf (jump-values term) (rest (jump-values term))))
                                (t
                                 (let ((here (nthcdr (1- index) (jump-values term))))
                                   (setf (cdr here) (cddr here)))))))
                      (cond ((zerop index)
                             (setf (label-phis inst) (rest (label-phis inst))))
                            (t
                             (let ((here (nthcdr (1- index) (label-phis inst))))
                               (setf (cdr here) (cddr here)))))
                      (incf n-removed)
                      (setf did-something t)
                      (return))
                 (cond (did-something
                        (setf did-something nil))
                       (t
                        (return)))))))
        n-removed))))

(defun compute-phi-webs (backend-function)
  (let ((phi-values (make-hash-table))
        (results (make-hash-table))
        (defs (nth-value 1 (build-use/def-maps backend-function))))
    (do-instructions (inst backend-function)
      (when (typep inst 'jump-instruction)
        (loop
           for value in (jump-values inst)
           for phi in (label-phis (jump-target inst))
           do
             (pushnew value (gethash phi phi-values)))))
    (loop
       for phi being the hash-keys of phi-values
       do
         (let ((visited '())
               (worklist (list phi)))
           (setf (gethash phi results) '())
           (loop
              (when (endp worklist)
                (return))
              (let ((other-phi (pop worklist)))
                (when (not (member other-phi visited))
                  (push other-phi visited)
                  (dolist (value (gethash other-phi phi-values))
                    (cond ((typep (first (gethash value defs)) 'label)
                           ;; Another phi.
                           (push value worklist))
                          (t
                           (pushnew value (gethash phi results))))))))))
    results))
