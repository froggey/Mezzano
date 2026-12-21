(in-package :mezzano.supervisor)

;; IO-APIC MMIO registers.
(defconstant +io-apic-reg-index+ 0)
(defconstant +io-apic-reg-data+  #x10)

;; IO-APIC register offsets.
(defconstant +io-apic-version+     #x01)
(defconstant +io-apic-redirection+ #x10)

;; Redirection entry low-word bit fields.
(defconstant +io-apic-entry-mask+         #x00010000)
(defconstant +io-apic-entry-trigger-mode+ #x00008000)
(defconstant +io-apic-entry-polarity+     #x00002000)

;; Device vectors start at 48, skipping the reserved IPI range #x80..#x8F
;; so the GSI <-> vector mapping stays bijective.
(defconstant +io-apic-base-vector+   48)
(defconstant +io-apic-ipi-gap-start+ #x80)
(defconstant +io-apic-ipi-gap-end+   #x90)
(defconstant +io-apic-last-vector+   #xFC)
(defconstant +io-apic-max-gsi+ (- +io-apic-last-vector+ +io-apic-base-vector+
                                  (- +io-apic-ipi-gap-end+ +io-apic-ipi-gap-start+)))

(declaim (inline gsi->vector vector->gsi))
(defun gsi->vector (gsi)
  (let ((v (+ +io-apic-base-vector+ gsi)))
    (if (>= v +io-apic-ipi-gap-start+)
        (+ v (- +io-apic-ipi-gap-end+ +io-apic-ipi-gap-start+))
        v)))

(defun vector->gsi (vector)
  (cond ((>= vector +io-apic-ipi-gap-end+)
         (- vector +io-apic-base-vector+
            (- +io-apic-ipi-gap-end+ +io-apic-ipi-gap-start+)))
        ((< vector +io-apic-ipi-gap-start+)
         (- vector +io-apic-base-vector+))
        (t
         -1)))

(sys.int::defglobal *io-apics* nil)
(sys.int::defglobal *io-apic-irqs* nil)
(sys.int::defglobal *isa-irq-to-gsi* nil)

(defstruct (io-apic
             (:area :wired))
  (id 0 :type (unsigned-byte 8))
  (gsi-base 0 :type (unsigned-byte 32))
  (mmio-base 0)
  (max-redirection 0 :type (unsigned-byte 8))
  ;; Acquired with interrupts disabled, inside any per-IRQ lock.
  (lock (place-spinlock-initializer)))

(defun io-apic-reg (apic offset)
  (setf (physical-memref-unsigned-byte-32
         (+ (io-apic-mmio-base apic) +io-apic-reg-index+))
        offset)
  (physical-memref-unsigned-byte-32
   (+ (io-apic-mmio-base apic) +io-apic-reg-data+)))

(defun (setf io-apic-reg) (value apic offset)
  (setf (physical-memref-unsigned-byte-32
         (+ (io-apic-mmio-base apic) +io-apic-reg-index+))
        offset)
  (setf (physical-memref-unsigned-byte-32
         (+ (io-apic-mmio-base apic) +io-apic-reg-data+))
        value))

(defun io-apic-find-entry (gsi)
  (dolist (apic *io-apics*)
    (let ((entry (- gsi (io-apic-gsi-base apic))))
      (when (<= 0 entry (io-apic-max-redirection apic))
        (return (values apic entry))))))

(defun io-apic-set-mask (gsi masked)
  (multiple-value-bind (apic entry) (io-apic-find-entry gsi)
    (when apic
      (safe-without-interrupts (apic entry masked)
        (with-place-spinlock ((io-apic-lock apic))
          (let* ((reg (+ +io-apic-redirection+ (* entry 2)))
                 (low (io-apic-reg apic reg)))
            (setf (io-apic-reg apic reg)
                  (if masked
                      (logior low +io-apic-entry-mask+)
                      (logand low (lognot +io-apic-entry-mask+)))))))
      t)))

(defun io-apic-mask-irq (gsi)
  (io-apic-set-mask gsi t))

(defun io-apic-unmask-irq (gsi)
  (io-apic-set-mask gsi nil))

(defun initialize-early-io-apics ()
  (setf *io-apic-active-p* nil
        *io-apics* '()
        *io-apic-irqs* nil
        *isa-irq-to-gsi* nil))

(defun io-apic-entry-flags (madt-flags gsi)
  (logior (case (ldb (byte 2 0) madt-flags)
            (1 0)
            (3 +io-apic-entry-polarity+)
            (t (if (>= gsi 16) +io-apic-entry-polarity+ 0)))
          (case (ldb (byte 2 2) madt-flags)
            (1 0)
            (3 +io-apic-entry-trigger-mode+)
            (t (if (>= gsi 16) +io-apic-entry-trigger-mode+ 0)))))

(defun process-isa-overrides (controllers gsi-flags)
  (let ((mapping (sys.int::make-simple-vector 16 :wired)))
    (dotimes (i 16)
      (setf (svref mapping i) i))
    (dotimes (i (sys.int::simple-vector-length controllers))
      (let ((entry (svref controllers i)))
        (when (and (acpi-madt-interrupt-source-override-p entry)
                   (eql (acpi-madt-interrupt-source-override-bus entry) 0)
                   (< (acpi-madt-interrupt-source-override-source entry) 16))
          (let ((source (acpi-madt-interrupt-source-override-source entry))
                (gsi (acpi-madt-interrupt-source-override-global-system-interrupt entry))
                (flags (acpi-madt-interrupt-source-override-flags entry)))
            (setf (svref mapping source) gsi)
            (when (<= 0 gsi +io-apic-max-gsi+)
              (setf (svref gsi-flags gsi) flags))
            (debug-print-line "MADT override: ISA IRQ " source " -> GSI " gsi)))))
    (setf *isa-irq-to-gsi* mapping)))

(defun init-one-io-apic (entry bsp-apic-id gsi-flags)
  (let* ((phys-addr (acpi-madt-ioapic-address entry))
         (id (acpi-madt-ioapic-id entry))
         (gsi-base (acpi-madt-ioapic-global-system-interrupt-base entry)))
    (map-physical-memory-early (align-down phys-addr +4k-page-size+)
                               +4k-page-size+ "IO-APIC")
    (let* ((apic (make-io-apic :id id :gsi-base gsi-base :mmio-base phys-addr))
           (max-redir (ldb (byte 8 16) (io-apic-reg apic +io-apic-version+)))
           (n-entries (1+ max-redir))
           (dest-high (ash bsp-apic-id 24)))
      (when (> (+ gsi-base max-redir) +io-apic-max-gsi+)
        (debug-print-line "IO-APIC GSI range exceeds supported maximum " +io-apic-max-gsi+)
        (return-from init-one-io-apic nil))
      (dotimes (e n-entries)
        (when (io-apic-find-entry (+ gsi-base e))
          (debug-print-line "Overlapping IO-APIC GSI range at " (+ gsi-base e))
          (return-from init-one-io-apic nil)))
      (setf (io-apic-max-redirection apic) max-redir)
      (push-wired apic *io-apics*)
      (dotimes (e n-entries)
        (let* ((gsi (+ gsi-base e))
               (reg (+ +io-apic-redirection+ (* e 2)))
               (low (logior (gsi->vector gsi)
                            +io-apic-entry-mask+
                            (io-apic-entry-flags (svref gsi-flags gsi) gsi))))
          ;; Write masked low word before destination half.
          (setf (io-apic-reg apic reg) low
                (io-apic-reg apic (1+ reg)) dest-high
                (svref *io-apic-irqs* gsi) (make-irq :platform-number gsi))))
      (debug-print-line "IO-APIC " id " at " phys-addr
                        " GSI base " gsi-base " max redirect " max-redir)
      t)))

(defun initialize-io-apics ()
  (initialize-early-io-apics)
  (let ((madt (acpi-get-table 'acpi-madt-table-p)))
    (unless madt
      (debug-print-line "No MADT table, IO-APIC not available.")
      (return-from initialize-io-apics))
    (let ((bsp-id (x86-64-cpu-apic-id *bsp-cpu*)))
      (when (> bsp-id #xff)
        (debug-print-line "IO-APIC cannot target BSP APIC ID " bsp-id "; using i8259.")
        (return-from initialize-io-apics))
      (let* ((controllers (acpi-madt-table-controllers madt))
             (gsi-flags (sys.int::make-simple-vector (1+ +io-apic-max-gsi+) :wired)))
        (dotimes (gsi (sys.int::simple-vector-length gsi-flags))
          (setf (svref gsi-flags gsi) 0))
        (process-isa-overrides controllers gsi-flags)
        (setf *io-apic-irqs* (sys.int::make-simple-vector (1+ +io-apic-max-gsi+) :wired))
        (dotimes (gsi (sys.int::simple-vector-length *io-apic-irqs*))
          (setf (svref *io-apic-irqs* gsi) nil))
        (dotimes (i (sys.int::simple-vector-length controllers))
          (let ((entry (svref controllers i)))
            (when (and (acpi-madt-ioapic-p entry)
                       (not (init-one-io-apic entry bsp-id gsi-flags)))
              (initialize-early-io-apics)
              (debug-print-line "IO-APIC routing unavailable; using i8259.")
              (return-from initialize-io-apics))))
        (unless (and *io-apics*
                     (loop for source below 16
                           for gsi = (svref *isa-irq-to-gsi* source)
                           always (and (<= 0 gsi +io-apic-max-gsi+)
                                       (svref *io-apic-irqs* gsi))))
          (initialize-early-io-apics)
          (debug-print-line "IO-APIC routing unavailable; using i8259.")
          (return-from initialize-io-apics))
        (dotimes (gsi (sys.int::simple-vector-length *io-apic-irqs*))
          (when (svref *io-apic-irqs* gsi)
            (hook-user-interrupt (gsi->vector gsi) 'io-apic-interrupt-handler)))
        (when (boundp '*i8259-shadow-mask*)
          (setf (sys.int::io-port/8 #x21) #xFF
                (sys.int::io-port/8 #xA1) #xFF
                *i8259-shadow-mask* #xFFFF))
        (setf (lapic-reg +lapic-reg-lvt-lint0+)
              (logior (lapic-reg +lapic-reg-lvt-lint0+) +lapic-lvt-mask+)
              (lapic-reg +lapic-reg-lvt-lint1+)
              (logior (lapic-reg +lapic-reg-lvt-lint1+) +lapic-lvt-mask+)
              *io-apic-active-p* t)))))

(defun io-apic-interrupt-handler (interrupt-frame info)
  (let* ((gsi (vector->gsi info))
         (irq (when (<= 0 gsi +io-apic-max-gsi+)
                (svref *io-apic-irqs* gsi))))
    (when irq
      (irq-deliver interrupt-frame irq))
    (lapic-eoi)
    (maybe-preempt-via-interrupt interrupt-frame)))
