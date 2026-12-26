;;; Helpers shared by the Gas City VM system tests: the bootloader, the
;;; aarch64 QEMU arguments and kernel arguments of the marionette VM, and
;;; the minimal offline city the tests run.

(define-module (tests r0man guix services gascity system-support)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader u-boot)
  #:use-module (gnu system)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (r0man guix services gascity)
  #:export (%bootloader
            %marionette-qemu-args
            %kernel-arguments
            %supported-systems
            %service-timeout
            %environment-variables
            skip-derivation
            minimal-city))

;; Never installed (the VM boots with -kernel); unlike GRUB it builds on
;; aarch64.
(define %bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX"))))

;; On aarch64 the serial console is the PL011 UART of the virt machine.
;; GitHub's aarch64 runners have no KVM: give the emulated VM several CPUs, or
;; polling `herd status' starves the services the tests wait for.
;; net.ifnames=0 names the NIC eth0, which %qemu-static-networking expects.
(define %marionette-qemu-args
  (if (target-aarch64?) '("-M" "virt" "-cpu" "max" "-smp" "4") '()))

(define %kernel-arguments
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    '("net.ifnames=0")
    %default-kernel-arguments)))

(define %supported-systems '("x86_64-linux" "aarch64-linux"))

;; Seconds to wait for a service in the VM.  Generous, since booting takes
;; over ten times longer without KVM; waiting ends as soon as it is up.
(define %service-timeout 600)

;; Without KVM, `gc init' exceeds the two minutes gc gives the bead store.
(define %environment-variables
  '("GC_PROVIDER_OP_TIMEOUT=10m"))

(define (skip-derivation name)
  "Return a derivation named NAME that records that the VM test requires an
x86_64 or aarch64 host and succeeds."
  (gexp->derivation
   name
   #~(begin
       (display "SKIP: the VM test requires an x86_64 or aarch64 host.\n")
       (exit 0))))

(define %builtin-pack-pin
  ;; The builtin packs gc ships, so genesis needs no network.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(define (builtin-pack-imports)
  "Return the core and bd pack imports at %builtin-pack-pin, which gc
pre-seeds, so nothing is fetched."
  (list
   (cons "core"
         (gascity-import-configuration
          (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
          (version %builtin-pack-pin)))
   (cons "bd"
         (gascity-import-configuration
          (source "https://github.com/gastownhall/gascity.git//examples/bd")
          (version %builtin-pack-pin)))))

(define (claude-provider)
  "Return the `claude' provider catalog entry, gc's builtin provider."
  (cons "claude"
        (gascity-provider-configuration
         (base "builtin:claude"))))

(define (minimal-city name)
  "Return a minimal offline city configuration named NAME: the builtin
`claude' provider, no pack fetching, and the builtin core and bd packs."
  (gascity-city-configuration
   (name name)
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name name)
               (provider "claude")))
   (providers (list (claude-provider)))
   (pack (gascity-pack-configuration
          (name name)
          (schema 2)
          (imports (builtin-pack-imports))))))
