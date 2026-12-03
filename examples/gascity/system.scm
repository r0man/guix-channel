;;; A minimal system Gas City configuration: one machine-wide supervisor with
;;; a single city, "swarm", using the builtin "claude" provider.  It runs as
;;; the "gascity" account with its state in /var/lib/gascity, its logs in
;;; /var/log/gascity and GC_HOME at /var/lib/gascity/.gc.
;;;
;;; From the repository root, build it or run it as a container or a VM:
;;;
;;;   guix system build     -L modules examples/gascity/system.scm
;;;   guix system container -L modules examples/gascity/system.scm
;;;   guix system vm        -L modules examples/gascity/system.scm
;;;
;;; On aarch64, give the VM launcher QEMU's machine and CPU:
;;;
;;;   $(guix system vm -L modules examples/gascity/system.scm) -M virt -cpu max

(use-modules (gnu)
             (gnu packages linux)
             (gnu services)
             (gnu services base)
             (gnu system)
             (gnu system linux-initrd)
             (gnu tests)
             (guix utils)
             (r0man guix services gascity))

;;; QEMU's aarch64 `virt' machine has its serial console on ttyAMA0, not the
;;; ttyS0 that `guix system vm' passes.
(define %kernel-arguments
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    %default-kernel-arguments)))

(operating-system
 (inherit
  (simple-operating-system
   ;; The provision one-shot requires `networking'; `guix system vm' and
   ;; `guix system container' provide the QEMU user-mode network.
   (service static-networking-service-type
            (list %qemu-static-networking))
   (service gascity-service-type
            (gascity-service-config
             ;; Dolt requires a commit author identity for managed bd
             ;; storage; without one `gc init' fails at genesis.
             (dolt (gascity-supervisor-dolt-configuration
                           (user-name "Gas City")
                           (user-email "gascity@example.com")))
             (cities
              (list
               (gascity-city-configuration
                (name "swarm")
                ;; Fetch nothing: the example is self-contained and offline.
                (install-packs? #f)
                (workspace (gascity-workspace-configuration
                            (name "swarm")
                            (provider "claude")))
                (providers
                 (list (cons "claude"
                             (gascity-provider-configuration
                              (base "builtin:claude")))))
                (daemon (gascity-daemon-configuration
                         (patrol-interval "30s")
                         (max-restarts 5)))
                (pack (gascity-pack-configuration
                       (name "swarm")
                       (schema 2)
                       ;; The builtin packs `gc init' needs; gc ships
                       ;; these versions, so nothing is fetched.
                       (imports
                        (list
                         (cons "core"
                               (gascity-import-configuration
                                (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                                (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
                         (cons "bd"
                               (gascity-import-configuration
                                (source "https://github.com/gastownhall/gascity.git//examples/bd")
                                (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))))))
                ;; Read mail is purged a day after it was read; mail itself stays
                ;; with the default provider (beads).
                (mail (gascity-mail-configuration
                       (retention-ttl "24h")))
                ;; The city API listens on the loopback interface only.
                (api (gascity-api-configuration
                      (bind "127.0.0.1"))))))))))
 ;; The VM's virtio NIC needs its driver for `networking' to come up.
 (initrd-modules (cons* "virtio_net" (base-initrd-modules linux-libre)))
 (kernel-arguments %kernel-arguments))
