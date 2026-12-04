;;; An interactive system Gas City demo: the "bright-lights" city with the
;;; agent CLIs of bright-lights-common.scm and a declared rig,
;;; /var/lib/gascity/my-project, ready for `gc sling my-project/claude ...'.
;;; Run it with scripts/gascity/system-container, which shares your agent
;;; logins with the "gascity" account and boots a container or a VM.
;;;
;;; GASCITY_DEMO_UID and GASCITY_DEMO_GID, set by that script, give the
;;; "gascity" account your ids so the shared files stay yours.  Without them
;;; the service creates its usual system account.
;;;
;;;   guix system build -L modules examples/gascity/bright-lights-system.scm
;;;
;;; Log in on the VM's serial console as `root' (no password).

(use-modules (gnu)
             (gnu bootloader)
             (gnu bootloader u-boot)
             (gnu packages linux)
             (gnu packages version-control)
             (gnu services)
             (gnu services base)
             (gnu services shepherd)
             (gnu system)
             (gnu system file-systems)
             (gnu system linux-initrd)
             (gnu system pam)
             (gnu tests)
             (guix gexp)
             (guix utils)
             (gnu packages bash)
             (gnu system shadow)
             (r0man guix services gascity))

;;; The %demo-* definitions.
(load (string-append (dirname (current-filename)) "/bright-lights-common.scm"))

(define %demo-uid
  (and=> (getenv "GASCITY_DEMO_UID") string->number))

(define %demo-gid
  (and=> (getenv "GASCITY_DEMO_GID") string->number))

(define %city
  (gascity-city-configuration
   (name "bright-lights")
   ;; Fetch nothing: the example is self-contained and offline.
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name "bright-lights")
               (provider %demo-default-provider)))
   (providers %demo-provider-records)
   ;; The controller initializes a declared rig itself, as the "gascity"
   ;; account; do not also run `gc rig add', least of all as root.
   (rigs
    (list
     (gascity-rig-configuration
      (name "my-project")
      (path "/var/lib/gascity/my-project")
      (prefix "mp"))))
   (daemon (gascity-daemon-configuration
            (patrol-interval "30s")
            (max-restarts 5)))
   (pack (gascity-pack-configuration
          (name "bright-lights")
          (schema 2)
          ;; The builtin packs `gc init' needs; gc ships these versions, so
          ;; nothing is fetched.
          (imports
           (list
            (cons "core"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                   (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
            (cons "bd"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//examples/bd")
                   (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))))
          ;; The tutorial's code reviewer, bound to the rig: sling to
          ;; `my-project/reviewer'.
          (agents (list %demo-reviewer-agent))))
   ;; Its prompt.
   (files %demo-files)
   ;; Read mail is purged a day after it was read; mail itself stays
   ;; with the default provider (beads).
   (mail (gascity-mail-configuration
          (retention-ttl "24h")))
   ;; The city API listens on the loopback interface only.
   (api (gascity-api-configuration
         (bind "127.0.0.1")))))

(define %declared-supervisor
  (gascity-supervisor-configuration
           ;; Dolt requires a commit author identity for managed bd storage;
           ;; without one `gc init' fails at genesis.
           (dolt (gascity-supervisor-dolt-configuration
                         (user-name "Gas City")
                         (user-email "gascity@example.com")))
           (port %demo-port)
           ;; With the invoking user's ids, the account is declared below.
           (create-account? (not %demo-uid))
           ;; The agent CLIs on the agents' PATH.
           (packages %demo-provider-packages)
           (cities (list %city))))

;;; The agents' tmux sockets live in GC_HOME rather than /tmp/tmux-<uid>.
;;; The account shares your uid and, in a container, the host's network
;;; namespace, so gc would mistake a host tmux server at the same path for
;;; its own and never start the agents.
(define %demo-tmux-directory
  (gascity-supervisor-gc-home %declared-supervisor))

;;; Normalized, so the paths derived below match the service's.
(define %supervisor
  (car
   (gascity-supervisor-configurations
    (list (gascity-supervisor-configuration
           (inherit %declared-supervisor)
           (environment-variables
            (list (string-append "TMUX_TMPDIR=" %demo-tmux-directory))))))))

(define %service-user (gascity-supervisor-user %supervisor))
(define %service-home (gascity-supervisor-state-directory %supervisor))

;;; Set in every login shell so `gc' reaches the supervisor and the agents.
(define %demo-login-environment
  `(("GC_HOME" . ,(gascity-supervisor-gc-home %supervisor))
    ("TMUX_TMPDIR" . ,%demo-tmux-directory)))

;;; The "gascity" account and group with the invoking user's ids.  tmux
;;; runs the account's login shell, so it needs a real one.
(define %demo-accounts
  (if %demo-uid
      (list (user-account
             (name %service-user)
             (uid %demo-uid)
             (group (gascity-supervisor-group %supervisor))
             ;; No colon here: the comment is a field of /etc/passwd.
             (comment "Gas City supervisor with the invoking user's ids")
             (home-directory %service-home)
             (shell (file-append bash "/bin/bash"))))
      '()))

(define %demo-groups
  (if %demo-uid
      (list (user-group
             (name (gascity-supervisor-group %supervisor))
             (id (or %demo-gid %demo-uid))))
      '()))

;;; Bind-mount the host's shared agent state into the service home, which
;;; is a tmpfs mounted after the shares.  The wrapper shares it at
;;; /mnt/gascity-demo-host (container) or, for single files in a VM, as hard
;;; links in ~/.gascity-demo-shared.
(define %demo-host-directory "/mnt/gascity-demo-host")

(define %demo-shared-files-service
  (shepherd-service
   (documentation
    "Bind-mount the host's shared agent state into the service home.")
   (provision '(gascity-demo-shared-files))
   (requirement '(file-systems))
   (one-shot? #t)
   (modules `((guix build syscalls) (ice-9 ftw) ,@%default-modules))
   (start
    (with-imported-modules '((guix build syscalls) (guix build utils))
      #~(lambda _
          (define (bind-entries shared)
            (when (file-exists? shared)
              (for-each
               (lambda (name)
                 (let* ((source (string-append shared "/" name))
                        (target (string-append #$%service-home "/" name))
                        (owner (stat source)))
                   (unless (file-exists? target)
                     (if (eq? 'directory (stat:type owner))
                         (mkdir target)
                         (call-with-output-file target (const #t)))
                     (chown target (stat:uid owner) (stat:gid owner)))
                   (mount source target "none" MS_BIND)))
               (scandir shared
                        (lambda (name)
                          (not (member name '("." ".."))))))))
          (bind-entries #$%demo-host-directory)
          (bind-entries #$(string-append %service-home
                                         "/.gascity-demo-shared"))
          #t)))
   (stop #~(const #f))
   (respawn? #f)))

(define %serial-tty
  (if (target-aarch64?) "ttyAMA0" "ttyS0"))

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

(define %base-os
  (simple-operating-system
   ;; The provision one-shot requires `networking'; `guix system vm' and
   ;; `guix system container' provide the QEMU user-mode network.
   (service static-networking-service-type
            (list %qemu-static-networking))
   (service gascity-service-type (list %supervisor))
   ;; Bind the shared files before the supervisor starts.
   (simple-service 'gascity-demo-shared-files
                   shepherd-root-service-type
                   (list %demo-shared-files-service))
   (simple-service 'gascity-demo-shared-files-order
                   user-processes-service-type
                   '(gascity-demo-shared-files))
   ;; /etc/environment covers `login' and `su'; /etc/profile.d covers
   ;; shells that bypass PAM, such as `guix container exec'.
   (simple-service 'gascity-demo-session-environment
                   session-environment-service-type
                   %demo-login-environment)
   (simple-service 'gascity-demo-profile
                   etc-service-type
                   (list `("profile.d/gascity-demo.sh"
                           ,(plain-file
                             "gascity-demo.sh"
                             (apply string-append
                                    (map (lambda (entry)
                                           (string-append "export " (car entry)
                                                          "=" (cdr entry) "\n"))
                                         %demo-login-environment))))))
   ;; A login prompt on the VM's serial console.
   (service agetty-service-type
            (agetty-configuration
             (tty %serial-tty)
             (term "vt100")
             (baud-rate "115200")))))

(operating-system
 (inherit %base-os)
 ;; An ephemeral state directory.  The VM's root image is too small for Dolt,
 ;; which needs 0.5 GiB free.  Mounted from the initrd so the activation
 ;; writes the generated files onto it.
 (file-systems
  (cons (file-system
          (mount-point (gascity-supervisor-state-directory %supervisor))
          (device "none")
          (type "tmpfs")
          (create-mount-point? #t)
          (needed-for-boot? #t)
          (options "size=4096M"))
        (operating-system-file-systems %base-os)))
 (users (append %demo-accounts (operating-system-users %base-os)))
 (groups (append %demo-groups (operating-system-groups %base-os)))
 ;; The agent CLIs, and git for gc's bead scripts, in interactive shells.
 (packages (append %demo-provider-packages (cons git %base-packages)))
 ;; Never installed (the VM boots the kernel directly), but GRUB, the
 ;; default, cannot be built on aarch64.
 (bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX"))))
 ;; The VM's virtio NIC needs its driver for `networking' to come up.
 (initrd-modules (cons* "virtio_net" (base-initrd-modules linux-libre)))
 (kernel-arguments %kernel-arguments))
