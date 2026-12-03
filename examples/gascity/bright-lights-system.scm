;;; An interactive, ephemeral system Gas City demo: a fresh "bright-lights" city.
;;;
;;; It runs one machine-wide Gas City supervisor with a single city named
;;; "bright-lights" that uses the builtin "claude" provider (or "pi", or both:
;;; GASCITY_DEMO_PROVIDER, see bright-lights-common.scm), the same minimal
;;; shape as examples/gascity/system.scm.  The city also declares the
;;; tutorial's project rig /var/lib/gascity/my-project (the service user's
;;; `~').  Because the rig is declared in the city config, the service
;;; initializes its beads store itself, as the gascity user, when the city
;;; starts -- `gc sling my-project/claude ...' works without running
;;; `gc rig add'.  (Do not run `gc rig add' as root: it would create
;;; root-owned beads files that the gascity supervisor cannot read.)  On top
;;; of that it puts the agent CLI on both the supervisor's agent PATH (so
;;; `gc sling' can spawn an agent) and the system PATH (so `claude' or `pi'
;;; can be run by hand).
;;;
;;; The agents use the operator's own logins: the wrapper
;;; (`scripts/gascity-system-container') shares the host's `~/.claude',
;;; `~/.claude.json' and `~/.pi' read-write into the service user's home,
;;; exactly as the Home demo does.  For that to work the "gascity" account of
;;; the demo gets the uid and gid of the user who starts it
;;; (GASCITY_DEMO_UID, GASCITY_DEMO_GID, set by the wrapper): a system
;;; container maps uids one to one, and a VM's 9p share reports the host's
;;; uids, so the service user then reads and writes those files as their
;;; owner and nothing on the host changes hands.  Without the two variables
;;; the service creates its usual system account and nothing is shared.
;;;
;;; Everything else uses the service defaults: the supervisor runs as the
;;; "gascity" account, its state directory is /var/lib/gascity (the account
;;; home), its log directory /var/log/gascity, and its GC_HOME
;;; /var/lib/gascity/.gc.
;;;
;;; The operating system inherits `simple-operating-system' (from (gnu tests),
;;; the small OS used throughout Guix's own tests) so the file is directly
;;; runnable.  Build a container or a VM:
;;;
;;;   guix system build     -L modules examples/gascity/bright-lights-system.scm
;;;   guix system container -L modules examples/gascity/bright-lights-system.scm
;;;   guix system vm        -L modules examples/gascity/bright-lights-system.scm
;;;
;;; scripts/gascity-system-container wraps the invocation, shares the host's
;;; agent state and boots the result.  On aarch64 the
;;; generated launcher must also be given QEMU's machine and CPU (the script
;;; does this; see below).
;;;
;;; The VM console is architecture-dependent.  On x86_64 Guix defaults to
;;; `console=ttyS0' and QEMU's default machine wires it to the serial port; on
;;; aarch64 `guix system vm' still passes `console=ttyS0', but QEMU's `virt'
;;; machine wires its PL011 serial device to `ttyAMA0', so the console stays
;;; empty.  The OS therefore selects `ttyAMA0' on aarch64 (see
;;; `%kernel-arguments') and runs a serial `agetty' on that tty, so the VM
;;; presents a `login:' prompt on the console:
;;;
;;;   $(guix system vm -L modules examples/gascity/bright-lights-system.scm) \
;;;       -M virt -cpu max
;;;
;;; Log in as `root' with no password (a fresh Guix System leaves the root
;;; account passwordless).  The system container smoke test and the opt-in
;;; make target are added separately (see docs/gascity-service.org).

(use-modules (gnu)
             (gnu bootloader)
             (gnu bootloader u-boot)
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

;;; The providers of the city (GASCITY_DEMO_PROVIDER), shared with the Home
;;; demo: %demo-provider-packages, %demo-default-provider,
;;; %demo-provider-records and %demo-port.
(load (string-append (dirname (current-filename)) "/bright-lights-common.scm"))

;;; The uid and gid of the user who starts the demo, or #f: see the header.
(define %demo-uid
  (and=> (getenv "GASCITY_DEMO_UID") string->number))

(define %demo-gid
  (and=> (getenv "GASCITY_DEMO_GID") string->number))

;;; The single fresh city, mirroring examples/gascity/system.scm.
(define %city
  (gascity-city-configuration
   (name "bright-lights")
   ;; Fetch nothing: the example is self-contained and offline.
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name "bright-lights")
               (provider %demo-default-provider)))
   (providers %demo-provider-records)
   ;; The tutorial's project rig, declared so it has a name, prefix and path.
   ;; The service runs as the "gascity" account, so its `~' is the state
   ;; directory: /var/lib/gascity/my-project.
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
          ;; The builtin `core' and `bd' packs provide the bead script
          ;; `gc init' runs at genesis.  gc resolves this pin from the copy
          ;; it ships, so `install-packs? #f' fetches nothing; it is a pin
          ;; both the stable gascity and gascity-next accept.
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
         (bind "127.0.0.1")))))

;;; The supervisor as declared.  The agent CLIs on its `packages' put them on
;;; its agent PATH, so a spawned session resolves `claude' or `pi' by name.
(define %declared-supervisor
  (gascity-supervisor-configuration
           ;; Dolt requires a commit author identity for managed bd storage;
           ;; without one `gc init' fails at genesis.
           (dolt (gascity-supervisor-dolt-configuration
                         (user-name "Gas City")
                         (user-email "gascity@example.com")))
           ;; The container shares the host network namespace, where a host
           ;; supervisor usually owns 8372, so bind the demo elsewhere;
           ;; override with GASCITY_DEMO_PORT at build time.
           (port %demo-port)
           ;; With the invoking user's ids the account is declared below,
           ;; with exactly those ids; the service must not declare it too.
           (create-account? (not %demo-uid))
           (packages %demo-provider-packages)
           (cities (list %city))))

;;; Where the demo's tmux keeps its sockets: GC_HOME, private to the service
;;; account, instead of tmux's default /tmp/tmux-<uid>.
;;;
;;; The account has the invoking user's uid, and `guix system container
;;; --network' shares the host's network namespace, so the container sees the
;;; host's Unix sockets in /proc/net/unix.  gc consults that table to decide
;;; whether its tmux server is dead, so a host city of the same name (whose
;;; server listens at the same /tmp/tmux-<uid>/<city> path on the host) made
;;; the container's gc believe its own, absent server was alive: it then
;;; deferred every agent start forever.  A socket directory only the demo
;;; uses cannot collide.  Interactive shells get the same value (see
;;; %demo-login-environment), so `gc session peek' and friends reach the
;;; agents' server.
(define %demo-tmux-directory
  (gascity-supervisor-gc-home %declared-supervisor))

;;; Normalize the supervisor once so the derived paths (state directory,
;;; gc-home, log file) referenced below match exactly what the service uses.
(define %supervisor
  (car
   (gascity-supervisor-configurations
    (list (gascity-supervisor-configuration
           (inherit %declared-supervisor)
           (environment-variables
            (list (string-append "TMUX_TMPDIR=" %demo-tmux-directory))))))))

(define %service-user (gascity-supervisor-user %supervisor))
(define %service-home (gascity-supervisor-state-directory %supervisor))

;;; What every interactive shell of the demo gets, so `gc' works there as it
;;; does for the supervisor without exporting anything by hand: GC_HOME, and
;;; the tmux socket directory of the agents (see %demo-tmux-directory).
(define %demo-login-environment
  `(("GC_HOME" . ,(gascity-supervisor-gc-home %supervisor))
    ("TMUX_TMPDIR" . ,%demo-tmux-directory)))

;;; The "gascity" account with the ids of the user who starts the demo, so
;;; that the shared host files are its own.  The group is a system group of
;;; its own with that gid.  A real shell, as the service gives its account:
;;; tmux falls back to the login shell.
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

;;; The host's agent state reaches the service user's home through this
;;; one-shot, which runs after the file systems are mounted:
;;;
;;;   - In a container the wrapper shares `~/.claude', `~/.claude.json' and
;;;     `~/.pi' at `/mnt/gascity-demo-host', not at the home itself: the
;;;     container's shares are mounted before the system boots, and the tmpfs
;;;     this file mounts at the state directory would cover them (the agents
;;;     then find no login and ask to authenticate).
;;;   - A VM shares directories only, so the wrapper cannot mount the host's
;;;     single file `~/.claude.json' there.  It shares a directory holding a
;;;     hard link to it at `~/.gascity-demo-shared' instead.
;;;
;;; Every entry found in either directory is bind-mounted onto the entry of
;;; the same name in the home.  Claude Code, which normally replaces
;;; `~/.claude.json' by a rename, then writes a bind-mounted file in place,
;;; into the host's own file.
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

;;; On aarch64 the serial console is the PL011 UART (`ttyAMA0'); on x86_64 it
;;; is the 16550 UART (`ttyS0').  Both match `%kernel-arguments' below.
(define %serial-tty
  (if (target-aarch64?) "ttyAMA0" "ttyS0"))

;;; On aarch64 `guix system vm' boots with no default machine and the plain
;;; `console=ttyS0' kernel argument, but QEMU's `virt' machine wires its PL011
;;; serial device to `ttyAMA0'; without this the VM boots but the console
;;; stays empty.  Select the virt machine CPU in the launcher (see the header)
;;; and point the kernel at the PL011 UART here.  On x86_64 Guix's defaults
;;; (ttyS0) already work.
(define %kernel-arguments
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    %default-kernel-arguments)))

;;; The base OS: the services and the serial console login, wrapped in a
;;; value so the `file-systems' field below can extend the inherited list.
(define %base-os
  (simple-operating-system
   ;; The provision one-shot requires `networking'; `guix system vm' and
   ;; `guix system container' provide the QEMU user-mode network.
   (service static-networking-service-type
            (list %qemu-static-networking))
   (service gascity-service-type (list %supervisor))
   ;; The shared files are in place before the supervisor (which requires
   ;; `user-processes') starts.
   (simple-service 'gascity-demo-shared-files
                   shepherd-root-service-type
                   (list %demo-shared-files-service))
   (simple-service 'gascity-demo-shared-files-order
                   user-processes-service-type
                   '(gascity-demo-shared-files))
   ;; The login environment twice over: PAM's pam_env applies
   ;; /etc/environment to `login' and `su' (also without `-l'), and
   ;; /etc/profile.d covers the login shells that bypass PAM, such as
   ;; `guix container exec ... bash --login'.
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
   ;; A serial console login.  Root has no password on a fresh Guix System,
   ;; so `login:' accepts `root' directly.
   (service agetty-service-type
            (agetty-configuration
             (tty %serial-tty)
             (term "vt100")
             (baud-rate "115200")))))

(operating-system
 (inherit %base-os)
 ;; `guix system vm' shares the host store but boots a tiny root image (under
 ;; 0.5 GiB free here), and Dolt's managed server refuses to start below its
 ;; 0.5 GiB free-space floor (`GC_DOLT_MIN_FREE_BYTES'), which would fail
 ;; genesis for a reason unrelated to the service.  Mount a roomy tmpfs at
 ;; the service state directory from the initrd (`needed-for-boot?') so it
 ;; exists before activation materializes the generated TOML; the demo state
 ;; is volatile anyway.  (A later mount would shadow the generated files.)
 ;; The same tmpfs caps `guix system container' too, where the state dir would
 ;; otherwise live on the (large) container root.  1 GiB proved too small:
 ;; the bead store and session history filled it, which starved Dolt
 ;; (connection refused) and stalled every agent.  4 GiB is ample and tmpfs
 ;; only charges pages that are actually written.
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
 ;; The agent CLIs on the system PATH so `claude' or `pi' can be run by hand
 ;; from the console; the supervisor's own `packages' field adds them to its
 ;; agent PATH.  `git' is here because `gc rig add' and the bundled bead shim
 ;; (`gc-beads-bd.sh') look it up by name from the interactive shell.
 (packages (append %demo-provider-packages (cons git %base-packages)))
 ;; The VM fallback boots the kernel directly with `-kernel', so the
 ;; bootloader is never installed.  u-boot-bootloader carries no package,
 ;; unlike the default grub-bootloader, which cannot even be built on
 ;; aarch64 hosts (grub-pc); this keeps the VM build offline and portable.
 (bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX"))))
 ;; Load the virtio NIC driver before shepherd starts; on aarch64 -M virt the
 ;; NIC is virtio-net-pci.  Without this the `%qemu-static-networking' device
 ;; has no driver and the `networking' provision never comes up.
 (initrd-modules (cons* "virtio_net" %base-initrd-modules))
 (kernel-arguments %kernel-arguments))
