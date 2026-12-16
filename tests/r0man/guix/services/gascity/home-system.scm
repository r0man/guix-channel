;;; Marionette system test for gascity-service-type and the Home service
;;; (home-gascity-service-type) on one machine: a machine-wide supervisor
;;; running as the gascity account and alice's user-level supervisor running
;;; as alice, each with its own port, GC_HOME, city directory and registry.
;;; Read the output of a failing run with:
;;;
;;;   guix build --log-file $(guix build -e '(@ (tests r0man guix services gascity home-system) %test-gascity-home-system)')

(define-module (tests r0man guix services gascity home-system)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader u-boot)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages linux)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services guix)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system linux-initrd)
  #:use-module (gnu system shadow)
  #:use-module (gnu system vm)
  #:use-module (gnu tests)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (r0man guix home services gascity)
  #:use-module (r0man guix services gascity)
  #:use-module (srfi srfi-64)
  #:export (%test-gascity-home-system))

;; Never installed (the VM boots with -kernel); unlike GRUB it builds on
;; aarch64.
(define %bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX"))))

;; On aarch64 the serial console is the PL011 UART of the virt machine.
;; `net.ifnames=0' names the NIC eth0, which %qemu-static-networking expects.
(define %marionette-qemu-args
  (if (target-aarch64?) '("-M" "virt" "-cpu" "max") '()))

(define %kernel-arguments
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    '("net.ifnames=0")
    %default-kernel-arguments)))

(define %pin
  ;; The builtin packs gc ships, so genesis needs no network.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(define (city name)
  (gascity-city-configuration
   (name name)
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name name)
               (provider "claude")))
   (providers
    (list (cons "claude"
                (gascity-provider-configuration
                 (base "builtin:claude")))))
   (pack (gascity-pack-configuration
          (name name)
          (schema 2)
          (imports
           (list
            (cons "core"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                   (version %pin)))
            (cons "bd"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//examples/bd")
                   (version %pin)))))))))

(define %system-supervisor
  (gascity-supervisor-configuration
   (port 8372)
   (dolt (gascity-supervisor-dolt-configuration
          (user-name "Gas City")
          (user-email "gascity@example.com")))
   (cities (list (city "system-city")))))

(define %home-supervisor
  (gascity-supervisor-configuration
   ;; Distinct from the system service's default port; both run on the same
   ;; host and share its network namespace.
   (port 8373)
   (dolt (gascity-supervisor-dolt-configuration
          (user-name "Gas City")
          (user-email "gascity@example.com")))
   (cities (list (city "home-city")))))

(define %home
  (home-environment
   (services
    (append
     (list (service home-gascity-service-type (list %home-supervisor)))
     %base-home-services))))

(define %base-os
  (simple-operating-system
   (service static-networking-service-type
            (list %qemu-static-networking))
   (service gascity-service-type (list %system-supervisor))
   (service guix-home-service-type `(("alice" ,%home)))))

(define %gascity-os
  (operating-system
    (inherit %base-os)
    ;; The account whose Home environment runs the second supervisor.
    (users (cons* (user-account
                   (name "alice")
                   (group "users")
                   (home-directory "/home/alice"))
                  %base-user-accounts))
    ;; The VM root image is too small for Dolt's 0.5 GiB free-space floor.
    ;; Give both supervisors' state a tmpfs to live on.
    (file-systems
     (cons* (file-system
              (mount-point "/home")
              (device "none")
              (type "tmpfs")
              (create-mount-point? #t)
              (needed-for-boot? #t)
              (options "size=2048M"))
            (file-system
              (mount-point "/var/lib/gascity")
              (device "none")
              (type "tmpfs")
              (create-mount-point? #t)
              (needed-for-boot? #t)
              (options "size=2048M"))
            (operating-system-file-systems %base-os)))
    (initrd-modules (cons* "virtio_net" (base-initrd-modules linux-libre)))
    (bootloader %bootloader)
    (kernel-arguments %kernel-arguments)))

(define %gc
  (file-append (gascity-supervisor-configuration-package %system-supervisor)
               "/bin/gc"))

(define %start-home-shepherd
  (program-file
   "start-home-shepherd"
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils)
                      (ice-9 match))
         (define user "alice")
         (define account (getpwnam user))
         (define uid (passwd:uid account))
         (define gid (passwd:gid account))
         (define home (passwd:dir account))
         (define runtime-directory (format #f "/run/user/~a" uid))

         ;; Do what elogind and a login shell would.
         (mkdir-p runtime-directory)
         (chown runtime-directory uid gid)
         (chmod runtime-directory #o700)

         (define output (open-file "/tmp/alice-login.log" "a"))
         (match (primitive-fork)
           (0
            (catch #t
              (lambda ()
                (setsid)
                (setgroups #())
                (setgid gid)
                (setuid uid)
                (chdir home)
                (dup2 (fileno output) 1)
                (dup2 (fileno output) 2)
                (environ
                 (list (string-append "HOME=" home)
                       (string-append "USER=" user)
                       (string-append "LOGNAME=" user)
                       (string-append "XDG_RUNTIME_DIR=" runtime-directory)
                       "PATH=/run/current-system/profile/bin"))
                (execl #$(file-append bash "/bin/bash") "bash" "-c"
                       ". \"$HOME/.guix-home/setup-environment\" && exec \"$HOME/.guix-home/on-first-login\""))
              (lambda args
                (format output "on-first-login child failed: ~s~%" args)
                (force-output output)
                (primitive-exit 1))))
           (pid
            (close-port output)
            (exit 0)))))))

(define (run-gascity-home-system-test)
  "Run tests in %gascity-os, which runs both a machine-wide supervisor and
alice's Home supervisor."
  (define os
    (marionette-operating-system %gascity-os))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 2048)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (gnu build marionette)
                       (ice-9 format)
                       (ice-9 popen)
                       (ice-9 textual-ports)
                       (srfi srfi-1)
                       (srfi srfi-13)
                       (srfi srfi-64))

          (define marionette
            (make-marionette (cons* #$vm '#$%marionette-qemu-args)))

          (define gc #$(file-append %gc ""))
          (define login-program #$(file-append %start-home-shepherd ""))
          (define builder-home #$(or (getenv "HOME") ""))
          (define system-state "/var/lib/gascity")
          (define system-gc-home "/var/lib/gascity/.gc")
          (define system-city-directory "/var/lib/gascity/system-city")
          (define home-state "/home/alice/.local/state/gascity")
          (define home-gc-home "/home/alice/.gc")
          (define home-city-directory
            "/home/alice/.local/state/gascity/home-city")
          (define alice-home "/home/alice")

          (define (eventually predicate seconds)
            (let loop ((remaining seconds))
              (cond ((predicate) #t)
                    ((<= remaining 0) #f)
                    (else (sleep 1) (loop (- remaining 1))))))

          (define (guest-file-exists? file)
            (marionette-eval `(file-exists? ,file) marionette))

          (define (guest-slurp file)
            (marionette-eval
             `(begin
                (use-modules (ice-9 textual-ports))
                (false-if-exception
                 (call-with-input-file ,file get-string-all)))
             marionette))

          (define (herd-running? name)
            (marionette-eval
             `(begin
                (use-modules (ice-9 popen) (ice-9 textual-ports))
                (let* ((port (open-input-pipe
                              (string-append "herd status " ,name)))
                       (text (get-string-all port)))
                  (close-pipe port)
                  (and (string? text)
                       (or (string-contains text "running")
                           (string-contains text "started")))))
             marionette))

          (define (file-owned-by? file user)
            (marionette-eval
             `(and (file-exists? ,file)
                   (= (passwd:uid (getpwnam ,user))
                      (stat:uid (stat ,file))))
             marionette))

          (define (city-valid? home gc-home city-directory)
            (marionette-eval
             `(begin
                (setenv "HOME" ,home)
                (setenv "GC_HOME" ,gc-home)
                (unsetenv "XDG_RUNTIME_DIR")
                (chdir ,city-directory)
                (let ((status (false-if-exception
                               (system* ,gc "config" "show" "--validate"))))
                  (and (integer? status) (zero? status))))
             marionette))

          (define (supervisor-pids user)
            (marionette-eval
             `(begin
                (use-modules (ice-9 ftw) (ice-9 textual-ports)
                             (srfi srfi-1) (srfi srfi-13))
                (let ((uid (passwd:uid (getpwnam ,user))))
                  (filter-map
                   (lambda (entry)
                     (and (string-every char-numeric? entry)
                          (let ((cmdline
                                 (false-if-exception
                                  (call-with-input-file
                                      (string-append "/proc/" entry "/cmdline")
                                    get-string-all))))
                            (and cmdline
                                 (string-contains cmdline "supervisor\x00run")
                                 (not (string-contains cmdline "bash"))
                                 (= uid (stat:uid
                                         (stat (string-append "/proc/" entry))))
                                 (string->number entry)))))
                   (or (false-if-exception (scandir "/proc")) '()))))
             marionette))

          (define (process-environment pid)
            (marionette-eval
             `(begin
                (use-modules (ice-9 textual-ports)
                             (srfi srfi-1) (srfi srfi-13))
                (let ((text (false-if-exception
                             (call-with-input-file
                                 (string-append "/proc/"
                                                ,(number->string pid)
                                                "/environ")
                               get-string-all))))
                  (if text
                      (filter-map
                       (lambda (entry)
                         (let ((equals (string-index entry #\=)))
                           (and equals
                                (cons (substring entry 0 equals)
                                      (substring entry (+ equals 1))))))
                       (string-split text #\nul))
                      '())))
             marionette))

          (test-runner-current (system-test-runner #$output))

          (test-begin "gascity-home-system")

          (test-assert "both accounts exist"
            (and (zero? (marionette-eval '(system* "id" "gascity")
                                         marionette))
                 (zero? (marionette-eval '(system* "id" "alice")
                                         marionette))))

          (test-assert "the machine-wide supervisor is running"
            (eventually
             (lambda () (herd-running? "gascity-supervisor"))
             120))

          (test-assert "the machine-wide city is materialized, owned and valid"
            (and (eventually
                  (lambda ()
                    (and (guest-file-exists?
                          "/var/lib/gascity/system-city/city.toml")
                         (guest-file-exists?
                          "/var/lib/gascity/system-city/pack.toml")))
                  120)
                 (every (lambda (file) (file-owned-by? file "gascity"))
                        (list "/var/lib/gascity" "/var/lib/gascity/.gc"
                              "/var/lib/gascity/system-city"
                              "/var/lib/gascity/system-city/city.toml"
                              "/var/lib/gascity/.gc/cities.toml"))
                 (city-valid? system-state system-gc-home
                              system-city-directory)))

          (test-assert "the Home activation materialized alice's city"
            (eventually
             (lambda ()
               (and (guest-file-exists?
                     "/home/alice/.guix-home/on-first-login")
                    (guest-file-exists?
                     "/home/alice/.local/state/gascity/home-city/city.toml")))
             180))

          (test-assert "alice's user Shepherd starts her supervisor"
            (and (zero? (marionette-eval `(system* ,login-program)
                                         marionette))
                 (eventually
                  (lambda ()
                    (and (guest-file-exists?
                          "/home/alice/.gc/supervisor.sock")
                         (guest-file-exists?
                          "/home/alice/.gc/cities.toml")
                         (pair? (supervisor-pids "alice"))))
                  180)))

          (test-assert "the Home city is materialized, owned and valid"
            (and (guest-file-exists?
                  "/home/alice/.local/state/gascity/home-city/city.toml")
                 (every (lambda (file) (file-owned-by? file "alice"))
                        (list alice-home home-state home-gc-home
                              home-city-directory
                              "/home/alice/.local/state/gascity/home-city/city.toml"
                              "/home/alice/.local/state/gascity/home-city/.gc/site.toml"
                              "/home/alice/.gc/cities.toml"
                              "/home/alice/.gc/supervisor.toml"))
                 (city-valid? alice-home home-gc-home home-city-directory)))

          (test-assert "the Home supervisor runs as alice with her paths"
            (let* ((pids (supervisor-pids "alice"))
                   (pid (and (pair? pids) (car pids)))
                   (environment (and pid (process-environment pid))))
              (and (integer? pid)
                   (file-owned-by? (string-append "/proc/"
                                                  (number->string pid))
                                   "alice")
                   (let ((home (assoc-ref environment "HOME"))
                         (gc-home (assoc-ref environment "GC_HOME"))
                         (user (assoc-ref environment "USER"))
                         (logname (assoc-ref environment "LOGNAME")))
                     (and (string=? home alice-home)
                          (string=? gc-home home-gc-home)
                          (string=? user "alice")
                          (string=? logname "alice")
                          ;; Not set: Dolt and the agents use HOME and /tmp.
                          (not (assoc-ref environment "DOLT_ROOT_PATH"))
                          (not (assoc-ref environment "TMPDIR")))))))

          (test-assert "the two supervisors use distinct registries, sockets and ports"
            (let ((system-registry (guest-slurp
                                    "/var/lib/gascity/.gc/cities.toml"))
                  (home-registry (guest-slurp
                                  "/home/alice/.gc/cities.toml"))
                  (system-settings (guest-slurp
                                    "/var/lib/gascity/.gc/supervisor.toml"))
                  (home-settings (guest-slurp
                                  "/home/alice/.gc/supervisor.toml")))
              (and system-registry home-registry system-settings home-settings
                   (string-contains system-registry "system-city")
                   (string-contains system-registry system-city-directory)
                   (not (string-contains system-registry "home-city"))
                   (string-contains home-registry "home-city")
                   (string-contains home-registry home-city-directory)
                   (not (string-contains home-registry "system-city"))
                   (string-contains system-settings "port = 8372")
                   (string-contains home-settings "port = 8373")
                   (not (string=? "/var/lib/gascity/.gc/supervisor.sock"
                                  "/home/alice/.gc/supervisor.sock")))))

          (test-assert "the Home files and environment do not mention the builder's home"
            (let* ((files '("/home/alice/.gc/cities.toml"
                            "/home/alice/.gc/supervisor.toml"
                            "/home/alice/.local/state/gascity/home-city/.gc/site.toml"))
                   (pids (supervisor-pids "alice"))
                   (pid (and (pair? pids) (car pids)))
                   (environment (and pid (process-environment pid))))
              (or (string-null? builder-home)
                  (string=? builder-home alice-home)
                  (and (not (any (lambda (file)
                                   (let ((text (guest-slurp file)))
                                     (and text
                                          (string-contains text builder-home))))
                                 files))
                       (not (any (lambda (entry)
                                   (string-contains (cdr entry) builder-home))
                                 environment))))))

          (test-end))))
  (gexp->derivation "gascity-home-system-test" test))

(define %supported-systems '("x86_64-linux" "aarch64-linux"))

(define (skip-derivation)
  (gexp->derivation
   "gascity-home-system-test"
   #~(begin
       (display "SKIP: the VM test requires an x86_64 or aarch64 host.\n")
       (exit 0))))

(define %test-gascity-home-system
  (system-test
   (name "gascity-home-system")
   (description
    "Boot a VM running both a machine-wide Gas City supervisor and alice's
Home Gas City supervisor, and verify both start, materialize and validate
their cities, use distinct registries/sockets/ports, run as their own
accounts, and that the Home supervisor uses only alice's paths.")
   (value
    (if (member (%current-system) %supported-systems)
        (run-gascity-home-system-test)
        (skip-derivation)))))
