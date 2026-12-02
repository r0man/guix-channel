;;; A test-only operating system for the `home-system' Gas City smoke test:
;;; the Home service in a home that another account builds.
;;;
;;; Like gascity-container.scm this is not an importable module:
;;; `scripts/gascity-container-smoke-test home-system' feeds the file to
;;; `guix system container FILE' (or `guix system vm'), so the last
;;; expression is the `operating-system'.
;;;
;;; The user `alice' of `simple-operating-system' gets a Home environment
;;; through `guix-home-service-type', with `home-gascity-service-type' running
;;; one trivial "swarm" city.  The home is built by whoever runs `guix
;;; system', never by alice, which is the situation guix-channel-qpb.12 is
;;; about: a Home service that resolved $HOME or $XDG_STATE_HOME when it was
;;; built would point alice's supervisor at the builder's directories.
;;;
;;; At boot, the system Shepherd's `guix-home-alice' one-shot runs the home's
;;; activation as alice (with no HOME in its environment: the activation
;;; looks the home up itself), which materializes the generated city.  The
;;; user Shepherd normally starts at alice's first login; the check program
;;; stands in for that login: it creates /run/user/<uid>, as elogind would,
;;; and runs the home's `on-first-login' as alice.  It then waits for the
;;; supervisor and checks that everything lives below /home/alice: the
;;; supervisor's environment, the city, the registry, and the ownership, and
;;; that nothing mentions the builder's home.

(use-modules (gnu)
             (gnu bootloader)
             (gnu bootloader u-boot)
             (gnu home)
             (gnu home services)
             (gnu packages bash)
             (gnu services)
             (gnu services guix)
             (gnu services shepherd)
             (gnu system)
             (gnu system file-systems)
             (gnu tests)
             (guix gexp)
             (guix utils)
             (r0man guix home services gascity)
             (srfi srfi-1))

(define %user "alice")

(define %builder-home
  ;; The home of the account that builds this system (and thus alice's home):
  ;; none of it may show up in what alice runs.
  (getenv "HOME"))

;;; The single trivial city, as in gascity-container.scm.
(define %city
  (gascity-city-configuration
   (name "swarm")
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name "swarm")
               (provider "claude")))
   (providers
    (list (cons "claude"
                (gascity-provider-configuration
                 (base "builtin:claude")))))
   (pack (gascity-pack-configuration
          (name "swarm")
          (schema 2)
          ;; The gc binary pre-seeds these pinned versions offline, so
          ;; `install-packs? #f' fetches nothing.
          (imports
           (list
            (cons "core"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                   (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
            (cons "bd"
                  (gascity-import-configuration
                   (source "https://github.com/gastownhall/gascity.git//examples/bd")
                   (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))))))))

(define %supervisor
  (gascity-supervisor-configuration
   (dolt (gascity-supervisor-dolt-configuration
          (user-name "Gas City")
          (user-email "gascity@example.com")))
   (cities (list %city))))

(define %home
  (home-environment
   (services
    (append (list (service home-gascity-service-type (list %supervisor)))
            %base-home-services))))

(define %gc
  (file-append (gascity-supervisor-configuration-package %supervisor)
               "/bin/gc"))

(define %kernel-arguments
  ;; See gascity-container.scm: the PL011 console of aarch64 `-M virt'.
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    %default-kernel-arguments)))

;;; The assertion program.  It runs as root.
(define %check-program
  (program-file
   "gascity-home-system-check"
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils)
                      (ice-9 ftw)
                      (ice-9 match)
                      (ice-9 textual-ports)
                      (srfi srfi-1)
                      (srfi srfi-13))

         (define user #$%user)
         (define account (getpwnam user))
         (define uid (passwd:uid account))
         (define gid (passwd:gid account))
         (define home (passwd:dir account))
         (define builder-home #$%builder-home)

         ;; Where the Home service must have put things for alice.
         (define state-directory (string-append home "/.local/state/gascity"))
         (define gc-home (string-append home "/.gc"))
         (define city-directory (string-append state-directory "/swarm"))
         (define registry (string-append gc-home "/cities.toml"))
         (define city-toml (string-append city-directory "/city.toml"))
         (define site-toml (string-append city-directory "/.gc/site.toml"))
         (define supervisor-toml (string-append gc-home "/supervisor.toml"))
         (define provision-log
           (string-append state-directory "/supervisor-provision.log"))
         (define supervisor-log (string-append state-directory "/supervisor.log"))
         (define runtime-directory (format #f "/run/user/~a" uid))
         (define gc #$%gc)

         (define shared "/shared")
         (define progress-file (string-append shared "/progress.log"))

         (define (slurp file)
           (false-if-exception (call-with-input-file file get-string-all)))

         (define (append-progress text)
           (catch #t
             (lambda ()
               (let ((port (open-file progress-file "a")))
                 (display text port)
                 (close-port port)))
             (const #f)))

         (define (log fmt . args)
           (let ((text (apply format #f fmt args)))
             (display text)
             (newline)
             (force-output)
             (append-progress (string-append text "\n"))))

         (define (log-file file)
           (let ((text (slurp file)))
             (when text
               (log "----- ~a -----" file)
               (append-progress text)
               (append-progress "\n"))))

         (define (write-atomically file content)
           (let ((temp (string-append file ".tmp")))
             (call-with-output-file temp
               (lambda (port) (display content port)))
             (rename-file temp file)))

         (define (finish status)
           (log "verdict: ~a" status)
           (write-atomically (string-append shared "/result")
                             (string-append status "\n"))
           (write-atomically (string-append shared "/done") "done\n")
           (exit 0))

         (define (dump-diagnostics)
           (for-each log-file
                     (list provision-log supervisor-log
                           (string-append shared "/on-first-login.log")))
           (log "files below ~a:" home)
           (catch #t
             (lambda ()
               (for-each (lambda (file) (append-progress (string-append file "\n")))
                         (find-files home (const #t) #:directories? #t)))
             (const #f)))

         (define (wait-for what ready? seconds)
           ;; Poll READY? once a second; fail the test after SECONDS.
           (log "waiting (up to ~as) for ~a..." seconds what)
           (let loop ((remaining seconds))
             (cond ((ready?) (log "~a: ok" what))
                   ((<= remaining 0)
                    (dump-diagnostics)
                    (finish (string-append "FAIL: timed out waiting for " what)))
                   (else (sleep 1) (loop (- remaining 1))))))

         (define (start-user-shepherd)
           ;; What a login does: elogind creates /run/user/<uid>, and the
           ;; login shell sources setup-environment and runs on-first-login,
           ;; which starts the user Shepherd.  Run it detached as alice.
           (mkdir-p runtime-directory)
           (chown runtime-directory uid gid)
           (chmod runtime-directory #o700)
           ;; Opened as root: alice cannot create files in /shared.
           (define output
             (open-file (string-append shared "/on-first-login.log") "a"))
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
              (log "started on-first-login as ~a (pid ~a)" user pid))))

         (define (supervisor-pids)
           ;; The processes whose command line is `gc supervisor run'.
           (filter-map
            (lambda (name)
              (and (string-every char-numeric? name)
                   (let ((cmdline (slurp (string-append "/proc/" name
                                                        "/cmdline"))))
                     (and cmdline
                          (string-contains cmdline "supervisor\x00run")
                          (not (string-contains cmdline "bash"))
                          name))))
            (or (scandir "/proc") '())))

         (define (process-environment pid)
           (let ((text (slurp (string-append "/proc/" pid "/environ"))))
             (if text
                 (filter-map (lambda (entry)
                               (let ((equals (string-index entry #\=)))
                                 (and equals
                                      (cons (substring entry 0 equals)
                                            (substring entry (+ equals 1))))))
                             (string-split text #\nul))
                 '())))

         (catch #t
           (lambda ()
             (log "alice's home: ~a; built with HOME=~a" home builder-home)

             ;; The system Shepherd's guix-home-alice one-shot activates the
             ;; home at boot, which materializes the city.
             (wait-for "the home activation to materialize city.toml"
                       (lambda () (file-exists? city-toml))
                       300)

             (start-user-shepherd)
             (wait-for "the supervisor socket and cities.toml"
                       (lambda ()
                         (and (file-exists? (string-append gc-home
                                                           "/gc/supervisor.sock"))
                              (file-exists? registry)))
                       420)
             (wait-for "the gc supervisor run process"
                       (lambda () (pair? (supervisor-pids)))
                       60)
             (log-file provision-log)

             (define problems '())
             (define (expect condition message)
               (unless condition
                 (set! problems (cons message problems))))

             ;; Everything is below alice's home and hers.
             (for-each
              (lambda (file)
                (expect (and (file-exists? file)
                             (= uid (stat:uid (stat file))))
                        (string-append file " is missing or not owned by "
                                       user)))
              (list state-directory gc-home city-directory city-toml
                    site-toml registry supervisor-toml))

             (let ((text (slurp registry)))
               (expect (and text (string-contains text city-directory))
                       "cities.toml does not register the swarm city at its \
home path"))

             ;; The supervisor runs as alice, with alice's paths.
             (let* ((pid (car (supervisor-pids)))
                    (environment (process-environment pid)))
               (expect (= uid (stat:uid (stat (string-append "/proc/" pid))))
                       "the supervisor does not run as alice")
               (for-each
                (match-lambda
                  ((name . expected)
                   (let ((actual (assoc-ref environment name)))
                     (log "supervisor ~a=~a" name actual)
                     (expect (equal? actual expected)
                             (format #f "the supervisor's ~a is ~s, not ~s"
                                     name actual expected)))))
                `(("HOME" . ,home)
                  ("GC_HOME" . ,gc-home)
                  ("DOLT_ROOT_PATH" . ,state-directory)
                  ("TMPDIR" . ,(string-append state-directory "/tmp"))
                  ("USER" . ,user)
                  ("LOGNAME" . ,user)))

               ;; Nothing the supervisor sees names the builder's home.
               (when (and builder-home
                          (not (string-null? builder-home))
                          (not (string=? builder-home home)))
                 (for-each
                  (lambda (entry)
                    (expect (not (string-contains (cdr entry) builder-home))
                            (format #f "the supervisor's ~a mentions the \
builder's home ~a: ~a" (car entry) builder-home (cdr entry))))
                  environment)
                 (for-each
                  (lambda (file)
                    (let ((text (slurp file)))
                      (expect (not (and text (string-contains text builder-home)))
                              (format #f "~a mentions the builder's home ~a"
                                      file builder-home))))
                  (list registry supervisor-toml site-toml))))

             ;; gc accepts the generated city.
             (setenv "HOME" home)
             (setenv "GC_HOME" gc-home)
             (setenv "XDG_RUNTIME_DIR" gc-home)
             (chdir city-directory)
             (let ((status (status:exit-val
                            (system* gc "config" "show" "--validate"))))
               (log "gc config show --validate exit status: ~a" status)
               (expect (and status (zero? status))
                       "gc config show --validate failed"))

             (if (null? problems)
                 (finish "PASS: home-system")
                 (begin
                   (dump-diagnostics)
                   (finish (string-append
                            "FAIL: " (string-join (reverse problems) "; "))))))
           (lambda (key . args)
             (if (eq? key 'quit)
                 (apply throw key args)
                 (begin
                   (dump-diagnostics)
                   (finish (format #f "FAIL: exception ~a ~s" key args))))))))))

(define %check-service
  (shepherd-service
   (documentation "Assert that alice's Home Gas City service uses her paths.")
   (provision '(gascity-home-system-check))
   (requirement '(user-processes))
   (one-shot? #t)
   (start #~(lambda _
              (zero? (system* #$%check-program))))
   (stop #~(const #f))
   (respawn? #f)))

(define %base-os
  (simple-operating-system
   (service guix-home-service-type `((,%user ,%home)))
   (simple-service 'gascity-home-system-check
                   shepherd-root-service-type
                   (list %check-service))))

(operating-system
 (inherit %base-os)
 ;; Dolt's managed server refuses to start below 0.5 GiB of free space, more
 ;; than the tiny root image of `guix system vm' has: give the homes a roomy
 ;; tmpfs, mounted from the initrd so it is there before the activation
 ;; creates alice's home (see gascity-container.scm).
 (file-systems
  (cons (file-system
          (mount-point "/home")
          (device "none")
          (type "tmpfs")
          (create-mount-point? #t)
          (needed-for-boot? #t)
          (options "size=4096M"))
        (operating-system-file-systems %base-os)))
 (initrd-modules (cons* "virtio_net" %base-initrd-modules))
 (kernel-arguments %kernel-arguments)
 ;; The VM boots the kernel directly; see gascity-container.scm.
 (bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX")))))
