;;; Operating system for `scripts/gascity/container-smoke-test system', which
;;; boots it with `guix system container' (or a VM as a fallback).  It mirrors
;;; examples/gascity/system.scm, replaces QEMU networking with a no-op
;;; `networking' service, and adds a one-shot `gascity-container-check'
;;; service that asserts the supervisor lifecycle and writes `PASS' or
;;; `FAIL: reason' and a `done' marker into the host directory /shared.

(use-modules (gnu)
             (gnu bootloader)
             (gnu bootloader u-boot)
             (gnu packages admin)
             (gnu packages linux)
             (gnu services)
             (gnu services shepherd)
             (gnu system)
             (gnu system file-systems)
             (gnu system linux-initrd)
             (gnu tests)
             (guix gexp)
             (guix utils)
             (r0man guix services gascity)
             (r0man guix toml)
             (srfi srfi-1))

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
   (daemon (gascity-daemon-configuration
            (patrol-interval "30s")
            (max-restarts 5)))
   (pack (gascity-pack-configuration
          (name "swarm")
          (schema 2)
          ;; `gc init' needs the bead script from `core' and `bd'; gc
          ;; pre-seeds these pinned versions, so nothing is fetched.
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
   (extra-config
    (list (toml-table 'mail
                      (toml-field 'provider "smtp")
                      (toml-field 'retention_ttl "24h"))
          (toml-table 'api
                      (toml-field 'bind "127.0.0.1"))))))

;;; Normalized, so the derived paths match what the service uses.
(define %supervisor
  (car
   (gascity-supervisor-configurations
    (list (gascity-supervisor-configuration
           (dolt (gascity-supervisor-dolt-configuration
                         (user-name "Gas City")
                         (user-email "gascity@example.com")))
           (cities (list %city)))))))

(define %state-directory (gascity-supervisor-state-directory %supervisor))
(define %gc-home (gascity-supervisor-gc-home %supervisor))
(define %city-directory (gascity-city-directory %supervisor %city))
(define %log-directory (gascity-supervisor-log-directory %supervisor))
(define %supervisor-service-name
  (symbol->string (gascity-supervisor-shepherd-service-name %supervisor)))
(define %gc
  (file-append (gascity-supervisor-configuration-package %supervisor) "/bin/gc"))
(define %herd (file-append shepherd "/bin/herd"))

;;; QEMU's aarch64 `virt' machine has its serial console on the PL011 UART
;;; (ttyAMA0), not ttyS0.
(define %kernel-arguments
  (delete
   "quiet"
   (append
    (if (target-aarch64?)
        '("earlycon=pl011,0x9000000" "console=ttyAMA0")
        '())
    %default-kernel-arguments)))

;;; The container has no interface to configure; loopback is brought up by
;;; %base-services.
(define %networking-service
  (shepherd-service
   (documentation
    "Provide the 'networking' provision in a container without an interface.")
   (provision '(networking))
   (start #~(lambda () #t))
   (stop #~(lambda (_) #f))
   (respawn? #f)))

(define %check-program
  (program-file
   "gascity-container-check"
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils)
                      (ice-9 ftw)
                      (ice-9 popen)
                      (ice-9 textual-ports)
                      (srfi srfi-1)
                      (srfi srfi-13))

         (define user "gascity")
         (define state-directory #$%state-directory)
         (define gc-home #$%gc-home)
         (define city-directory #$%city-directory)
         (define gc #$%gc)
         (define herd #$%herd)
         (define supervisor-service #$%supervisor-service-name)
         (define supervisor-log #$(gascity-supervisor-log-file %supervisor))
         (define provision-log
           (string-append #$%log-directory "/supervisor-provision.log"))
         (define dolt-log
           (string-append city-directory
                          "/.gc/runtime/packs/dolt/dolt.log"))

         (define shared "/shared")
         (define result-file (string-append shared "/result"))
         (define done-file (string-append shared "/done"))
         (define started-file (string-append shared "/started"))
         (define progress-file (string-append shared "/progress.log"))
         ;; gc puts its socket in `<gc-home>/gc/' when GC_HOME is `$HOME/.gc'
         ;; and directly in `<gc-home>' otherwise; accept either.
         (define supervisor-socket
           (string-append gc-home "/gc/supervisor.sock"))
         (define supervisor-socket-in-gc-home
           (string-append gc-home "/supervisor.sock"))
         (define (live-supervisor-socket)
           (cond ((file-exists? supervisor-socket) supervisor-socket)
                 ((file-exists? supervisor-socket-in-gc-home)
                  supervisor-socket-in-gc-home)
                 (else #f)))
         (define registry (string-append gc-home "/cities.toml"))
         (define city-toml (string-append city-directory "/city.toml"))
         (define pack-toml (string-append city-directory "/pack.toml"))
         (define site-toml (string-append city-directory "/.gc/site.toml"))

         (define (append-progress text)
           (catch #t
             (lambda ()
               (let ((port (open-file progress-file "a")))
                 (display text port)
                 (force-output port)
                 (close-port port)))
             (lambda _ #f)))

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

         (define (slurp file)
           (false-if-exception
            (call-with-input-file file get-string-all)))

         (define (write-atomically file content)
           (let ((temp (string-append file ".tmp")))
             (call-with-output-file temp
               (lambda (port)
                 (display content port)
                 (force-output port)))
             (rename-file temp file)))

         (define (finish status)
           (log "verdict: ~a" status)
           (write-atomically result-file (string-append status "\n"))
           (write-atomically done-file "done\n")
           (exit 0))

         (define (dump-diagnostics)
           (for-each log-file
                     (list provision-log supervisor-log dolt-log))
           (dump-logs (string-append city-directory "/.gc"))
           (catch #t
             (lambda ()
               (let ((runtime (string-append city-directory "/.gc/runtime"))
                     (destination (string-append shared "/diagnostics/runtime")))
                 (when (file-exists? runtime)
                   (copy-recursively runtime destination))))
             (lambda _ #f)))

         (define (provision-failed?)
           (let ((text (slurp provision-log)))
             (and text (string-contains text "gc init failed"))))

         (define (dump-logs root)
           (catch #t
             (lambda ()
               (for-each (lambda (file)
                           (when (string-suffix? ".log" file)
                             (log-file file)))
                         (find-files root)))
             (lambda _ #f)))

         (define (service-running? name)
           ;; `herd status' says "It is running since ..." or "It is
           ;; transient, running since ..." for a running service ("It is
           ;; started" before Shepherd 0.10), and "It is stopped ...",
           ;; "It is starting." or "It is being stopped." otherwise.
           (let* ((port (open-input-pipe
                         (string-append herd " status " name)))
                  (text (get-string-all port)))
             (close-pipe port)
             (and (string? text)
                  (any (lambda (phrase) (string-contains text phrase))
                       '("It is running since"
                         "It is transient, running since"
                         "It is started"))
                  #t)))

         (catch #t
           (lambda ()
             (log "check service started; GC_HOME=~a city=~a"
                  gc-home city-directory)
             (write-atomically started-file "started\n")
             (log "waiting (up to 300s) for supervisor.sock and cities.toml...")
             (let loop ((remaining 300))
               (cond
                ((and (live-supervisor-socket)
                      (file-exists? registry))
                 (log "supervisor socket (~a) and cities.toml (~a) are present"
                      (live-supervisor-socket) registry))
                ((provision-failed?)
                 (log "the provision one-shot failed; stopping early")
                 (dump-diagnostics)
                 (finish "FAIL: the provision one-shot failed (see provision log)"))
                ((<= remaining 0)
                 (log "timed out: supervisor socket=~a cities.toml=~a"
                      (live-supervisor-socket)
                      (file-exists? registry))
                 (dump-diagnostics)
                 (finish "FAIL: timed out waiting for supervisor.sock and cities.toml"))
                (else (sleep 1) (loop (- remaining 1)))))
             (log-file provision-log)

             (define problems '())
             (define (expect condition message)
               (unless condition
                 (set! problems (cons message problems))))

             (define (expect-file file)
               (expect (file-exists? file) (string-append file " is missing")))

             (expect (service-running? supervisor-service)
                     "the gascity-supervisor service is not running")

             (expect-file city-toml)
             (expect-file pack-toml)

             (expect-file site-toml)
             (let ((registry-text (slurp registry)))
               (expect (and registry-text
                            (string-contains registry-text "[[cities]]")
                            (string-contains registry-text "swarm"))
                       "cities.toml does not list the swarm city"))

             (let ((uid (passwd:uid (getpwnam user))))
               (for-each
                (lambda (path)
                  (expect (and (file-exists? path)
                               (= uid (stat:uid (stat path))))
                          (string-append path " is not owned by " user)))
                (list state-directory city-directory city-toml
                      registry site-toml (live-supervisor-socket))))

             (setenv "HOME" state-directory)
             (setenv "GC_HOME" gc-home)
             (setenv "XDG_RUNTIME_DIR" gc-home)
             (chdir city-directory)
             (let ((status (status:exit-val (system* gc "config" "show" "--validate"))))
               (log "gc config show --validate exit status: ~a" status)
               (expect (and status (zero? status))
                       "gc config show --validate failed"))

             ;; Restarting the supervisor re-runs the provision one-shot,
             ;; which must tolerate an already initialized city.
             (define (herd-ok? . args)
               (let ((code (status:exit-val (apply system* herd args))))
                 (log "herd ~a exit status: ~a" (string-join args " ") code)
                 (and code (zero? code))))

             (define (wait-until-running label)
               (let wait ((remaining 60))
                 (cond
                  ((service-running? supervisor-service)
                   (log "~a: gascity-supervisor is running again" label))
                  ((<= remaining 0)
                   (expect #f (string-append label
                                             ": gascity-supervisor did not "
                                             "come back (provision one-shot "
                                             "not re-runnable?)")))
                  (else (sleep 1) (wait (- remaining 1))))))

             ;; gc logs how it was asked to shut down.  `herd stop' must
             ;; reach the supervisor's socket as the service user.
             (define (socket-stops)
               (let ((text (or (slurp supervisor-log) "")))
                 (let loop ((start 0) (count 0))
                   (let ((index (string-contains text "source=socket_stop"
                                                 start)))
                     (if index
                         (loop (+ index 1) (+ count 1))
                         count)))))

             (define (processes-matching text)
               ;; The PIDs whose command line contains TEXT.
               (filter-map
                (lambda (entry)
                  (let ((cmdline (false-if-exception
                                  (call-with-input-file
                                      (string-append "/proc/" entry "/cmdline")
                                    get-string-all))))
                    (and cmdline (string-contains cmdline text) entry)))
                (or (false-if-exception (scandir "/proc" string->number))
                    '())))

             (define (expect-stopped-by-socket label before)
               (expect (> (socket-stops) before)
                       (string-append label ": the supervisor was not "
                                      "stopped with gc supervisor stop"))
               (sleep 2)
               (let ((dolt (processes-matching "sql-server")))
                 (log "~a: Dolt processes left: ~a" label dolt)
                 (expect (null? dolt)
                         (string-append label ": Dolt survived"))))

             (let ((before (socket-stops)))
               (expect (herd-ok? "stop" supervisor-service)
                       "herd stop gascity-supervisor failed")
               (expect-stopped-by-socket "herd stop" before))
             (expect (herd-ok? "start" supervisor-service)
                     "herd start gascity-supervisor failed")
             (wait-until-running "stop/start")

             (expect (herd-ok? "restart" supervisor-service)
                     "herd restart gascity-supervisor failed")
             (wait-until-running "restart")

             (let ((before (socket-stops)))
               (expect (herd-ok? "stop-all" supervisor-service)
                       "herd stop-all gascity-supervisor failed")
               (expect (not (service-running? supervisor-service))
                       "gascity-supervisor runs after herd stop-all")
               (expect-stopped-by-socket "herd stop-all" before))

             (if (null? problems)
                 (finish "PASS: system")
                 (begin
                   (log "problems: ~a" (string-join (reverse problems) "; "))
                   (dump-diagnostics)
                   (finish (string-append "FAIL: "
                                          (string-join (reverse problems) "; "))))))
           (lambda (key . args)
             ;; `finish' exits by throwing 'quit.
             (if (eq? key 'quit)
                 (apply throw key args)
                 (begin
                   (dump-diagnostics)
                   (finish (format #f "FAIL: exception ~a ~s" key args))))))))))

(define %check-service
  (shepherd-service
   (documentation "Assert the full Gas City system lifecycle in a container.")
   (provision '(gascity-container-check))
   ;; Not the supervisor, so that its failure is still reported.
   (requirement '(user-processes))
   (one-shot? #t)
   (start #~(lambda _
              (zero? (system* #$%check-program))))
   (stop #~(const #f))
   (respawn? #f)))

(define %base-os
  (simple-operating-system
   (service gascity-service-type (list %supervisor))
   (simple-service 'gascity-container-networking
                   shepherd-root-service-type
                   (list %networking-service))
   (simple-service 'gascity-container-check
                   shepherd-root-service-type
                   (list %check-service))))

(operating-system
 (inherit %base-os)
 ;; The VM root image is too small for Dolt's 0.5 GiB free-space floor.  The
 ;; tmpfs is mounted from the initrd so activation writes into it rather than
 ;; under it.
 (file-systems
  (cons (file-system
          (mount-point (gascity-supervisor-state-directory %supervisor))
          (device "none")
          (type "tmpfs")
          (create-mount-point? #t)
          (needed-for-boot? #t)
          (options "size=4096M"))
        (operating-system-file-systems %base-os)))
 (initrd-modules (cons* "virtio_net" (base-initrd-modules linux-libre)))
 (kernel-arguments %kernel-arguments)
 ;; Never installed (the VM boots with `-kernel'); unlike GRUB it builds on
 ;; aarch64.
 (bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX")))))
