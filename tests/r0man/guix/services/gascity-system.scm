;;; Marionette system test for gascity-service-type: three supervisor
;;; instances, each with its own gc-home, port and city, one of them reusing
;;; an account the OS declares (`create-account?' #f).  Read the output of a
;;; failing run with:
;;;
;;;   guix build --log-file $(guix build -e '(@ (tests r0man guix services gascity-system) %test-gascity-system)')

(define-module (tests r0man guix services gascity-system)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader u-boot)
  #:use-module (gnu packages linux)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu system)
  #:use-module (gnu system accounts)
  #:use-module (gnu system linux-initrd)
  #:use-module (gnu system shadow)
  #:use-module (gnu system vm)
  #:use-module (gnu tests)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (r0man guix services gascity)
  #:use-module (srfi srfi-64)
  #:export (%test-gascity-system))

;; Never installed (the VM boots with -kernel); unlike GRUB it builds on
;; aarch64.
(define %bootloader
  (bootloader-configuration
   (bootloader u-boot-bootloader)
   (targets '("/dev/sdX"))))

;; On aarch64 the serial console is the PL011 UART of the virt machine.
;; net.ifnames=0 names the NIC eth0, which %qemu-static-networking expects.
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

(define %gascity-os
  (operating-system
    (inherit
     (simple-operating-system
      (service static-networking-service-type
               (list %qemu-static-networking))
      (service gascity-service-type
               (list (gascity-supervisor-configuration
                      (id "a")
                      (state-directory "/var/lib/gascity/a")
                      (gc-home "/var/lib/gascity/a/.gc")
                      (port 8372)
                      (cities (list (gascity-city-configuration
                                     (name "alpha")
                                     (genesis? #t)
                                     (install-packs? #f)
                                     (register? #t)))))
                     (gascity-supervisor-configuration
                      (id "b")
                      (state-directory "/var/lib/gascity/b")
                      (gc-home "/var/lib/gascity/b/.gc")
                      (port 8373)
                      (cities (list (gascity-city-configuration
                                     (name "beta")
                                     (genesis? #t)
                                     (install-packs? #f)
                                     (register? #t)))))
                     (gascity-supervisor-configuration
                      (id "c")
                      (user "gascity-reuse")
                      (group "users")
                      (create-account? #f)
                      (state-directory "/var/lib/gascity/c")
                      (gc-home "/var/lib/gascity/c/.gc")
                      (port 8374)
                      (cities (list (gascity-city-configuration
                                     (name "gamma")
                                     (genesis? #t)
                                     (install-packs? #f)
                                     (register? #t)))))))))
    ;; The account instance `c' reuses.
    (users (cons* (user-account
                   (name "gascity-reuse")
                   (group "users")
                   (home-directory "/home/gascity-reuse"))
                  %base-user-accounts))
    (initrd-modules (cons* "virtio_net" (base-initrd-modules linux-libre)))
    (bootloader %bootloader)
    (kernel-arguments %kernel-arguments)))

(define (run-gascity-system-test)
  "Run tests in %gascity-os, which runs three Gas City supervisor instances."
  (define os
    (marionette-operating-system %gascity-os))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 1536)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (gnu build marionette)
                       (ice-9 format)
                       (ice-9 textual-ports)
                       (srfi srfi-64))

          (define marionette
            (make-marionette (cons* #$vm '#$%marionette-qemu-args)))

          (define (eventually predicate)
            (let loop ((attempt 0))
              (or (predicate)
                  (>= attempt 60)
                  (begin (sleep 1) (loop (+ attempt 1))))))

          (test-runner-current (system-test-runner #$output))

          (test-begin "gascity-system")

          (test-assert "the gascity account exists"
            (marionette-eval '(zero? (system* "id" "gascity")) marionette))

          ;; tmux's `default-shell' falls back to the login shell, so with
          ;; `nologin' every agent pane would exit 1 at once.
          (test-assert "the gascity account's login shell runs commands"
            (marionette-eval
             '(let ((shell (passwd:shell (getpwnam "gascity"))))
                (and (not (string-suffix? "nologin" shell))
                     (zero? (system* shell "-c" "exit 0"))))
             marionette))

          (test-assert "create-account? #f does not duplicate the OS account"
            (marionette-eval
             '(begin
                (use-modules (ice-9 textual-ports) (srfi srfi-1))
                (let* ((passwd (call-with-input-file "/etc/passwd"
                                 get-string-all))
                       (group (call-with-input-file "/etc/group"
                                get-string-all))
                       (lines (lambda (text)
                                (string-split text #\newline)))
                       (entries (lambda (text prefix)
                                  (count (lambda (line)
                                           (string-prefix? prefix line))
                                         (lines text)))))
                  (and (= 1 (entries passwd "gascity-reuse:"))
                       (= 1 (entries group "users:"))
                       (zero? (system* "id" "gascity-reuse")))))
             marionette))

          (test-assert "all three supervisor services are running"
            (eventually
             (lambda ()
               (marionette-eval
                '(begin
                   (use-modules (ice-9 popen) (ice-9 textual-ports))
                   (define (running? name)
                     (let* ((port (open-input-pipe
                                   (string-append "herd status " name)))
                            (text (get-string-all port)))
                       (close-pipe port)
                       (string-contains text "running")))
                   (and (running? "gascity-supervisor-a")
                        (running? "gascity-supervisor-b")
                        (running? "gascity-supervisor-c")))
                marionette))))

          (test-assert "state directories are owned by their service accounts"
            (marionette-eval
             '(let ((gascity (passwd:uid (getpwnam "gascity")))
                    (reuse (passwd:uid (getpwnam "gascity-reuse"))))
                (and (= gascity (stat:uid (stat "/var/lib/gascity/a")))
                     (= gascity (stat:uid (stat "/var/lib/gascity/b")))
                     (= reuse (stat:uid (stat "/var/lib/gascity/c")))))
             marionette))

          (test-assert "each registry lists only its own city"
            (eventually
             (lambda ()
               (marionette-eval
                '(let ((a #f) (b #f) (c #f))
                   (false-if-exception
                    (set! a (call-with-input-file
                                "/var/lib/gascity/a/.gc/cities.toml"
                              get-string-all)))
                   (false-if-exception
                    (set! b (call-with-input-file
                                "/var/lib/gascity/b/.gc/cities.toml"
                              get-string-all)))
                   (false-if-exception
                    (set! c (call-with-input-file
                                "/var/lib/gascity/c/.gc/cities.toml"
                              get-string-all)))
                   (and a b c
                        (string-contains a "alpha")
                        (not (string-contains a "beta"))
                        (string-contains b "beta")
                        (not (string-contains b "alpha"))
                        (string-contains c "gamma")
                        (not (string-contains c "alpha"))
                        (not (string-contains c "beta"))))
                marionette))))

          (test-assert "the three supervisors' control sockets and locks differ"
            (eventually
             (lambda ()
               (marionette-eval
                '(begin
                   (use-modules (srfi srfi-1))
                   (let* ((paths (map (lambda (id)
                                        (string-append
                                         "/var/lib/gascity/" id
                                         "/.gc/supervisor."))
                                      '("a" "b" "c")))
                          (files (lambda (suffix)
                                   (map (lambda (path)
                                          (string-append path suffix))
                                        paths)))
                          (sockets (files "sock"))
                          (locks (files "lock")))
                     (and (every file-exists? sockets)
                          (every file-exists? locks)
                          (= (length sockets)
                             (length (delete-duplicates sockets)))
                          (= (length locks)
                             (length (delete-duplicates locks))))))
                marionette))))

          (test-end))))
  (gexp->derivation "gascity-system-test" test))

(define %supported-systems '("x86_64-linux" "aarch64-linux"))

(define (skip-derivation)
  (gexp->derivation
   "gascity-system-test"
   #~(begin
       (display "SKIP: the VM test requires an x86_64 or aarch64 host.\n")
       (exit 0))))

(define %test-gascity-system
  (system-test
   (name "gascity-system")
   (description
    "Boot a VM running three Gas City supervisor instances, each with its own
gc-home, port and trivial city, and verify that all three Shepherd services
run, that each registry lists only its own city, that the instances' control
socket and lock paths differ, and that an instance with `create-account?' #f
reuses the account the OS declares without duplicating it or its group.")
   (value
    (if (member (%current-system) %supported-systems)
        (run-gascity-system-test)
        (skip-derivation)))))
