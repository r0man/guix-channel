;;; Unit tests for the root half of the Gas City system activation program.
;;; Root must chown, so each scenario runs the program in an unprivileged
;;; user and mount namespace (`unshare --map-auto --map-root-user --mount')
;;; on a tmpfs at /mnt; the scenarios are skipped where that is unavailable.

(define-module (test-r0man-guix-services-gascity-activation)
  #:use-module (guix build utils)
  #:use-module (guix gexp)
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix services gascity runner)
  #:use-module (tests r0man guix services gascity test-support)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-64)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports))

(define %config
  (gascity-supervisor-configuration
   (user "nobody")
   (group "nogroup")
   (state-directory "/mnt/gascity/state")
   (log-directory "/mnt/gascity/log")))

(define (activation-program config name)
  "Return the activation program of CONFIG as a file that plain `guile' can
run; NAME tells the files of one test run apart."
  (let ((file (string-append (or (getenv "TMPDIR") "/tmp")
                             "/gascity-activation-test-" name "-"
                             (number->string (getpid)) ".scm")))
    (write-program-source (gascity-supervisor-activation-program config)
                          file)
    file))

(define %program
  (activation-program %config "default"))

(define %identity-program
  ;; The same instance with a declared Dolt identity.
  (activation-program (gascity-supervisor-configuration
                       (inherit %config)
                       (dolt (gascity-supervisor-dolt-configuration
                                     (user-name "Alice Liddell")
                                     (user-email "alice@example.com"))))
                      "identity"))

(define (activation-gexp-program configs chown? name)
  "Return the activation gexp of CONFIGS as a file that plain `guile' can
run; NAME tells the files of one test run apart."
  (let ((file (string-append (or (getenv "TMPDIR") "/tmp")
                             "/gascity-activation-gexp-test-" name "-"
                             (number->string (getpid)) ".scm")))
    (write-program-source
     (program-file "activation"
                   (gascity-supervisor-activation-gexp configs
                                                      #:chown? chown?))
     file)
    file))

(define %system-gexp-program
  (activation-gexp-program (list %config) #t "system"))

(define %system-pair-gexp-program
  (activation-gexp-program
   (list (gascity-supervisor-configuration (inherit %config) (id "a"))
         (gascity-supervisor-configuration (inherit %config) (id "b")))
   #t "system-pair"))

(define %home-gexp-program
  (activation-gexp-program (list %config) #f "home"))

(define* (run-scenario setup report #:optional (program %program)
                       #:key capture-stderr?)
  "Run the activation program PROGRAM in a fresh namespace after the shell
commands SETUP, then the shell commands REPORT.  Return the combined output,
which starts with a `status=N' line for the program's exit status.  With
CAPTURE-STDERR?, include the standard error of the program in the output."
  (let* ((script
          (string-append
           "set -e\n"
           "mount -t tmpfs -o mode=755 none /mnt\n"
           "mkdir -m 755 /mnt/target\n"
           "echo secret > /mnt/target/file\n"
           "chmod 600 /mnt/target/file\n"
           setup "\n"
           "set +e\n"
           "guile --no-auto-compile -L " %guix-modules " " program
           (if capture-stderr?
               " 2>&1 >/dev/null\n"
               " >/dev/null 2>&1\n")
           "echo status=$?\n"
           report "\n"))
         (port (open-pipe* OPEN_READ "unshare" "--map-auto" "--map-root-user"
                           "--mount" "sh" "-c" script))
         (output (get-string-all port)))
    (close-pipe port)
    output))

(define (stat-line file)
  "Return the shell command that prints owner, group, mode and type of FILE."
  (string-append "stat -c '%n %U %G %a %F' " file))

(define %namespaces?
  (string-contains (run-scenario "" "echo ok") "ok"))

(test-begin "gascity-activation")

;;;
;;; `gascity-run-activation', as the current user.
;;;

(define %directory
  (let ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                  "/gascity-runner-test-"
                                  (number->string (getpid)))))
    (when (file-exists? directory)
      (delete-file-recursively directory))
    (mkdir directory)
    directory))

(define (in-directory file)
  (string-append %directory "/" file))

(define (read-file file)
  (call-with-input-file file get-string-all))

(define (write-file file content)
  (call-with-output-file file
    (lambda (port) (display content port))))

(define* (run-activation program failure-file #:key root? state-directory)
  "Return the result of `gascity-run-activation' and what it printed."
  (let* ((result #f)
         (output (call-with-output-string
                   (lambda (port)
                     (with-error-to-port port
                       (lambda ()
                         (set! result
                               (gascity-run-activation
                                'gascity-test program
                                #:state-directory state-directory
                                #:failure-file failure-file
                                #:root? root?))))))))
    (list result output)))

(test-group "gascity-run-activation"
  (define marker (in-directory "log/failed"))

  (test-assert "a failure is reported and recorded, mode 0600"
    (match (run-activation "false" marker)
      ((result output)
       (and (not result)
            (string-contains output "gascity-test failed (status 1)")
            (string-contains (read-file marker) "with status 1")
            (= #o600 (stat:perms (stat marker)))))))

  (test-assert "a success clears the record"
    (match (run-activation "true" marker)
      ((result output)
       (and result (not (file-exists? marker))))))

  (test-assert "a success clears a record that is a dangling link"
    (begin
      (symlink "/nonexistent/target" marker)
      (run-activation "true" marker)
      (not (false-if-exception (lstat marker)))))

  (test-assert "a program that cannot be run is a failure, never an error"
    (match (run-activation (in-directory "missing") marker)
      ((result output)
       (and (not result) (file-exists? marker)))))

  (test-assert "a state directory that cannot be created is one too"
    (begin
      (delete-file marker)
      (write-file (in-directory "file") "")
      (match (run-activation "true" marker
                             #:state-directory (in-directory "file/state"))
        ((result output)
         (and (not result) (file-exists? marker))))))

  (test-equal "a failure file that is a symbolic link is not followed"
    '(#f "keep")
    (begin
      (delete-file marker)
      (write-file (in-directory "target") "keep")
      (symlink (in-directory "target") marker)
      (let ((result (run-activation "false" marker)))
        (list (car result) (read-file (in-directory "target"))))))

  (test-assert "nor is a directory that is one"
    (begin
      (mkdir (in-directory "real"))
      (symlink (in-directory "real") (in-directory "link"))
      (match (run-activation "false" (in-directory "link/failed"))
        ((result output)
         (and (not result)
              (string-contains output "is not a directory")
              (not (file-exists? (in-directory "real/failed"))))))))

  (test-assert "as root it refuses a directory below a user's"
    (match (run-activation "false" (in-directory "root/log/failed")
                           #:root? #t)
      ((result output)
       (and (not result)
            (string-contains output "is not a root-owned, non-writable")
            (not (file-exists? (in-directory "root"))))))))

(delete-file-recursively %directory)

(unless %namespaces?
  (test-skip 100))

(test-group "a fresh activation"
  (define output
    (run-scenario
     ""
     (string-join
      (map stat-line
           '("/mnt/gascity/state" "/mnt/gascity/log"
             "/mnt/gascity/log/supervisor-provision.log"
             "/mnt/gascity/state/.gc/supervisor.toml"
             "/mnt/gascity/state/.dolt/config_global.json"))
      "\n")))

  (test-assert "it succeeds"
    (string-contains output "status=0"))
  (test-assert "the state directory belongs to the service user"
    (string-contains output "/mnt/gascity/state nobody nogroup 700 directory"))
  (test-assert "the log directory stays root's"
    (string-contains output "/mnt/gascity/log root root 755 directory"))
  (test-assert "root pre-creates the provision log for the service user"
    (string-contains output
                     "supervisor-provision.log nobody nogroup 640 regular"))
  (test-assert "files below the state directory are written as the user"
    (and (string-contains output
                          "supervisor.toml nobody nogroup 600 regular")
         (string-contains output
                          "config_global.json nobody nogroup 600 regular"))))

(test-group "a declared Dolt identity and the file Dolt wrote"
  ;; Dolt keeps its SQL server identity in the same file; the service user
  ;; owns it, and root must merge into it as that user.
  (define dolt-file "/mnt/gascity/state/.dolt/config_global.json")

  (define output
    (run-scenario
     (string-append
      "mkdir -p /mnt/gascity/state/.dolt\n"
      "printf '%s' '{\"sqlserver.global.server_uuid\":\"e53ad8f5\","
      "\"user.email\":\"old@example.com\",\"user.name\":\"Old\"}' > "
      dolt-file "\n"
      "chmod 644 " dolt-file "\n"
      "chown -R 65534:997 /mnt/gascity/state\n")
     (string-append (stat-line dolt-file) "\n"
                    "cat " dolt-file "\n"
                    "ls -A /mnt/gascity/state/.dolt")
     %identity-program))

  (test-assert "it succeeds"
    (string-contains output "status=0"))
  (test-assert "the server_uuid Dolt wrote survives"
    (string-contains output "\"sqlserver.global.server_uuid\": \"e53ad8f5\""))
  (test-assert "the declared identity replaces the old one"
    (and (string-contains output "\"user.name\": \"Alice Liddell\"")
         (string-contains output "\"user.email\": \"alice@example.com\"")
         (not (string-contains output "old@example.com"))))
  (test-assert "the file stays the service user's, mode 0600"
    (string-contains output "config_global.json nobody nogroup 600 regular"))
  (test-assert "no temporary or backup file is left behind"
    (not (or (string-contains output "gascity-new")
             (string-contains output "unparseable")))))

(test-group "a symbolic link planted below the state directory"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity/state\n"
                    "chown 65534:997 /mnt/gascity/state\n"
                    "ln -s /mnt/target /mnt/gascity/state/.gc\n"
                    "chown -h 65534:997 /mnt/gascity/state/.gc")
     (string-append (stat-line "/mnt/target") "\n"
                    "ls /mnt/target")))

  (test-assert "the target directory keeps its owner and mode"
    (string-contains output "/mnt/target root root 755 directory"))
  (test-assert "nothing is written into the target"
    (not (string-contains output "supervisor.toml"))))

(test-group "a state directory that is a symbolic link"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity\n"
                    "ln -s /mnt/target /mnt/gascity/state")
     (stat-line "/mnt/target")))

  (test-assert "activation refuses it"
    (string-contains output "status=1"))
  (test-assert "the target keeps its owner and mode"
    (string-contains output "/mnt/target root root 755 directory")))

(test-group "a state directory below a user-owned parent"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity\n"
                    "chown 65534:997 /mnt/gascity")
     "test -e /mnt/gascity/state || echo state-absent"))

  (test-assert "activation refuses to manage it as root"
    (and (string-contains output "status=1")
         (string-contains output "state-absent"))))

(test-group "a system activation failure into a world-writable log directory"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity/log\n"
                    "chmod 0777 /mnt/gascity/log")
     (string-append "test -e /mnt/gascity/log/supervisor-activation-failed"
                    " && echo marker-present || echo marker-absent\n"
                    (stat-line "/mnt/gascity/log"))
     %system-gexp-program
     #:capture-stderr? #t))

  (test-assert "does not record the failure marker"
    (string-contains output "marker-absent"))
  (test-assert "prints a clear diagnostic"
    (string-contains output
                     "/mnt/gascity/log is not a root-owned, \
non-writable directory"))
  (test-assert "leaves the log directory unchanged"
    (string-contains output "/mnt/gascity/log root root 777 directory")))

(test-group "a system activation failure into a user-owned log directory"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity/log\n"
                    "chown 65534:997 /mnt/gascity/log")
     "test -e /mnt/gascity/log/supervisor-activation-failed \
&& echo marker-present || echo marker-absent"
     %system-gexp-program))

  (test-assert "does not record the failure marker"
    (string-contains output "marker-absent")))

(test-group "a system activation failure below a user-owned parent"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity\n"
                    "chown 65534:997 /mnt/gascity")
     (string-append "test -e /mnt/gascity/log && echo log-present \
|| echo log-absent\n"
                    "test -e /mnt/gascity/log/supervisor-activation-failed \
&& echo marker-present || echo marker-absent")
     %system-gexp-program))

  (test-assert "does not create the log directory"
    (string-contains output "log-absent"))
  (test-assert "does not record the failure marker"
    (string-contains output "marker-absent")))

(test-group "a system activation failure creates a root-owned log directory"
  (define output
    (run-scenario
     ""
     (string-join
      (map stat-line
           '("/mnt/gascity" "/mnt/gascity/log"
             "/mnt/gascity/log/supervisor-activation-failed"))
      "\n")
     %system-gexp-program))

  (test-assert "creates the missing components with mode 0755"
    (and (string-contains output "/mnt/gascity root root 755 directory")
         (string-contains output "/mnt/gascity/log root root 755 directory")))
  (test-assert "records the failure marker as root, mode 0600"
    (string-contains output
                     "/mnt/gascity/log/supervisor-activation-failed root root 600 regular")))

(test-group "a system failure marker that is a symbolic link"
  (define output
    (run-scenario
     (string-append
      "mkdir -p /mnt/gascity/log\n"
      "ln -s /mnt/target/file /mnt/gascity/log/supervisor-activation-failed")
     (string-append (stat-line "/mnt/target/file") "\n"
                    "cat /mnt/target/file")
     %system-gexp-program))

  (test-assert "is not followed and does not abort the activation"
    (and (string-contains output "status=0")
         (string-contains output "/mnt/target/file root root 600 regular")
         (string-contains output "secret"))))

(test-group "system instances whose activation programs fail"
  (define output
    (run-scenario
     ""
     (string-join
      (map stat-line
           '("/mnt/gascity/log/supervisor-a-activation-failed"
             "/mnt/gascity/log/supervisor-b-activation-failed"))
      "\n")
     %system-pair-gexp-program))

  (test-assert "do not abort the system activation"
    (string-contains output "status=0"))
  (test-assert "are each recorded"
    (and (string-contains output
                          "supervisor-a-activation-failed root root 600 regular")
         (string-contains output
                          "supervisor-b-activation-failed root root 600 regular"))))

(test-group "a home activation failure into a user-owned log directory"
  (define output
    (run-scenario
     (string-append "mkdir -p /mnt/gascity/log\n"
                    "chown 65534:997 /mnt/gascity/log\n"
                    "chmod 0777 /mnt/gascity/log")
     "test -e /mnt/gascity/log/supervisor-activation-failed \
&& echo marker-present || echo marker-absent"
     %home-gexp-program))

  (test-assert "records the failure marker"
    (string-contains output "marker-present")))

(test-rendered-documents)

(test-end "gascity-activation")

(delete-file %program)
(delete-file %identity-program)
(delete-file %system-gexp-program)
(delete-file %system-pair-gexp-program)
(delete-file %home-gexp-program)
