;;; provision.scm --- provision the cities of a Gas City supervisor
;;; Copyright © 2026 Roman Scherer <roman@burningswell.com>
;;;
;;; This file is part of the r0man Guix channel.
;;;
;;; This program is free software: you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by the
;;; Free Software Foundation, either version 3 of the License, or (at your
;;; option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License along
;;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; The body of the provision one-shot of a Gas City supervisor, kept out of
;;; `(r0man guix services gascity)' so the generated program can import it
;;; without pulling in the whole package graph.  The service computes the
;;; per-config data in `gascity-supervisor-provision-program' and calls
;;; `gascity-provision' with it.
;;;
;;; Every supervisor start re-runs provisioning, so it is idempotent: a
;;; stamp under `GC-HOME' records the inputs of the last successful run and
;;; a rerun with the same inputs does nothing.  The "already initialized"
;;; exit code 2 of `gc init' counts as success.
;;;
;;; Code:

(define-module (r0man guix services gascity provision)
  #:use-module (guix build utils)
  #:use-module (guix build syscalls)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix services gascity script)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (gascity-provision))

(define* (gascity-provision
          #:key
          user gc gc-home log-file failure-file stamp-file
          environment cities)
  "Provision the cities of a Gas City supervisor.

USER names the service account, GC is the `gc' executable and GC-HOME its
home directory.  LOG-FILE receives the diagnostics, FAILURE-FILE is the
activation failure marker that stops provisioning while it exists, and
STAMP-FILE records the inputs of the last successful run.  ENVIRONMENT is a
thunk that sets up the supervisor environment before GC runs.  CITIES is a
list of (DIRECTORY SITE-TOML GENESIS? INSTALL-PACKS? REGISTER? NAME)
entries.

For each enabled city this writes `.gc/site.toml' and runs `gc init', then
merges the cities into `<gc-home>/cities.toml' under its lock, reloading a
running supervisor when the registry changed, and re-syncs the imports of
`install-packs?' cities.  It needs network access only for `install-packs?'."
  ;; Shepherd's `spawn-command' has no `#:log-file', so redirect diagnostics
  ;; to the provision log ourselves.
  (catch #t
    (lambda ()
      (mkdir-p (dirname log-file))
      (let ((port (open-file log-file "a")))
        (setvbuf port 'line)
        (set-current-error-port port)
        (set-current-output-port port)))
    (lambda args #t))

  (define log (gascity-user-logger user))

  (define (fail fmt . args)
    (apply log fmt args)
    (exit 1))

  ;; The last activation of this instance failed: its files may be half
  ;; written, so do not provision or start on them.
  (when (catch 'system-error
          (lambda () (lstat failure-file) #t)
          ;; Fail closed: only a missing file means the activation passed.
          (lambda args (not (= ENOENT (system-error-errno args)))))
    (fail "the last activation failed (~a); fix it and reconfigure, then \
start the supervisor again"
          failure-file))

  (environment)

  (define registry-entries
    (filter-map (match-lambda
                  ((directory _ _ _ register? name)
                   (and register? (cons directory name))))
                cities))

  (define (read-file file)
    (if (file-exists? file)
        (call-with-input-file file get-string-all #:encoding "UTF-8")
        ""))

  (define city-manifest
    (match-lambda
      ((directory site genesis? install-packs? register? name)
       (string-append
        "city " name "\n"
        "directory " directory "\n"
        "genesis " (if genesis? "yes" "no") "\n"
        "install-packs " (if install-packs? "yes" "no") "\n"
        "register " (if register? "yes" "no") "\n"
        ;; The activation has already written city.toml and pack.toml;
        ;; site.toml is written below, so use its text.
        "city.toml\n"
        (read-file (string-append directory "/city.toml")) "\n"
        "pack.toml\n"
        (read-file (string-append directory "/pack.toml")) "\n"
        "site.toml\n" site "\n"))))

  (define (provision-manifest)
    (string-append "gc " gc "\n"
                   (apply string-append
                          (map city-manifest cities))))

  (define city-provisioned?
    ;; So that a wiped `.gc' is provisioned again despite the stamp.
    (match-lambda
      ((directory _ genesis? _ _ _)
       (and (file-exists?
             (string-append directory "/.gc/site.toml"))
            (or (not genesis?)
                (and (file-exists?
                      (string-append directory "/.gc/runtime"))
                     (file-exists?
                      (string-append directory "/.gc/events.jsonl"))))))))

  (define (registry-provisioned?)
    ;; So that a deleted or truncated registry is restored.
    (if (null? registry-entries)
        #t
        (and (file-exists? registry)
             (string=? (read-file registry)
                       (gascity-cities-toml-merge
                        (read-file registry) registry-entries)))))

  (define (provision-complete? manifest)
    (and (file-exists? stamp-file)
         (string=? (read-file stamp-file) manifest)
         (every city-provisioned? cities)
         (registry-provisioned?)))

  (define (already-initialized? status)
    (let ((code (status:exit-val status)))
      (and (integer? code) (= code 2))))

  (define (adopt-store? directory)
    ;; gc refuses to initialize over an existing `.gc/store' unless told to
    ;; adopt it.  The store belongs to the city declared here, so adopt it
    ;; when the `gc' supports the flag.
    (and (file-exists? (string-append directory "/.gc/store"))
         (not (file-exists?
               (string-append directory "/.gc/runtime")))
         (gascity-gc-init-supports? gc "--adopt-store")))

  (define (run-gc-init directory)
    (apply system* gc "init"
           "--file" (string-append directory "/city.toml")
           "--preserve-existing"
           "--no-start"
           "--skip-provider-readiness"
           (append
            (if (adopt-store? directory)
                (begin
                  (log "~a holds a store (.gc/store) \
but no runtime scaffold; initializing over it with --adopt-store" directory)
                  '("--adopt-store"))
                '())
            (list directory))))

  (define (log-size)
    (or (false-if-exception (stat:size (stat log-file))) 0))

  (define (timed-out? offset)
    ;; Whether gc reported a timeout in the log after OFFSET.
    (->bool
     (false-if-exception
      (call-with-input-file log-file
        (lambda (port)
          (seek port offset SEEK_SET)
          (string-contains (get-string-all port)
                           "deadline exceeded"))))))

  (define (gc-init directory)
    ;; gc gives the bead store two minutes, which a slow or busy machine
    ;; exceeds.  Run it again then: gc keeps what it has done, and the
    ;; supervisor finishes the store.  Other failures are not retried, since
    ;; the second run could report a broken city as initialized.
    (let* ((offset (log-size))
           (status (run-gc-init directory)))
      (if (and (not (zero? status))
               (not (already-initialized? status))
               (timed-out? offset))
          (begin
            (log "gc init timed out for ~a; running it again" directory)
            (run-gc-init directory))
          status)))

  ;; Derived from GC-HOME, where the registry lives.
  (define registry (string-append gc-home "/cities.toml"))

  (define manifest (provision-manifest))

  (if (provision-complete? manifest)
      (log "provisioning already complete for the current inputs; skipping")
      (begin
        (for-each
         (match-lambda
           ((directory site genesis? _ _ name)
            (log "provisioning city ~a in ~a" name directory)
            (mkdir-p (string-append directory "/.gc"))
            (chmod (string-append directory "/.gc") #o700)
            (gascity-install-file
             (string-append directory "/.gc/site.toml") site #o600)
            (when genesis?
              (let ((status (gc-init directory)))
                (unless (or (zero? status)
                            (already-initialized? status))
                  (fail "gc init failed for city ~a (exit ~a)"
                        name (status:exit-val status))))
              ;; `gc init' renames the city after its directory in site.toml;
              ;; restore the declared identity.
              (gascity-install-file
               (string-append directory "/.gc/site.toml")
               site #o600))))
         cities)

        (let* ((lock-file (string-append registry ".lock"))
               (lock-port (open-file lock-file "a")))
          (chmod lock-file #o600)
          (flock (fileno lock-port) LOCK_EX)
          (let* ((current (read-file registry))
                 (merged (gascity-cities-toml-merge
                          current registry-entries))
                 (changed? (not (string=? current merged))))
            (when changed?
              (gascity-write-file-atomically registry merged #o600))
            (flock (fileno lock-port) LOCK_UN)
            (close-port lock-port)
            ;; Best effort; only a running supervisor reloads, and gc
            ;; finds its socket itself.
            (when changed?
              (false-if-exception
               (system* gc "supervisor" "reload")))))

        (gascity-install-file stamp-file manifest #o600)
        (log "provisioning complete")))

  ;; On every run, so imports match before the supervisor loads the city.
  ;; Not fatal: a failure only leaves that city down.
  (for-each (match-lambda
              ((directory _ _ install-packs? _ _)
               (when (and install-packs?
                          (file-exists?
                           (string-append directory "/city.toml")))
                 (gascity-sync-packs gc directory log))))
            cities))
