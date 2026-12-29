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
;;; exit code 2 of `gc init' counts as success.  A city that fails does not
;;; stop the others, and is tried again on the next run.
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
          (activate #f) environment cities)
  "Provision the cities of a Gas City supervisor.

USER names the service account, GC is the `gc' executable and GC-HOME its
home directory.  LOG-FILE receives the diagnostics, FAILURE-FILE is the
activation failure marker that stops provisioning while it exists, and
STAMP-FILE records the inputs of the last successful run.  ACTIVATE is a
thunk that runs the activation first, or #f.  ENVIRONMENT is a thunk that sets
up the supervisor environment before GC runs.  CITIES is a list of (DIRECTORY
SITE-TOML GENESIS? INSTALL-PACKS? REGISTER? NAME) entries.

For each enabled city this writes `.gc/site.toml' and runs `gc init', then
merges the cities into `<gc-home>/cities.toml' under its lock, reloading a
running supervisor when the registry changed, and re-syncs the imports of
`install-packs?' cities.  It needs network access only for `install-packs?'.

A city that fails is logged and skipped: it is not registered, though an entry
it already has is kept.  Exit with status 1 only when every city failed."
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

  (when activate
    (activate))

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

  (define (registry-entries existing failed)
    ;; The entries for CITIES.  A city in FAILED has only the entry the
    ;; registry text EXISTING holds for it, if any.
    (define registered (gascity-cities-toml-entries existing))
    (filter-map (match-lambda
                  ((and city (directory _ _ _ register? name))
                   (and register?
                        (if (memq city failed)
                            (assoc directory registered)
                            (cons directory name)))))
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
    (let* ((current (read-file registry))
           (entries (registry-entries current '())))
      (or (null? entries)
          (and (file-exists? registry)
               (string=? current
                         (gascity-cities-toml-merge current entries))))))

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

  ;; Derived from GC-HOME, where the registry lives.
  (define registry (string-append gc-home "/cities.toml"))

  (define manifest (provision-manifest))

  (define (initialize-city directory name)
    ;; Run `gc init' and return whether the city is initialized.
    (let ((status
           (apply
            system* gc "init"
            "--file"
            (string-append directory "/city.toml")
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
             (list directory)))))
      (or (zero? status)
          (already-initialized? status)
          (begin
            (log "gc init failed for city ~a (exit ~a)"
                 name (status:exit-val status))
            #f))))

  (define provision-city
    ;; Return whether the city was provisioned; never raise.
    (match-lambda
      ((directory site genesis? _ _ name)
       (define city-file (string-append directory "/city.toml"))
       (define site-file (string-append directory "/.gc/site.toml"))
       (catch #t
         (lambda ()
           (log "provisioning city ~a in ~a" name directory)
           (if (file-exists? city-file)
               (begin
                 (mkdir-p (dirname site-file))
                 (chmod (dirname site-file) #o700)
                 (gascity-install-file site-file site #o600)
                 (or (not genesis?)
                     (let ((initialized? (initialize-city directory name)))
                       ;; `gc init' renames the city after its directory in
                       ;; site.toml; restore the declared identity.
                       (gascity-install-file site-file site #o600)
                       initialized?)))
               (begin
                 (log "~a does not exist: the activation has not written the \
files of city ~a; reconfigure" city-file name)
                 #f)))
         (lambda args
           (log "provisioning city ~a failed: ~s" name args)
           #f)))))

  (define (update-registry failed)
    (let* ((lock-file (string-append registry ".lock"))
           (lock-port (open-file lock-file "a")))
      (chmod lock-file #o600)
      (flock (fileno lock-port) LOCK_EX)
      (let* ((current (read-file registry))
             (merged (gascity-cities-toml-merge
                      current (registry-entries current failed)))
             (changed? (not (string=? current merged))))
        (when changed?
          (gascity-write-file-atomically registry merged #o600))
        (flock (fileno lock-port) LOCK_UN)
        (close-port lock-port)
        ;; Best effort; only a running supervisor reloads, and gc
        ;; finds its socket itself.
        (when changed?
          (false-if-exception
           (system* gc "supervisor" "reload"))))))

  (define failed
    ;; The cities that could not be provisioned.
    (if (provision-complete? manifest)
        (begin
          (log "provisioning already complete for the current inputs; skipping")
          '())
        (let ((failed (remove provision-city cities)))
          (update-registry failed)
          (if (null? failed)
              (begin
                (gascity-install-file stamp-file manifest #o600)
                (log "provisioning complete"))
              (begin
                ;; Without a stamp the next run tries them again.
                (when (file-exists? stamp-file)
                  (delete-file stamp-file))
                (log "provisioning failed for ~a of ~a cities: ~a"
                     (length failed) (length cities)
                     (string-join (map last failed) ", "))))
          failed)))

  ;; On every run, so imports match before the supervisor loads the city.
  ;; Not fatal: a failure only leaves that city down.
  (for-each (match-lambda
              ((directory _ _ install-packs? _ _)
               (when (and install-packs?
                          (file-exists?
                           (string-append directory "/city.toml")))
                 (gascity-sync-packs gc directory log))))
            cities)

  (when (and (pair? cities)
             (= (length failed) (length cities)))
    (fail "no city could be provisioned; not starting the supervisor")))
