;;; activation.scm --- materialize the files of a Gas City supervisor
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
;;; The body of the activation program of a Gas City supervisor, kept out of
;;; `(r0man guix services gascity)' so the generated program can import it
;;; without pulling in the whole package graph.  The service computes the
;;; per-config data in `gascity-supervisor-activation-program' and calls
;;; `gascity-activate' with it.
;;;
;;; `files' and `rig-files' are converged to their declared entries; a
;;; running city whose files changed is re-synced and soft-reloaded.  When
;;; `chown?' is true (system activation, as root), root only creates the
;;; state and log directories and the provision log, then drops privileges
;;; to the service user before writing anything below the state directory,
;;; where the agents could plant symbolic links.
;;;
;;; Code:

(define-module (r0man guix services gascity activation)
  #:use-module (guix build utils)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix services gascity dolt-config)
  #:use-module (r0man guix services gascity runner)
  #:use-module (r0man guix services gascity script)
  #:use-module (srfi srfi-1)
  #:export (gascity-files-manifest
            gascity-reserved-destinations
            gascity-activate))

(define gascity-files-manifest
  ;; Relative to a city or rig root.
  ".gc/gascity-files.manifest")

(define gascity-pack-record
  ;; Relative to a city root: a copy of the pack.toml the service wrote.
  ".gc/gascity-pack.toml")

(define gascity-reserved-destinations
  ;; Paths below a city root the service writes itself.
  (list "city.toml" "pack.toml" ".gc/site.toml"
        gascity-pack-record gascity-files-manifest))

(define* (gascity-activate
          #:key
          user group (chown? #t)
          gc
          state-directory log-directory provision-log-file
          gc-home home-directory
          supervisor-toml
          dolt-config-file dolt-settings dolt-defaults
          cities
          environment)
  "Materialize the files of a Gas City supervisor.

USER and GROUP name the service account.  GC is the `gc' executable.
STATE-DIRECTORY, LOG-DIRECTORY, PROVISION-LOG-FILE, GC-HOME,
HOME-DIRECTORY and DOLT-CONFIG-FILE are absolute file names, resolved by
the caller.  SUPERVISOR-TOML and the per-city TOML strings are the file
contents.  DOLT-SETTINGS is the alist merged into the Dolt global
configuration, DOLT-DEFAULTS its default-only keys, and CITIES is a list of
(DIRECTORY SITE-TOML CITY-TOML PACK-TOML FILES RIG-FILES RIG-DIRECTORIES
INSTALL-PACKS? SOFT-RELOAD?) entries.  ENVIRONMENT is a thunk that sets up
the supervisor environment before GC runs.

When CHOWN? is true, root only creates the state and log directories and the
provision log, then drops privileges to USER before writing anything below
the state directory.  Otherwise everything is written as the current user."
  (define warn (gascity-user-logger user))

  (define (fatal fmt . args)
    (apply warn fmt args)
    (exit 1))

  ;;
  ;; The service user's part: everything below the state directory.
  ;;

  (define (ensure-directory directory)
    (mkdir-p directory)
    (chmod directory #o700))

  (define changed?
    ;; Whether a file of the current city changed; reset per city.
    #f)

  (define (install-file file content mode)
    (when (gascity-install-file file content mode)
      (set! changed? #t)))

  ;;
  ;; `files' and `rig-files': converge each root to its entries.
  ;;

  (define (file-type file)
    (let ((st (false-if-exception (lstat file))))
      (and st (stat:type st))))

  (define (directory? file)
    ;; Follows symbolic links, unlike `file-type'.
    (let ((st (stat file #f)))
      (and st (eq? 'directory (stat:type st)))))

  (define (file-bytes file)
    (call-with-input-file file get-bytevector-all #:binary #t))

  (define (converge-file file source)
    ;; Make FILE a copy of SOURCE, mode 0755 or 0644 after whether SOURCE is
    ;; executable, unless it already matches.
    (let ((mode (if (zero? (logand (stat:perms (stat source)) #o111))
                    #o644
                    #o755)))
      (case (file-type file)
        ((directory)
         (warn "~a is a directory; not replacing it" file))
        ((regular)
         (if (equal? (file-bytes file) (file-bytes source))
             (unless (= mode (stat:perms (stat file)))
               (chmod file mode)
               (set! changed? #t))
             (replace-file file source mode)))
        (else
         (replace-file file source mode)))))

  (define (replace-file file source mode)
    (let ((temporary (string-append file ".gascity-new")))
      (mkdir-p (dirname file))
      (when (file-type temporary)
        (delete-file temporary))
      (copy-file source temporary)
      (chmod temporary mode)
      (rename-file temporary file)
      (set! changed? #t)))

  (define (converge-symlink file target)
    (let ((type (file-type file)))
      (unless (and (eq? type 'symlink)
                   (string=? (readlink file) target))
        ;; A directory is left alone but still counts as a change.
        (set! changed? #t)
        (case type
          ((directory)
           (warn "~a is a directory; not replacing it" file))
          ((#f)
           (mkdir-p (dirname file))
           (symlink target file))
          (else
           (delete-file file)
           (symlink target file))))))

  (define (expand-entries entries)
    ;; Replace every directory source in ENTRIES by one entry per file below
    ;; it.
    (append-map
     (match-lambda
       ((destination 'symlink target)
        (list (list destination 'symlink target)))
       ((destination 'file source)
        (if (directory? source)
            (map (lambda (file)
                   (let ((relative (string-drop
                                    file
                                    (+ 1 (string-length source)))))
                     (list (if (string=? destination ".")
                               relative
                               (string-append destination "/"
                                              relative))
                           'file file)))
                 (find-files source #:stat stat))
            (list (list destination 'file source)))))
     entries))

  (define (reserved? entry)
    ;; A file of a directory source must not replace what the service
    ;; writes itself.
    (and (member (car entry) gascity-reserved-destinations)
         (begin
           (warn "not installing ~a over a file the service writes"
                 (car entry))
           #t)))

  (define (read-manifest file)
    ;; The manifest lives where the agents can write, so keep only entries
    ;; that cannot name a file outside the root.
    (if (file-exists? file)
        (filter gascity-relative-file-name?
                (string-split (call-with-input-file file
                                get-string-all
                                #:encoding "UTF-8")
                              #\newline))
        '()))

  (define (prune-directories directory root)
    (let loop ((directory directory))
      (when (and (string-prefix? (string-append root "/") directory)
                 (false-if-exception (rmdir directory)))
        (loop (dirname directory)))))

  (define (converge-root root entries)
    ;; Return the absolute file names of the removed entries.
    (let* ((expanded (remove reserved? (expand-entries entries)))
           (manifest (string-append root "/" gascity-files-manifest))
           (previous (read-manifest manifest))
           (current (sort (delete-duplicates (map car expanded))
                          string<?)))
      (for-each
       (match-lambda
         ((destination 'file source)
          (converge-file (string-append root "/" destination) source))
         ((destination 'symlink target)
          (converge-symlink (string-append root "/" destination)
                            target)))
       expanded)
      (let ((removed
             (filter-map
              (lambda (destination)
                (let ((file (string-append root "/" destination)))
                  (and (not (member destination current))
                       (memq (file-type file) '(regular symlink))
                       (begin
                         (delete-file file)
                         (set! changed? #t)
                         (warn "removed ~a (no longer declared)" file)
                         (prune-directories (dirname file) root)
                         file))))
              previous)))
        (cond
         ((pair? current)
          (mkdir-p (dirname manifest))
          (install-file manifest
                        (string-append (string-join current "\n")
                                       "\n")
                        #o600))
         ((file-exists? manifest)
          (delete-file manifest)))
        removed)))

  (define (remove-dangling-formula-links roots removed)
    ;; gc links `.beads/formulas/' entries to formula files; drop the links
    ;; to files this activation removed.
    (for-each
     (lambda (root)
       (let ((directory (string-append root "/.beads/formulas")))
         (when (directory? directory)
           (for-each
            (lambda (link)
              (when (and (eq? 'symlink (file-type link))
                         (not (file-exists? link))
                         (member (readlink link) removed))
                (delete-file link)
                (warn "removed dangling formula link ~a" link)))
            (find-files directory
                        (lambda (file stat)
                          (eq? 'symlink (stat:type stat))))))))
     roots))

  (define environment-ready? #f)

  (define (ensure-environment)
    (unless environment-ready?
      (environment)
      (set! environment-ready? #t)))

  (define (provisioned? directory)
    (file-exists? (string-append directory "/.gc/runtime")))

  (define (converge-pack directory pack-toml)
    ;; Install PACK-TOML as the pack.toml of the city in DIRECTORY and record
    ;; it.  When it is #f, retire the one an earlier generation recorded; any
    ;; other pack.toml belongs to gc or the user.
    (let ((file (string-append directory "/pack.toml"))
          (record (string-append directory "/" gascity-pack-record)))
      (cond
       (pack-toml
        (install-file file pack-toml #o600)
        (gascity-install-file record pack-toml #o600))
       ((file-type record)
        (cond
         ((not (file-type file)) #t)
         ((not (and (eq? 'regular (file-type file))
                    (eq? 'regular (file-type record))
                    (equal? (file-bytes file) (file-bytes record))))
          (warn "~a is no longer declared, but was changed since the service \
wrote it; leaving it alone" file))
         ((provisioned? directory)
          ;; gc init writes a pack.toml only at genesis, and without one the
          ;; city loses gc's builtin packs, so restore gc's default.
          (warn "~a is no longer declared; restoring gc's default" file)
          (install-file file
                        (string-append "[pack]\nname = "
                                       (gascity-toml-quote-string
                                        (basename directory))
                                       "\nschema = 2\n")
                        #o600)
          (ensure-environment)
          (gascity-add-builtin-imports gc directory warn))
         (else
          (warn "removed ~a (no longer declared)" file)
          (delete-file file)
          (set! changed? #t)))
        (delete-file record)))))

  (define (update-running-city directory install-packs? soft-reload?)
    ;; A soft reload keeps open sessions instead of draining them (the
    ;; session driving this reconfigure may be one of them).  A city that
    ;; was never provisioned is left to provisioning.
    (when (and changed?
               (provisioned? directory)
               (or install-packs? soft-reload?))
      (ensure-environment)
      (when install-packs?
        (gascity-sync-packs gc directory warn))
      (when soft-reload?
        (gascity-soft-reload gc directory warn))))

  (define (materialize)
    (ensure-directory gc-home)

    (install-file (string-append gc-home "/supervisor.toml")
                  supervisor-toml #o600)

    ;; Merge the declared keys into Dolt's global configuration, which Dolt
    ;; also writes to itself.
    ;; For the Home service this is the user's own ~/.dolt, so its mode is
    ;; left alone.
    (mkdir-p (dirname dolt-config-file))
    (gascity-install-json-object
     dolt-config-file dolt-settings warn
     #:keep-existing dolt-defaults
     #:mode #o600)

    (for-each
     (match-lambda
       ((directory site-toml city-toml pack-toml files rig-files
                   rig-directories install-packs? soft-reload?)
        (set! changed? #f)
        (ensure-directory directory)
        ;; site.toml first: the reload a new city.toml triggers must already
        ;; see the rig paths, and gc does not reload for a site.toml change.
        (ensure-directory (string-append directory "/.gc"))
        (install-file (string-append directory "/.gc/site.toml")
                      site-toml #o600)
        (install-file (string-append directory "/city.toml")
                      city-toml #o600)
        (converge-pack directory pack-toml)
        (let ((removed
               (append
                (converge-root directory files)
                (append-map (lambda (rig-directory)
                              (converge-root rig-directory rig-files))
                            rig-directories))))
          (remove-dangling-formula-links
           (cons directory rig-directories)
           removed))
        (update-running-city directory install-packs? soft-reload?)))
     cities))

  (if chown?
      (let ()
        ;; Root only touches root-owned paths here.
        (define account
          (or (getpwnam user)
              (fatal "no such user; not activating")))

        (define uid (passwd:uid account))

        (define gid
          (let ((entry (getgrnam group)))
            (if entry
                (group:gid entry)
                (fatal "no such group ~a; not activating" group))))

        (define (ensure-root-parents file)
          (let ((unsafe (gascity-unsafe-root-directory (dirname file))))
            (when unsafe
              (fatal "~a is not a root-owned, non-writable directory; \
refusing to manage ~a as root" unsafe file))))

        (define (secure-directory directory owner group mode)
          ;; Create DIRECTORY and set its owner and mode without following a
          ;; symbolic link.
          (ensure-root-parents directory)
          (match (false-if-exception (lstat directory))
            (#f (mkdir directory mode))
            ((= stat:type 'directory) #t)
            (st (fatal "~a is a ~a, not a directory; refusing to touch it"
                       directory (stat:type st))))
          (let ((fd (open-fdes directory
                               (logior O_RDONLY O_DIRECTORY
                                       O_NOFOLLOW O_CLOEXEC))))
            (chown fd owner group)
            (chmod fd mode)
            (close-fdes fd)))

        (define (as-service-user thunk)
          ;; Run THUNK in a child process as the service user, without
          ;; supplementary groups.
          (match (primitive-fork)
            (0
             (catch #t
               (lambda ()
                 (setgroups #())
                 (setgid gid)
                 (setuid uid)
                 (umask #o077)
                 (setenv "HOME" home-directory)
                 (thunk)
                 (primitive-exit 0))
               (lambda args
                 (format (current-error-port)
                         "gascity[~a]: activation failed: ~s~%"
                         user args)
                 (force-output (current-error-port))
                 (primitive-exit 1))))
            (pid
             (match (waitpid pid)
               ((_ . status)
                (unless (zero? status)
                  (fatal "activation as the service user failed (status ~a)"
                         status)))))))

        (secure-directory state-directory uid gid #o700)
        ;; Shepherd opens the supervisor log as root, following symbolic
        ;; links, so the service user must not own this.  It stays root's
        ;; group too: instances of different groups may share it, and each
        ;; log file below it carries its own ownership.
        (secure-directory log-directory 0 0 #o755)
        ;; Provisioning runs as the service user and appends to this log.
        (let ((fd (open-fdes provision-log-file
                             (logior O_WRONLY O_CREAT O_APPEND
                                     O_NOFOLLOW O_CLOEXEC)
                             #o640)))
          (chown fd uid gid)
          (chmod fd #o640)
          (close-fdes fd))
        (as-service-user materialize))
      (begin
        (ensure-directory state-directory)
        (ensure-directory log-directory)
        (ensure-directory gc-home)
        ;; The Home activation and the provision one-shot may both run this
        ;; program.  Closing the lock on exec keeps it from gc's children.
        (let ((lock (open-fdes (string-append gc-home
                                              "/.gascity-activation.lock")
                               (logior O_WRONLY O_CREAT O_NOFOLLOW O_CLOEXEC)
                               #o600)))
          (flock lock LOCK_EX)
          (materialize)
          (close-fdes lock)))))
