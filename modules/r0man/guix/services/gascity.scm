;;; gascity.scm --- Gas City service, root records and TOML documents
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
;;; The Gas City system service: the validation of its value, the activation
;;; and provision programs, the Shepherd services and the service type.  The
;;; records are in the modules below `(r0man guix services gascity records)';
;;; the supervisor, city and pack records and the `city.toml' and `pack.toml'
;;; document builders are in `(… records root)'.  This module re-exports them
;;; all, so importing it alone gives a record field for every key of
;;; `city.toml' and `pack.toml'.  The field types and the serializers stay in
;;; those modules and in `(r0man guix services gascity fields)'.
;;;
;;; Escape hatches for what the records do not cover:
;;;
;;;   - `extra-config', TOML IR nodes merged over the generated document: a
;;;     field at the same key replaces the generated one, tables merge;
;;;   - `extra-toml', a string or file-like appended verbatim, which can only
;;;     add whole new tables;
;;;   - `files' and `rig-files', `(destination . file-like)' pairs copied into
;;;     the city and rig directories at activation.
;;;
;;; Secrets must not appear literally in a record, the generated TOML,
;;; `files' or `environment-variables'; the document builders reject values
;;; that look like tokens.  Refer to them as `$VAR' and provide the values
;;; through `secrets-file'.
;;;
;;; Code:

(define-module (r0man guix services gascity)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services configuration)
  #:use-module ((gnu services) #:hide (delete))
  #:use-module (gnu services shepherd)
  #:use-module (gnu system accounts)
  #:use-module (gnu system shadow)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module (r0man guix packages task-management)
  #:use-module (r0man guix services gascity activation)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records)
  #:use-module (r0man guix services gascity records operations)
  #:use-module (r0man guix services gascity records services)
  #:use-module (r0man guix services gascity records root)
  #:use-module (r0man guix services gascity script)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-34)
  #:export (gascity-git-config-text
            gascity-symlink
            gascity-symlink?
            gascity-symlink-target
            gascity-service-config
            gascity-service-type
            gascity-supervisor-configurations
            gascity-supervisor-provision
            gascity-supervisor-shepherd-service-name
            gascity-supervisor-shepherd-services
            gascity-supervisor-profile
            gascity-supervisor-id-suffix
            gascity-supervisor-user
            gascity-supervisor-group
            gascity-supervisor-state-directory
            gascity-supervisor-home-directory
            gascity-supervisor-log-directory
            gascity-supervisor-gc-home
            gascity-supervisor-bind
            gascity-supervisor-port
            gascity-supervisor-secrets-file
            gascity-supervisor-dolt-user-name
            gascity-supervisor-dolt-user-email
            gascity-supervisor-dolt-config-file
            gascity-supervisor-dolt-settings
            gascity-supervisor-dolt-defaults
            gascity-supervisor-log-file
            gascity-supervisor-static-environment
            gascity-supervisor-environment
            gascity-city-directory
            gascity-city-site->toml-string
            gascity-supervisor-activation-program
            gascity-supervisor-activation-failure-file
            gascity-supervisor-activation-gexp
            gascity-supervisor-provision-program
            gascity-supervisor-provision-stamp-file
            gascity-supervisor-program
            gascity-supervisor-command
            gascity-supervisor-stop-command
            gascity-supervisor-stop
            gascity-supervisor-stop-all-action
            gascity-supervisor-gc-action
            gascity-supervisor-provision-action
            gascity-home-file-name
            gascity-state-home-file-name
            gascity-file-name-append
            gascity-file-name->gexp)
  #:re-export (gascity-set?
               gascity-secret-value?
               gascity-sanitize-and-validate))

;; The records and document builders, without the field types and serializers.
(gascity-re-export! '((r0man guix services gascity records)
                      (r0man guix services gascity records operations)
                      (r0man guix services gascity records services)
                      (r0man guix services gascity records root))
                    gascity-public-name?)


;;;
;;; System service type and lifecycle.
;;;
;;; The value of `gascity-service-type' is a list of
;;; <gascity-supervisor-configuration> records, one per supervisor process.
;;; Gas City isolates supervisors by `GC_HOME', so instances must not share a
;;; `gc-home' or an effective bind address and port.  Enabled cities must not
;;; share a directory anywhere in the service, and enabled cities of
;;; supervisors running as the same user must not share an effective tmux
;;; socket.  Paths are compared lexically after normalizing repeated slashes,
;;; `.` and `..` components and trailing slashes; symbolic links are not
;;; resolved.
;;;
;;; Each instance is a Shepherd service running `gc supervisor run' plus a
;;; one-shot provision service that runs genesis, fetches packs and updates
;;; the registry as the service user (activation runs as root).  Shepherd
;;; re-runs that one-shot whenever the supervisor starts, so the provision
;;; program skips its work when a stamp shows its inputs are unchanged.

(define %gascity-user
  ;; The account every instance runs as, unless it overrides `user'.
  "gascity")

(define %gascity-group
  "gascity")

(define %gascity-state-directory
  ;; The account's home, and the parent of the derived city directories.
  "/var/lib/gascity")

(define %gascity-log-directory
  "/var/log/gascity")

(define %gascity-default-bind
  ;; The address the API listens on when neither the instance nor its
  ;; settings sets one.
  "127.0.0.1")

(define %gascity-default-port
  ;; The API port a lone instance binds; Gas City resolves any `<= 0' value to
  ;; it, so it is never "disabled" and a second instance must set its own.
  8372)

(define %gascity-default-dolt-user-name
  ;; `gc init' fails without a Dolt commit identity; this is the fallback.
  "Gas City")

(define %gascity-default-dolt-user-email
  "gascity@localhost")


;;;
;;; File names resolved where the service runs.
;;;
;;; A Home environment may be built by another account than the one it runs
;;; for (root, `guix deploy'), so the Home service's default paths are
;;; resolved at runtime: a base (the account's home directory from its passwd
;;; entry, or its XDG state directory) plus a suffix.  The passwd entry is
;;; used rather than $HOME because the generated programs set HOME
;;; themselves.  The record is defined in `(r0man guix services gascity
;;; records root)', whose path fields accept it.

(define (gascity-runtime-file-name-display name)
  "Return a human-readable rendering of the runtime file name NAME, such as
`~/.gc' or `$XDG_STATE_HOME/gascity'."
  (string-append (case (gascity-runtime-file-name-base name)
                   ((home) "~")
                   ((state-home) "$XDG_STATE_HOME"))
                 (gascity-runtime-file-name-suffix name)))

(set-record-type-printer! <gascity-runtime-file-name>
  (lambda (name port)
    (format port "#<gascity-runtime-file-name ~a>"
            (gascity-runtime-file-name-display name))))

(define (gascity-runtime-file-name-suffix-for who name)
  (unless (and (string? name)
               (not (string-prefix? "/" name)))
    (raise (formatted-message
            (G_ "~a: expected a file name relative to the base directory, \
got ~s")
            who name)))
  (if (string-null? name) "" (string-append "/" name)))

(define* (gascity-home-file-name #:optional (name ""))
  "Return the file name NAME below the home directory of the account the
service runs as, resolved where the service runs rather than when it is
built.  NAME is relative; the empty string stands for the home directory
itself.  Only the Home service accepts such a file name."
  (make-gascity-runtime-file-name
   'home (gascity-runtime-file-name-suffix-for 'gascity-home-file-name name)))

(define* (gascity-state-home-file-name #:optional (name ""))
  "Return the file name NAME below the XDG state directory of the account the
service runs as ($XDG_STATE_HOME, or ~/.local/state), resolved where the
service runs rather than when it is built.  NAME is relative; the empty
string stands for the state directory itself.  Only the Home service accepts
such a file name."
  (make-gascity-runtime-file-name
   'state-home
   (gascity-runtime-file-name-suffix-for 'gascity-state-home-file-name name)))

(define (gascity-file-name-append name . parts)
  "Return the file name NAME, a string or a runtime file name, with the
strings PARTS appended, of the same kind as NAME."
  (if (gascity-runtime-file-name? name)
      (make-gascity-runtime-file-name
       (gascity-runtime-file-name-base name)
       (apply string-append (gascity-runtime-file-name-suffix name) parts))
      (apply string-append name parts)))

(define (gascity-normalize-absolute-file-name path)
  "Return PATH, an absolute file name string, normalized lexically for
comparison: repeated slashes and `.' components are dropped, `..' removes the
preceding component but never escapes above `/`, and a trailing slash is
dropped except for `/` itself.  Symbolic links are not resolved."
  (let loop ((components (string-split path #\/))
             (normalized '()))
    (cond
     ((null? components)
      (if (null? normalized)
          "/"
          (string-append "/" (string-join (reverse normalized) "/"))))
     ((member (car components) '("" "."))
      (loop (cdr components) normalized))
     ((string=? ".." (car components))
      (loop (cdr components)
            (if (null? normalized) '() (cdr normalized))))
     (else
      (loop (cdr components)
            (cons (car components) normalized))))))

(define (gascity-normalize-file-name name)
  "Return NAME, an absolute file name string or a runtime file name,
normalized lexically for comparison.  The base of a runtime file name counts
as its root, so a suffix cannot escape above it.  Symbolic links are not
resolved: the comparison is lexical."
  (if (gascity-runtime-file-name? name)
      (let* ((base (gascity-runtime-file-name-base name))
             (suffix (gascity-runtime-file-name-suffix name))
             (normalized (if (string-null? suffix)
                             ""
                             (let ((path (gascity-normalize-absolute-file-name
                                          suffix)))
                               (if (string=? path "/") "" path)))))
        (make-gascity-runtime-file-name base normalized))
      (gascity-normalize-absolute-file-name name)))

(define (gascity-file-name-key name)
  "Return a string that identifies the file name NAME, a string or a runtime
file name, for comparisons and messages.  Aliases that differ only in
repeated slashes, `.', `..' or a trailing slash have the same key.  The key
keeps the human-readable display of a runtime file name; symbolic links are
not resolved."
  (let ((name (gascity-normalize-file-name name)))
    (if (gascity-runtime-file-name? name)
        (gascity-runtime-file-name-display name)
        name)))

(define %gascity-runtime-home
  ;; Guile core only: this runs in Shepherd as well as in the programs.
  #~(passwd:dir (getpwuid (getuid))))

(define %gascity-runtime-state-home
  #~(let ((state (getenv "XDG_STATE_HOME")))
      (if (and state (string-prefix? "/" state))
          state
          (string-append #$%gascity-runtime-home "/.local/state"))))

(define (gascity-file-name->gexp name)
  "Return what a gexp should splice for the file name NAME: NAME itself when
it is not a runtime file name, otherwise a gexp that resolves it where it is
evaluated."
  (if (gascity-runtime-file-name? name)
      (let ((base (case (gascity-runtime-file-name-base name)
                    ((home) %gascity-runtime-home)
                    ((state-home) %gascity-runtime-state-home)))
            (suffix (gascity-runtime-file-name-suffix name)))
        (if (string-null? suffix)
            base
            #~(string-append #$base #$suffix)))
      name))

(define (gascity-uses-state-home? name)
  "Return #t when NAME is a runtime file name below the XDG state
directory."
  (and (gascity-runtime-file-name? name)
       (eq? 'state-home (gascity-runtime-file-name-base name))))

(define (gascity-supervisor-user config)
  "Return the user name the supervisor instance CONFIG runs as."
  (let ((user (gascity-supervisor-configuration-user config)))
    (if (toml-unset? user) %gascity-user user)))

(define (gascity-supervisor-user-name config)
  "Return the name of the user the supervisor instance CONFIG runs as, for
the programs and the environment the service generates: a string, or, for a
`user' of `current' (the Home service), a gexp that looks up the name of the
running process's uid."
  (let ((user (gascity-supervisor-user config)))
    (if (eq? user 'current)
        #~(passwd:name (getpwuid (getuid)))
        user)))

(define (gascity-supervisor-group config)
  "Return the group name the supervisor instance CONFIG runs as."
  (let ((group (gascity-supervisor-configuration-group config)))
    (if (toml-unset? group) %gascity-group group)))

(define (gascity-supervisor-state-directory config)
  "Return the state directory of the supervisor instance CONFIG, the home of
its account and the parent of its derived city directories."
  (let ((directory (gascity-supervisor-configuration-state-directory config)))
    (if (toml-unset? directory) %gascity-state-directory directory)))

(define (gascity-supervisor-home-directory config)
  "Return the HOME of the supervisor instance CONFIG, the home of the account
it runs as: the state directory for the system service, the user's own home
for the Home service (a `user' of `current')."
  (if (eq? (gascity-supervisor-configuration-user config) 'current)
      (gascity-home-file-name)
      (gascity-supervisor-state-directory config)))

(define (gascity-supervisor-log-directory config)
  "Return the log directory of the supervisor instance CONFIG."
  (let ((directory (gascity-supervisor-configuration-log-directory config)))
    (if (toml-unset? directory) %gascity-log-directory directory)))

(define (gascity-supervisor-gc-home config)
  "Return the GC_HOME of the supervisor instance CONFIG: its `gc-home' field,
`<state-directory>/.gc' otherwise.  The registry, settings, control socket
and instance lock all live under it."
  (let ((home (gascity-supervisor-configuration-gc-home config)))
    (if (toml-unset? home)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/.gc")
        home)))

(define (gascity-supervisor-bind config)
  "Return the API bind address of the supervisor instance CONFIG: its `bind'
field, falling back to the bind of its settings record, or \"127.0.0.1\".  A
settings bind that is unset or blank counts as absent, as Gas City defaults a
blank bind to 127.0.0.1."
  (let ((bind (gascity-supervisor-configuration-bind config)))
    (if (toml-unset? bind)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (toml-unset? settings)
              %gascity-default-bind
              (let ((settings-bind
                     (gascity-supervisor-settings-configuration-bind settings)))
                (if (gascity-blank? settings-bind)
                    %gascity-default-bind
                    settings-bind))))
        bind)))

(define (gascity-supervisor-port config)
  "Return the API port the supervisor instance CONFIG binds (an integer), or
`unset': its `port' field, falling back to the port of its settings record.  A
settings port `<= 0' counts as unset, as Gas City resolves it to the default."
  (let ((port (gascity-supervisor-configuration-port config)))
    (if (toml-unset? port)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (toml-unset? settings)
              'unset
              (let ((settings-port
                     (gascity-supervisor-settings-configuration-port settings)))
                (if (or (toml-unset? settings-port) (<= settings-port 0))
                    'unset
                    settings-port))))
        port)))

(define (gascity-supervisor-secrets-file config)
  "Return the dotenv file the supervisor instance CONFIG loads into its
environment, `<gc-home>/secrets.env' by default.  The file holds the values
of the `$VAR' references of the generated TOML and is read only at runtime,
so it never enters the store."
  (let ((file (gascity-supervisor-configuration-secrets-file config)))
    (if (toml-unset? file)
        (gascity-file-name-append (gascity-supervisor-gc-home config)
                                  "/secrets.env")
        file)))

(define (gascity-supervisor-dolt-user-name config)
  "Return the effective Dolt `user.name' of the supervisor instance CONFIG:
the `user-name' of its `dolt' record, or the default identity when
unset."
  (let ((name (gascity-supervisor-dolt-configuration-user-name
               (gascity-supervisor-configuration-dolt config))))
    (if (toml-unset? name) %gascity-default-dolt-user-name name)))

(define (gascity-supervisor-dolt-user-email config)
  "Return the effective Dolt `user.email' of the supervisor instance CONFIG:
the `user-email' of its `dolt' record, or the default identity when
unset."
  (let ((email (gascity-supervisor-dolt-configuration-user-email
                (gascity-supervisor-configuration-dolt config))))
    (if (toml-unset? email) %gascity-default-dolt-user-email email)))

(define (gascity-supervisor-dolt-config-file config)
  "Return the path of the Dolt global configuration file of the supervisor
instance CONFIG: `$HOME/.dolt/config_global.json', where Dolt looks for it."
  (gascity-file-name-append (gascity-supervisor-home-directory config)
                            "/.dolt/config_global.json"))

(define (gascity-supervisor-dolt-settings config)
  "Return what the activation merges into the Dolt global configuration file
of the supervisor instance CONFIG, as an alist of `config_global.json' keys
and values: the identity, then the `extra-settings' of its `dolt' record."
  `(("user.name" . ,(gascity-supervisor-dolt-user-name config))
    ("user.email" . ,(gascity-supervisor-dolt-user-email config))
    ,@(gascity-supervisor-dolt-configuration-extra-settings
       (gascity-supervisor-configuration-dolt config))))

(define (gascity-supervisor-dolt-defaults config)
  "Return the keys of `gascity-supervisor-dolt-settings' that are only
defaults for the supervisor instance CONFIG, i.e. the identity fields left
unset: the activation sets them only when `config_global.json' has no value
yet, while every other key is always set."
  (let ((dolt (gascity-supervisor-configuration-dolt config)))
    (append
     (if (toml-unset? (gascity-supervisor-dolt-configuration-user-name dolt))
         '("user.name")
         '())
     (if (toml-unset? (gascity-supervisor-dolt-configuration-user-email dolt))
         '("user.email")
         '()))))

(define (gascity-supervisor-id-suffix config)
  "Return the suffix that tells the names of the supervisor instance CONFIG
apart from those of other instances: `-ID' when it has an id, the empty
string otherwise."
  (let ((id (gascity-supervisor-configuration-id config)))
    (if (toml-unset? id) "" (string-append "-" id))))

(define (gascity-supervisor-log-directory-file config extension)
  "Return `<log-directory>/supervisor<id-suffix>EXTENSION' for the supervisor
instance CONFIG."
  (gascity-file-name-append (gascity-supervisor-log-directory config)
                            "/supervisor"
                            (gascity-supervisor-id-suffix config)
                            extension))

(define (gascity-supervisor-log-file config)
  "Return the log file of the supervisor instance CONFIG, named after its id."
  (gascity-supervisor-log-directory-file config ".log"))

(define (gascity-city-directory config city)
  "Return the directory of CITY under the supervisor instance CONFIG: its
`directory' field, `<state-directory>/<name>' otherwise."
  (let ((directory (gascity-city-configuration-directory city)))
    (if (toml-unset? directory)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/" (gascity-city-configuration-name city))
        directory)))

(define (gascity-city-effective-socket city)
  "Return the tmux socket name of CITY: its `[session].socket' when that is
set to a non-blank string, its name otherwise."
  (let ((session (gascity-city-configuration-session city)))
    (if (toml-unset? session)
        (gascity-city-configuration-name city)
        (let ((socket (gascity-session-configuration-socket session)))
          (if (gascity-blank? socket)
              (gascity-city-configuration-name city)
              socket)))))

(define* (gascity-supervisor-service-symbol base config #:key home?)
  "Return the Shepherd service name BASE of the supervisor instance CONFIG,
suffixed with its id and, with HOME?, prefixed with `home-'."
  (string->symbol (string-append (if home? "home-" "") base
                                 (gascity-supervisor-id-suffix config))))

(define* (gascity-supervisor-provision config #:key home?)
  "Return the Shepherd service name of the provision one-shot of the
supervisor instance CONFIG: `gascity-provision' (`home-gascity-provision'
with HOME?), suffixed with its id."
  (gascity-supervisor-service-symbol "gascity-provision" config #:home? home?))

(define* (gascity-supervisor-shepherd-service-name config #:key home?)
  "Return the Shepherd service name of the supervisor instance CONFIG:
`gascity-supervisor' (`home-gascity-supervisor' with HOME?), suffixed with
its id."
  (gascity-supervisor-service-symbol "gascity-supervisor" config #:home? home?))

(define (gascity-supervisor-cities config)
  "Return the enabled cities of the supervisor instance CONFIG."
  (filter gascity-city-configuration-enabled?
          (gascity-supervisor-configuration-cities config)))


;;;
;;; `files' and `rig-files' entries.
;;;
;;; Each entry is `(DESTINATION . SOURCE)'.  SOURCE is a file-like object or
;;; an absolute file name (a file, or a directory installed below
;;; DESTINATION), or a `gascity-symlink'.  The activation records what it
;;; installed in a manifest and removes what a later generation drops.

(define-record-type <gascity-symlink>
  (gascity-symlink target)
  gascity-symlink?
  ;; A string, or a file-like object or `file-append' lowering to a file name.
  (target gascity-symlink-target))

;; Defined in `(r0man guix services gascity activation)' so the validation
;; here and the activation program share one list.
(define %gascity-files-manifest gascity-files-manifest)

(define %gascity-reserved-destinations gascity-reserved-destinations)

(define (gascity-valid-destination? destination)
  "Return true when DESTINATION is `.' (the root itself, for a directory
source) or a non-empty relative file name whose components are neither empty,
`.' nor `..', so it cannot escape its root."
  (or (equal? destination ".")
      (gascity-relative-file-name? destination)))

(define-syntax-rule (invalid message argument ...)
  "Raise a `formatted-message' with the (G_ ...) form MESSAGE."
  (raise (formatted-message message argument ...)))

(define (gascity-check-distinct items key refuse)
  "Unless the keys KEY returns for ITEMS are distinct, call REFUSE with the
first repeated key and the items that have it, in order."
  (let ((duplicates (gascity-find-duplicates (map key items))))
    (unless (null? duplicates)
      (apply refuse (car duplicates)
             (filter (lambda (item) (equal? (car duplicates) (key item)))
                     items)))))

(define (gascity-validate-files city field entries)
  "Raise a `formatted-message' unless ENTRIES, the FIELD (`files' or
`rig-files') of CITY, is a list of (DESTINATION . SOURCE) pairs with valid,
distinct, non-reserved destinations and a file-like, absolute file name or
`gascity-symlink' source."
  (define name (gascity-city-configuration-name city))
  (for-each
   (lambda (entry)
     (let ((destination (car entry))
           (source (cdr entry)))
       (unless (gascity-valid-destination? destination)
         (invalid (G_ "gascity: city ~s: '~a' destination ~s must be \".\" or \
a relative file name without empty, '.' or '..' components")
                  name field destination))
       (when (member destination %gascity-reserved-destinations)
         (invalid (G_ "gascity: city ~s: '~a' destination ~s is written by the \
service itself")
                  name field destination))
       (unless (or (file-like? source)
                   (gexp? source)
                   (and (string? source) (string-prefix? "/" source))
                   (and (gascity-symlink? source)
                        (let ((target (gascity-symlink-target source)))
                          (or (and (string? target)
                                   (not (string-null? target)))
                              (file-like? target)
                              (gexp? target)))))
         (invalid (G_ "gascity: city ~s: '~a' source for ~s must be a \
file-like object, an absolute file name or a gascity-symlink, got ~s")
                  name field destination source))))
   entries)
  (gascity-check-distinct
   entries car
   (lambda (destination . _)
     (invalid (G_ "gascity: city ~s: '~a' declares ~s more than once")
              name field destination))))

(define (gascity-files-entry->gexp entry)
  "Return a gexp lowering to the (DESTINATION KIND SOURCE) list the
activation program installs for ENTRY, a `files'/`rig-files' pair."
  (let ((destination (car entry))
        (source (cdr entry)))
    (if (gascity-symlink? source)
        #~(list #$destination 'symlink #$(gascity-symlink-target source))
        #~(list #$destination 'file #$source))))


;;;
;;; Validation and normalization.
;;;

(define %gascity-id-char-set
  ;; Characters allowed in a supervisor id: it becomes a Shepherd service
  ;; name, part of the log file name and part of the gc-home socket path.
  (char-set-intersection char-set:ascii
                         (char-set-union char-set:letter+digit
                                         (string->char-set "._-"))))

(define (gascity-valid-id? id)
  (and (string? id)
       (not (string-null? id))
       (string-every %gascity-id-char-set id)))

(define (gascity-describe-value value)
  "Return a short description of VALUE for an error message: the type of a
record instead of all its fields (a city record prints as hundreds of
characters), the first elements of a list, and anything else as `write'
shows it, cut at 60 characters."
  (cond
   ((and (record? value)
         (not (file-like? value)))
    (format #f "a ~a record"
            (record-type-name (record-type-descriptor value))))
   ((and (list? value) (pair? value))
    (string-append
     "a list of "
     (string-join (map gascity-describe-value (take value (min 3 (length value))))
                  ", ")
     (if (> (length value) 3) ", ..." "")))
   (else
    (let ((text (format #f "~s" value)))
      (if (> (string-length text) 60)
          (string-append (string-take text 57) "...")
          text)))))

(define* (gascity-supervisor-configurations value
                                            #:key (runtime-file-names? #f))
  "Return the normalized list of <gascity-supervisor-configuration> records
the service VALUE stands for, validating it and filling in derived values.
The path fields may hold runtime file names (see `gascity-home-file-name')
only when RUNTIME-FILE-NAMES? is true, which is what the Home service passes.

Raise a `formatted-message' when VALUE is not a list of records, when an id
is invalid or two instances would provide the same Shepherd service, when a
multi-instance service leaves an effective `port' implicit, when two
instances share a `gc-home' or an effective `(bind, port)', when the system
activation would refuse a state or log directory, when two enabled cities
share a directory, or when two enabled cities of supervisors running as the
same user share an effective tmux socket.  Paths are compared lexically
after normalizing repeated slashes, `.` and `..` components and trailing
slashes; symbolic links are not resolved.  A lone instance defaults to
port 8372; blank settings binds and non-positive settings ports count as
unset."
  (unless (and (list? value)
               (every gascity-supervisor-configuration? value))
    (invalid (G_ "gascity: the service value must be a list of \
<gascity-supervisor-configuration> records, got ~a; write (list \
(gascity-supervisor-configuration ...)) or use gascity-service-config")
             (gascity-describe-value value)))

  (define configs
    (map (lambda (config)
           (let ((id (gascity-supervisor-configuration-id config)))
             (unless (or (toml-unset? id) (gascity-valid-id? id))
               (invalid (G_ "gascity: invalid supervisor id ~s (expected a \
non-empty string of letters, digits, '.', '_', and '-')")
                        id))
             (gascity-supervisor-configuration
              (inherit config)
              (id (if (toml-unset? id) 'unset id)))))
         value))

  (define normalized
    (if (= (length configs) 1)
        (let ((config (car configs)))
          (if (toml-unset? (gascity-supervisor-port config))
              (list (gascity-supervisor-configuration
                     (inherit config) (port %gascity-default-port)))
              configs))
        (begin
          (for-each
           (lambda (config)
             (when (toml-unset? (gascity-supervisor-port config))
               (invalid (G_ "gascity: every supervisor instance must set \
'port' explicitly when the service has more than one; ~a does not")
                        (gascity-supervisor-provision config))))
           configs)
          configs)))

  (for-each (lambda (config)
              (gascity-validate-supervisor
               config #:runtime-file-names? runtime-file-names?))
            normalized)

  (gascity-check-distinct
   normalized gascity-supervisor-provision
   (lambda (provision . _)
     (invalid (G_ "gascity: more than one supervisor instance would provide \
the Shepherd service '~a'; give each instance a distinct 'id'")
              provision)))

  (gascity-check-distinct
   normalized (compose gascity-file-name-key gascity-supervisor-gc-home)
   (lambda (gc-home . _)
     (invalid (G_ "gascity: more than one supervisor instance uses 'gc-home' \
~s; each instance needs its own gc-home so it has its own socket and lock")
              gc-home)))

  (gascity-check-distinct
   normalized
   (lambda (config)
     (cons (gascity-supervisor-bind config) (gascity-supervisor-port config)))
   (lambda (listener . _)
     (invalid (G_ "gascity: more than one supervisor instance binds \
~a:~a; each instance needs a distinct (bind, port)")
              (car listener) (cdr listener))))

  ;; The Home activation has no root step, which these rules are about.
  (unless runtime-file-names?
    (gascity-validate-directories normalized))
  (gascity-validate-enabled-cities normalized)

  normalized)

(define (gascity-validate-directories configs)
  "Raise a `formatted-message' when the system activation could not manage the
state and log directories of the supervisor instances CONFIGS.  It gives each
state directory to the user of its instance, and refuses, as root, to manage
a directory below one that root does not own."
  (define name gascity-supervisor-shepherd-service-name)
  (define user gascity-supervisor-user)
  (define state-directory
    (compose gascity-file-name-key gascity-supervisor-state-directory))
  (define log-directory
    (compose gascity-file-name-key gascity-supervisor-log-directory))

  (define (below? directory parent)
    (string-prefix? (string-append parent "/") directory))

  (define (refuse-inside field directory config owner)
    (invalid (G_ "gascity: the '~a' ~s of ~a lies in the 'state-directory' \
~s of ~a, which belongs to the user ~a, so root refuses to manage it; set \
'~a' to a directory outside it")
             field directory (name config)
             (state-directory owner) (name owner) (user owner)
             field))

  (define (check config owner)
    (let ((state (state-directory config))
          (log (log-directory config))
          (owned (state-directory owner)))
      (when (and (string=? state owned)
                 (not (string=? (user config) (user owner))))
        (invalid (G_ "gascity: ~a and ~a run as different users (~a and ~a) \
but share the 'state-directory' ~s, which belongs to one user; set a distinct \
'state-directory' for each")
                 (name owner) (name config) (user owner) (user config)
                 owned))
      ;; What belongs to a supervisor that runs as root is root's.
      (unless (string=? "root" (user config) (user owner))
        (when (below? state owned)
          (refuse-inside 'state-directory state config owner))
        (when (or (string=? log owned) (below? log owned))
          (refuse-inside 'log-directory log config owner)))))

  (for-each (lambda (owner)
              (for-each (lambda (config) (check config owner)) configs))
            configs))

(define (gascity-validate-enabled-cities configs)
  "Raise a `formatted-message' when two enabled cities of the supervisor
instances CONFIGS share a directory, a rig, or the tmux socket of one user."
  ;; The checks below work on (CONFIG . CITY) pairs.
  (define cities
    (append-map (lambda (config)
                  (map (lambda (city) (cons config city))
                       (gascity-supervisor-cities config)))
                configs))

  (define (supervisor-name entry)
    (gascity-supervisor-shepherd-service-name (car entry)))

  (define (city-name entry)
    (gascity-city-configuration-name (cdr entry)))

  (gascity-check-distinct
   cities
   (lambda (entry)
     (gascity-file-name-key
      (gascity-city-directory (car entry) (cdr entry))))
   (lambda (directory first second . _)
     (invalid (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
share the directory ~s; each enabled city needs its own directory")
              (city-name first) (supervisor-name first)
              (city-name second) (supervisor-name second)
              directory)))

  (gascity-check-distinct
   cities
   (lambda (entry)
     (cons (gascity-supervisor-user (car entry))
           (gascity-city-effective-socket (cdr entry))))
   (lambda (user+socket first second . _)
     (invalid (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
run as the same user (~a) and would share the tmux socket ~s; set a distinct \
[session].socket or city name")
              (city-name first) (supervisor-name first)
              (city-name second) (supervisor-name second)
              (if (eq? 'current (car user+socket))
                  "the current user"
                  (car user+socket))
              (cdr user+socket))))

  ;; Each city converges the files of its rigs, so two cities sharing a
  ;; rig would keep deleting each other's files.
  (gascity-check-distinct
   (append-map (lambda (entry)
                 (let ((rigs (gascity-city-configuration-rigs (cdr entry))))
                   (filter-map (lambda (rig)
                                 (let ((path (gascity-rig-configuration-path
                                              rig)))
                                   (and (not (toml-unset? path))
                                        (cons path entry))))
                               (if (toml-unset? rigs) '() rigs))))
               cities)
   (compose gascity-file-name-key car)
   (lambda (path first second . _)
     (let ((first (cdr first))
           (second (cdr second)))
       (invalid (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
share the rig ~s; a rig belongs to one city")
                (city-name first) (supervisor-name first)
                (city-name second) (supervisor-name second)
                path)))))

(define %gascity-privileged-groups
  ;; Groups that hand their members root, devices or other users' data.  The
  ;; agents run anything their account can, so a Gas City account never
  ;; joins one.
  '("root" "wheel" "sudo" "docker" "libvirt" "kvm" "video" "input" "netdev"
    "disk"))

(define %gascity-reserved-environment-variables
  ;; Variables `environment-variables' may not set, with the field that
  ;; controls each instead.
  '(("HOME" . "the account's home (for the system service, \
'state-directory')")
    ("GC_HOME" . "'gc-home'")
    ("PATH" . "'packages' and 'path-directories'")
    ("GIT_CONFIG_GLOBAL" . "'git-config'")
    ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"
     . "'preserve-sessions-on-stop?'")))

(define (gascity-environment-variable-name entry)
  "Return the name of ENTRY, a `NAME=value' string."
  (substring entry 0 (string-index entry #\=)))

(define %gascity-city-name-start-char-set
  ;; ASCII letters and digits.
  (char-set-intersection char-set:ascii char-set:letter+digit))

(define (gascity-city-name? name)
  "Return #t when NAME can be the registry name of a city and the last
component of its default directory: a non-empty string matching
^[a-zA-Z0-9][a-zA-Z0-9._-]*$."
  (and (string? name)
       (not (string-null? name))
       (char-set-contains? %gascity-city-name-start-char-set
                           (string-ref name 0))
       (string-every %gascity-id-char-set name)))

(define (gascity-validate-supervisor-dolt supervisor dolt)
  "Raise a `formatted-message' when the `extra-settings' of DOLT, the
<gascity-supervisor-dolt-configuration> of the supervisor instance named
SUPERVISOR, has a key twice or sets an identity key."
  (let ((settings (gascity-supervisor-dolt-configuration-extra-settings
                   dolt)))
    (for-each
     (lambda (entry)
       (when (member (car entry) '("user.name" "user.email"))
         (invalid (G_ "gascity: ~a: dolt: field 'extra-settings' may \
not set ~s; use the field '~a' of the record instead")
                  supervisor (car entry)
                  (if (string=? (car entry) "user.name")
                      'user-name
                      'user-email))))
     settings)
    (gascity-check-distinct
     settings car
     (lambda (key . _)
       (invalid (G_ "gascity: ~a: dolt: field 'extra-settings' has \
the key ~s more than once")
                supervisor key)))))

(define* (gascity-validate-supervisor config #:key (runtime-file-names? #f))
  "Raise a `formatted-message' unless the supervisor instance CONFIG and its
cities are well formed beyond the field types the records check.  The path
fields may be runtime file names only when RUNTIME-FILE-NAMES? is true, and
`user' may be `current' only then.  The `city.toml' and `pack.toml' fields
are left to the TOML emitter."
  (define name (gascity-supervisor-shepherd-service-name config))

  (let* ((settings (gascity-supervisor-configuration-settings config))
         (port (if (toml-unset? settings)
                   'unset
                   (gascity-supervisor-settings-configuration-port settings))))
    (unless (toml-unset? port)
      (when (> port 65535)
        (invalid (G_ "gascity: ~a: the settings port ~a is out of range; a \
port is an integer from 1 to 65535 (a value <= 0 means the default)")
                 name port))))

  ;; What only the Home service may use.
  (unless runtime-file-names?
    (when (eq? 'current (gascity-supervisor-configuration-user config))
      (invalid (G_ "gascity: ~a: 'user' must be a user name, got current")
               name))
    (for-each
     (lambda (field value)
       (when (gascity-runtime-file-name? value)
         (invalid (G_ "gascity: ~a: '~a' must be an absolute file name, got ~a")
                  name field (gascity-file-name-key value))))
     '(gc-home state-directory log-directory secrets-file)
     (list (gascity-supervisor-configuration-gc-home config)
           (gascity-supervisor-configuration-state-directory config)
           (gascity-supervisor-configuration-log-directory config)
           (gascity-supervisor-configuration-secrets-file config))))

  (let ((names (map gascity-environment-variable-name
                    (gascity-supervisor-configuration-environment-variables
                     config))))
    ;; Overriding a variable a field controls would make the activation and
    ;; the supervisor disagree on where things are.
    (for-each
     (lambda (variable)
       (let ((owner (assoc-ref %gascity-reserved-environment-variables
                               variable)))
         (when owner
           (invalid (G_ "gascity: ~a: 'environment-variables' must not set \
~a, which the service derives from ~a; set that instead")
                    name variable owner))))
     names)
    ;; Runtime paths below XDG_STATE_HOME would move if the generated
    ;; programs changed the variable half-way through.
    (when (and (member "XDG_STATE_HOME" names)
               (any gascity-uses-state-home?
                    (cons (gascity-supervisor-configuration-secrets-file config)
                          (append
                           (list (gascity-supervisor-state-directory config)
                                 (gascity-supervisor-home-directory config)
                                 (gascity-supervisor-log-directory config)
                                 (gascity-supervisor-gc-home config))
                           (map gascity-city-configuration-directory
                                (gascity-supervisor-configuration-cities
                                 config))))))
      (invalid (G_ "gascity: ~a: 'environment-variables' must not set \
XDG_STATE_HOME, which a path of the service is resolved from; set the path \
explicitly instead")
               name))
    (gascity-check-distinct
     names identity
     (lambda (variable . _)
       (invalid (G_ "gascity: ~a: 'environment-variables' sets ~a more than \
once")
                name variable))))
  ;; The environment ends up in the store, so it must not hold a literal
  ;; secret.
  (gascity-sanitize-and-validate
   (gascity-supervisor-configuration-environment-variables config))
  (when (file-like? (gascity-supervisor-configuration-secrets-file config))
    (invalid (G_ "gascity: ~a: 'secrets-file' must not be a file-like object: \
its content would end up in the world-readable store; give the absolute file \
name of a file that exists only on the machine, such as the one \
sops-secret->secret-file returns")
             name))
  (gascity-validate-supervisor-dolt
   name (gascity-supervisor-configuration-dolt config))

  (let ((group (gascity-supervisor-group config)))
    ;; The Home service runs as the current user and ignores 'group'.
    (when (and (member group %gascity-privileged-groups)
               (not (member (gascity-supervisor-user config)
                            '(current "root"))))
      (invalid (G_ "gascity: ~a runs its agents in the privileged group ~s; \
give it a group of its own")
               name group)))

  ;; The system activation gives the log directory to root, so it must not
  ;; be the state directory the service user owns.
  (when (and (not runtime-file-names?)
             (equal? (gascity-file-name-key
                      (gascity-supervisor-log-directory config))
                     (gascity-file-name-key
                      (gascity-supervisor-state-directory config))))
    (invalid (G_ "gascity: ~a: 'log-directory' must not be the \
'state-directory' ~a")
             name (gascity-file-name-key
                   (gascity-supervisor-log-directory config))))

  (gascity-validate-path-packages config)

  (for-each (lambda (city)
              (gascity-validate-city
               config city #:runtime-file-names? runtime-file-names?)
              (gascity-validate-city-providers city))
            (gascity-supervisor-configuration-cities config))

  (gascity-check-distinct
   (gascity-supervisor-configuration-cities config)
   gascity-city-configuration-name
   (lambda (city . _)
     (invalid (G_ "gascity: ~a: the city ~s is declared more than once; \
city names must be unique per supervisor")
              name city))))

(define (gascity-validate-path-packages config)
  "Raise a `formatted-message' when the `packages' of the supervisor instance
CONFIG list another build of a tool its `package' already puts on PATH: such
a package would be shadowed and never run.  Packages are compared by home
page, since variants of a project share it but not their names."
  (let* ((name (gascity-supervisor-shepherd-service-name config))
         (package (gascity-supervisor-configuration-package config))
         (own (cons package
                    (filter-map gascity-input-package
                                (package-transitive-propagated-inputs
                                 package)))))
    (for-each
     (lambda (extra)
       (when (and (package? extra)
                  (not (memq extra own))
                  (package-home-page extra))
         (let ((shadowing (find (lambda (candidate)
                                  (equal? (package-home-page candidate)
                                          (package-home-page extra)))
                                own)))
           (when shadowing
             (invalid (G_ "gascity: ~a: 'packages' lists ~a, but 'package' \
(~a) already puts ~a first on PATH, so ~a would never run; drop it from \
'packages' (the service adds 'package' and what it propagates itself), or \
choose the 'package' that propagates the version you want")
                      name
                      (package-full-name extra "@")
                      (package-full-name package "@")
                      (package-full-name shadowing "@")
                      (package-full-name extra "@"))))))
     (gascity-supervisor-configuration-packages config))))

(define (gascity-validate-city-providers city)
  "Raise a `formatted-message' when CITY, a <gascity-city-configuration>,
names a provider that nothing declares, which makes `gc init' fail.  Even a
builtin provider needs a `[providers.NAME]' table.  The check only applies to
a city without `pack', `imports', `include' or `extra-toml', since those can
declare providers too."
  (define name (gascity-city-configuration-name city))

  (define (unset-or-empty? value)
    (or (toml-unset? value) (null? value)))

  (define declared
    (append
     (let ((providers (gascity-city-configuration-providers city)))
       (if (toml-unset? providers) '() (map car providers)))
     ;; `extra-config' may add `[providers.NAME]' tables.
     (append-map
      (lambda (node)
        (if (and (toml-table? node)
                 (string=? "providers" (toml-table-key node)))
            (filter-map (lambda (child)
                          (and (toml-table? child) (toml-table-key child)))
                        (toml-table-nodes node))
            '()))
      (gascity-city-configuration-extra-config city))))

  (define (check what provider)
    (when (and (string? provider)
               (not (string-null? (string-trim-both provider)))
               (not (member provider declared)))
      (invalid (G_ "gascity: city '~a': ~a names the provider ~s, which \
'providers' does not declare; gc refuses such a city.  Add (providers (list \
(cons ~s (gascity-provider-configuration (base \"builtin:~a\"))))) for a \
provider gc ships, or a record with its 'command'")
               name what provider provider provider)))

  (when (and (toml-unset? (gascity-city-configuration-pack city))
             (unset-or-empty? (gascity-city-configuration-imports city))
             (unset-or-empty? (gascity-city-configuration-include city))
             (not (gascity-city-configuration-extra-toml city)))
    ;; Such a city has no agents of its own (see `gascity-validate-city').
    (let ((workspace (gascity-city-configuration-workspace city)))
      (when (gascity-workspace-configuration? workspace)
        (check "'workspace'"
               (gascity-workspace-configuration-provider workspace))))))

(define (gascity-builtin-system-pack-include? include)
  "Return #t if INCLUDE, an entry of the workspace `includes', names a builtin
system pack, `.gc/system/packs/NAME': the one kind of entry gc still loads
from a schema-2 city."
  (and (string? include)
       (let ((components (remove (lambda (component)
                                   (member component '("" ".")))
                                 (string-split (string-trim-both include)
                                               #\/))))
         (and (= 4 (length components))
              (equal? (take components 3) '(".gc" "system" "packs"))
              (not (string=? ".." (last components)))))))

(define* (gascity-validate-city config city #:key (runtime-file-names? #f))
  "Raise a `formatted-message' unless the service-level fields of CITY, a
<gascity-city-configuration> of the supervisor instance CONFIG, are well
formed beyond their types.  Its `directory' may be a runtime file name only
when RUNTIME-FILE-NAMES? is true."
  (define supervisor (gascity-supervisor-shepherd-service-name config))
  (define name (gascity-city-configuration-name city))

  (unless (gascity-city-name? name)
    (invalid (G_ "gascity: ~a: city ~s: 'name' must be a non-empty string of \
ASCII letters, digits, '.', '_' and '-', starting with a letter or digit")
             supervisor name))
  (let ((directory (gascity-city-configuration-directory city)))
    (when (and (not runtime-file-names?)
               (gascity-runtime-file-name? directory))
      (invalid (G_ "gascity: ~a: city ~s: 'directory' must be an absolute \
file name, got ~a")
               supervisor name (gascity-file-name-key directory))))

  (let ((rigs (gascity-city-configuration-rigs city)))
    (unless (toml-unset? rigs)
      (for-each
       (lambda (rig)
         (let ((rig-name (gascity-rig-configuration-name rig)))
           (unless (and (string? rig-name) (not (string-null? rig-name)))
             (invalid (G_ "gascity: ~a: city ~s: a rig 'name' must be a \
non-empty string, got ~s")
                      supervisor name rig-name))
           (let ((path (gascity-rig-configuration-path rig)))
             (when (toml-unset? path)
               (invalid (G_ "gascity: ~a: city ~s: rig ~s: 'path' is \
required: gc does not start a city with a rig that has no path")
                        supervisor name rig-name))
             (unless (gascity-absolute-file-name? path)
               (invalid (G_ "gascity: ~a: city ~s: rig ~s: 'path' must be \
an absolute file name, got ~s")
                        supervisor name rig-name path)))))
       rigs)
      (gascity-check-distinct
       rigs gascity-rig-configuration-name
       (lambda (rig . _)
         (invalid (G_ "gascity: ~a: city ~s: the rig ~s is declared more \
than once")
                  supervisor name rig)))
      ;; gc refuses rig prefixes that collide ignoring case.  Only explicit
      ;; prefixes are checked; gc derives the others from the rig names.
      (gascity-check-distinct
       (filter (lambda (prefix)
                 (and (string? prefix) (not (string-null? prefix))))
               (map gascity-rig-configuration-prefix rigs))
       string-downcase
       (lambda (prefix . _)
         (invalid (G_ "gascity: ~a: city ~s: two rigs have the prefix ~s; \
gc requires distinct prefixes")
                  supervisor name prefix)))))

  ;; gc refuses the PackV1 surfaces of `city.toml' unless the city's pack
  ;; has schema 1; `gc init' writes a schema-2 pack.
  (let* ((pack (gascity-city-configuration-pack city))
         (schema-1? (and (gascity-pack-configuration? pack)
                         (eqv? 1 (gascity-pack-configuration-schema pack))))
         (workspace (gascity-city-configuration-workspace city))
         (set-list (lambda (value)
                     (if (and (list? value) (pair? value)) value '()))))
    (unless schema-1?
      (unless (null? (set-list (gascity-city-configuration-agents city)))
        (invalid (G_ "gascity: ~a: city ~s: 'agents' emits [[agent]] tables \
into city.toml, a PackV1 surface gc no longer loads; declare the agents in \
the 'agents' field of the city's 'pack' record instead")
                 supervisor name))
      (when (gascity-workspace-configuration? workspace)
        (let ((legacy
               (remove gascity-builtin-system-pack-include?
                       (set-list
                        (gascity-workspace-configuration-includes workspace)))))
          (unless (null? legacy)
            (invalid (G_ "gascity: ~a: city ~s: the workspace 'includes' ~s \
are a PackV1 surface gc no longer loads; import the packs with the 'imports' \
field of the city instead")
                     supervisor name legacy)))
        (unless (null? (set-list
                        (gascity-workspace-configuration-default-rig-includes
                         workspace)))
          (invalid (G_ "gascity: ~a: city ~s: the workspace \
'default-rig-includes' is a PackV1 surface gc no longer loads; use the \
'imports' of the city's 'defaults' record (defaults.rig.imports) instead")
                   supervisor name)))))

  (gascity-validate-files city "files" (gascity-city-configuration-files city))
  ;; An `agent.toml' the pack's agents generate may not be given as a file
  ;; too.
  (gascity-validate-files city "files" (gascity-city-files city))
  (gascity-validate-files city "rig-files"
                          (gascity-city-configuration-rig-files city))

  ;; A string `extra-toml' bypasses the document builders' secret check.
  (let ((extra-toml (gascity-city-configuration-extra-toml city)))
    (when (string? extra-toml)
      (gascity-sanitize-and-validate extra-toml))))

(define-syntax-rule (gascity-service-config field ...)
  "Return a service value holding a single
<gascity-supervisor-configuration>, so the common one-instance case is not a
one-element list."
  (list (gascity-supervisor-configuration field ...)))


;;;
;;; `.gc/site.toml': the machine-local workspace identity and rig paths.
;;;

(define (gascity-rig-site->toml rig)
  "Return the TOML nodes of RIG, a <gascity-rig-configuration>, as a
`.gc/site.toml' `[[rig]]' element."
  (append
   (gascity-serialize-string "name" (gascity-rig-configuration-name rig))
   (gascity-serialize-maybe-string "path" (gascity-rig-configuration-path rig))))

(define (gascity-city-site->toml-string city)
  "Return a gexp lowering to the `.gc/site.toml' text of CITY, a
<gascity-city-configuration>: its workspace name and prefix and one `[[rig]]'
entry per declared rig (name and path)."
  (let* ((workspace (gascity-city-configuration-workspace city))
         (nodes
          (append
           (if (toml-unset? workspace)
               '()
               (append
                (gascity-serialize-maybe-string
                 "workspace_name"
                 (gascity-workspace-configuration-name workspace))
                (gascity-serialize-maybe-string
                 "workspace_prefix"
                 (gascity-workspace-configuration-prefix workspace))))
           (gascity-serialize-subtables
            "rig" (gascity-city-configuration-rigs city) gascity-rig-site->toml))))
    (gascity-document->string (apply toml-document nodes) #f)))


;;;
;;; supervisor.toml.
;;;

(define (gascity-supervisor-effective-settings config)
  "Return the settings record whose `supervisor.toml' text the supervisor
instance CONFIG owns: its `settings' field, with the effective listener
`bind' and `port' of CONFIG layered over it.
CONFIG is normalized (see `gascity-supervisor-configurations'), so its port
is set."
  (let ((settings (gascity-supervisor-configuration-settings config)))
    (gascity-supervisor-settings-configuration
     (inherit (if (toml-unset? settings)
                  (gascity-supervisor-settings-configuration)
                  settings))
     (port (gascity-supervisor-port config))
     (bind (gascity-supervisor-bind config)))))

(define (gascity-supervisor-toml-string config)
  "Return a gexp lowering to the `supervisor.toml' text of the supervisor
instance CONFIG."
  (gascity-supervisor-settings->toml-string
   (gascity-supervisor-effective-settings config)))


;;;
;;; PATH.
;;;

(define (gascity-input-package input)
  "Return the package INPUT stands for, or #f when INPUT is not a package
input (transitive inputs are (LABEL PACKAGE OUTPUTS...) lists)."
  (cond ((package? input) input)
        ((and (pair? input) (package? (cadr input))) (cadr input))
        ((and (pair? input) (package? (car input))) (car input))
        (else #f)))

(define (gascity-supervisor-path-packages config)
  "Return the packages whose bin directories head the PATH of the supervisor
instance CONFIG: its `package' and the closure of the packages it propagates
(so every tool `gc' looks up by name is present), its `packages' field, plus
coreutils, git and the tools gc's bundled beads/dolt script runs by name."
  (let ((package (gascity-supervisor-configuration-package config)))
    (delete-duplicates
     (append
      (list package)
      (filter-map gascity-input-package
                  (package-transitive-propagated-inputs package))
      (gascity-supervisor-configuration-packages config)
      (list coreutils git sed gawk which bash sqlite netcat)))))

(define %gascity-resolved-environment
  ;; A gexp lowering to the (NAME . VALUE) pairs resolved when a process
  ;; starts: the CA bundle variables (git, gh, curl and Go each read a
  ;; different one).
  #~(let* ((bundle "/etc/ssl/certs/ca-certificates.crt")
           (file (or (getenv "SSL_CERT_FILE")
                     (and (file-exists? bundle) bundle)))
           (directory (or (getenv "SSL_CERT_DIR")
                          (and (file-exists? "/etc/ssl/certs")
                               "/etc/ssl/certs"))))
      (append
       (if file
           (list (cons "SSL_CERT_FILE" file)
                 (cons "GIT_SSL_CAINFO" file))
           '())
       (if directory
           (list (cons "SSL_CERT_DIR" directory))
           '()))))

(define %gascity-git-config-defaults
  ;; gc's bd script runs `git config --global beads.role maintainer' unless
  ;; it is set, which fails when GIT_CONFIG_GLOBAL is read-only.
  "[beads]\n\trole = maintainer\n")

(define (gascity-git-config-quote-path path)
  "Return PATH, an absolute file name string, as a double-quoted value of
Git's configuration syntax.  Spaces and single quotes need no escape inside
double quotes; a backslash and a double quote are escaped so Git recovers
PATH."
  (let ((port (open-output-string)))
    (write-char #\" port)
    (string-for-each
     (lambda (char)
       (case char
         ((#\\) (display "\\\\" port))
         ((#\") (display "\\\"" port))
         (else (write-char char port))))
     path)
    (write-char #\" port)
    (get-output-string port)))

(define (gascity-git-config-text git-config)
  "Return the list of strings and file-likes whose concatenation is the
global git configuration of a supervisor whose `git-config' is GIT-CONFIG:
`%gascity-git-config-defaults' followed by an include of GIT-CONFIG, so a
value GIT-CONFIG sets wins.  A string GIT-CONFIG must be a safe absolute file
name; it is quoted and escaped in the include directive.  A file-like object
is spliced as its store file name, quoted the same way."
  (when (string? git-config)
    (unless (gascity-absolute-file-name? git-config)
      (raise (formatted-message
              (G_ "gascity: git-config must be a safe absolute file name, \
got ~s")
              git-config))))
  (append
   (list %gascity-git-config-defaults "[include]\n\tpath = ")
   (if (string? git-config)
       (list (gascity-git-config-quote-path git-config))
       (list "\"" git-config "\""))
   (list "\n")))

(define (gascity-supervisor-git-config-file config)
  "Return the read-only global git configuration (GIT_CONFIG_GLOBAL) of the
supervisor instance CONFIG, whose `git-config' must be set: its `git-config'
plus the settings `gc' would otherwise try to write there."
  (apply mixed-text-file "gascity-git-config"
         (gascity-git-config-text
          (gascity-supervisor-configuration-git-config config))))

(define (gascity-supervisor-static-environment config)
  "Return the ordered alist of the non-secret environment variables of the
supervisor instance CONFIG whose values are known when the service is built:
(NAME . VALUE) pairs, VALUE a string, a gexp or a file-like object.  Both
the Shepherd environment and the activation and provision programs use it,
so they always agree."
  (let ((home (gascity-file-name->gexp
               (gascity-supervisor-home-directory config)))
        (user (gascity-supervisor-user-name config))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (packages (gascity-supervisor-path-packages config))
        (directories (gascity-supervisor-configuration-path-directories config))
        (git-config (gascity-supervisor-configuration-git-config config)))
    `(("HOME" . ,home)
      ;; Shepherd passes no other environment; git and agents read these.
      ("USER" . ,user)
      ("LOGNAME" . ,user)
      ("GC_HOME" . ,gc-home)
      ,@(if (gascity-supervisor-configuration-preserve-sessions-on-stop? config)
            ;; SIGTERM then shuts gc down without stopping the sessions.
            '(("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL" . "1"))
            '())
      ("PATH" . ,#~(string-join
                    (list #$@(map (lambda (package)
                                    (file-append package "/bin"))
                                  packages)
                          #$@directories)
                    ":"))
      ,@(if (toml-unset? git-config)
            '()
            `(("GIT_CONFIG_GLOBAL"
               . ,(gascity-supervisor-git-config-file config)))))))

(define (gascity-supervisor-environment-entry entry)
  "Return ENTRY, a (NAME . VALUE) pair of `gascity-supervisor-static-environment',
as a gexp lowering to the `NAME=value' string the Shepherd environment wants."
  (let ((name (car entry))
        (value (cdr entry)))
    (if (string? value)
        (string-append name "=" value)
        #~(string-append #$name "=" #$value))))

(define (gascity-supervisor-extra-environment-names config)
  "Return the names the operator's `environment-variables' of the supervisor
instance CONFIG set; they replace the service's own entries of those names."
  (map gascity-environment-variable-name
       (gascity-supervisor-configuration-environment-variables config)))

(define (gascity-supervisor-own-environment config)
  "Return the entries of `gascity-supervisor-static-environment' for the
supervisor instance CONFIG that its `environment-variables' do not override."
  (let ((overridden (gascity-supervisor-extra-environment-names config)))
    (remove (lambda (entry) (member (car entry) overridden))
            (gascity-supervisor-static-environment config))))

(define* (gascity-supervisor-environment config #:key home?)
  "Return a gexp lowering to the Shepherd environment-variables list of the
supervisor instance CONFIG: `gascity-supervisor-static-environment', the
entries resolved at startup, and the operator's `environment-variables',
which replace the service's entries of the same name.  With HOME?, as other
Home services do, the list also holds the variables of the Home Shepherd,
the user's login environment, that none of those entries set."
  (let ((extra (gascity-supervisor-configuration-environment-variables config))
        (overridden (gascity-supervisor-extra-environment-names config)))
    #~(let ((own
             (append
              (list #$@(map gascity-supervisor-environment-entry
                            (gascity-supervisor-own-environment config)))
              ;; Guile core only: this runs in the Shepherd process.
              (map (lambda (entry)
                     (string-append (car entry) "=" (cdr entry)))
                   (filter (lambda (entry)
                             (not (member (car entry) '#$overridden)))
                           #$%gascity-resolved-environment))
              (list #$@extra))))
        #$(if home?
              #~(let ((names (map (lambda (entry)
                                    (substring entry 0
                                               (string-index entry #\=)))
                                  own)))
                  (append own
                          (filter (lambda (entry)
                                    (let ((equals (string-index entry #\=)))
                                      (not (and equals
                                                (member (substring entry 0
                                                                   equals)
                                                        names)))))
                                  (default-environment-variables))))
              #~own))))

(define (gascity-supervisor-program-environment config)
  "Return a gexp that sets up, in the program running it, the same
environment `gascity-supervisor-environment' hands the supervisor: the
entries of `gascity-supervisor-static-environment', the entries resolved at
startup (`%gascity-resolved-environment'), and the operator's
`environment-variables' over both."
  #~(begin
      #$@(map (lambda (entry)
                #~(setenv #$(car entry) #$(cdr entry)))
              (gascity-supervisor-static-environment config))
      (for-each (lambda (entry)
                  (setenv (car entry) (cdr entry)))
                #$%gascity-resolved-environment)
      ;; Last, so that they win.
      (for-each (lambda (entry)
                  (let ((equals (string-index entry #\=)))
                    (setenv (substring entry 0 equals)
                            (substring entry (+ equals 1)))))
                '#$(gascity-supervisor-configuration-environment-variables
                    config))))


;;;
;;; Programs.
;;;

(define (gascity-activation-city config city)
  "Return a gexp lowering to the city entry `gascity-activate' takes for
CITY, a city of the supervisor instance CONFIG."
  (let* ((directory (gascity-file-name->gexp
                     (gascity-city-directory config city)))
         (pack (gascity-city-configuration-pack city))
         (files (gascity-city-files city))
         (rig-files (gascity-city-configuration-rig-files city))
         (rigs (gascity-city-configuration-rigs city))
         (rig-directories
          (filter-map
           (lambda (rig)
             (let ((path (gascity-rig-configuration-path rig)))
               (and (not (toml-unset? path)) path)))
           (if (toml-unset? rigs) '() rigs))))
    #~(list #$directory
            #$(gascity-city-site->toml-string city)
            #$(gascity-city->toml-string city)
            #$(if (toml-unset? pack)
                  #f
                  (gascity-pack->toml-string
                   pack
                   #:inline-agents?
                   (not (gascity-pack-agent-files? pack))))
            (list #$@(map gascity-files-entry->gexp files))
            (list #$@(map gascity-files-entry->gexp rig-files))
            (list #$@rig-directories)
            #$(gascity-city-configuration-install-packs? city)
            #$(gascity-city-configuration-soft-reload? city))))

(define* (gascity-supervisor-activation-program config #:key (chown? #t))
  "Return a Guile program, as a file-like object, that materializes the
files of the supervisor instance CONFIG: its directories, `supervisor.toml',
and for each enabled city `.gc/site.toml', `city.toml', `pack.toml' and
`files'/`rig-files'.  Unchanged files are left alone so a no-op reconfigure
does not disturb a running controller; a running city whose files changed is
re-synced and soft-reloaded.  It never runs `gc init'; provisioning does.

When CHOWN? is true (system activation, as root), root only creates the
state and log directories and the provision log, then drops privileges to
the service user before writing anything below the state directory, where
the agents could plant symbolic links.  The Home activation passes CHOWN? #f
and writes everything as the user.

The program body lives in `(r0man guix services gascity activation)'."
  (let ((user (gascity-supervisor-user-name config))
        (group (gascity-supervisor-group config))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config)))
        (log-directory (gascity-file-name->gexp
                        (gascity-supervisor-log-directory config)))
        (provision-log-file (gascity-file-name->gexp
                             (gascity-supervisor-provision-log-file config)))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (home-directory (gascity-file-name->gexp
                         (gascity-supervisor-home-directory config)))
        (supervisor-toml (gascity-supervisor-toml-string config))
        (dolt-config-file (gascity-file-name->gexp
                           (gascity-supervisor-dolt-config-file config)))
        (dolt-settings
         (gascity-supervisor-dolt-settings config))
        (dolt-defaults
         (gascity-supervisor-dolt-defaults config))
        (cities (gascity-supervisor-cities config)))
    (program-file
     "gascity-activation"
     (with-extensions (list guile-json-4)
       (with-imported-modules '((guix build utils)
                                (r0man guix services gascity activation)
                                (r0man guix services gascity dolt-config)
                                (r0man guix services gascity runner)
                                (r0man guix services gascity script))
         #~(begin
             (use-modules (r0man guix services gascity activation))

             (define user #$user)
             (define group #$group)

             (define gc #$(file-append (gascity-supervisor-configuration-package
                                        config)
                                       "/bin/gc"))

             (gascity-activate
              #:user user
              #:group group
              #:chown? #$(and chown? #t)
              #:gc gc
              #:state-directory #$state-directory
              #:log-directory #$log-directory
              #:provision-log-file #$provision-log-file
              #:gc-home #$gc-home
              #:home-directory #$home-directory
              #:supervisor-toml #$supervisor-toml
              #:dolt-config-file #$dolt-config-file
              #:dolt-settings '#$dolt-settings
              #:dolt-defaults '#$dolt-defaults
              #:environment (lambda ()
                              #$(gascity-supervisor-program-environment config))
              #:cities (list #$@(map (lambda (city)
                                       (gascity-activation-city config city))
                                     cities)))))))))

(define* (gascity-supervisor-run-activation config
                                            #:key
                                            chown? name
                                            create-state-directory?)
  "Return a gexp that runs the activation program of the supervisor instance
CONFIG with `gascity-run-activation'.  NAME is its Shepherd service name; see
`gascity-supervisor-activation-gexp' for the other arguments."
  #~(gascity-run-activation
     '#$name
     #$(gascity-supervisor-activation-program config #:chown? chown?)
     #:state-directory #$(and create-state-directory?
                              (gascity-file-name->gexp
                               (gascity-supervisor-state-directory config)))
     #:failure-file #$(gascity-file-name->gexp
                       (gascity-supervisor-activation-failure-file config))
     #:root? #$(and chown? #t)))

(define (gascity-provision-city config city)
  "Return a gexp lowering to the city entry `gascity-provision' takes for
CITY, a city of the supervisor instance CONFIG."
  #~(list #$(gascity-file-name->gexp
              (gascity-city-directory config city))
          #$(gascity-city-site->toml-string city)
          #$(gascity-city-configuration-genesis? city)
          #$(gascity-city-configuration-install-packs? city)
          #$(gascity-city-configuration-register? city)
          #$(gascity-city-configuration-name city)))

(define (gascity-supervisor-provision-program config)
  "Return a Guile program, as a file-like object, that provisions the
supervisor instance CONFIG as the service user: for each enabled city it
writes `.gc/site.toml' and runs `gc init', then merges the cities into
`<gc-home>/cities.toml' under its lock, reloading a running supervisor when
the registry changed, and re-syncs the imports of `install-packs?' cities.
It needs network access only for `install-packs?'.

Every supervisor start re-runs this program, so it is idempotent: a stamp
under `<gc-home>' records the inputs of the last successful run and a rerun
with the same inputs does nothing.  The \"already initialized\" exit code 2
of `gc init' counts as success.

For a Home instance (`user' is `current') it runs the activation program
first: Guix Home may load the Shepherd configuration, which starts this
program, before its own activation of the instance has written the files.

The program body lives in `(r0man guix services gascity provision)'."
  (let ((user (gascity-supervisor-user-name config))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (gc (file-append (gascity-supervisor-configuration-package config)
                         "/bin/gc"))
        (home? (eq? 'current (gascity-supervisor-user config)))
        (cities (gascity-supervisor-cities config)))
    (program-file
     "gascity-provision"
     (with-imported-modules '((guix build utils)
                              (guix build syscalls)
                              (r0man guix services gascity provision)
                              (r0man guix services gascity runner)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (r0man guix services gascity provision)
                        (r0man guix services gascity runner))

           (define gc #$gc)

           (gascity-provision
            #:user #$user
            #:gc gc
            #:gc-home #$gc-home
            #:log-file #$(gascity-file-name->gexp
                         (gascity-supervisor-provision-log-file config))
            #:failure-file #$(gascity-file-name->gexp
                             (gascity-supervisor-activation-failure-file config))
            #:stamp-file #$(gascity-file-name->gexp
                           (gascity-supervisor-provision-stamp-file config))
            #:activate #$(and home?
                              #~(lambda ()
                                  #$(gascity-supervisor-run-activation
                                     config
                                     #:chown? #f
                                     #:name
                                     (gascity-supervisor-shepherd-service-name
                                      config #:home? #t)
                                     #:create-state-directory? #t)))
            #:environment (lambda ()
                            #$(gascity-supervisor-program-environment config))
            #:cities (list #$@(map (lambda (city)
                                     (gascity-provision-city config city))
                                   cities))))))))

(define (gascity-supervisor-program config)
  "Return a Guile program, as a file-like object, that loads the dotenv
`secrets-file' of the supervisor instance CONFIG into its environment (mode
0400, owned by the service user, or a decrypted path such as a sops-guix
output) and then execs `gc supervisor run', so no secret enters the store.
It takes the secrets file as its first argument, since it may be a runtime
file name that Shepherd resolves, and `default' as its second when that file
is the default one, which it creates empty when missing.  Metadata and parse
errors are logged by file/line without line text or values and fail closed:
the supervisor does not start and no partial environment is loaded.  With
`--check' it validates the file and exits without starting gc."
  (let ((package (gascity-supervisor-configuration-package config)))
    (program-file
     "gascity-supervisor"
     (with-imported-modules '((guix build utils)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (guix build utils)
                        (ice-9 textual-ports)
                        (r0man guix services gascity script))

           (define (log fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity-supervisor: " fmt "~%")
                    args)
             (force-output (current-error-port)))

           (define secrets-file (cadr (command-line)))
           (define default-secrets-file?
             (string=? (caddr (command-line)) "default"))
           (define check?
             (and (>= (length (command-line)) 4)
                  (string=? (cadddr (command-line)) "--check")))
           (define expected-user
             #$(let ((user (gascity-supervisor-user config)))
                 (if (eq? user 'current) #f user)))
           (define expected-group
             #$(let ((group (gascity-supervisor-group config)))
                 (if (eq? group 'current) #f group)))

           ;; Variables the service controls: a secrets file setting one
           ;; would make the supervisor disagree with the activation.
           (define reserved-variables
             '#$(cons* "XDG_STATE_HOME" "USER" "LOGNAME"
                       (map car %gascity-reserved-environment-variables)))

           (define (fail-metadata errors)
             (for-each (lambda (error) (log "~a" error)) errors)
             (exit 1))

           (define (load-secrets file)
             (let ((metadata-errors
                    (gascity-env-file-errors
                     file
                     #:user expected-user
                     #:group expected-group
                     #:mode #o400)))
               (unless (null? metadata-errors)
                 (fail-metadata metadata-errors)))
             (call-with-values
                 (lambda ()
                   (gascity-parse-env-file
                    (call-with-input-file file get-string-all
                      #:encoding "UTF-8")))
               (lambda (entries errors)
                 (unless (null? errors)
                   (for-each (lambda (error)
                               (log "secrets file ~a: ~a" file error))
                             errors)
                   (exit 1))
                 (for-each (lambda (entry)
                             (if (member (car entry) reserved-variables)
                                 (log "secrets file ~a: ignoring ~a, which \
the service sets itself" file (car entry))
                                 (setenv (car entry) (cdr entry))))
                           entries))))

           (cond
            (check?
             (unless (file-exists? secrets-file)
               (log "secrets file ~a: missing file" secrets-file)
               (exit 1))
             (load-secrets secrets-file)
             (log "secrets file ~a: ok" secrets-file)
             (exit 0))
            ((file-exists? secrets-file)
             (log "loading secrets from ~a" secrets-file)
             (load-secrets secrets-file))
            (default-secrets-file?
             ;; An empty default file lets $VAR references resolve to empty
             ;; values; a non-default file is left to its provider.
             (log "creating empty secrets file ~a" secrets-file)
             (mkdir-p (dirname secrets-file))
             (call-with-output-file secrets-file (lambda (port) #t))
             (chmod secrets-file #o400))
            (else
             (log "secrets file ~a: missing file" secrets-file)
             (exit 1)))

           ;; A secret reaches agent sessions only when GC_SUPERVISOR_ENV,
           ;; gc's allowlist of forwarded variables, names it.
           (execl #$(file-append package "/bin/gc") "gc" "supervisor" "run"))))))


;;;
;;; Shepherd services.
;;;

(define (gascity-supervisor-command config)
  "Return a gexp lowering to the command line Shepherd starts the supervisor
instance CONFIG with: `gascity-supervisor-program', its secrets file,
resolved where Shepherd evaluates it, and `default' when that file is the
default one, `custom' otherwise."
  #~(list #$(gascity-supervisor-program config)
          #$(gascity-file-name->gexp (gascity-supervisor-secrets-file config))
          #$(if (toml-unset? (gascity-supervisor-configuration-secrets-file
                              config))
                "default"
                "custom")))

(define (gascity-supervisor-provision-log-file config)
  "Return the log file of the provision one-shot of the supervisor instance
CONFIG."
  (gascity-supervisor-log-directory-file config "-provision.log"))

(define (gascity-supervisor-provision-stamp-file config)
  "Return the file where the provision one-shot of the supervisor instance
CONFIG records the generated inputs of its last successful run."
  (gascity-file-name-append (gascity-supervisor-gc-home config)
                            "/.gascity-provision-stamp"))

(define* (gascity-supervisor-account-arguments config #:key home?)
  "Return the `#:user' and `#:group' arguments that run a process of the
supervisor instance CONFIG as its service user, or none with HOME?: a Home
service runs its processes as the current user."
  (if home?
      '()
      (list #:user (gascity-supervisor-user config)
            #:group (gascity-supervisor-group config))))

(define* (gascity-supervisor-provision-shepherd-service config #:key home?)
  "Return the one-shot Shepherd service of the supervisor instance CONFIG:
it runs the provision program as the service user and waits for it to exit,
so the supervisor does not start before genesis has finished.  With HOME?,
it is the Home service, run as the current user."
  (let ((account (gascity-supervisor-account-arguments config #:home? home?)))
    (shepherd-service
     (documentation
      (if home?
          "Provision a Gas City city as a user service: genesis, site binding, \
packs and registry."
          "Provision a Gas City city: genesis, site binding, packs and registry."))
     (provision (list (gascity-supervisor-provision config #:home? home?)))
     (requirement
      (append (if home? '() '(user-processes networking))
              (gascity-supervisor-configuration-shepherd-requirement config)
              (gascity-supervisor-configuration-provision-shepherd-requirement
               config)))
     (one-shot? #t)
     (start #~(lambda args
                (zero? (spawn-command
                        (list #$(gascity-supervisor-provision-program config))
                        #$@account))))
     (stop #~(const #f)))))

(define* (gascity-supervisor-spawn config command
                                   #:key (user #f) (group #f) home?)
  "Return a gexp that runs COMMAND, a gexp lowering to a command line, as USER
and GROUP (#f: the user running Shepherd) in the state directory and with the
environment of the supervisor instance CONFIG (HOME?: that of the Home
service), and lowers to its wait status.  It does not block Shepherd."
  #~(spawn-command #$command
                   #:user #$user
                   #:group #$group
                   #:directory #$(gascity-file-name->gexp
                                  (gascity-supervisor-state-directory config))
                   #:environment-variables
                   #$(gascity-supervisor-environment config #:home? home?)))

(define (gascity-supervisor-stop-command config)
  "Return the command line that stops the supervisor instance CONFIG through
its control socket and waits up to its `stop-timeout' for every city, agent
and session to stop."
  (list (file-append (gascity-supervisor-configuration-package config)
                     "/bin/gc")
        "supervisor" "stop" "--wait" "--wait-timeout"
        (string-append (number->string
                        (gascity-supervisor-configuration-stop-timeout config))
                       "s")))

(define* (gascity-supervisor-stop config #:key (user #f) (group #f) home?)
  "Return a gexp lowering to the Shepherd stop procedure of the supervisor
instance CONFIG.  With `preserve-sessions-on-stop?', it sends SIGTERM and
SIGKILL after `stop-timeout' seconds.  Otherwise, and whenever it is passed
'stop-all, it runs `gascity-supervisor-stop-command' as USER and GROUP (#f:
the user running Shepherd) with the supervisor's environment (HOME?: that
of the Home service), so that it reaches the supervisor's socket, and kills what is left 10 seconds after
that."
  (let ((timeout (gascity-supervisor-configuration-stop-timeout config))
        (preserve? (gascity-supervisor-configuration-preserve-sessions-on-stop?
                    config)))
    #~(lambda (process . args)
        (define (alive?)
          (false-if-exception (begin (kill (process-id process) 0) #t)))
        (if (and #$preserve? (not (memq 'stop-all args)))
            ((make-kill-destructor #:grace-period #$timeout) process)
            (let ((status #$(gascity-supervisor-spawn
                             config
                             #~(list #$@(gascity-supervisor-stop-command
                                         config))
                             #:user user #:group group #:home? home?)))
              (unless (zero? status)
                (format #t "gc supervisor stop failed with status ~a~%"
                        status))
              (if (alive?)
                  ((make-kill-destructor #:grace-period 10) process)
                  #f))))))

(define (gascity-supervisor-stop-all-action stop-service-name)
  "Return the `stop-all' Shepherd action of the supervisor service
STOP-SERVICE-NAME: stop it with `gc supervisor stop --wait' even when
`preserve-sessions-on-stop?' would leave the sessions running."
  (shepherd-action
   (name 'stop-all)
   (documentation
    "Stop the supervisor, every city, its agents and their tmux sessions,
whatever preserve-sessions-on-stop? says.")
   (procedure
    #~(lambda (running . args)
        (stop-service (lookup-service '#$stop-service-name) 'stop-all)
        #t))))

(define* (gascity-supervisor-gc-action config action documentation subcommand
                                       #:key (user #f) (group #f) home?)
  "Return the Shepherd action ACTION, a symbol, of the supervisor instance
CONFIG, described by DOCUMENTATION: run `gc supervisor SUBCOMMAND' like
`gascity-supervisor-spawn', print its output and fail when it fails."
  (shepherd-action
   (name action)
   (documentation documentation)
   (procedure
    #~(lambda (running . args)
        ;; Shepherd logs the output of a command but does not return it, so
        ;; collect it in a file.  USER may write anything there: read it
        ;; through the port opened here, and only so much of it.
        (let* ((port (mkstemp "/tmp/gascity-XXXXXX" "w+e"))
               (file (port-filename port))
               (user #$user))
          (when user
            (chown port (passwd:uid (getpwnam user)) -1))
          (let* ((status
                  ;; Without a current service, or the log of this command
                  ;; would replace that of the running supervisor.
                  (parameterize ((current-service #f))
                    #$(gascity-supervisor-spawn
                       config
                       #~(list #$(file-append bash "/bin/sh") "-c"
                               "exec \"$@\" > \"$0\" 2>&1" file
                               #$(file-append
                                  (gascity-supervisor-configuration-package
                                   config)
                                  "/bin/gc")
                               "supervisor" #$subcommand)
                       #:user user #:group group #:home? home?)))
                 (output (begin
                           (set-port-encoding! port "UTF-8")
                           (get-string-n port 65536))))
            (close-port port)
            (false-if-exception (delete-file file))
            (unless (eof-object? output)
              (display output))
            (unless (zero? status)
              (format #t "gc supervisor ~a failed with status ~a~%"
                      #$subcommand (or (status:exit-val status) status)))
            (zero? status)))))))

(define* (gascity-supervisor-provision-action config #:key home?)
  "Return the `provision' Shepherd action of the supervisor instance CONFIG:
run its provision one-shot again.  With HOME?, it is that of the Home
service."
  (shepherd-action
   (name 'provision)
   (documentation
    "Provision the cities again: genesis, packs and registry, as far as they
are not up to date.")
   (procedure
    #~(lambda (running . args)
        (or (start-service
             (lookup-service
              '#$(gascity-supervisor-provision config #:home? home?)))
            (begin
              (format #t "provisioning failed; see ~a~%"
                      #$(gascity-file-name->gexp
                         (gascity-supervisor-provision-log-file config)))
              #f))))))

(define* (gascity-supervisor-shepherd-service config #:key home?)
  "Return the long-running Shepherd service of the supervisor instance
CONFIG: the secrets-loading wrapper that execs `gc supervisor run'.  With
HOME?, it is the Home service, run as the current user."
  (let ((account (gascity-supervisor-account-arguments config #:home? home?))
        (name (gascity-supervisor-shepherd-service-name config #:home? home?))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config))))
    (shepherd-service
     (documentation
      (if home?
          "Run a Gas City supervisor as a user service (gc supervisor run)."
          "Run a Gas City machine-wide supervisor (gc supervisor run)."))
     (provision (list name))
     (requirement
      (append (if home? '() '(user-processes networking))
              (list (gascity-supervisor-provision config #:home? home?))
              (gascity-supervisor-configuration-shepherd-requirement config)
              (gascity-supervisor-configuration-supervisor-shepherd-requirement
               config)))
     (start #~(make-forkexec-constructor
               #$(gascity-supervisor-command config)
               #$@account
               #:directory #$state-directory
               #:log-file #$(gascity-file-name->gexp
                             (gascity-supervisor-log-file config))
               #:environment-variables
               #$(gascity-supervisor-environment config #:home? home?)))
     (stop (apply gascity-supervisor-stop config #:home? home? account))
     (actions
      (list (gascity-supervisor-stop-all-action name)
            (apply gascity-supervisor-gc-action config 'reload
                   "Read the registry again and reconcile every city now."
                   "reload" #:home? home? account)
            (gascity-supervisor-provision-action config #:home? home?)
            (apply gascity-supervisor-gc-action config 'gc-status
                   "Show what gc says about the supervisor."
                   "status" #:home? home? account)))
     (modules (cons '(ice-9 textual-ports) %default-modules))
     (respawn? #t))))

(define* (gascity-supervisor-shepherd-services value
                                               #:key
                                               home?
                                               (configurations
                                                gascity-supervisor-configurations))
  "Return the Shepherd services of the supervisor instances of VALUE, as
normalized by CONFIGURATIONS: for each instance, the provision one-shot
followed by the supervisor, which requires it.  With HOME?, they are Home
services."
  (append-map (lambda (config)
                (list (gascity-supervisor-provision-shepherd-service
                       config #:home? home?)
                      (gascity-supervisor-shepherd-service
                       config #:home? home?)))
              (configurations value)))


;;;
;;; Accounts, activation and profile.
;;;

(define (gascity-supervisor-accounts value)
  "Return the accounts and groups of the supervisor instances of VALUE: one
system account per distinct user whose instances create it (see
`create-account?'), with the state directory of its first instance as home,
and one system group per distinct group such an account references.  A
shared account's primary group is that of its first instance and its
supplementary groups are those of the others.  Root is left to the
operator."
  (define configs
    (gascity-supervisor-configurations value))

  (define users
    (delete-duplicates (map gascity-supervisor-user configs)))

  (define (instances-of user)
    (filter (lambda (config)
              (string=? user (gascity-supervisor-user config)))
            configs))

  (define (creates-account? config)
    (gascity-supervisor-configuration-create-account? config))

  (define created-users
    (filter (lambda (user)
              (and (not (string=? user "root"))
                   (any creates-account? (instances-of user))))
            users))

  ;; Only the groups of created accounts, so as not to duplicate a group the
  ;; operator declares.
  (define created-groups
    (delete "root"
            (delete-duplicates
             (append-map (lambda (user)
                           (map gascity-supervisor-group
                                (instances-of user)))
                         created-users))))

  ;; Instances that share a user share every credential it can read.
  (for-each (lambda (user)
              (let ((instances (instances-of user)))
                (when (> (length instances) 1)
                  (warning (G_ "gascity: ~a supervisor instances run as the \
user ~s and share its credentials~%")
                           (length instances) user))))
            users)

  (append
   (map (lambda (name)
          (user-group (name name) (system? #t)))
        created-groups)
   (map
    (lambda (user)
      (let* ((instances (instances-of user))
             (first (car instances))
             (group (gascity-supervisor-group first)))
        (user-account
         (name user)
         (group group)
         (supplementary-groups
          (delete group
                  (delete-duplicates
                   (map gascity-supervisor-group instances))))
         (system? #t)
         (comment "Gas City supervisor")
         (home-directory (gascity-supervisor-state-directory first))
         ;; Not `nologin': agents run in tmux, which uses the login shell.
         ;; The account still has no password.
         (shell (file-append bash "/bin/bash")))))
    created-users)))

(define (gascity-supervisor-activation-failure-file config)
  "Return the file that records a failed activation of the supervisor
instance CONFIG.  The activation writes it when the instance's activation
program fails and removes it when the program succeeds; while it exists the
provision one-shot fails, so the supervisor does not start on files the
activation left half written.  It lives in the log directory, which stays
root's on the system, so the service user cannot forge or remove it."
  (gascity-supervisor-log-directory-file config "-activation-failed"))

(define* (gascity-supervisor-activation-gexp configs
                                             #:key
                                             (chown? #t)
                                             (service-name
                                              gascity-supervisor-shepherd-service-name)
                                             (create-state-directory? #f))
  "Return a gexp that runs the activation program of each supervisor
instance in CONFIGS, passing CHOWN? to `gascity-supervisor-activation-program'.
The system and the Home activation share it, so a failing instance is
handled the same way in both: it is reported on the error port, recorded in
its `gascity-supervisor-activation-failure-file', and skipped, so it cannot
abort the other instances or the rest of the activation.  SERVICE-NAME
returns the Shepherd service name the messages use.  With
CREATE-STATE-DIRECTORY?, each instance's state directory is created first."
  (with-imported-modules '((guix build utils)
                           (r0man guix services gascity runner))
    #~(begin
        (use-modules (r0man guix services gascity runner))
        #$@(map (lambda (config)
                  (gascity-supervisor-run-activation
                   config
                   #:chown? chown?
                   #:name (service-name config)
                   #:create-state-directory? create-state-directory?))
                configs))))

(define (gascity-supervisor-activation value)
  "Return the activation gexp of VALUE: run each instance's activation
program as root.  A failing instance is reported, recorded and skipped, so
it cannot abort the activation of the rest of the system."
  (gascity-supervisor-activation-gexp
   (gascity-supervisor-configurations value)))

(define* (gascity-supervisor-profile value
                                     #:key
                                     (configurations
                                      gascity-supervisor-configurations))
  "Return the packages of the supervisor instances of VALUE, as normalized
by CONFIGURATIONS."
  (delete-duplicates
   (map gascity-supervisor-configuration-package
        (configurations value))))


;;;
;;; Service type.
;;;

(define gascity-service-type
  (service-type
   (name 'gascity)
   (extensions
    (list (service-extension account-service-type
                             gascity-supervisor-accounts)
          (service-extension activation-service-type
                             gascity-supervisor-activation)
          (service-extension shepherd-root-service-type
                             gascity-supervisor-shepherd-services)
          (service-extension profile-service-type
                             gascity-supervisor-profile)))
   (compose concatenate)
   (extend append)
   (default-value (list (gascity-supervisor-configuration)))
   (description
    "Run machine-wide Gas City supervisors (gc supervisor run) as daemons.
The value is a list of @code{gascity-supervisor-configuration} records, one
per supervisor process.  Each instance has its own @code{gc-home} (the
registry, settings, control socket and instance lock live under it) and its
own API @code{port}, so several supervisors coexist on one machine: a lone
instance defaults to port 8372, and every instance of a multi-instance
service must set @code{port} explicitly.  A paired one-shot Shepherd service
provisions each instance's cities (genesis, site binding, optional pack
fetching and the @file{cities.toml} registry) as the service user before the
supervisor starts.  Use @code{gascity-service-config} to configure the common
single-instance case, and pass @code{'()} when only extending a configured
service with further instances.")))
