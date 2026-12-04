;;; Home service counterpart of (r0man guix services gascity).
;;;
;;; Like the system service, its value is a list of supervisor
;;; configurations, one per user-level supervisor process.  The supervisors
;;; run as the user who owns the Home environment, with state under
;;; $XDG_STATE_HOME/gascity and GC_HOME at ~/.gc.

(define-module (r0man guix home services gascity)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (r0man guix services gascity)
  #:use-module (srfi srfi-1)
  #:export (home-gascity-service-type
            home-gascity-state-directory
            home-gascity-home-directory
            home-gascity-log-directory
            home-gascity-gc-home
            home-gascity-supervisor-configuration
            home-gascity-supervisor-configurations
            home-gascity-supervisor-provision
            home-gascity-supervisor-shepherd-service-name))

;;;
;;; Home path defaults.
;;;
;;; These are runtime file names (see `gascity-home-file-name'), resolved
;;; where the service runs rather than where the Home environment is built:
;;; the two can be different accounts, for instance with `guix deploy' or
;;; `guix-home-service-type'.

(define (home-gascity-state-directory)
  "Return the state directory of the Home Gas City service, a runtime file
name: $XDG_STATE_HOME/gascity, or ~/.local/state/gascity."
  (gascity-state-home-file-name "gascity"))

(define (home-gascity-home-directory)
  "Return the HOME of the Home Gas City service, a runtime file name: the
home directory of the user who runs the Home environment, so a user-level
supervisor sees that user's own tools, git configuration and SSH/GitHub
credentials.  An explicit `home-directory' on the supervisor configuration
overrides it."
  (gascity-home-file-name))

(define (home-gascity-log-directory)
  "Return the log directory of the Home Gas City service: the state
directory."
  (home-gascity-state-directory))

(define (home-gascity-gc-home)
  "Return the default GC_HOME of the Home Gas City service, a runtime file
name: ~/.gc, the registry, settings, control socket and instance lock of a
user supervisor."
  (gascity-home-file-name ".gc"))


;;;
;;; Configuration normalization.
;;;

(define (home-gascity-supervisor-configuration config)
  "Return the <gascity-supervisor-configuration> CONFIG with the Home path
defaults filled in: `state-directory' and `log-directory' default to
$XDG_STATE_HOME/gascity, `home-directory' to the user's home and `gc-home' to
~/.gc.  The `group' and `create-account?' fields are ignored, since a Home
environment has no system accounts."
  (gascity-supervisor-configuration
   (inherit config)
   (state-directory
    (let ((directory (gascity-supervisor-configuration-state-directory config)))
      (if (toml-unset? directory) (home-gascity-state-directory) directory)))
   (home-directory
    (let ((directory (gascity-supervisor-configuration-home-directory config)))
      (if (toml-unset? directory) (home-gascity-home-directory) directory)))
   (log-directory
    (let ((directory (gascity-supervisor-configuration-log-directory config)))
      (if (toml-unset? directory) (home-gascity-log-directory) directory)))
   (gc-home
    (let ((directory (gascity-supervisor-configuration-gc-home config)))
      (if (toml-unset? directory) (home-gascity-gc-home) directory)))))

(define (home-gascity-supervisor-configurations value)
  "Return the supervisor configurations of the Home service VALUE with the
Home path defaults filled in, validated as the system service does except
that path fields may be runtime file names.  The `user' of each
configuration becomes `current': the supervisor runs as the user who owns the
Home environment, looked up when it starts."
  (map (lambda (config)
         (gascity-supervisor-configuration
          (inherit config)
          (user 'current)))
       (gascity-supervisor-configurations
        (if (and (list? value)
                 (every gascity-supervisor-configuration? value))
            (map home-gascity-supervisor-configuration value)
            value)
        #:runtime-file-names? #t)))


;;;
;;; Shepherd service names.
;;;

(define (home-gascity-supervisor-provision config)
  "Return the Home Shepherd service name of the provision one-shot of the
supervisor instance CONFIG: `home-gascity-provision', suffixed with its id."
  (string->symbol (string-append "home-gascity-provision"
                                 (gascity-supervisor-id-suffix config))))

(define (home-gascity-supervisor-shepherd-service-name config)
  "Return the Home Shepherd service name of the supervisor instance CONFIG:
`home-gascity-supervisor', suffixed with its id."
  (string->symbol (string-append "home-gascity-supervisor"
                                 (gascity-supervisor-id-suffix config))))


;;;
;;; Shepherd services.
;;;

(define (home-gascity-supervisor-provision-shepherd-service config)
  "Return the one-shot Home Shepherd service of the supervisor instance
CONFIG, which runs the provision program as the current user."
  (shepherd-service
   (documentation
    "Provision a Gas City city as a user service: genesis, site binding, \
packs and registry.")
   (provision (list (home-gascity-supervisor-provision config)))
   (requirement
    (gascity-supervisor-configuration-shepherd-requirement config))
   (one-shot? #t)
   (start #~(lambda args
              (zero? (spawn-command
                      (list #$(gascity-supervisor-provision-program
                               config))))))
   (stop #~(const #f))))

(define (home-gascity-supervisor-shepherd-service config)
  "Return the long-running Home Shepherd service of the supervisor instance
CONFIG, which runs `gc supervisor run' as the current user."
  (let ((home (gascity-file-name->gexp
               (gascity-supervisor-state-directory config))))
    (shepherd-service
     (documentation
      "Run a Gas City supervisor as a user service (gc supervisor run).")
     (provision (list (home-gascity-supervisor-shepherd-service-name config)))
     (requirement
      (cons (home-gascity-supervisor-provision config)
            (gascity-supervisor-configuration-shepherd-requirement config)))
     (start #~(make-forkexec-constructor
               #$(gascity-supervisor-command config)
               #:directory #$home
               #:log-file #$(gascity-file-name->gexp
                             (gascity-supervisor-log-file config))
               #:environment-variables
               #$(gascity-supervisor-environment config)))
     (stop #~(make-kill-destructor))
     (respawn? #t))))

(define (home-gascity-supervisor-shepherd-services value)
  "Return the Home Shepherd services of the supervisor instances of VALUE:
for each instance, the provision one-shot followed by the supervisor, which
requires it."
  (append-map (lambda (config)
                (list (home-gascity-supervisor-provision-shepherd-service
                       config)
                      (home-gascity-supervisor-shepherd-service config)))
              (home-gascity-supervisor-configurations value)))


;;;
;;; Activation and profile.
;;;

(define (home-gascity-supervisor-activation value)
  "Return the Home activation gexp of VALUE: create each instance's state
directory and write its generated files, without the chown of the system
activation."
  (let* ((configs (home-gascity-supervisor-configurations value))
         (directories
          (map (lambda (config)
                 (gascity-file-name->gexp
                  (gascity-supervisor-state-directory config)))
               configs)))
    #~(begin
        (use-modules (guix build utils))
        (for-each mkdir-p (list #$@directories))
        #$@(map (lambda (config)
                  #~(invoke
                     #$(gascity-supervisor-activation-program
                        config #:chown? #f)))
                configs))))

(define (home-gascity-supervisor-profile value)
  "Return the packages of the supervisor instances of VALUE."
  (delete-duplicates
   (map gascity-supervisor-configuration-package
        (home-gascity-supervisor-configurations value))))


;;;
;;; Service type.
;;;

(define home-gascity-service-type
  (service-type
   (inherit (system->home-service-type gascity-service-type))
   ;; The system extensions create an account and run as root under /var,
   ;; so they are replaced rather than inherited.
   (extensions
    (list (service-extension home-shepherd-service-type
                             home-gascity-supervisor-shepherd-services)
          (service-extension home-activation-service-type
                             home-gascity-supervisor-activation)
          (service-extension home-profile-service-type
                             home-gascity-supervisor-profile)))
   (default-value
     (list (home-gascity-supervisor-configuration
            (gascity-supervisor-configuration))))
   (description
    "Run Gas City supervisors (gc supervisor run) as user-level Shepherd
services.  This is the Home counterpart of @code{gascity-service-type}: the
value is a list of @code{gascity-supervisor-configuration} records, one per
supervisor process, and the supervisors run as the user that owns the Home
environment.  Each instance has its own @code{gc-home} (the registry,
settings, control socket and instance lock live under it) and its own API
@code{port}, so several supervisors coexist: a lone instance defaults to port
8372, and every instance of a multi-instance service must set @code{port}
explicitly.  The state and log directories default to
@file{$XDG_STATE_HOME/gascity} and @code{gc-home} to @file{$HOME/.gc}.  A
paired one-shot Shepherd service provisions each instance's cities (genesis,
site binding, optional pack fetching and the @file{cities.toml} registry)
before the supervisor starts.  Use @code{gascity-service-config} to configure
the common single-instance case, and pass @code{'()} when only extending a
configured service with further instances.")))

;; Let `guix-home-service-type' map the system service to this one.
(define-service-type-mapping
  gascity-service-type => home-gascity-service-type)

;;;
;;; Re-export the whole public interface of (r0man guix services gascity),
;;; so that a Home configuration only needs to import this module.
;;;

(eval-when (expand load eval)
  (module-re-export!
   (current-module)
   (module-map
    (lambda (symbol variable) symbol)
    (module-public-interface
     (resolve-module '(r0man guix services gascity))))))
