;;; Unit tests for the Home Gas City service: the home path defaults, the
;;; validation of the service value, the suffixed Home Shepherd service names
;;; and their requirements, the activation that creates the state directory,
;;; and the mapping of a system service value to the Home service type.
;;; Nothing is built or booted.

(define-module (test-r0man-guix-services-gascity-home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (r0man guix home services gascity)
  #:use-module (r0man guix services gascity)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

;; The extension procedures are private; reach them directly.
(define home-shepherd-services
  (@@ (r0man guix home services gascity)
      home-gascity-supervisor-shepherd-services))
(define home-activation
  (@@ (r0man guix home services gascity)
      home-gascity-supervisor-activation))

(define (supervisor . fields)
  ;; Shorthand for a supervisor configuration.  A single instance does not
  ;; have to set a port, so default to the one Gas City uses.
  (apply (lambda* (#:key (id #f) (port 8372) (state-directory 'unset)
                   (cities '()))
           (gascity-supervisor-configuration
            (id id) (port port) (state-directory state-directory)
            (cities cities)))
         fields))

(define (error-message thunk)
  "Call THUNK and return the text of the formatted message it raises, or #f
if it returns normally."
  (guard (c ((formatted-message? c)
             (apply format #f (formatted-message-string c)
                    (formatted-message-arguments c))))
    (thunk)
    #f))

(define (with-environment bindings thunk)
  "Call THUNK with BINDINGS, a list of (NAME . VALUE), in the environment.
A #f VALUE unsets NAME.  The previous environment is restored afterwards."
  (define names (map car bindings))
  (define saved (map (lambda (name) (cons name (getenv name))) names))
  (define (apply-bindings bindings)
    (for-each (lambda (binding)
                (if (cdr binding)
                    (setenv (car binding) (cdr binding))
                    (unsetenv (car binding))))
              bindings))
  (dynamic-wind
    (lambda () (apply-bindings bindings))
    thunk
    (lambda () (apply-bindings saved))))

(define (service-named name services)
  (find (lambda (service)
          (memq name (shepherd-service-provision service)))
        services))

(define (approximate-string thing)
  (format #f "~s" (gexp->approximate-sexp thing)))


(test-begin "gascity-home")

;;;
;;; Home path defaults.
;;;
;;; The Home paths are runtime file names: they are resolved where the
;;; service runs, from the account's passwd entry and XDG_STATE_HOME, and
;;; never from the environment of whoever builds the Home environment.

(define %home
  ;; The home directory of the account the tests run as, which is what a
  ;; runtime home file name resolves to.
  (passwd:dir (getpwuid (getuid))))

(define %builder-environment
  ;; The environment of an account that builds a home for another one.
  '(("HOME" . "/home/builder") ("XDG_STATE_HOME" . "/builder-state")))

(define (resolve name)
  "Resolve the file name NAME, a string or a runtime file name, in the current
environment, as the process that uses it would."
  (let ((value (gascity-file-name->gexp name)))
    (if (gexp? value)
        (eval (gexp->approximate-sexp value) (current-module))
        value)))

(define (key name)
  ((@@ (r0man guix services gascity) gascity-file-name-key) name))

(define (deep-string thing)
  "Return the approximate source of THING, a gexp, a program file or a
structure holding them, with every nested gexp and program file expanded."
  (format #f "~s"
          (let deep ((thing thing))
            (cond ((gexp? thing) (deep (gexp->approximate-sexp thing)))
                  ((program-file? thing) (deep (program-file-gexp thing)))
                  ((pair? thing) (cons (deep (car thing)) (deep (cdr thing))))
                  (else thing)))))

(define (default-config)
  (home-gascity-supervisor-configuration (gascity-supervisor-configuration)))

(test-equal "the home defaults are runtime file names"
  '("$XDG_STATE_HOME/gascity" "$XDG_STATE_HOME/gascity" "~" "~/.gc")
  (with-environment %builder-environment
    (lambda ()
      (let ((config (default-config)))
        (map key
             (list (gascity-supervisor-state-directory config)
                   (gascity-supervisor-log-directory config)
                   (gascity-supervisor-home-directory config)
                   (gascity-supervisor-gc-home config)))))))

(test-equal "the state directory follows XDG_STATE_HOME where it runs"
  "/state/gascity"
  (with-environment '(("XDG_STATE_HOME" . "/state"))
    (lambda () (resolve (home-gascity-state-directory)))))

(test-equal "the state directory falls back to the account's home"
  (string-append %home "/.local/state/gascity")
  (with-environment '(("XDG_STATE_HOME" . #f) ("HOME" . "/home/builder"))
    (lambda () (resolve (home-gascity-state-directory)))))

(test-equal "a relative XDG_STATE_HOME is ignored"
  (string-append %home "/.local/state/gascity")
  (with-environment '(("XDG_STATE_HOME" . "state"))
    (lambda () (resolve (home-gascity-state-directory)))))

(test-equal "the log directory is the state directory"
  (key (home-gascity-state-directory))
  (key (home-gascity-log-directory)))

(test-equal "gc-home and HOME come from the account, not from $HOME"
  (list (string-append %home "/.gc") %home)
  (with-environment '(("HOME" . "/home/builder"))
    (lambda ()
      (let ((config (default-config)))
        (list (resolve (gascity-supervisor-gc-home config))
              (resolve (gascity-supervisor-home-directory config)))))))

(test-equal "derived paths stay runtime file names"
  '("$XDG_STATE_HOME/gascity/swarm"
    "$XDG_STATE_HOME/gascity/tmp"
    "$XDG_STATE_HOME/gascity/.dolt/config_global.json"
    "~/.gc/secrets.env"
    "~/.gc/.gascity-provision-stamp")
  (let* ((config (home-gascity-supervisor-configuration
                  (gascity-supervisor-configuration
                   (cities (list (gascity-city-configuration
                                  (name "swarm")))))))
         (city (car (gascity-supervisor-configuration-cities config))))
    (map key
         (list (gascity-city-directory config city)
               ((@@ (r0man guix services gascity)
                    gascity-supervisor-tmp-directory) config)
               (gascity-supervisor-dolt-config-file config)
               (gascity-supervisor-secrets-file config)
               (gascity-supervisor-provision-stamp-file config)))))

(test-equal "a city directory resolves below the state directory"
  "/state/gascity/swarm"
  (with-environment '(("XDG_STATE_HOME" . "/state"))
    (lambda ()
      (let* ((config (home-gascity-supervisor-configuration
                      (gascity-supervisor-configuration
                       (cities (list (gascity-city-configuration
                                      (name "swarm"))))))))
        (resolve (gascity-city-directory
                  config
                  (car (gascity-supervisor-configuration-cities config))))))))

(test-equal "explicit paths are not overridden by the home defaults"
  '("/scratch/state" "/scratch/log" "/scratch/home" "/scratch/gc")
  (let ((config (home-gascity-supervisor-configuration
                 (gascity-supervisor-configuration
                  (state-directory "/scratch/state")
                  (log-directory "/scratch/log")
                  (home-directory "/scratch/home")
                  (gc-home "/scratch/gc")))))
    (list (gascity-supervisor-state-directory config)
          (gascity-supervisor-log-directory config)
          (gascity-supervisor-home-directory config)
          (gascity-supervisor-gc-home config))))

(test-equal "explicit runtime file names are accepted"
  '("~/.gc-work" "$XDG_STATE_HOME/work")
  (let ((config (car (home-gascity-supervisor-configurations
                      (list (gascity-supervisor-configuration
                             (port 8372)
                             (gc-home (gascity-home-file-name ".gc-work"))
                             (state-directory
                              (gascity-state-home-file-name "work"))))))))
    (list (key (gascity-supervisor-gc-home config))
          (key (gascity-supervisor-state-directory config)))))

(test-assert "a runtime file name must be relative"
  (guard (c ((formatted-message? c) #t))
    (gascity-home-file-name "/etc")
    #f))

(test-assert "the system service rejects runtime file names"
  (string-contains
   (error-message
    (lambda ()
      (gascity-supervisor-configurations
       (list (gascity-supervisor-configuration
              (gc-home (gascity-home-file-name ".gc")))))))
   "'gc-home' must be an absolute file name"))

(test-assert "environment-variables may not move a path's XDG_STATE_HOME"
  (string-contains
   (error-message
    (lambda ()
      (home-gascity-supervisor-configurations
       (list (gascity-supervisor-configuration
              (port 8372)
              (environment-variables '("XDG_STATE_HOME=/elsewhere")))))))
   "must not set XDG_STATE_HOME"))

(test-equal "environment-variables may set XDG_STATE_HOME when no path uses it"
  1
  (length (home-gascity-supervisor-configurations
           (list (gascity-supervisor-configuration
                  (port 8372)
                  (state-directory "/scratch/state")
                  (log-directory "/scratch/log")
                  (environment-variables '("XDG_STATE_HOME=/elsewhere")))))))

(test-assert "the home supervisor environment resolves HOME where it runs"
  (let* ((environment (gascity-supervisor-static-environment (default-config)))
         (home (assoc-ref environment "HOME")))
    (and (gexp? home)
         (string=? %home (eval (gexp->approximate-sexp home)
                               (current-module))))))

;; The point of the runtime file names: building the home as another account
;; leaves no trace of that account's paths in what the home runs.
(test-assert "the builder's HOME and XDG_STATE_HOME do not leak into the home"
  (with-environment %builder-environment
    (lambda ()
      (let* ((value (list (gascity-supervisor-configuration
                           (cities (list (gascity-city-configuration
                                          (name "swarm")))))))
             (configs (home-gascity-supervisor-configurations value))
             (source
              (deep-string
               (list (map shepherd-service-start (home-shepherd-services value))
                     (home-activation value)
                     (map (lambda (config)
                            (list (gascity-supervisor-activation-program
                                   config #:chown? #f)
                                  (gascity-supervisor-provision-program config)
                                  (gascity-supervisor-command config)))
                          configs)))))
        (and (not (string-contains source "/home/builder"))
             (not (string-contains source "/builder-state"))
             (string-contains source "XDG_STATE_HOME")
             (string-contains source "(passwd:dir (getpwuid (getuid)))"))))))

(test-assert "the supervisor gets its secrets paths from Shepherd"
  (let ((source (deep-string
                 (shepherd-service-start
                  (service-named 'home-gascity-supervisor
                                 (home-shepherd-services
                                  (list (supervisor))))))))
    (string-contains source "\"/.gc/secrets.env\"")))

;;;
;;; The service value.
;;;

(test-equal "the default value is one instance whose paths are the home ones"
  (map key (list (home-gascity-state-directory) (home-gascity-gc-home)))
  (let ((configs (home-gascity-supervisor-configurations
                  (service-type-default-value home-gascity-service-type))))
    (map key
         (list (gascity-supervisor-state-directory (car configs))
               (gascity-supervisor-gc-home (car configs))))))

(test-equal "a home value normalizes to its configurations"
  1
  (length (home-gascity-supervisor-configurations
           (list (supervisor)))))

(test-equal "the home value derives the state directory from XDG_STATE_HOME"
  (list "/state/gascity" "/state/gascity")
  (with-environment '(("XDG_STATE_HOME" . "/state"))
    (lambda ()
      (let ((config (car (home-gascity-supervisor-configurations
                          (list (supervisor))))))
        (list (resolve (gascity-supervisor-state-directory config))
              (resolve (gascity-supervisor-log-directory config)))))))

(test-assert "a bare configuration is rejected"
  (string-contains
   (error-message (lambda () (home-gascity-supervisor-configurations #f)))
   "must be a list"))

(test-assert "two instances sharing a gc-home are rejected"
  (string-contains
   (error-message
    (lambda ()
      (home-gascity-supervisor-configurations
       (list (supervisor #:id "a" #:port 8372)
             (supervisor #:id "b" #:port 8373)))))
   "gc-home"))

;;;
;;; Home Shepherd services.
;;;

(test-equal "one home provision one-shot and supervisor per instance"
  '((home-gascity-provision) (home-gascity-supervisor))
  (map shepherd-service-provision
       (home-shepherd-services (list (supervisor)))))

(test-equal "the home provision and supervisor names are suffixed with the id"
  '((home-gascity-provision-a) (home-gascity-supervisor-a))
  (map shepherd-service-provision
       (home-shepherd-services (list (supervisor #:id "a")))))

(test-equal "the home supervisor requires the home provision one-shot"
  '(home-gascity-provision)
  (shepherd-service-requirement
   (service-named 'home-gascity-supervisor
                  (home-shepherd-services (list (supervisor))))))

(test-equal "the suffixed home supervisor requires its suffixed one-shot"
  '(home-gascity-provision-a)
  (shepherd-service-requirement
   (service-named 'home-gascity-supervisor-a
                  (home-shepherd-services (list (supervisor #:id "a"))))))

(test-equal "the home services also require the shepherd-requirement"
  '((sops-secrets) (home-gascity-provision sops-secrets))
  (map shepherd-service-requirement
       (home-shepherd-services
        (list (gascity-supervisor-configuration
               (port 8372)
               (shepherd-requirement '(sops-secrets)))))))

(test-assert "the home provision one-shot is a one-shot"
  (shepherd-service-one-shot?
   (service-named 'home-gascity-provision
                  (home-shepherd-services (list (supervisor))))))

;; The Home supervisor runs as the user that owns the Home environment, so
;; its USER and LOGNAME name that user, whatever the `user' field says and
;; whoever builds the home: the name is looked up where the supervisor starts.
(test-equal "USER and LOGNAME are looked up when the Home supervisor starts"
  (let ((me (passwd:name (getpwuid (getuid)))))
    (list 'current '(passwd:name (getpwuid (getuid))) me me))
  ;; The builder's environment must not leak in.
  (with-environment '(("USER" . "builder") ("LOGNAME" . "builder"))
    (lambda ()
      (let* ((config (car (home-gascity-supervisor-configurations
                           (list (gascity-supervisor-configuration
                                  (port 8372)
                                  (user "gascity"))))))
             (environment (gascity-supervisor-static-environment config))
             (user (assoc-ref environment "USER")))
        (list (gascity-supervisor-user config)
              (gexp->approximate-sexp user)
              (eval (gexp->approximate-sexp user) (current-module))
              (eval (gexp->approximate-sexp (assoc-ref environment "LOGNAME"))
                    (current-module)))))))

(test-assert "the Home Shepherd environment computes USER and LOGNAME itself"
  (let ((source (format #f "~s"
                        (let deep ((thing (shepherd-service-start
                                           (service-named
                                            'home-gascity-supervisor
                                            (home-shepherd-services
                                             (list (supervisor)))))))
                          (cond ((gexp? thing)
                                 (deep (gexp->approximate-sexp thing)))
                                ((pair? thing)
                                 (cons (deep (car thing)) (deep (cdr thing))))
                                (else thing))))))
    (and (string-contains
          source
          "(string-append \"USER\" \"=\" (passwd:name (getpwuid (getuid))))")
         (string-contains
          source
          "(string-append \"LOGNAME\" \"=\" (passwd:name (getpwuid (getuid))))"))))

(test-assert "the home supervisor start drops #:user"
  (let ((service (service-named 'home-gascity-supervisor
                                (home-shepherd-services (list (supervisor))))))
    (not (string-contains (approximate-string (shepherd-service-start service))
                          "#:user"))))

(test-assert "the home provision one-shot start drops #:user"
  (let ((service (service-named 'home-gascity-provision
                                (home-shepherd-services (list (supervisor))))))
    (not (string-contains (approximate-string (shepherd-service-start service))
                          "#:user"))))

(test-equal "the home supervisor log file is under the state directory"
  "$XDG_STATE_HOME/gascity/supervisor-a.log"
  (key (gascity-supervisor-log-file
        (car (home-gascity-supervisor-configurations
              (list (supervisor #:id "a")))))))

(test-assert "the home activation creates the state directory"
  (let ((source (deep-string (home-activation (list (supervisor))))))
    (and (string-contains source "(for-each mkdir-p (list")
         (string-contains source "XDG_STATE_HOME")
         (string-contains source "\"/gascity\""))))

;;;
;;; System to Home service mapping.
;;;
;;; Guix does not map the services of a Home environment through
;;; 'system->home-service-type' (see (gnu home services)); the mapping is
;;; applied to the extension targets of a system service type, and
;;; 'system->home-service-type' is the documented mapping API.  The entry
;;; 'gascity-service-type => home-gascity-service-type' makes a system
;;; service type that extends the system Gas City service derive to the Home
;;; service type.

;; A stand-in for such a service type.
(define gascity-container-service-type
  (service-type
   (name 'gascity-container)
   (extensions (list (service-extension gascity-service-type (const '()))))
   (description "A stand-in for a system service type that extends Gas City.")))

(test-eq "a gascity extension is mapped to the home service type"
  home-gascity-service-type
  (service-extension-target
   (find (lambda (extension)
           (eq? (service-type-name (service-extension-target extension))
                'home-gascity))
         (service-type-extensions
          (system->home-service-type gascity-container-service-type)))))

(test-equal "the derived home type extends shepherd, activation and profile"
  (list home-shepherd-service-type
        home-activation-service-type
        home-profile-service-type)
  (map service-extension-target
       (service-type-extensions home-gascity-service-type)))

(test-end "gascity-home")
