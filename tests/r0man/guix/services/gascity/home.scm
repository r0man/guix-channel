;;; Unit tests for the Home Gas City service.  Nothing is built or booted.

(define-module (test-r0man-guix-services-gascity-home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu services)
  #:use-module ((gnu services configuration)
                #:select (configuration-field-name))
  #:use-module (gnu services shepherd)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (r0man guix home services gascity)
  #:use-module (r0man guix services gascity)
  #:use-module (tests r0man guix services gascity test-support)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(define home-shepherd-services
  (@@ (r0man guix home services gascity)
      home-gascity-supervisor-shepherd-services))
(define home-activation
  (@@ (r0man guix home services gascity)
      home-gascity-supervisor-activation))

(define (supervisor . fields)
  (apply (lambda* (#:key (id 'unset) (port 8372) (state-directory 'unset)
                   (cities '()))
           (gascity-supervisor-configuration
            (id id) (port port) (state-directory state-directory)
            (cities cities)))
         fields))

(define (service-named name services)
  (find (lambda (service)
          (memq name (shepherd-service-provision service)))
        services))

(define (approximate-string thing)
  (format #f "~s" (gexp->approximate-sexp thing)))


(test-begin "gascity-home")

(test-group "public interface"
  (define (names module)
    (module-map (lambda (name variable) name) (resolve-interface module)))
  (define service-names (names '(r0man guix services gascity)))
  (define home-names (names '(r0man guix home services gascity)))

  (test-equal "the Home module exports all the service module does"
    '()
    (lset-difference eq? service-names home-names))
  (test-equal "field types and serializers are not exported"
    '()
    (filter (lambda (name)
              (let ((name (symbol->string name)))
                (any (lambda (prefix) (string-prefix? prefix name))
                     '("maybe-" "list-of-" "alist-of-" "required-"
                       "string-" "make-" "toml-" "gascity-serialize-"))))
            home-names))
  (test-equal "every record has its constructor, predicate, fields and accessors"
    '()
    (append-map
     (lambda (name)
       (let ((fields (module-ref (resolve-interface
                                  '(r0man guix services gascity))
                                 name))
             (stem (string->symbol
                    (string-drop-right (symbol->string name)
                                       (string-length "-fields")))))
         (lset-difference
          eq?
          (cons* stem (symbol-append stem '?)
                 (map (lambda (field)
                        (symbol-append stem '-
                                       (configuration-field-name field)))
                      fields))
          service-names)))
     (filter (lambda (name)
               (string-suffix? "-configuration-fields" (symbol->string name)))
             service-names))))

;;;
;;; Home path defaults.
;;;
;;; Home paths are resolved where the service runs, never in the environment
;;; of whoever builds the Home environment.

(define %home
  (passwd:dir (getpwuid (getuid))))

(define %builder-environment
  ;; An account building a home for another one.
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
  (format #f "~s" (approximate-deeply thing
                                     #:placeholder #f
                                     #:expand-program-files? #t)))

(define (as-home config)
  "Return CONFIG with the Home defaults filled in and running as the current
user, as `home-gascity-supervisor-configurations' leaves it."
  (gascity-supervisor-configuration
   (inherit (home-gascity-supervisor-configuration config))
   (user 'current)))

(define (default-config)
  (as-home (gascity-supervisor-configuration)))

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

(test-equal "gc-home and HOME come from the account, not from $HOME"
  (list (string-append %home "/.gc") %home)
  (with-environment '(("HOME" . "/home/builder"))
    (lambda ()
      (let ((config (default-config)))
        (list (resolve (gascity-supervisor-gc-home config))
              (resolve (gascity-supervisor-home-directory config)))))))

(test-equal "derived paths stay runtime file names"
  '("$XDG_STATE_HOME/gascity/swarm"
    "~/.dolt/config_global.json"
    "~/.gc/secrets.env"
    "~/.gc/.gascity-provision-stamp")
  (let* ((config (as-home
                  (gascity-supervisor-configuration
                   (cities (list (gascity-city-configuration
                                  (name "swarm")))))))
         (city (car (gascity-supervisor-configuration-cities config))))
    (map key
         (list (gascity-city-directory config city)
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
  '("/scratch/state" "/scratch/log" "/scratch/gc")
  (let ((config (home-gascity-supervisor-configuration
                 (gascity-supervisor-configuration
                  (state-directory "/scratch/state")
                  (log-directory "/scratch/log")
                  (gc-home "/scratch/gc")))))
    (list (gascity-supervisor-state-directory config)
          (gascity-supervisor-log-directory config)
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

(test-equal "runtime file name keys normalize lexical aliases"
  '("~" "~/.gc" "~/.gc" "~/.gc" "$XDG_STATE_HOME/city"
    "$XDG_STATE_HOME/city")
  (map key
       (list (gascity-home-file-name ".")
             (gascity-home-file-name ".gc")
             (gascity-home-file-name "./.gc/")
             (gascity-home-file-name "a/../.gc")
             (gascity-state-home-file-name "city")
             (gascity-state-home-file-name "./city/"))))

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

(test-assert "the system service rejects the current user"
  (string-contains
   (error-message
    (lambda ()
      (gascity-supervisor-configurations
       (list (gascity-supervisor-configuration (user 'current))))))
   "'user' must be a user name"))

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

(test-assert "runtime gc-home aliases are rejected as duplicates"
  (let ((message
         (error-message
          (lambda ()
            (home-gascity-supervisor-configurations
             (list
              (gascity-supervisor-configuration
               (id "a") (port 8372)
               (gc-home (gascity-home-file-name ".gc"))
               (state-directory "/srv/state-a")
               (log-directory "/srv/log-a"))
              (gascity-supervisor-configuration
               (id "b") (port 8373)
               (gc-home (gascity-home-file-name "a/../.gc/"))
               (state-directory "/srv/state-b")
               (log-directory "/srv/log-b"))))))))
    (and message
         (string-contains message "'gc-home'")
         (string-contains message "~/.gc"))))

(test-assert "runtime XDG state-home gc-home aliases are rejected as duplicates"
  (let ((message
         (error-message
          (lambda ()
            (home-gascity-supervisor-configurations
             (list
              (gascity-supervisor-configuration
               (id "a") (port 8372)
               (gc-home (gascity-state-home-file-name "city"))
               (state-directory "/srv/state-a")
               (log-directory "/srv/log-a"))
              (gascity-supervisor-configuration
               (id "b") (port 8373)
               (gc-home (gascity-state-home-file-name "./city/"))
               (state-directory "/srv/state-b")
               (log-directory "/srv/log-b"))))))))
    (and message
         (string-contains message "'gc-home'")
         (string-contains message "$XDG_STATE_HOME/city"))))

(test-assert "runtime city directory aliases are rejected as duplicates"
  (let ((message
         (error-message
          (lambda ()
            (home-gascity-supervisor-configurations
             (list
              (gascity-supervisor-configuration
               (id "a") (port 8372)
               (gc-home "/srv/gc-a")
               (state-directory "/srv/state-a")
               (log-directory "/srv/log-a")
               (cities (list (gascity-city-configuration
                              (name "one")
                              (directory (gascity-state-home-file-name
                                          "cities/swarm"))))))
              (gascity-supervisor-configuration
               (id "b") (port 8373)
               (gc-home "/srv/gc-b")
               (state-directory "/srv/state-b")
               (log-directory "/srv/log-b")
               (cities (list (gascity-city-configuration
                              (name "two")
                              (directory (gascity-state-home-file-name
                                          "cities/other/../swarm/"))))))))))))
    (and message
         (string-contains message "directory")
         (string-contains message "$XDG_STATE_HOME/cities/swarm"))))

(test-equal "distinct runtime gc-home and city directory paths are accepted"
  '(8372 8373)
  (map gascity-supervisor-port
       (home-gascity-supervisor-configurations
        (list
         (gascity-supervisor-configuration
          (id "a") (port 8372)
          (gc-home (gascity-home-file-name ".gc-a"))
          (state-directory "/srv/state-a")
          (log-directory "/srv/log-a")
          (cities (list (gascity-city-configuration
                         (name "one")
                         (directory (gascity-home-file-name "cities/one"))))))
         (gascity-supervisor-configuration
          (id "b") (port 8373)
          (gc-home (gascity-home-file-name ".gc-b"))
          (state-directory "/srv/state-b")
          (log-directory "/srv/log-b")
          (cities (list (gascity-city-configuration
                         (name "two")
                         (directory (gascity-home-file-name
                                     "cities/two"))))))))))

(test-assert "a home instance may name a privileged group, which it ignores"
  (pair? (home-gascity-supervisor-configurations
          (list (gascity-supervisor-configuration (group "wheel"))))))

(test-assert "home instances declaring different users still share the current user's tmux socket"
  (let ((message (error-message
                  (lambda ()
                    (home-gascity-supervisor-configurations
                     (list
                      (gascity-supervisor-configuration
                       (id "a") (user "alice")
                       (port 8372) (gc-home "/srv/gc-a")
                       (state-directory "/srv/state-a")
                       (log-directory "/srv/log-a")
                       (cities (list (gascity-city-configuration
                                      (name "town")))))
                      (gascity-supervisor-configuration
                       (id "b") (user "bob")
                       (port 8373) (gc-home "/srv/gc-b")
                       (state-directory "/srv/state-b")
                       (log-directory "/srv/log-b")
                       (cities (list (gascity-city-configuration
                                      (name "town")))))))))))
    (and message
         (string-contains message "tmux socket")
         (string-contains message "town")
         (string-contains message "the current user")
         (not (string-contains message "alice")))))

(test-equal "home instances with distinct [session].socket values are accepted"
  '(8372 8373)
  (map gascity-supervisor-port
       (home-gascity-supervisor-configurations
        (list
         (gascity-supervisor-configuration
          (id "a") (user "alice")
          (port 8372) (gc-home "/srv/gc-a")
          (state-directory "/srv/state-a")
          (log-directory "/srv/log-a")
          (cities (list (gascity-city-configuration
                         (name "town")
                         (session (gascity-session-configuration
                                   (socket "town-a")))))))
         (gascity-supervisor-configuration
          (id "b") (user "bob")
          (port 8373) (gc-home "/srv/gc-b")
          (state-directory "/srv/state-b")
          (log-directory "/srv/log-b")
          (cities (list (gascity-city-configuration
                         (name "town")
                         (session (gascity-session-configuration
                                   (socket "town-b")))))))))))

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

(test-equal "USER and LOGNAME are looked up when the Home supervisor starts"
  (let ((me (passwd:name (getpwuid (getuid)))))
    (list 'current '(passwd:name (getpwuid (getuid))) me me))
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
  (let ((source (deep-string
                 (shepherd-service-start
                  (service-named 'home-gascity-supervisor
                                 (home-shepherd-services (list (supervisor))))))))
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

(let* ((services (home-shepherd-services
                  (list (supervisor #:id "a"))))
       (service (service-named 'home-gascity-supervisor-a services))
       (stop (deep-string (shepherd-service-stop service))))
  (test-assert "the home supervisor stops through gc supervisor stop --wait"
    (string-contains
     stop "\"supervisor\" \"stop\" \"--wait\" \"--wait-timeout\" \"120s\""))
  (test-assert "the home stop command runs as the current user"
    (string-contains stop "#:user #f #:group #f"))
  (test-assert "the home stop command gets the supervisor's GC_HOME"
    (string-contains stop "GC_HOME"))
  (test-assert "the home stop-all action stops the home supervisor"
    (string-contains
     (approximate-string
      (shepherd-action-procedure
       (car ((@@ (gnu services shepherd) shepherd-service-actions) service))))
     "(lookup-service (quote home-gascity-supervisor-a))")))

(test-assert "a home supervisor that preserves sessions stops with SIGTERM"
  (let ((service (service-named
                  'home-gascity-supervisor
                  (home-shepherd-services
                   (list (gascity-supervisor-configuration
                          (port 8372) (preserve-sessions-on-stop? #t)
                          (stop-timeout 90)))))))
    (string-contains (approximate-string (shepherd-service-stop service))
                     "(make-kill-destructor #:grace-period 90)")))

(test-equal "the home supervisor log file is under the state directory"
  "$XDG_STATE_HOME/gascity/supervisor-a.log"
  (key (gascity-supervisor-log-file
        (car (home-gascity-supervisor-configurations
              (list (supervisor #:id "a")))))))

(test-assert "the home activation creates the state directory"
  (let ((source (deep-string (home-activation (list (supervisor))))))
    (and (string-contains source "#:state-directory")
         (string-contains source "XDG_STATE_HOME")
         (string-contains source "\"/gascity\""))))

;;;
;;; A failing activation.
;;;
;;; The activation gexps are run with plain `guile'.  Their activation
;;; programs are store items, which `write-program-source' replaces by a file
;;; that does not exist (so the program fails), or, with %SUCCEED, by `true'.

(define %succeed
  (lambda (thing)
    (and (equal? thing '(*approximate*)) "true")))

(define (activation-directory name)
  (let ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                  "/gascity-activation-failure-" name "-"
                                  (number->string (getpid)))))
    (system* "rm" "-rf" directory)
    (mkdir directory)
    directory))

(define (instance directory id state-directory port)
  (gascity-supervisor-configuration
   (id id)
   (port port)
   (state-directory state-directory)
   (gc-home (string-append state-directory "/.gc"))
   (log-directory (string-append directory "/log"))))

(define (failure-file directory id)
  (string-append directory "/log/supervisor-" id "-activation-failed"))

(define (run-activation gexp directory . rewrite)
  (apply run-program (program-file "activation" gexp)
         (string-append directory "/activation.scm")
         (if (null? rewrite) '() (list #:rewrite (car rewrite)))))

(test-group "a home instance whose activation fails"
  ;; `bad' cannot create its state directory below a plain file; `good'
  ;; succeeds and has a failure recorded by an earlier activation.
  (define directory (activation-directory "home"))
  (call-with-output-file (string-append directory "/file") (const #t))
  (mkdir (string-append directory "/log"))
  (call-with-output-file (failure-file directory "good") (const #t))
  (define status
    (run-activation
     (home-activation
      (list (instance directory "bad" (string-append directory "/file/state")
                      8372)
            (instance directory "good" (string-append directory "/good")
                      8373)))
     directory %succeed))
  (test-eqv "does not abort the Home activation" 0 status)
  (test-assert "is recorded"
    (file-exists? (failure-file directory "bad")))
  (test-assert "does not stop the next instance"
    (file-exists? (string-append directory "/good")))
  (test-assert "a successful activation clears an earlier failure"
    (not (file-exists? (failure-file directory "good")))))


(test-assert "the provision refuses to run after a failed activation"
  (let* ((config (instance "/srv" "a" "/srv/a" 8372))
         (source (deep-string
                  (gascity-supervisor-provision-program config))))
    (and (string-contains source (failure-file "/srv" "a"))
         (string-contains (module-source '(r0man guix services gascity provision))
                          "the last activation failed"))))

;;;
;;; System to Home service mapping.
;;;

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

(test-rendered-documents)

(test-end "gascity-home")
