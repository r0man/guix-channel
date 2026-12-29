;;; Home configuration run by `scripts/gascity/container-smoke-test stop' and
;;; `stop-preserve' with the real `gc' in `guix home container': a city with
;;; one agent session that is always running, so that the checks can see
;;; what `herd stop' and `herd stop-all' leave behind.  The agent is `sleep',
;;; which needs no credentials.  GASCITY_SMOKE_PRESERVE=1 sets
;;; `preserve-sessions-on-stop?'.

(use-modules (gnu home)
             (gnu home services)
             (gnu packages base)
             (gnu packages tmux)
             (gnu services)
             (guix gexp)
             (r0man guix home services gascity))

(define %preserve?
  (equal? "1" (getenv "GASCITY_SMOKE_PRESERVE")))

(define %pin
  ;; The pin the gc binary pre-seeds, so nothing is fetched.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(home-environment
 (packages (list tmux))
 (services
  (append
   (list
    (service home-gascity-service-type
             (gascity-service-config
              (preserve-sessions-on-stop? %preserve?)
              (stop-timeout 150)
              (dolt (gascity-supervisor-dolt-configuration
                     (user-name "Gas City")
                     (user-email "gascity@example.com")))
              (cities
               (list
                (gascity-city-configuration
                 (name "stopper")
                 (install-packs? #f)
                 (workspace (gascity-workspace-configuration
                             (name "stopper")
                             (provider "sleeper")))
                 (providers
                  (list (cons "sleeper"
                              (gascity-provider-configuration
                               (command (file-append coreutils "/bin/sleep"))
                               (args '("100000"))
                               (prompt-mode "none")
                               (process-names '("sleep"))))))
                 (named-sessions
                  (list (gascity-named-session-configuration
                         (template "worker")
                         (mode "always"))))
                 (pack (gascity-pack-configuration
                        (name "stopper")
                        (schema 2)
                        (imports
                         (list
                          (cons "core"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                                 (version %pin)))
                          (cons "bd"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//examples/bd")
                                 (version %pin)))))
                        (agents
                         (list (gascity-agent-configuration
                                (name "worker")
                                (provider "sleeper"))))))))))))
   %base-home-services)))
