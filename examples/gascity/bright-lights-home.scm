;;; An interactive Home Gas City demo: the "bright-lights" city with the
;;; agent CLIs of bright-lights-common.scm and a declared rig, ~/my-project,
;;; ready for `gc sling my-project/claude ...'.  Run it with
;;; scripts/gascity/home-container, which shares your agent logins and drops
;;; you into a shell in an ephemeral `guix home container'.
;;;
;;;   guix home build -L modules examples/gascity/bright-lights-home.scm

(use-modules (gnu home)
             (gnu home services)
             (gnu packages base)
             (gnu packages gawk)
             (gnu packages version-control)
             (gnu services)
             (guix gexp)
             (r0man guix home services gascity))

;;; The %demo-* definitions.
(load (string-append (dirname (current-filename)) "/bright-lights-common.scm"))

(home-environment
 ;; The agent CLIs, and the tools gc's bead scripts expect on PATH.
 (packages
  (append %demo-provider-packages (list git sed gawk)))
 (services
  (cons
    (service home-gascity-service-type
             (gascity-service-config
              ;; Dolt requires a commit author identity for managed bd
              ;; storage; without one `gc init' fails at genesis.
              (dolt (gascity-supervisor-dolt-configuration
                            (user-name "Gas City")
                            (user-email "gascity@example.com")))
              ;; The agent CLIs on the agents' PATH.
              (packages %demo-provider-packages)
              (port %demo-port)
              (cities
               (list
                (gascity-city-configuration
                 (name "bright-lights")
                 ;; Fetch nothing: the example is self-contained and offline.
                 (install-packs? #f)
                 (workspace (gascity-workspace-configuration
                             (name "bright-lights")
                             (provider %demo-default-provider)))
                 (providers %demo-provider-records)
                 ;; The controller initializes a declared rig itself; do
                 ;; not also run `gc rig add'.
                 (rigs
                  (list
                   (gascity-rig-configuration
                    (name "my-project")
                    (path (string-append (getenv "HOME") "/my-project"))
                    (prefix "mp"))))
                 (daemon (gascity-daemon-configuration
                          (patrol-interval "30s")
                          (max-restarts 5)))
                 (pack (gascity-pack-configuration
                        (name "bright-lights")
                        (schema 2)
                        ;; The builtin packs `gc init' needs; gc ships
                        ;; these versions, so nothing is fetched.
                        (imports
                         (list
                          (cons "core"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                                 (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
                          (cons "bd"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//examples/bd")
                                 (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))))
                        ;; The tutorial's code reviewer, bound to the rig: sling to
                        ;; `my-project/reviewer'.
                        (agents (list %demo-reviewer-agent))))
                 ;; Its prompt.
                 (files %demo-files)
                 ;; Read mail is purged a day after it was read; mail itself stays
                 ;; with the default provider (beads).
                 (mail (gascity-mail-configuration
                        (retention-ttl "24h")))
                 ;; The city API listens on the loopback interface only.
                 (api (gascity-api-configuration
                       (bind "127.0.0.1"))))))))
   %base-home-services)))
