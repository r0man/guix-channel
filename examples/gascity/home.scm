;;; A minimal Home Gas City configuration: one user-level supervisor with a
;;; single city, "swarm", using the builtin "claude" provider.  State and logs
;;; live under $XDG_STATE_HOME/gascity and GC_HOME is ~/.gc.
;;;
;;; From the repository root, build it or run it in a throwaway container:
;;;
;;;   guix home build -L modules examples/gascity/home.scm
;;;   guix home container -L modules examples/gascity/home.scm -- gc --version

(use-modules (gnu home)
             (gnu home services)
             (gnu services)
             (r0man guix home services gascity))

(home-environment
 (services
  (append
   (list
    (service home-gascity-service-type
             (gascity-service-config
              ;; Dolt requires a commit author identity for managed bd
              ;; storage; without one `gc init' fails at genesis.
              (dolt (gascity-supervisor-dolt-configuration
                            (user-name "Gas City")
                            (user-email "gascity@example.com")))
              (cities
               (list
                (gascity-city-configuration
                 (name "swarm")
                 ;; Fetch nothing: the example is self-contained and offline.
                 (install-packs? #f)
                 (workspace (gascity-workspace-configuration
                             (name "swarm")
                             (provider "claude")))
                 (providers
                  (list (cons "claude"
                              (gascity-provider-configuration
                               (base "builtin:claude")))))
                 (daemon (gascity-daemon-configuration
                          (patrol-interval "30s")
                          (max-restarts 5)))
                 (pack (gascity-pack-configuration
                        (name "swarm")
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
                                 (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))))))
                 ;; Read mail is purged a day after it was read; mail itself stays
                 ;; with the default provider (beads).
                 (mail (gascity-mail-configuration
                        (retention-ttl "24h")))
                 ;; The city API listens on the loopback interface only.
                 (api (gascity-api-configuration
                       (bind "127.0.0.1")))))))))
   %base-home-services)))
