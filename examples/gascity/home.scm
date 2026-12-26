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

;;; The minimal-city and builtin pack helpers.
(load (string-append (dirname (current-filename)) "/common.scm"))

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
                 (inherit (minimal-city "swarm"))
                 (daemon (gascity-daemon-configuration
                          (patrol-interval "30s")
                          (max-restarts 5)))
                 ;; Read mail is purged a day after it was read; mail itself stays
                 ;; with the default provider (beads).
                 (mail (gascity-mail-configuration
                        (retention-ttl "24h")))
                 ;; The city API listens on the loopback interface only.
                 (api (gascity-api-configuration
                       (bind "127.0.0.1")))))))))
   %base-home-services)))
