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
                (bright-lights-city
                 (string-append (getenv "HOME") "/my-project"))))))
   %base-home-services)))
