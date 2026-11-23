;;; An interactive, ephemeral Home Gas City demo: a fresh "bright-lights" city.
;;;
;;; It runs one user-level Gas City supervisor with a single city named
;;; "bright-lights" that uses the builtin "claude" provider (or "pi", or both:
;;; see GASCITY_DEMO_PROVIDER below), the same minimal shape as
;;; examples/gascity/home.scm.  The city also declares the tutorial's
;;; project rig `~/my-project', so `cd ~/my-project && gc sling
;;; my-project/claude ...' has a target out of the box (the controller
;;; initializes the declared rig when the city starts; the wrapper waits for
;;; its bead store before dropping into the shell, and runs no `gc rig add').  On
;;; top of that it puts the agent CLI
;;; on both the supervisor's agent PATH (so `gc sling' can spawn an agent) and
;;; the interactive user's PATH (so `claude' or `pi' can be run by hand).
;;;
;;; GASCITY_DEMO_PROVIDER, read when the environment is built, chooses the
;;; providers: "claude" (the default), "pi", or both, comma-separated; the
;;; first is the city's default provider.
;;;
;;; The state and log directories live under $XDG_STATE_HOME/gascity (or
;;; $HOME/.local/state/gascity) and GC_HOME is $HOME/.gc, so `guix home
;;; container' keeps the whole city on its volatile tmpfs.
;;;
;;; scripts/gascity-home-container wraps the invocation, shares the host's
;;; ~/.claude, ~/.claude.json and ~/.pi read-write (so an existing login
;;; works; the agents can read and modify them), waits for the supervisor and
;;; drops the user into a login shell.  Build the environment without installing anything:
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

;;; The providers of the city (GASCITY_DEMO_PROVIDER), shared with the system
;;; demo: %demo-provider-packages, %demo-default-provider,
;;; %demo-provider-records and %demo-port.
(load (string-append (dirname (current-filename)) "/bright-lights-common.scm"))

(home-environment
 ;; On the interactive user's PATH: the agent CLIs, plus the git/sed/gawk
 ;; that `gc rig add' and the bundled bead shim (`gc-beads-bd.sh') look up by
 ;; name (the supervisor feeds them to its agents separately).
 (packages
  (append %demo-provider-packages (list git sed gawk)))
 (services
  ;; The Home service's supervisor runs with the user's real HOME, so the
  ;; agents find the host state the wrapper shares there (~/.claude,
  ;; ~/.claude.json, ~/.pi) without an extra service.
  (cons
    (service home-gascity-service-type
             (gascity-service-config
              ;; Dolt requires a commit author identity for managed bd
              ;; storage; without one `gc init' fails at genesis.
              (dolt (gascity-supervisor-dolt-configuration
                            (user-name "Gas City")
                            (user-email "gascity@example.com")))
              ;; The agent CLIs on the supervisor's agent PATH, so that a
              ;; spawned session resolves `claude' or `pi' by name.
              (packages %demo-provider-packages)
              ;; The container shares the host network namespace, so the
              ;; supervisor must not sit on the default 8372 (a host
              ;; supervisor likely owns it).  GASCITY_DEMO_PORT overrides the
              ;; default for the rare host that already uses 18372.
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
                 ;; The tutorial's project rig, declared so it has a name,
                 ;; prefix and path.  HOME is the container's tmpfs home, so
                 ;; the rig lives and dies with the demo.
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
                        ;; The builtin `core' and `bd' packs provide the bead script
                        ;; `gc init' runs at genesis.  gc resolves this pin from the
                        ;; copy it ships, so `install-packs? #f' fetches nothing; it
                        ;; is a pin both the stable gascity and gascity-next accept
                        ;; (each writes a newer one of its own when it creates a pack).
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
                       (bind "127.0.0.1"))))))))
   %base-home-services)))
