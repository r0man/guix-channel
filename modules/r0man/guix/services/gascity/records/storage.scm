;;; storage.scm --- Gas City storage records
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
;;; Records for the tables that say how a city runs and where it keeps its
;;; state: `[daemon]', `[dolt]', `[storage]', `[beads]', `[session]' and
;;; `[session_sleep]'.
;;; The conventions are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records storage)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (<gascity-daemon-configuration>
            <gascity-dolt-configuration>
            <gascity-storage-configuration>
            <gascity-storage-classes-configuration>
            <gascity-beads-configuration>
            <gascity-session-configuration>
            <gascity-session-sleep-configuration>
            <gascity-storage-binding-configuration>
            <gascity-bead-policy-configuration>
            <gascity-k8s-configuration>
            <gascity-acp-session-configuration>
            gascity-daemon-configuration
            gascity-daemon-configuration?
            gascity-daemon-configuration-formula-v2
            gascity-daemon-configuration-graph-workflows?
            gascity-daemon-configuration-patrol-interval
            gascity-daemon-configuration-max-restarts
            gascity-daemon-configuration-restart-window
            gascity-daemon-configuration-session-circuit-breaker?
            gascity-daemon-configuration-session-circuit-breaker-max-restarts
            gascity-daemon-configuration-session-circuit-breaker-window
            gascity-daemon-configuration-session-circuit-breaker-reset-after
            gascity-daemon-configuration-shutdown-timeout
            gascity-daemon-configuration-dolt-stop-timeout
            gascity-daemon-configuration-dolt-start-address-in-use-retry-window
            gascity-daemon-configuration-wisp-gc-interval
            gascity-daemon-configuration-wisp-ttl
            gascity-daemon-configuration-drift-drain-timeout
            gascity-daemon-configuration-drift-deferral-escalate-after
            gascity-daemon-configuration-observe-paths
            gascity-daemon-configuration-probe-concurrency
            gascity-daemon-configuration-max-wakes-per-tick
            gascity-daemon-configuration-nudge-dispatcher
            gascity-daemon-configuration-session-reconciler
            gascity-daemon-configuration-work-ladder
            gascity-daemon-configuration-auto-restart-on-drift?
            gascity-daemon-configuration-auto-reap-closed-bead-worktrees?
            gascity-daemon-configuration-auto-reap-closed-bead-worktrees-dry-run?
            gascity-daemon-configuration-auto-reap-closed-bead-worktrees-min-age-minutes
            gascity-daemon-configuration-start-ready-timeout
            gascity-daemon-configuration-tick-debounce
            gascity-daemon-configuration-auto-prune-worker-dir?
            gascity-dolt-configuration
            gascity-dolt-configuration?
            gascity-dolt-configuration-port
            gascity-dolt-configuration-host
            gascity-dolt-configuration-archive-level
            gascity-dolt-configuration-auto-gc-enabled?
            gascity-dolt-configuration-max-connections
            gascity-dolt-configuration-read-timeout-millis
            gascity-dolt-configuration-write-timeout-millis
            gascity-dolt-configuration-wait-timeout-seconds
            gascity-dolt-configuration-dolt-lock-release-timeout
            gascity-storage-configuration
            gascity-storage-configuration?
            gascity-storage-configuration-classes
            gascity-storage-configuration-bindings
            gascity-storage-classes-configuration
            gascity-storage-classes-configuration?
            gascity-storage-classes-configuration-work
            gascity-storage-classes-configuration-graph
            gascity-storage-classes-configuration-sessions
            gascity-storage-classes-configuration-messaging
            gascity-storage-classes-configuration-orders
            gascity-storage-classes-configuration-nudges
            gascity-beads-configuration
            gascity-beads-configuration?
            gascity-beads-configuration-provider
            gascity-beads-configuration-backend
            gascity-beads-configuration-event-hooks?
            gascity-beads-configuration-bd-compatibility
            gascity-beads-configuration-conditional-writes
            gascity-beads-configuration-guarded-release
            gascity-beads-configuration-allow-schema-behind-migrate?
            gascity-beads-configuration-migrate-command
            gascity-beads-configuration-proxied-idle-timeout
            gascity-beads-configuration-native-transport
            gascity-beads-configuration-ledger-feed
            gascity-beads-configuration-policies
            gascity-session-configuration
            gascity-session-configuration?
            gascity-session-configuration-provider
            gascity-session-configuration-k8s
            gascity-session-configuration-acp
            gascity-session-configuration-setup-timeout
            gascity-session-configuration-setup-max-timeout
            gascity-session-configuration-nudge-ready-timeout
            gascity-session-configuration-nudge-retry-interval
            gascity-session-configuration-nudge-poll-interval
            gascity-session-configuration-nudge-lock-timeout
            gascity-session-configuration-debounce-ms
            gascity-session-configuration-display-ms
            gascity-session-configuration-startup-timeout
            gascity-session-configuration-progress-stall-timeout
            gascity-session-configuration-claim-holder-stall-timeout
            gascity-session-configuration-socket
            gascity-session-configuration-remote-match
            gascity-session-configuration-program-status
            gascity-session-sleep-configuration
            gascity-session-sleep-configuration?
            gascity-session-sleep-configuration-interactive-resume
            gascity-session-sleep-configuration-interactive-fresh
            gascity-session-sleep-configuration-noninteractive
            gascity-storage-binding-configuration
            gascity-storage-binding-configuration?
            make-gascity-storage-binding-configuration
            gascity-storage-binding-configuration-provider
            gascity-storage-binding-configuration-path
            gascity-storage-binding-configuration-config-ref
            gascity-storage-binding-configuration-url
            gascity-storage-binding-configuration-auth
            gascity-bead-policy-configuration
            gascity-bead-policy-configuration?
            make-gascity-bead-policy-configuration
            gascity-bead-policy-configuration-storage
            gascity-bead-policy-configuration-delete-after-close
            gascity-k8s-configuration
            gascity-k8s-configuration?
            make-gascity-k8s-configuration
            gascity-k8s-configuration-namespace
            gascity-k8s-configuration-image
            gascity-k8s-configuration-context
            gascity-k8s-configuration-cpu-request
            gascity-k8s-configuration-mem-request
            gascity-k8s-configuration-cpu-limit
            gascity-k8s-configuration-mem-limit
            gascity-k8s-configuration-prebaked?
            gascity-acp-session-configuration
            gascity-acp-session-configuration?
            make-gascity-acp-session-configuration
            gascity-acp-session-configuration-handshake-timeout
            gascity-acp-session-configuration-nudge-busy-timeout
            gascity-acp-session-configuration-output-buffer-lines
            gascity-acp-session-configuration-stop-grace
            gascity-acp-session-configuration-cancel-timeout
            gascity-acp-session-configuration->toml))

(define-configuration gascity-session-sleep-configuration
  (interactive-resume
   maybe-string
   "The `interactive_resume' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (interactive-fresh
   maybe-string
   "The `interactive_fresh' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (noninteractive
   maybe-string
   "The `noninteractive' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (prefix gascity-))

(define-gascity-record gascity-session-sleep-configuration)


(define-configuration gascity-daemon-configuration
  (formula-v2
   maybe-boolean
   "The `formula_v2' key.")
  (graph-workflows?
   maybe-boolean
   "The `graph_workflows' key.")
  (patrol-interval
   maybe-duration
   "The `patrol_interval' key.")
  (max-restarts
   maybe-integer
   "The `max_restarts' key.")
  (restart-window
   maybe-duration
   "The `restart_window' key.")
  (session-circuit-breaker?
   maybe-boolean
   "The `session_circuit_breaker' key.")
  (session-circuit-breaker-max-restarts
   maybe-integer
   "The `session_circuit_breaker_max_restarts' key.")
  (session-circuit-breaker-window
   maybe-duration
   "The `session_circuit_breaker_window' key.")
  (session-circuit-breaker-reset-after
   maybe-duration
   "The `session_circuit_breaker_reset_after' key.")
  (shutdown-timeout
   maybe-duration
   "The `shutdown_timeout' key.")
  (dolt-stop-timeout
   maybe-string
   "The `dolt_stop_timeout' key."
   (serializer (gascity-duration-serializer #:sign 'non-negative)))
  (dolt-start-address-in-use-retry-window
   maybe-string
   "The `dolt_start_address_in_use_retry_window' key."
   (serializer (gascity-duration-serializer #:sign 'non-negative)))
  (wisp-gc-interval
   maybe-duration
   "The `wisp_gc_interval' key.")
  (wisp-ttl
   maybe-duration
   "The `wisp_ttl' key.")
  (drift-drain-timeout
   maybe-duration
   "The `drift_drain_timeout' key.")
  (drift-deferral-escalate-after
   maybe-duration
   "How long a config-drift restart may stay deferred before the controller
escalates; unset means \"1h\".")
  (observe-paths
   maybe-list-of-strings
   "The `observe_paths' key.")
  (probe-concurrency
   maybe-integer
   "The `probe_concurrency' key.")
  (max-wakes-per-tick
   maybe-integer
   "The `max_wakes_per_tick' key.")
  (nudge-dispatcher
   maybe-string
   "The `nudge_dispatcher' key."
   (serializer (gascity-enum-serializer '("legacy" "supervisor"))))
  (session-reconciler
   maybe-string
   "The session reconciler, \"legacy\" or \"v2\" (\"off\", \"auto\" and
\"require\" are deprecated aliases of \"legacy\"); unset prefers \"v2\"."
   (serializer (gascity-enum-serializer '("legacy" "v2" "off" "auto" "require"))))
  (work-ladder
   maybe-string
   "Whether the v2 reconciler paces outstanding work on pool seats, \"on\"
(the default) or \"off\"."
   (serializer (gascity-enum-serializer '("on" "off"))))
  (auto-restart-on-drift?
   maybe-boolean
   "The `auto_restart_on_drift' key.")
  (auto-reap-closed-bead-worktrees?
   maybe-boolean
   "The `auto_reap_closed_bead_worktrees' key.")
  (auto-reap-closed-bead-worktrees-dry-run?
   maybe-boolean
   "The `auto_reap_closed_bead_worktrees_dry_run' key.")
  (auto-reap-closed-bead-worktrees-min-age-minutes
   maybe-integer
   "The `auto_reap_closed_bead_worktrees_min_age_minutes' key.")
  (start-ready-timeout
   maybe-duration
   "The `start_ready_timeout' key.")
  (tick-debounce
   maybe-duration
   "The `tick_debounce' key.")
  (auto-prune-worker-dir?
   maybe-boolean
   "The `auto_prune_worker_dir' key.")
  (prefix gascity-))

(define-gascity-record gascity-daemon-configuration)


(define-configuration gascity-dolt-configuration
  (port
   maybe-integer
   "The `port' key.")
  (host
   maybe-string
   "The `host' key.")
  (archive-level
   maybe-integer
   "The `archive_level' key.")
  (auto-gc-enabled?
   maybe-boolean
   "The `auto_gc_enabled' key.")
  (max-connections
   maybe-integer
   "The `max_connections' key.")
  (read-timeout-millis
   maybe-integer
   "The `read_timeout_millis' key.")
  (write-timeout-millis
   maybe-integer
   "The `write_timeout_millis' key.")
  (wait-timeout-seconds
   maybe-integer
   "The `wait_timeout_seconds' key.")
  (dolt-lock-release-timeout
   maybe-string
   "The `dolt_lock_release_timeout' key."
   (serializer (gascity-duration-serializer #:sign 'non-negative)))
  (prefix gascity-))

(define-gascity-record gascity-dolt-configuration)


(define-configuration gascity-storage-classes-configuration
  (work
   maybe-string
   "The `work' key.")
  (graph
   maybe-string
   "The `graph' key.")
  (sessions
   maybe-string
   "The `sessions' key.")
  (messaging
   maybe-string
   "The `messaging' key.")
  (orders
   maybe-string
   "The `orders' key.")
  (nudges
   maybe-string
   "The `nudges' key.")
  (prefix gascity-))

(define-gascity-record gascity-storage-classes-configuration)


;; One `[storage.bindings.NAME]' table: a storage provider compiled into gc
;; and its secret-free configuration.
(define-configuration gascity-storage-binding-configuration
  (provider
   required-string
   "The identifier of a provider compiled into gc.")
  (path
   maybe-string
   "The root of an SQLite binding, relative to the city unless absolute.
Unset: \".gc/store\".  Excludes `config-ref'.")
  (config-ref
   maybe-string
   "An opaque reference the provider resolves, required by every provider but
SQLite.  Excludes `path'.")
  (url
   maybe-string
   "The http(s) endpoint of a remote beads workspace, without credentials.
Unset: the workspace is local.")
  (auth
   maybe-string
   "A reference to the credential for `url', never the credential itself:
\"gasworks\" or \"env:NAME\".")
  (prefix gascity-))

(define (gascity-storage-identifier? value)
  "Return #t if VALUE is a storage binding name, provider identifier or
config reference gc accepts: letters, digits, `-', `_' and `.'."
  (and (string? value)
       (not (string-null? value))
       (string-every (lambda (character)
                       (or (gascity-name? (string character))
                           (memv character '(#\_ #\- #\.))))
                     value)))

(define (gascity-storage-auth-reference? value)
  "Return #t if VALUE, a string, is a storage credential reference gc accepts:
\"gasworks\", or \"env:\" followed by an environment variable name."
  (or (string=? value "gasworks")
      (and (string-prefix? "env:" value)
           (gascity-identifier? (string-drop value 4)))))

(define (validate-storage-binding config)
  "Raise, for CONFIG, a <gascity-storage-binding-configuration>, when `path'
and `config-ref' are both set, when `url' lacks `config-ref', when `auth'
lacks `url', or when `auth' is not a credential reference."
  (define record "gascity-storage-binding-configuration")
  (define (set? value)
    (not (gascity-blank? value)))
  (match-record config <gascity-storage-binding-configuration>
    (provider path config-ref url auth)
    (when (and (set? path) (set? config-ref))
      (raise (formatted-message
              (G_ "gascity: gascity-storage-binding-configuration: the fields \
'path' and 'config_ref' are mutually exclusive"))))
    (when (and (set? url) (not (set? config-ref)))
      (raise (formatted-message
              (G_ "gascity: gascity-storage-binding-configuration: field \
'url' requires field 'config_ref'"))))
    (when (and (set? auth) (not (set? url)))
      (raise (formatted-message
              (G_ "gascity: gascity-storage-binding-configuration: field \
'auth' requires field 'url'"))))
    (when (and (set? auth)
               (not (and (string? auth)
                         (gascity-storage-auth-reference? auth))))
      ;; Like gc, do not echo the value: it may be a pasted credential.
      (raise (formatted-message
              (G_ "gascity: gascity-storage-binding-configuration: field \
'auth' must be \"gasworks\" or \"env:NAME\", a reference to a credential and \
never the credential"))))
    (unless (gascity-storage-identifier? provider)
      (raise (formatted-message
              (G_ "gascity: ~a: field 'provider' must be a provider \
identifier of letters, digits, '-', '_' and '.', got ~s")
              record provider)))
    (if (equal? provider "sqlite-beads")
        (when (set? config-ref)
          (raise (formatted-message
                  (G_ "gascity: ~a: the provider \"sqlite-beads\" does not \
accept field 'config_ref'")
                  record)))
        (begin
          (when (set? path)
            (raise (formatted-message
                    (G_ "gascity: ~a: field 'path' is only supported by the \
provider \"sqlite-beads\", got the provider ~s")
                    record provider)))
          (unless (set? config-ref)
            (raise (formatted-message
                    (G_ "gascity: ~a: field 'config_ref' is required for the \
provider ~s")
                    record provider)))
          (unless (gascity-storage-identifier? config-ref)
            (raise (formatted-message
                    (G_ "gascity: ~a: field 'config_ref' may only contain \
letters, digits, '-', '_' and '.', got ~s")
                    record config-ref)))))
    (when (and (set? url) (not (equal? provider "beads-workspace")))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'url' is only supported by the \
provider \"beads-workspace\", got the provider ~s")
              record provider)))))

(define-gascity-record gascity-storage-binding-configuration
  (validate validate-storage-binding))

;; gc requires all six `classes' once `[storage]' is present, but only in the
;; composed configuration, where fragments may supply some of them.
(define-configuration gascity-storage-configuration
  (classes
   maybe-gascity-storage-classes-configuration
   "The `[classes]' table.")
  (bindings
   maybe-alist-of-gascity-storage-binding-configuration
   "Alist of binding name to <gascity-storage-binding-configuration>.  gc
synthesizes the reserved \"work\" binding itself.")
  (prefix gascity-))

(define (validate-storage config)
  "Raise, for CONFIG, a <gascity-storage-configuration>, when CONFIG breaks a
rule gc enforces."
  (define record "gascity-storage-configuration")
  (match-record config <gascity-storage-configuration>
    (classes bindings)
    (unless (toml-unset? bindings)
      (for-each
       (lambda (entry)
         (let ((name (and (pair? entry) (car entry))))
           (when (equal? name "work")
             (raise (formatted-message
                     (G_ "gascity: ~a: field 'bindings' may not define the \
binding \"work\", which gc reserves and synthesizes")
                     record)))
           (unless (gascity-storage-identifier? name)
             (raise (formatted-message
                     (G_ "gascity: ~a: field 'bindings' has the binding \
name ~s; a name may only contain letters, digits, '-', '_' and '.'")
                     record name)))))
       bindings))))

(define-gascity-record gascity-storage-configuration
  (validate validate-storage))


;; One `[beads.policies.NAME]' table: storage and retention defaults for a
;; named use of beads.  gc keeps policy names it does not know.
(define-configuration gascity-bead-policy-configuration
  (storage
   maybe-string
   "The persistence tier, \"history\", \"no_history\" or \"ephemeral\"."
   (serializer (gascity-enum-serializer '("history" "no_history" "ephemeral"))))
  (delete-after-close
   maybe-string
   "Delete gc-owned beads this long after they closed; a duration that may
use whole days (\"7d\", \"1d12h\")."
   (serializer (gascity-duration-serializer #:days? #t #:sign 'positive)))
  (prefix gascity-))

(define-gascity-record gascity-bead-policy-configuration)


(define-configuration gascity-beads-configuration
  (provider
   maybe-string
   "The `provider' key.")
  (backend
   maybe-string
   "The `backend' key.")
  (event-hooks?
   maybe-boolean
   "The `event_hooks' key.")
  (bd-compatibility
   maybe-string
   "The `bd_compatibility' key."
   (serializer (gascity-enum-serializer '("bd-1.0.4" "bd-1.0.5"))))
  (conditional-writes
   maybe-string
   "The `conditional_writes' key."
   (serializer (gascity-enum-serializer '("off" "auto" "require"))))
  (guarded-release
   maybe-string
   "The `guarded_release' key."
   (serializer (gascity-enum-serializer '("off" "auto" "require"))))
  (allow-schema-behind-migrate?
   maybe-boolean
   "#t lets the beads library migrate a database whose schema is behind;
otherwise such a database fails the preflight.")
  (migrate-command
   maybe-string-or-gexp
   "The migration command gc's notices suggest for a bd database whose schema
is behind, a one-line Go template; gc never runs it.")
  (proxied-idle-timeout
   maybe-string
   "How long an idle bd-owned proxy and its Dolt child stay up: \"0\" (never
stop) or at least \"1m\"; unset means \"30m\"."
   (serializer (gascity-field-serializer gascity-serialize-proxied-idle-timeout)))
  (native-transport
   maybe-string
   "Whether bead stores may open the native Dolt store, \"auto\" (the
default) or \"off\"."
   (serializer (gascity-enum-serializer '("auto" "off"))))
  (ledger-feed
   maybe-string
   "Whether the controller tails each bead scope's mutation journal, \"off\"
(the default) or \"auto\"."
   (serializer (gascity-enum-serializer '("off" "auto"))))
  (policies
   maybe-alist-of-gascity-bead-policy-configuration
   "Alist of policy name to <gascity-bead-policy-configuration>.")
  (prefix gascity-))

(define-gascity-record gascity-beads-configuration)


;; The `[session.k8s]' table: the native Kubernetes session provider.
(define-configuration gascity-k8s-configuration
  (namespace
   maybe-string
   "Unset means \"gc\".")
  (image
   maybe-string
   "The `image' key.")
  (context
   maybe-string
   "The kubeconfig context; unset means the current one.")
  (cpu-request
   maybe-string
   "Unset means \"500m\".")
  (mem-request
   maybe-string
   "Unset means \"1Gi\".")
  (cpu-limit
   maybe-string
   "Unset means \"2\".")
  (mem-limit
   maybe-string
   "Unset means \"4Gi\".")
  (prebaked?
   maybe-boolean
   "#t skips init container staging, for images built by `gc build-image'.")
  (prefix gascity-))

(define-gascity-record gascity-k8s-configuration)


;; The `[session.acp]' table: the ACP (Agent Client Protocol) session
;; provider.
(define-configuration gascity-acp-session-configuration
  (handshake-timeout
   maybe-duration
   "Unset means \"30s\".")
  (nudge-busy-timeout
   maybe-duration
   "How long to wait for an agent to become idle before sending a new prompt;
unset means \"60s\".")
  (output-buffer-lines
   maybe-integer
   "Output lines kept for peeking; unset means 1000.")
  (stop-grace
   maybe-duration
   "Delay between SIGTERM and SIGKILL; unset means \"5s\".")
  (cancel-timeout
   maybe-duration
   "How long an interrupt waits for the turn to end before sending SIGINT;
unset means \"10s\".")
  (prefix gascity-))

(define-gascity-record gascity-acp-session-configuration)


(define-configuration gascity-session-configuration
  (provider
   maybe-string
   "The `provider' key.")
  (k8s
   maybe-gascity-k8s-configuration
   "The `[k8s]' table.")
  (acp
   maybe-gascity-acp-session-configuration
   "The `[acp]' table.")
  (setup-timeout
   maybe-duration
   "The `setup_timeout' key.")
  (setup-max-timeout
   maybe-duration
   "The `setup_max_timeout' key.")
  (nudge-ready-timeout
   maybe-duration
   "The `nudge_ready_timeout' key.")
  (nudge-retry-interval
   maybe-duration
   "The `nudge_retry_interval' key.")
  (nudge-poll-interval
   maybe-duration
   "The `nudge_poll_interval' key.")
  (nudge-lock-timeout
   maybe-duration
   "The `nudge_lock_timeout' key.")
  (debounce-ms
   maybe-integer
   "The `debounce_ms' key.")
  (display-ms
   maybe-integer
   "The `display_ms' key.")
  (startup-timeout
   maybe-duration
   "The `startup_timeout' key.")
  (progress-stall-timeout
   maybe-duration
   "The `progress_stall_timeout' key.")
  (claim-holder-stall-timeout
   maybe-duration
   "The `claim_holder_stall_timeout' key.")
  (socket
   maybe-string
   "The `socket' key.")
  (remote-match
   maybe-string
   "The `remote_match' key.")
  (program-status
   maybe-string
   "The city switch for OSC 7501 program status, \"off\" (the default),
\"shadow\" or \"on\"."
   (serializer (gascity-enum-serializer '("off" "shadow" "on"))))
  (prefix gascity-))

(define-gascity-record gascity-session-configuration)

;;; storage.scm ends here
