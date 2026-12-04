;;; records.scm --- Gas City leaf configuration records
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
;;; Records for the nested tables of `city.toml' and `pack.toml', one per Gas
;;; City configuration type, each with a `->toml' procedure.  The root records
;;; and the service live in `(r0man guix services gascity)', which re-exports
;;; everything here; the conventions are described in
;;; `(r0man guix services gascity fields)'.  The schema coverage test in
;;; tests/r0man/guix/services/gascity/records.scm checks the records against
;;; Gas City's JSON schemas.
;;;
;;; Code:

(define-module (r0man guix services gascity records)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module ((r0man guix services gascity records operations)
                #:select (maybe-list-of-gascity-github-pr-monitor-patch-configuration?
                          gascity-serialize-maybe-list-of-gascity-github-pr-monitor-patch-configuration))
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (;; Record types, for `match-record' and introspection.
            <gascity-workspace-configuration>
            <gascity-provider-configuration>
            <gascity-provider-patch-configuration>
            <gascity-import-configuration>
            <gascity-agent-configuration>
            <gascity-agent-defaults-configuration>
            <gascity-agent-override-configuration>
            <gascity-agent-patch-configuration>
            <gascity-named-session-configuration>
            <gascity-rig-configuration>
            <gascity-rig-patch-configuration>
            <gascity-patches-configuration>
            <gascity-pack-defaults-configuration>
            <gascity-pack-rig-defaults-configuration>
            <gascity-daemon-configuration>
            <gascity-dolt-configuration>
            <gascity-storage-configuration>
            <gascity-storage-classes-configuration>
            <gascity-beads-configuration>
            <gascity-session-configuration>
            <gascity-session-sleep-configuration>
            <gascity-upstream-configuration>
            <gascity-model-pricing-configuration>
            <gascity-pricing-tier-configuration>
            <gascity-pack-requirement-configuration>
            <gascity-pack-patches-configuration>
            <gascity-pack-global-configuration>
            <gascity-pack-runtime-entry-configuration>
            <gascity-pack-doctor-entry-configuration>
            <gascity-pack-command-entry-configuration>
            <gascity-context-advisory-configuration>
            <gascity-context-advisory-tier-configuration>
            <gascity-pool-override-configuration>
            <gascity-provider-option-configuration>
            <gascity-option-choice-configuration>
            <gascity-upstream-env-binding-configuration>
            <gascity-program-status-binding-configuration>
            <gascity-named-session-patch-configuration>
            <gascity-storage-binding-configuration>
            <gascity-bead-policy-configuration>
            <gascity-k8s-configuration>
            <gascity-acp-session-configuration>

            gascity-workspace-configuration
            gascity-workspace-configuration?
            gascity-workspace-configuration-name
            gascity-workspace-configuration-prefix
            gascity-workspace-configuration-provider
            gascity-workspace-configuration-timezone
            gascity-workspace-configuration-start-command
            gascity-workspace-configuration-suspended?
            gascity-workspace-configuration-suspended-on-start?
            gascity-workspace-configuration-max-active-sessions
            gascity-workspace-configuration-session-template
            gascity-workspace-configuration-install-agent-hooks
            gascity-workspace-configuration-global-fragments
            gascity-workspace-configuration-includes
            gascity-workspace-configuration-default-rig-includes
            gascity-workspace-configuration-env

            gascity-provider-configuration
            gascity-provider-configuration?
            gascity-provider-configuration-base
            gascity-provider-configuration-display-name
            gascity-provider-configuration-command
            gascity-provider-configuration-args
            gascity-provider-configuration-args-append
            gascity-provider-configuration-options-schema-merge
            gascity-provider-configuration-prompt-mode
            gascity-provider-configuration-prompt-flag
            gascity-provider-configuration-ready-delay-ms
            gascity-provider-configuration-ready-prompt-prefix
            gascity-provider-configuration-not-ready-markers
            gascity-provider-configuration-process-names
            gascity-provider-configuration-emits-permission-warning
            gascity-provider-configuration-accept-startup-dialogs?
            gascity-provider-configuration-env
            gascity-provider-configuration-path-check
            gascity-provider-configuration-supports-acp?
            gascity-provider-configuration-supports-hooks?
            gascity-provider-configuration-instructions-file
            gascity-provider-configuration-resume-flag
            gascity-provider-configuration-resume-style
            gascity-provider-configuration-resume-command
            gascity-provider-configuration-session-id-flag
            gascity-provider-configuration-fork-flag
            gascity-provider-configuration-permission-modes
            gascity-provider-configuration-option-defaults
            gascity-provider-configuration-options-schema
            gascity-provider-configuration-upstream-env
            gascity-provider-configuration-program-status
            gascity-provider-configuration-print-args
            gascity-provider-configuration-title-model
            gascity-provider-configuration-acp-command
            gascity-provider-configuration-acp-args

            gascity-provider-patch-configuration
            gascity-provider-patch-configuration?
            gascity-provider-patch-configuration-name
            gascity-provider-patch-configuration-base
            gascity-provider-patch-configuration-command
            gascity-provider-patch-configuration-acp-command
            gascity-provider-patch-configuration-args
            gascity-provider-patch-configuration-acp-args
            gascity-provider-patch-configuration-args-append
            gascity-provider-patch-configuration-options-schema-merge
            gascity-provider-patch-configuration-prompt-mode
            gascity-provider-patch-configuration-prompt-flag
            gascity-provider-patch-configuration-ready-delay-ms
            gascity-provider-patch-configuration-accept-startup-dialogs?
            gascity-provider-patch-configuration-env
            gascity-provider-patch-configuration-env-remove
            gascity-provider-patch-configuration-replace?

            gascity-import-configuration
            gascity-import-configuration?
            gascity-import-configuration-source
            gascity-import-configuration-version
            gascity-import-configuration-agents-exclude

            gascity-agent-configuration
            gascity-agent-configuration?
            gascity-agent-configuration-name
            gascity-agent-configuration-description
            gascity-agent-configuration-dir
            gascity-agent-configuration-work-dir
            gascity-agent-configuration-tmux-alias
            gascity-agent-configuration-scope
            gascity-agent-configuration-suspended?
            gascity-agent-configuration-pre-start
            gascity-agent-configuration-prompt-template
            gascity-agent-configuration-nudge
            gascity-agent-configuration-session
            gascity-agent-configuration-provider
            gascity-agent-configuration-context-advisory
            gascity-agent-configuration-upstream
            gascity-agent-configuration-start-command
            gascity-agent-configuration-lifecycle
            gascity-agent-configuration-args
            gascity-agent-configuration-prompt-mode
            gascity-agent-configuration-prompt-flag
            gascity-agent-configuration-ready-delay-ms
            gascity-agent-configuration-ready-prompt-prefix
            gascity-agent-configuration-process-names
            gascity-agent-configuration-emits-permission-warning
            gascity-agent-configuration-env
            gascity-agent-configuration-option-defaults
            gascity-agent-configuration-max-active-sessions
            gascity-agent-configuration-min-active-sessions
            gascity-agent-configuration-scale-check
            gascity-agent-configuration-scale-check-authoritative?
            gascity-agent-configuration-drain-timeout
            gascity-agent-configuration-on-boot
            gascity-agent-configuration-on-death
            gascity-agent-configuration-namepool
            gascity-agent-configuration-work-query
            gascity-agent-configuration-sling-query
            gascity-agent-configuration-idle-timeout
            gascity-agent-configuration-max-session-age
            gascity-agent-configuration-max-session-age-jitter
            gascity-agent-configuration-assigned-work-defer-limit
            gascity-agent-configuration-sleep-after-idle
            gascity-agent-configuration-auto-reclaim-stale-claims?
            gascity-agent-configuration-install-agent-hooks
            gascity-agent-configuration-skills
            gascity-agent-configuration-mcp
            gascity-agent-configuration-hooks-installed?
            gascity-agent-configuration-session-setup
            gascity-agent-configuration-session-setup-script
            gascity-agent-configuration-session-live
            gascity-agent-configuration-overlay-dir
            gascity-agent-configuration-default-sling-formula
            gascity-agent-configuration-inject-fragments
            gascity-agent-configuration-append-fragments
            gascity-agent-configuration-inject-assigned-skills
            gascity-agent-configuration-attach?
            gascity-agent-configuration-depends-on
            gascity-agent-configuration-resume-command
            gascity-agent-configuration-wake-mode
            gascity-agent-configuration-mouse-mode

            gascity-agent-defaults-configuration
            gascity-agent-defaults-configuration?
            gascity-agent-defaults-configuration-context-advisory
            gascity-agent-defaults-configuration-provider
            gascity-agent-defaults-configuration-model
            gascity-agent-defaults-configuration-upstream
            gascity-agent-defaults-configuration-wake-mode
            gascity-agent-defaults-configuration-default-sling-formula
            gascity-agent-defaults-configuration-allow-overlay
            gascity-agent-defaults-configuration-allow-env-override
            gascity-agent-defaults-configuration-append-fragments
            gascity-agent-defaults-configuration-skills
            gascity-agent-defaults-configuration-mcp

            gascity-agent-override-configuration
            gascity-agent-override-configuration?
            gascity-agent-override-configuration-agent
            gascity-agent-override-configuration-dir
            gascity-agent-override-configuration-work-dir
            gascity-agent-override-configuration-tmux-alias
            gascity-agent-override-configuration-scope
            gascity-agent-override-configuration-suspended?
            gascity-agent-override-configuration-pool
            gascity-agent-override-configuration-env
            gascity-agent-override-configuration-env-remove
            gascity-agent-override-configuration-pre-start
            gascity-agent-override-configuration-prompt-template
            gascity-agent-override-configuration-session
            gascity-agent-override-configuration-provider
            gascity-agent-override-configuration-context-advisory
            gascity-agent-override-configuration-upstream
            gascity-agent-override-configuration-args
            gascity-agent-override-configuration-start-command
            gascity-agent-override-configuration-lifecycle
            gascity-agent-override-configuration-nudge
            gascity-agent-override-configuration-idle-timeout
            gascity-agent-override-configuration-max-session-age
            gascity-agent-override-configuration-max-session-age-jitter
            gascity-agent-override-configuration-assigned-work-defer-limit
            gascity-agent-override-configuration-sleep-after-idle
            gascity-agent-override-configuration-auto-reclaim-stale-claims?
            gascity-agent-override-configuration-install-agent-hooks
            gascity-agent-override-configuration-skills
            gascity-agent-override-configuration-mcp
            gascity-agent-override-configuration-hooks-installed?
            gascity-agent-override-configuration-inject-assigned-skills
            gascity-agent-override-configuration-session-setup
            gascity-agent-override-configuration-session-setup-script
            gascity-agent-override-configuration-session-live
            gascity-agent-override-configuration-overlay-dir
            gascity-agent-override-configuration-default-sling-formula
            gascity-agent-override-configuration-inject-fragments
            gascity-agent-override-configuration-append-fragments
            gascity-agent-override-configuration-pre-start-append
            gascity-agent-override-configuration-session-setup-append
            gascity-agent-override-configuration-session-live-append
            gascity-agent-override-configuration-install-agent-hooks-append
            gascity-agent-override-configuration-skills-append
            gascity-agent-override-configuration-mcp-append
            gascity-agent-override-configuration-inject-fragments-append
            gascity-agent-override-configuration-attach?
            gascity-agent-override-configuration-depends-on
            gascity-agent-override-configuration-resume-command
            gascity-agent-override-configuration-wake-mode
            gascity-agent-override-configuration-mouse-mode
            gascity-agent-override-configuration-max-active-sessions
            gascity-agent-override-configuration-min-active-sessions
            gascity-agent-override-configuration-scale-check
            gascity-agent-override-configuration-scale-check-authoritative?
            gascity-agent-override-configuration-option-defaults

            gascity-agent-patch-configuration
            gascity-agent-patch-configuration?
            gascity-agent-patch-configuration-name
            gascity-agent-patch-configuration-dir
            gascity-agent-patch-configuration-rig
            gascity-agent-patch-configuration-work-dir
            gascity-agent-patch-configuration-tmux-alias
            gascity-agent-patch-configuration-scope
            gascity-agent-patch-configuration-suspended?
            gascity-agent-patch-configuration-pool
            gascity-agent-patch-configuration-env
            gascity-agent-patch-configuration-env-remove
            gascity-agent-patch-configuration-pre-start
            gascity-agent-patch-configuration-prompt-template
            gascity-agent-patch-configuration-session
            gascity-agent-patch-configuration-provider
            gascity-agent-patch-configuration-context-advisory
            gascity-agent-patch-configuration-upstream
            gascity-agent-patch-configuration-args
            gascity-agent-patch-configuration-start-command
            gascity-agent-patch-configuration-lifecycle
            gascity-agent-patch-configuration-nudge
            gascity-agent-patch-configuration-idle-timeout
            gascity-agent-patch-configuration-max-session-age
            gascity-agent-patch-configuration-max-session-age-jitter
            gascity-agent-patch-configuration-assigned-work-defer-limit
            gascity-agent-patch-configuration-sleep-after-idle
            gascity-agent-patch-configuration-auto-reclaim-stale-claims?
            gascity-agent-patch-configuration-install-agent-hooks
            gascity-agent-patch-configuration-skills
            gascity-agent-patch-configuration-mcp
            gascity-agent-patch-configuration-skills-append
            gascity-agent-patch-configuration-mcp-append
            gascity-agent-patch-configuration-hooks-installed?
            gascity-agent-patch-configuration-inject-assigned-skills
            gascity-agent-patch-configuration-session-setup
            gascity-agent-patch-configuration-session-setup-script
            gascity-agent-patch-configuration-session-live
            gascity-agent-patch-configuration-overlay-dir
            gascity-agent-patch-configuration-default-sling-formula
            gascity-agent-patch-configuration-inject-fragments
            gascity-agent-patch-configuration-append-fragments
            gascity-agent-patch-configuration-attach?
            gascity-agent-patch-configuration-depends-on
            gascity-agent-patch-configuration-resume-command
            gascity-agent-patch-configuration-wake-mode
            gascity-agent-patch-configuration-mouse-mode
            gascity-agent-patch-configuration-pre-start-append
            gascity-agent-patch-configuration-session-setup-append
            gascity-agent-patch-configuration-session-live-append
            gascity-agent-patch-configuration-install-agent-hooks-append
            gascity-agent-patch-configuration-inject-fragments-append
            gascity-agent-patch-configuration-max-active-sessions
            gascity-agent-patch-configuration-min-active-sessions
            gascity-agent-patch-configuration-scale-check
            gascity-agent-patch-configuration-scale-check-authoritative?
            gascity-agent-patch-configuration-option-defaults

            gascity-named-session-configuration
            gascity-named-session-configuration?
            gascity-named-session-configuration-name
            gascity-named-session-configuration-template
            gascity-named-session-configuration-scope
            gascity-named-session-configuration-dir
            gascity-named-session-configuration-mode

            gascity-rig-configuration
            gascity-rig-configuration?
            gascity-rig-configuration-name
            gascity-rig-configuration-path
            gascity-rig-configuration-prefix
            gascity-rig-configuration-default-branch
            gascity-rig-configuration-default-merge-strategy
            gascity-rig-configuration-suspended?
            gascity-rig-configuration-suspended-on-start?
            gascity-rig-configuration-formulas-dir
            gascity-rig-configuration-includes
            gascity-rig-configuration-imports
            gascity-rig-configuration-max-active-sessions
            gascity-rig-configuration-overrides
            gascity-rig-configuration-patches
            gascity-rig-configuration-default-sling-target
            gascity-rig-configuration-default-sling-targets
            gascity-rig-configuration-federation
            gascity-rig-configuration-namespace
            gascity-rig-configuration-session-sleep
            gascity-rig-configuration-dolt-host
            gascity-rig-configuration-dolt-port
            gascity-rig-configuration-formula-vars
            gascity-rig-configuration-beads-proxied-idle-timeout

            gascity-rig-patch-configuration
            gascity-rig-patch-configuration?
            gascity-rig-patch-configuration-name
            gascity-rig-patch-configuration-path
            gascity-rig-patch-configuration-prefix
            gascity-rig-patch-configuration-default-branch
            gascity-rig-patch-configuration-default-merge-strategy
            gascity-rig-patch-configuration-suspended?
            gascity-rig-patch-configuration-suspended-on-start?
            gascity-rig-patch-configuration-formula-vars
            gascity-rig-patch-configuration-beads-proxied-idle-timeout

            gascity-patches-configuration
            gascity-patches-configuration?
            gascity-patches-configuration-agents
            gascity-patches-configuration-named-sessions
            gascity-patches-configuration-rigs
            gascity-patches-configuration-providers
            gascity-patches-configuration-github-pr-monitors

            gascity-pack-defaults-configuration
            gascity-pack-defaults-configuration?
            gascity-pack-defaults-configuration-rig

            gascity-pack-rig-defaults-configuration
            gascity-pack-rig-defaults-configuration?
            gascity-pack-rig-defaults-configuration-imports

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

            gascity-upstream-configuration
            gascity-upstream-configuration?
            gascity-upstream-configuration-description
            gascity-upstream-configuration-base-url
            gascity-upstream-configuration-api-key
            gascity-upstream-configuration-auth-token
            gascity-upstream-configuration-base-url-env
            gascity-upstream-configuration-api-key-env
            gascity-upstream-configuration-auth-token-env
            gascity-upstream-configuration-env

            gascity-model-pricing-configuration
            gascity-model-pricing-configuration?
            gascity-model-pricing-configuration-provider
            gascity-model-pricing-configuration-model
            gascity-model-pricing-configuration-tier
            gascity-model-pricing-configuration-last-verified

            gascity-pricing-tier-configuration
            gascity-pricing-tier-configuration?
            gascity-pricing-tier-configuration-prompt-usd-per-1m
            gascity-pricing-tier-configuration-completion-usd-per-1m
            gascity-pricing-tier-configuration-cache-read-usd-per-1m
            gascity-pricing-tier-configuration-cache-creation-usd-per-1m

            gascity-pack-requirement-configuration
            gascity-pack-requirement-configuration?
            gascity-pack-requirement-configuration-scope
            gascity-pack-requirement-configuration-agent

            gascity-pack-patches-configuration
            gascity-pack-patches-configuration?
            gascity-pack-patches-configuration-agents

            gascity-pack-global-configuration
            gascity-pack-global-configuration?
            gascity-pack-global-configuration-session-live

            gascity-pack-runtime-entry-configuration
            gascity-pack-runtime-entry-configuration?
            gascity-pack-runtime-entry-configuration-command
            gascity-pack-runtime-entry-configuration-protocol
            gascity-pack-runtime-entry-configuration-prompt-delivery

            gascity-pack-doctor-entry-configuration
            gascity-pack-doctor-entry-configuration?
            gascity-pack-doctor-entry-configuration-name
            gascity-pack-doctor-entry-configuration-script
            gascity-pack-doctor-entry-configuration-description
            gascity-pack-doctor-entry-configuration-fix
            gascity-pack-doctor-entry-configuration-warmup?

            gascity-pack-command-entry-configuration
            gascity-pack-command-entry-configuration?
            gascity-pack-command-entry-configuration-name
            gascity-pack-command-entry-configuration-description
            gascity-pack-command-entry-configuration-long-description
            gascity-pack-command-entry-configuration-script

            gascity-context-advisory-configuration
            gascity-context-advisory-configuration?
            make-gascity-context-advisory-configuration
            gascity-context-advisory-configuration-enabled?
            gascity-context-advisory-configuration-window-tokens
            gascity-context-advisory-configuration-tiers

            gascity-context-advisory-tier-configuration
            gascity-context-advisory-tier-configuration?
            make-gascity-context-advisory-tier-configuration
            gascity-context-advisory-tier-configuration-threshold
            gascity-context-advisory-tier-configuration-message
            gascity-context-advisory-tier-configuration-enabled?

            gascity-pool-override-configuration
            gascity-pool-override-configuration?
            make-gascity-pool-override-configuration
            gascity-pool-override-configuration-min
            gascity-pool-override-configuration-max
            gascity-pool-override-configuration-check
            gascity-pool-override-configuration-drain-timeout
            gascity-pool-override-configuration-on-death
            gascity-pool-override-configuration-on-boot

            gascity-provider-option-configuration
            gascity-provider-option-configuration?
            make-gascity-provider-option-configuration
            gascity-provider-option-configuration-key
            gascity-provider-option-configuration-label
            gascity-provider-option-configuration-type
            gascity-provider-option-configuration-default
            gascity-provider-option-configuration-choices
            gascity-provider-option-configuration-flag-template
            gascity-provider-option-configuration-omit?

            gascity-option-choice-configuration
            gascity-option-choice-configuration?
            make-gascity-option-choice-configuration
            gascity-option-choice-configuration-value
            gascity-option-choice-configuration-label
            gascity-option-choice-configuration-flag-args
            gascity-option-choice-configuration-flag-aliases

            gascity-upstream-env-binding-configuration
            gascity-upstream-env-binding-configuration?
            make-gascity-upstream-env-binding-configuration
            gascity-upstream-env-binding-configuration-base-url
            gascity-upstream-env-binding-configuration-api-key
            gascity-upstream-env-binding-configuration-auth-token

            gascity-program-status-binding-configuration
            gascity-program-status-binding-configuration?
            make-gascity-program-status-binding-configuration
            gascity-program-status-binding-configuration-protocol
            gascity-program-status-binding-configuration-app
            gascity-program-status-binding-configuration-relay?
            gascity-program-status-binding-configuration-hold-mid-turn?
            gascity-program-status-binding-configuration-decide-startup?
            gascity-program-status-binding-configuration-decide-settle?
            gascity-program-status-binding-configuration-env

            gascity-named-session-patch-configuration
            gascity-named-session-patch-configuration?
            make-gascity-named-session-patch-configuration
            gascity-named-session-patch-configuration-dir
            gascity-named-session-patch-configuration-name
            gascity-named-session-patch-configuration-template
            gascity-named-session-patch-configuration-mode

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

            gascity-workspace-configuration->toml
            gascity-provider-configuration->toml
            gascity-provider-patch-configuration->toml
            gascity-import-configuration->toml
            gascity-agent-configuration->toml
            gascity-agent-defaults-configuration->toml
            gascity-agent-override-configuration->toml
            gascity-agent-patch-configuration->toml
            gascity-named-session-configuration->toml
            gascity-rig-configuration->toml
            gascity-rig-configuration->city-toml
            gascity-rig-patch-configuration->toml
            gascity-patches-configuration->toml
            gascity-pack-defaults-configuration->toml
            gascity-pack-rig-defaults-configuration->toml
            gascity-daemon-configuration->toml
            gascity-dolt-configuration->toml
            gascity-storage-configuration->toml
            gascity-storage-classes-configuration->toml
            gascity-beads-configuration->toml
            gascity-session-configuration->toml
            gascity-session-sleep-configuration->toml
            gascity-upstream-configuration->toml
            gascity-model-pricing-configuration->toml
            gascity-pricing-tier-configuration->toml
            gascity-pack-requirement-configuration->toml
            gascity-pack-patches-configuration->toml
            gascity-pack-global-configuration->toml
            gascity-pack-runtime-entry-configuration->toml
            gascity-pack-doctor-entry-configuration->toml
            gascity-pack-command-entry-configuration->toml
            gascity-context-advisory-configuration->toml
            gascity-context-advisory-tier-configuration->toml
            gascity-pool-override-configuration->toml
            gascity-provider-option-configuration->toml
            gascity-option-choice-configuration->toml
            gascity-upstream-env-binding-configuration->toml
            gascity-program-status-binding-configuration->toml
            gascity-named-session-patch-configuration->toml
            gascity-storage-binding-configuration->toml
            gascity-bead-policy-configuration->toml
            gascity-k8s-configuration->toml
            gascity-acp-session-configuration->toml))


;;;
;;; Shared value sets and validating serializers.
;;;

;; The merge strategies `gc sling' knows; the schemas do not list them.
(define %gascity-merge-strategies
  '("direct" "mr" "local"))

(define %gascity-branch-characters
  ;; What gc accepts in a rig's `default_branch'.
  (string->char-set
   (string-append "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
                  "0123456789._/@+=-")))

(define (gascity-validate-default-branch record value)
  "Raise unless VALUE is blank or a branch name gc accepts.  gc restricts it
because the value is interpolated into prompts, formula variables and shell
commands."
  (unless (or (gascity-blank? value)
              (and (string? value)
                   (string-every %gascity-branch-characters value)))
    (raise (formatted-message
            (G_ "gascity: ~a: field 'default_branch' may only contain \
[A-Za-z0-9._/@+=-], got ~s")
            record value))))

(define (gascity-validate-name record key value)
  "Raise unless VALUE is `unset', the empty string or a name gc accepts for an
agent or a named session (see `gascity-name?').  Return VALUE."
  (unless (or (toml-unset? value) (equal? value "") (gascity-name? value))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must match [a-zA-Z0-9][a-zA-Z0-9_-]* \
(no spaces, slashes or dots), got ~s")
            record key value)))
  value)

(define (gascity-validate-session-bounds record minimum maximum)
  "Raise when MINIMUM, a `min_active_sessions', exceeds MAXIMUM, a
`max_active_sessions' that is not -1 (unlimited)."
  (when (and (exact-integer? maximum)
             (exact-integer? minimum)
             (>= maximum 0)
             (> minimum maximum))
    (raise (formatted-message
            (G_ "gascity: ~a: field 'min_active_sessions' (~a) must not \
exceed field 'max_active_sessions' (~a)")
            record minimum maximum))))

(define (gascity-serialize-proxied-idle-timeout record key value)
  "Return a field node for KEY with VALUE, the idle timeout of a bd-owned
proxy, or nothing when VALUE is `unset'.  Raise unless VALUE is a Go duration
that is \"0\" (never) or at least one minute, which is what gc's
`ParseProxiedIdleTimeout' accepts."
  ;; gc reads an empty string as an invalid timeout, not as unset.
  (when (equal? value "")
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must be \"0\" (never) or a \
duration of at least \"1m\", got the empty string; leave the field unset \
to inherit")
            record key)))
  (gascity-validate-duration record key value #:sign 'non-negative)
  (let ((nanoseconds (and (string? value)
                          (gascity-parse-duration value))))
    (when (and nanoseconds (< 0 nanoseconds (* 60 1000000000)))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be \"0\" (never) or a \
duration of at least \"1m\", got ~s")
              record key value))))
  (gascity-serialize-maybe-string key value))


;;;
;;; Workspace and provider records.
;;;

(define-configuration gascity-workspace-configuration
  (name
   maybe-string
   "The `name' key.")
  (prefix
   maybe-string
   "The `prefix' key.")
  (provider
   maybe-string
   "The `provider' key.")
  (timezone
   maybe-string
   "The `timezone' key.")
  (start-command
   maybe-string-or-gexp
   "Deprecated: set the `start-command' of each agent instead.")
  (suspended?
   maybe-boolean
   "Deprecated: gc warns whenever it is set, even to #f.")
  (suspended-on-start?
   maybe-boolean
   "The `suspended_on_start' key.")
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key.")
  (session-template
   maybe-string
   "The `session_template' key.")
  (install-agent-hooks
   maybe-list-of-strings
   "Deprecated: set `install-agent-hooks' per agent.")
  (global-fragments
   maybe-list-of-strings
   "Deprecated: use `append-fragments' of the agent defaults.")
  (includes
   maybe-list-of-strings
   "PackV1 only: a schema-2 city may only list builtin system packs
(`.gc/system/packs/NAME') here; use the `imports' of the city instead.")
  (default-rig-includes
   maybe-list-of-strings
   "PackV1 only, refused for a schema-2 city; use `[defaults.rig.imports]'.")
  (env
   maybe-string-map
   "The `env' key.")
  (prefix gascity-))

(define-gascity-record gascity-workspace-configuration)


;;;
;;; Provider option, upstream binding and program status records.
;;;

;; One `[[providers.NAME.options_schema.choices]]' entry.
(define-configuration gascity-option-choice-configuration
  (value
   required-string
   "The identifier matched against the option's default and the user's
selection.")
  (label
   maybe-string
   "`label' and `flag_args' are optional although the schema says required
(the Go fields lack `omitempty'); gc reads a missing one as empty.")
  (flag-args
   maybe-list-of-strings-or-gexps
   "CLI arguments injected when the choice is selected.")
  (flag-aliases
   maybe-list-of-string-lists
   "List of equivalent argument lists stripped from legacy provider args.")
  (prefix gascity-))

(define-gascity-record gascity-option-choice-configuration)


;; One `[[providers.NAME.options_schema]]' entry: an option the provider
;; supports and how each of its choices renders to CLI arguments.
(define-configuration gascity-provider-option-configuration
  (key
   required-string
   "The option identifier, such as \"model\"; the merge key for
`options_schema_merge = \"by_key\"'.")
  (label
   maybe-string
   "`label', `type', `default' and `choices' are optional although the schema
says required (the Go fields lack `omitempty'): an `omit?' entry carries
nothing but its key.")
  (type
   maybe-string
   "gc only knows \"select\".")
  (default
   maybe-string
   "The value selected when the user makes no choice.")
  (choices
   maybe-list-of-gascity-option-choice-configuration
   "Emitted as `[[choices]]'.")
  (flag-template
   maybe-list-of-strings
   "The arguments a value outside `choices' renders to; unset allows only the
declared choices.")
  (omit?
   maybe-boolean
   "#t removes the inherited option with the same key (with
`options_schema_merge = \"by_key\"').")
  (prefix gascity-))

(define-gascity-record gascity-provider-option-configuration)


;; The `[providers.NAME.upstream_env]' table.  Each field names an environment
;; variable the harness reads, never its value; unset inherits.
(define-configuration gascity-upstream-env-binding-configuration
  (base-url
   maybe-string
   "Such as \"ANTHROPIC_BASE_URL\".")
  (api-key
   maybe-string
   "The `api_key' key.")
  (auth-token
   maybe-string
   "The `auth_token' key.")
  (prefix gascity-))

(define-gascity-record gascity-upstream-env-binding-configuration)


;; The `[providers.NAME.program_status]' table: whether the harness reports its
;; state over the OSC 7501 Program Status Protocol.  Inert unless
;; `[session] program_status' is "shadow" or "on".  Unset fields inherit.
(define-configuration gascity-program-status-binding-configuration
  (protocol
   maybe-string
   "\"osc7501\" declares the protocol, \"none\" undeclares an inherited one."
   (serializer (gascity-enum-serializer '("osc7501" "none"))))
  (app
   maybe-string
   "The program name reports are accepted from; unset accepts any.")
  (relay?
   maybe-boolean
   "Wrap the agent in the relay that answers the program's support probe.")
  (hold-mid-turn?
   maybe-boolean
   "Whether the program aborts its running turn when input is typed.")
  (decide-startup?
   maybe-boolean
   "Let the program's reports decide the startup ladder.")
  (decide-settle?
   maybe-boolean
   "Let the program's reports decide the interrupt settle.")
  (env
   maybe-string-map
   "Variables forced into the session environment when capture is armed; gc
rejects GC_*, BEADS_*, BD_* and GT_ROOT, which it sets itself.")
  (prefix gascity-))

(define (validate-program-status-binding config)
  "Raise, for CONFIG, a <gascity-program-status-binding-configuration>, an
error on an unknown protocol and on an `env' key that is not a variable name
or that gc reserves."
  (define record "gascity-program-status-binding-configuration")
  (match-record config <gascity-program-status-binding-configuration>
    (protocol app relay? hold-mid-turn? decide-startup? decide-settle? env)
    (unless (toml-unset? env)
      (for-each
       (lambda (entry)
         (unless (gascity-program-status-env-key? (car entry))
           (raise (formatted-message
                   (G_ "gascity: gascity-program-status-binding-configuration: \
field 'env' has the key ~s, which is not an environment variable name or is \
one gc sets itself (GC_*, BEADS_*, BD_*, GT_ROOT)")
                   (car entry)))))
       env))
    (unless (or (gascity-blank? app)
                (and (string? app)
                     (<= (string-length app) 32)
                     (string-every
                      (lambda (character)
                        (or (gascity-name? (string character))
                            (memv character '(#\_ #\. #\+ #\-))))
                      app)))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'app' must be at most 32 letters, \
digits, '.', '_', '+' or '-', got ~s")
              record app)))))

(define-gascity-record gascity-program-status-binding-configuration
  (validate validate-program-status-binding))

(define (gascity-program-status-env-key? key)
  "Return #t if KEY is an environment variable name that a program status
binding may set: any but the names gc sets itself."
  (and (gascity-identifier? key)
       (not (any (lambda (prefix) (string-prefix? prefix key))
                 '("GC_" "BEADS_" "BD_")))
       (not (string=? key "GT_ROOT"))))


(define-configuration gascity-provider-configuration
  (base
   maybe-string
   "The `base' key.")
  (display-name
   maybe-string
   "The `display_name' key.")
  (command
   maybe-string-or-gexp
   "The `command' key.")
  (args
   maybe-list-of-strings-or-gexps
   "The `args' key.")
  (args-append
   maybe-list-of-strings-or-gexps
   "The `args_append' key.")
  (options-schema-merge
   maybe-string
   "The `options_schema_merge' key."
   (serializer (gascity-enum-serializer '("replace" "by_key"))))
  (prompt-mode
   maybe-string
   "The `prompt_mode' key."
   (serializer (gascity-enum-serializer '("arg" "flag" "none"))))
  (prompt-flag
   maybe-string
   "The `prompt_flag' key.")
  (ready-delay-ms
   maybe-integer
   "The `ready_delay_ms' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (ready-prompt-prefix
   maybe-string
   "The `ready_prompt_prefix' key.")
  (not-ready-markers
   maybe-list-of-strings
   "Text the provider prints when it discards a prompt submitted before it
was ready; seeing one after the startup prompt makes gc resend it.")
  (process-names
   maybe-list-of-strings-or-gexps
   "The `process_names' key.")
  (emits-permission-warning
   maybe-boolean
   "The `emits_permission_warning' key.")
  (accept-startup-dialogs?
   maybe-boolean
   "The `accept_startup_dialogs' key.")
  (env
   maybe-string-map
   "The `env' key.")
  (path-check
   maybe-string-or-gexp
   "The `path_check' key.")
  (supports-acp?
   maybe-boolean
   "The `supports_acp' key.")
  (supports-hooks?
   maybe-boolean
   "The `supports_hooks' key.")
  (instructions-file
   maybe-string
   "The `instructions_file' key.")
  (resume-flag
   maybe-string
   "The `resume_flag' key.")
  (resume-style
   maybe-string
   "The `resume_style' key.")
  (resume-command
   maybe-string-or-gexp
   "The `resume_command' key.")
  (session-id-flag
   maybe-string
   "The `session_id_flag' key.")
  (fork-flag
   maybe-string
   "The `fork_flag' key.")
  (permission-modes
   maybe-string-map
   "Alist of permission mode name to CLI flags, for external clients.")
  (option-defaults
   maybe-string-map
   "The `option_defaults' key.")
  (options-schema
   maybe-list-of-gascity-provider-option-configuration
   "The options this provider supports; unset inherits those of `base'.")
  (upstream-env
   maybe-gascity-upstream-env-binding-configuration
   "The environment variables the harness reads for its upstream; unset
inherits those of `base'.")
  (program-status
   maybe-gascity-program-status-binding-configuration
   "How the harness reports its state over OSC 7501; unset inherits that of
`base'.")
  (print-args
   maybe-list-of-strings-or-gexps
   "The `print_args' key.")
  (title-model
   maybe-string
   "The `title_model' key.")
  (acp-command
   maybe-string-or-gexp
   "The `acp_command' key.")
  (acp-args
   maybe-list-of-strings-or-gexps
   "The `acp_args' key.")
  (prefix gascity-))

(define-gascity-record gascity-provider-configuration)


(define-configuration gascity-provider-patch-configuration
  (name
   required-string
   "The `name' key.")
  (base
   maybe-string
   "The `base' key.")
  (command
   maybe-string-or-gexp
   "The `command' key.")
  (acp-command
   maybe-string-or-gexp
   "The `acp_command' key.")
  (args
   maybe-list-of-strings-or-gexps
   "The `args' key.")
  (acp-args
   maybe-list-of-strings-or-gexps
   "The `acp_args' key.")
  (args-append
   maybe-list-of-strings-or-gexps
   "The `args_append' key.")
  (options-schema-merge
   maybe-string
   "The `options_schema_merge' key."
   (serializer (gascity-enum-serializer '("replace" "by_key"))))
  (prompt-mode
   maybe-string
   "The `prompt_mode' key."
   (serializer (gascity-enum-serializer '("arg" "flag" "none"))))
  (prompt-flag
   maybe-string
   "The `prompt_flag' key.")
  (ready-delay-ms
   maybe-integer
   "The `ready_delay_ms' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (accept-startup-dialogs?
   maybe-boolean
   "The `accept_startup_dialogs' key.")
  (env
   maybe-string-map
   "The `env' key.")
  (env-remove
   maybe-list-of-strings
   "The `env_remove' key.")
  (replace?
   maybe-boolean
   "The `_replace' key.")
  (prefix gascity-))

(define-gascity-record gascity-provider-patch-configuration)



;;;
;;; Import record.
;;;

(define-configuration gascity-import-configuration
  (source
   required-string
   "The `source' key.")
  (version
   maybe-string
   "The `version' key.")
  (agents-exclude
   maybe-list-of-strings
   "Local names of agent templates to leave out of this import.")
  (prefix gascity-))

(define-gascity-record gascity-import-configuration)




;;;
;;; Context advisory and pool override records (agent tables).
;;;

;; A `context_advisory.tiers' entry: the message an agent is shown once its
;; context window is THRESHOLD percent full.
(define-configuration gascity-context-advisory-tier-configuration
  (threshold
   integer
   "Integer from 0 to 100.  The schema does not mark `threshold' and
`message' required, but gc rejects a tier without them."
   (serializer (gascity-integer-serializer #:minimum 0 #:maximum 100)))
  (message
   string
   "A Go template.")
  (enabled?
   maybe-boolean
   "#f switches the tier off.")
  (prefix gascity-))

(define (validate-context-advisory-tier config)
  "Raise, for CONFIG, a <gascity-context-advisory-tier-configuration>, an
error when the threshold is not an integer from 0 to 100 or the message is
blank."
  (define record "gascity-context-advisory-tier-configuration")
  (match-record config <gascity-context-advisory-tier-configuration>
    (threshold message enabled?)
    (gascity-validate-required-string record "message" message)))

(define-gascity-record gascity-context-advisory-tier-configuration
  (validate validate-context-advisory-tier))


;; A `context_advisory' table of the agent defaults, an agent, an override or
;; a patch.  Each unset field inherits from the wider scope.
(define-configuration gascity-context-advisory-configuration
  (enabled?
   maybe-boolean
   "Whether agents get context-pressure guidance.")
  (window-tokens
   maybe-integer
   "The context window size in tokens that the tier thresholds refer to."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (tiers
   maybe-list-of-gascity-context-advisory-tier-configuration
   "Tiers with ascending thresholds, replacing the inherited ones as a whole;
the empty list clears them."
   (serializer
    (lambda (name value)
      ;; An empty list is emitted, as an empty array: it clears the tiers.
      (if (null? value)
          (list (toml-field "tiers" (toml-array)))
          (gascity-serialize-maybe-list-of-gascity-context-advisory-tier-configuration
           name value)))))
  (prefix gascity-))

(define (validate-context-advisory config)
  "Raise, for CONFIG, a <gascity-context-advisory-configuration>, when the
thresholds of the tiers do not strictly ascend."
  (let ((tiers (gascity-context-advisory-configuration-tiers config)))
    (unless (toml-unset? tiers)
      (let ((thresholds
             (map gascity-context-advisory-tier-configuration-threshold
                  tiers)))
        (unless (or (null? thresholds)
                    (not (every real? thresholds))
                    (apply < thresholds))
          (raise (formatted-message
                  (G_ "gascity: gascity-context-advisory-configuration: the \
thresholds of field 'tiers' must ascend, got ~s")
                  thresholds)))))))

(define-gascity-record gascity-context-advisory-configuration
  (validate validate-context-advisory))


;;;
;;; Agent records.
;;;

(define-configuration gascity-agent-configuration
  (name
   required-string
   "The `name' key.")
  (description
   maybe-string
   "The `description' key.")
  (dir
   maybe-string
   "The `dir' key.")
  (work-dir
   maybe-string
   "The `work_dir' key.")
  (tmux-alias
   maybe-string
   "The `tmux_alias' key.")
  (scope
   maybe-string
   "The `scope' key."
   (serializer (gascity-enum-serializer '("city" "rig"))))
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (pre-start
   maybe-list-of-strings-or-gexps
   "The `pre_start' key.")
  (prompt-template
   maybe-string
   "The `prompt_template' key.")
  (nudge
   maybe-string
   "The `nudge' key.")
  (session
   maybe-string
   "The `session' key."
   (serializer (gascity-enum-serializer '("acp" "tmux"))))
  (provider
   maybe-string
   "The `provider' key.")
  (context-advisory
   maybe-gascity-context-advisory-configuration
   "Context-pressure guidance; unset inherits `[agent_defaults]'.")
  (upstream
   maybe-string
   "The `upstream' key.")
  (start-command
   maybe-string-or-gexp
   "The `start_command' key.")
  (lifecycle
   maybe-string
   "The `lifecycle' key."
   (serializer (gascity-enum-serializer '("one_shot"))))
  (args
   maybe-list-of-strings-or-gexps
   "The `args' key.")
  (prompt-mode
   maybe-string
   "The `prompt_mode' key."
   (serializer (gascity-enum-serializer '("arg" "flag" "none"))))
  (prompt-flag
   maybe-string
   "The `prompt_flag' key.")
  (ready-delay-ms
   maybe-integer
   "The `ready_delay_ms' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (ready-prompt-prefix
   maybe-string
   "The `ready_prompt_prefix' key.")
  (process-names
   maybe-list-of-strings-or-gexps
   "The `process_names' key.")
  (emits-permission-warning
   maybe-boolean
   "The `emits_permission_warning' key.")
  (env
   maybe-string-map
   "The `env' key.")
  (option-defaults
   maybe-string-map
   "The `option_defaults' key.")
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum -1)))
  (min-active-sessions
   maybe-integer
   "The `min_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (scale-check
   maybe-string-or-gexp
   "The `scale_check' key.")
  (scale-check-authoritative?
   maybe-boolean
   "#t makes `scale-check' authoritative for new demand (zeros included)
instead of combining it with gc's own count of routed work.")
  (drain-timeout
   maybe-duration
   "The `drain_timeout' key.")
  (on-boot
   maybe-string-or-gexp
   "The `on_boot' key.")
  (on-death
   maybe-string-or-gexp
   "The `on_death' key.")
  (namepool
   maybe-string
   "The `namepool' key.")
  (work-query
   maybe-string-or-gexp
   "The `work_query' key.")
  (sling-query
   maybe-string-or-gexp
   "The `sling_query' key.")
  (idle-timeout
   maybe-duration
   "The `idle_timeout' key.")
  (max-session-age
   maybe-duration
   "The `max_session_age' key.")
  (max-session-age-jitter
   maybe-duration
   "The `max_session_age_jitter' key.")
  (assigned-work-defer-limit
   maybe-integer
   "The `assigned_work_defer_limit' key.")
  (sleep-after-idle
   maybe-string
   "The `sleep_after_idle' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (auto-reclaim-stale-claims?
   maybe-boolean
   "The `auto_reclaim_stale_claims' key.")
  (install-agent-hooks
   maybe-list-of-strings
   "The `install_agent_hooks' key.")
  (skills
   maybe-list-of-strings
   "The `skills' key.")
  (mcp
   maybe-list-of-strings
   "The `mcp' key.")
  (hooks-installed?
   maybe-boolean
   "The `hooks_installed' key.")
  (session-setup
   maybe-list-of-strings-or-gexps
   "The `session_setup' key.")
  (session-setup-script
   maybe-string-or-gexp
   "The `session_setup_script' key.")
  (session-live
   maybe-list-of-strings-or-gexps
   "The `session_live' key.")
  (overlay-dir
   maybe-string
   "The `overlay_dir' key.")
  (default-sling-formula
   maybe-string
   "The `default_sling_formula' key.")
  (inject-fragments
   maybe-list-of-strings
   "The `inject_fragments' key.")
  (append-fragments
   maybe-list-of-strings
   "The `append_fragments' key.")
  (inject-assigned-skills
   maybe-boolean
   "The `inject_assigned_skills' key.")
  (attach?
   maybe-boolean
   "The `attach' key.")
  (depends-on
   maybe-list-of-strings
   "The `depends_on' key.")
  (resume-command
   maybe-string-or-gexp
   "The `resume_command' key.")
  (wake-mode
   maybe-string
   "The `wake_mode' key."
   (serializer (gascity-enum-serializer '("resume" "fresh"))))
  (mouse-mode
   maybe-string
   "The `mouse_mode' key."
   (serializer (gascity-enum-serializer '("on" "off"))))
  (prefix gascity-))

(define (validate-agent config)
  "Raise, for CONFIG, a <gascity-agent-configuration>, when CONFIG breaks a
rule gc enforces."
  (define record "gascity-agent-configuration")
  (match-record config <gascity-agent-configuration>
    (name description dir work-dir tmux-alias scope suspended? pre-start
          prompt-template nudge session provider context-advisory upstream
          start-command
          lifecycle args prompt-mode prompt-flag ready-delay-ms
          ready-prompt-prefix process-names emits-permission-warning env
          option-defaults max-active-sessions min-active-sessions scale-check
          scale-check-authoritative? drain-timeout on-boot on-death namepool
          work-query sling-query
          idle-timeout max-session-age max-session-age-jitter
          assigned-work-defer-limit sleep-after-idle auto-reclaim-stale-claims?
          install-agent-hooks skills mcp hooks-installed? session-setup
          session-setup-script session-live overlay-dir default-sling-formula
          inject-fragments append-fragments inject-assigned-skills attach?
          depends-on resume-command wake-mode mouse-mode)
    (gascity-validate-name record "name" name)
    (gascity-validate-session-bounds record min-active-sessions
                                     max-active-sessions)
    (when (and (equal? prompt-mode "flag")
               (gascity-blank? prompt-flag))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'prompt_flag' is required when field \
'prompt_mode' is \"flag\"")
              record)))))

(define-gascity-record gascity-agent-configuration
  (validate validate-agent))


(define-configuration gascity-agent-defaults-configuration
  (context-advisory
   maybe-gascity-context-advisory-configuration
   "City-wide context-pressure guidance; unset uses gc's built-in advisory.")
  (provider
   maybe-string
   "The `provider' key.")
  (model
   maybe-string
   "The `model' key.")
  (upstream
   maybe-string
   "The `upstream' key.")
  (wake-mode
   maybe-string
   "The `wake_mode' key."
   (serializer (gascity-enum-serializer '("resume" "fresh"))))
  (default-sling-formula
   maybe-string
   "The `default_sling_formula' key.")
  (allow-overlay
   maybe-list-of-strings
   "The `allow_overlay' key.")
  (allow-env-override
   maybe-list-of-strings
   "The `allow_env_override' key.")
  (append-fragments
   maybe-list-of-strings
   "The `append_fragments' key.")
  (skills
   maybe-list-of-strings
   "The `skills' key.")
  (mcp
   maybe-list-of-strings
   "The `mcp' key.")
  (prefix gascity-))

(define-gascity-record gascity-agent-defaults-configuration)


;; The `pool' table of an agent override or patch: the legacy spelling of the
;; session scaling fields.
(define-configuration gascity-pool-override-configuration
  (min
   maybe-integer
   "As `min_active_sessions'."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (max
   maybe-integer
   "As `max_active_sessions': -1 means unlimited."
   (serializer (gascity-integer-serializer #:minimum -1)))
  (check
   maybe-string-or-gexp
   "As `scale_check'.")
  (drain-timeout
   maybe-duration
   "The `drain_timeout' key.")
  (on-death
   maybe-string-or-gexp
   "The `on_death' key.")
  (on-boot
   maybe-string-or-gexp
   "The `on_boot' key.")
  (prefix gascity-))

(define-gascity-record gascity-pool-override-configuration)


(define-configuration gascity-agent-override-configuration
  (agent
   required-string
   "The `agent' key.")
  (dir
   maybe-string
   "The `dir' key.")
  (work-dir
   maybe-string
   "The `work_dir' key.")
  (tmux-alias
   maybe-string
   "The `tmux_alias' key.")
  (scope
   maybe-string
   "The `scope' key.")
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (pool
   maybe-gascity-pool-override-configuration
   "Legacy `[pool]' spelling of the session scaling fields.")
  (env
   maybe-string-map
   "The `env' key.")
  (env-remove
   maybe-list-of-strings
   "The `env_remove' key.")
  (pre-start
   maybe-list-of-strings-or-gexps
   "The `pre_start' key.")
  (prompt-template
   maybe-string
   "The `prompt_template' key.")
  (session
   maybe-string
   "The `session' key."
   (serializer (gascity-enum-serializer '("acp" "tmux"))))
  (provider
   maybe-string
   "The `provider' key.")
  (context-advisory
   maybe-gascity-context-advisory-configuration
   "Context-pressure guidance; unset inherits `[agent_defaults]'.")
  (upstream
   maybe-string
   "The `upstream' key.")
  (args
   maybe-list-of-strings-or-gexps
   "The `args' key.")
  (start-command
   maybe-string-or-gexp
   "The `start_command' key.")
  (lifecycle
   maybe-string
   "The `lifecycle' key."
   (serializer (gascity-enum-serializer '("one_shot"))))
  (nudge
   maybe-string
   "The `nudge' key.")
  (idle-timeout
   maybe-duration
   "The `idle_timeout' key.")
  (max-session-age
   maybe-duration
   "The `max_session_age' key.")
  (max-session-age-jitter
   maybe-duration
   "The `max_session_age_jitter' key.")
  (assigned-work-defer-limit
   maybe-integer
   "The `assigned_work_defer_limit' key.")
  (sleep-after-idle
   maybe-string
   "The `sleep_after_idle' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (auto-reclaim-stale-claims?
   maybe-boolean
   "The `auto_reclaim_stale_claims' key.")
  (install-agent-hooks
   maybe-list-of-strings
   "The `install_agent_hooks' key.")
  (skills
   maybe-list-of-strings
   "The `skills' key.")
  (mcp
   maybe-list-of-strings
   "The `mcp' key.")
  (hooks-installed?
   maybe-boolean
   "The `hooks_installed' key.")
  (inject-assigned-skills
   maybe-boolean
   "The `inject_assigned_skills' key.")
  (session-setup
   maybe-list-of-strings-or-gexps
   "The `session_setup' key.")
  (session-setup-script
   maybe-string-or-gexp
   "The `session_setup_script' key.")
  (session-live
   maybe-list-of-strings-or-gexps
   "The `session_live' key.")
  (overlay-dir
   maybe-string
   "The `overlay_dir' key.")
  (default-sling-formula
   maybe-string
   "The `default_sling_formula' key.")
  (inject-fragments
   maybe-list-of-strings
   "The `inject_fragments' key.")
  (append-fragments
   maybe-list-of-strings
   "The `append_fragments' key.")
  (pre-start-append
   maybe-list-of-strings-or-gexps
   "The `pre_start_append' key.")
  (session-setup-append
   maybe-list-of-strings-or-gexps
   "The `session_setup_append' key.")
  (session-live-append
   maybe-list-of-strings-or-gexps
   "The `session_live_append' key.")
  (install-agent-hooks-append
   maybe-list-of-strings
   "The `install_agent_hooks_append' key.")
  (skills-append
   maybe-list-of-strings
   "The `skills_append' key.")
  (mcp-append
   maybe-list-of-strings
   "The `mcp_append' key.")
  (inject-fragments-append
   maybe-list-of-strings
   "The `inject_fragments_append' key.")
  (attach?
   maybe-boolean
   "The `attach' key.")
  (depends-on
   maybe-list-of-strings
   "The `depends_on' key.")
  (resume-command
   maybe-string-or-gexp
   "The `resume_command' key.")
  (wake-mode
   maybe-string
   "The `wake_mode' key."
   (serializer (gascity-enum-serializer '("resume" "fresh"))))
  (mouse-mode
   maybe-string
   "The `mouse_mode' key."
   (serializer (gascity-enum-serializer '("on" "off"))))
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum -1)))
  (min-active-sessions
   maybe-integer
   "The `min_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (scale-check
   maybe-string-or-gexp
   "The `scale_check' key.")
  (scale-check-authoritative?
   maybe-boolean
   "#t makes `scale-check' authoritative for new demand (zeros included)
instead of combining it with gc's own count of routed work.")
  (option-defaults
   maybe-string-map
   "The `option_defaults' key.")
  (prefix gascity-))

(define (validate-agent-override config)
  "Raise, for CONFIG, a <gascity-agent-override-configuration>, when CONFIG
breaks a rule gc enforces."
  (define record "gascity-agent-override-configuration")
  (match-record config <gascity-agent-override-configuration>
    (agent dir work-dir tmux-alias scope suspended? pool env env-remove
           pre-start prompt-template session provider context-advisory
           upstream args start-command
           lifecycle nudge idle-timeout max-session-age max-session-age-jitter
           assigned-work-defer-limit sleep-after-idle
           auto-reclaim-stale-claims? install-agent-hooks skills mcp
           hooks-installed? inject-assigned-skills session-setup
           session-setup-script session-live overlay-dir default-sling-formula
           inject-fragments append-fragments pre-start-append
           session-setup-append session-live-append install-agent-hooks-append
           skills-append mcp-append inject-fragments-append attach? depends-on
           resume-command wake-mode mouse-mode max-active-sessions
           min-active-sessions scale-check scale-check-authoritative?
           option-defaults)
    (gascity-validate-session-bounds record min-active-sessions
                                     max-active-sessions)))

(define-gascity-record gascity-agent-override-configuration
  (validate validate-agent-override))


(define-configuration gascity-agent-patch-configuration
  (name
   required-string
   "The `name' key.")
  (dir
   maybe-string
   "The `dir' key.")
  (rig
   maybe-string
   "The `rig' key.")
  (work-dir
   maybe-string
   "The `work_dir' key.")
  (tmux-alias
   maybe-string
   "The `tmux_alias' key.")
  (scope
   maybe-string
   "The `scope' key.")
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (pool
   maybe-gascity-pool-override-configuration
   "Legacy `[pool]' spelling of the session scaling fields.")
  (env
   maybe-string-map
   "The `env' key.")
  (env-remove
   maybe-list-of-strings
   "The `env_remove' key.")
  (pre-start
   maybe-list-of-strings-or-gexps
   "The `pre_start' key.")
  (prompt-template
   maybe-string
   "The `prompt_template' key.")
  (session
   maybe-string
   "The `session' key."
   (serializer (gascity-enum-serializer '("acp" "tmux"))))
  (provider
   maybe-string
   "The `provider' key.")
  (context-advisory
   maybe-gascity-context-advisory-configuration
   "Context-pressure guidance; unset inherits `[agent_defaults]'.")
  (upstream
   maybe-string
   "The `upstream' key.")
  (args
   maybe-list-of-strings-or-gexps
   "The `args' key.")
  (start-command
   maybe-string-or-gexp
   "The `start_command' key.")
  (lifecycle
   maybe-string
   "The `lifecycle' key."
   (serializer (gascity-enum-serializer '("one_shot"))))
  (nudge
   maybe-string
   "The `nudge' key.")
  (idle-timeout
   maybe-duration
   "The `idle_timeout' key.")
  (max-session-age
   maybe-duration
   "The `max_session_age' key.")
  (max-session-age-jitter
   maybe-duration
   "The `max_session_age_jitter' key.")
  (assigned-work-defer-limit
   maybe-integer
   "The `assigned_work_defer_limit' key.")
  (sleep-after-idle
   maybe-string
   "The `sleep_after_idle' key."
   (serializer (gascity-duration-serializer #:off? #t)))
  (auto-reclaim-stale-claims?
   maybe-boolean
   "The `auto_reclaim_stale_claims' key.")
  (install-agent-hooks
   maybe-list-of-strings
   "The `install_agent_hooks' key.")
  (skills
   maybe-list-of-strings
   "The `skills' key.")
  (mcp
   maybe-list-of-strings
   "The `mcp' key.")
  (skills-append
   maybe-list-of-strings
   "The `skills_append' key.")
  (mcp-append
   maybe-list-of-strings
   "The `mcp_append' key.")
  (hooks-installed?
   maybe-boolean
   "The `hooks_installed' key.")
  (inject-assigned-skills
   maybe-boolean
   "The `inject_assigned_skills' key.")
  (session-setup
   maybe-list-of-strings-or-gexps
   "The `session_setup' key.")
  (session-setup-script
   maybe-string-or-gexp
   "The `session_setup_script' key.")
  (session-live
   maybe-list-of-strings-or-gexps
   "The `session_live' key.")
  (overlay-dir
   maybe-string
   "The `overlay_dir' key.")
  (default-sling-formula
   maybe-string
   "The `default_sling_formula' key.")
  (inject-fragments
   maybe-list-of-strings
   "The `inject_fragments' key.")
  (append-fragments
   maybe-list-of-strings
   "The `append_fragments' key.")
  (attach?
   maybe-boolean
   "The `attach' key.")
  (depends-on
   maybe-list-of-strings
   "The `depends_on' key.")
  (resume-command
   maybe-string-or-gexp
   "The `resume_command' key.")
  (wake-mode
   maybe-string
   "The `wake_mode' key."
   (serializer (gascity-enum-serializer '("resume" "fresh"))))
  (mouse-mode
   maybe-string
   "The `mouse_mode' key."
   (serializer (gascity-enum-serializer '("on" "off"))))
  (pre-start-append
   maybe-list-of-strings-or-gexps
   "The `pre_start_append' key.")
  (session-setup-append
   maybe-list-of-strings-or-gexps
   "The `session_setup_append' key.")
  (session-live-append
   maybe-list-of-strings-or-gexps
   "The `session_live_append' key.")
  (install-agent-hooks-append
   maybe-list-of-strings
   "The `install_agent_hooks_append' key.")
  (inject-fragments-append
   maybe-list-of-strings
   "The `inject_fragments_append' key.")
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum -1)))
  (min-active-sessions
   maybe-integer
   "The `min_active_sessions' key."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (scale-check
   maybe-string-or-gexp
   "The `scale_check' key.")
  (scale-check-authoritative?
   maybe-boolean
   "#t makes `scale-check' authoritative for new demand (zeros included)
instead of combining it with gc's own count of routed work.")
  (option-defaults
   maybe-string-map
   "The `option_defaults' key.")
  (prefix gascity-))

(define (validate-agent-patch config)
  "Raise, for CONFIG, a <gascity-agent-patch-configuration>, when CONFIG
breaks a rule gc enforces."
  (define record "gascity-agent-patch-configuration")
  (match-record config <gascity-agent-patch-configuration>
    (name dir rig work-dir tmux-alias scope suspended? pool env env-remove
          pre-start prompt-template session provider context-advisory
          upstream args start-command lifecycle
          nudge idle-timeout max-session-age max-session-age-jitter
          assigned-work-defer-limit sleep-after-idle auto-reclaim-stale-claims?
          install-agent-hooks skills mcp skills-append mcp-append
          hooks-installed? inject-assigned-skills session-setup
          session-setup-script session-live overlay-dir default-sling-formula
          inject-fragments append-fragments attach? depends-on resume-command
          wake-mode mouse-mode pre-start-append session-setup-append
          session-live-append install-agent-hooks-append
          inject-fragments-append max-active-sessions min-active-sessions
          scale-check scale-check-authoritative? option-defaults)
    (gascity-validate-session-bounds record min-active-sessions
                                     max-active-sessions)
    (unless (or (gascity-blank? dir) (gascity-blank? rig))
      (raise (formatted-message
              (G_ "gascity: ~a: the fields 'dir' and 'rig' exclude each \
other, got ~s and ~s")
              record dir rig)))))

(define-gascity-record gascity-agent-patch-configuration
  (validate validate-agent-patch))



;;;
;;; Named-session, rig, patches and defaults records.
;;;

(define-configuration gascity-named-session-configuration
  (name
   maybe-string
   "The `name' key.")
  (template
   required-string
   "The `template' key.")
  (scope
   maybe-string
   "The `scope' key."
   (serializer (gascity-enum-serializer '("city" "rig"))))
  (dir
   maybe-string
   "The `dir' key.")
  (mode
   maybe-string
   "The `mode' key."
   (serializer (gascity-enum-serializer '("on_demand" "always"))))
  (prefix gascity-))

(define (validate-named-session config)
  "Raise, for CONFIG, a <gascity-named-session-configuration>, when CONFIG
breaks a rule gc enforces."
  (define record "gascity-named-session-configuration")
  (match-record config <gascity-named-session-configuration>
    (name template scope dir mode)
    (gascity-validate-name record "name" name)
    ;; A template is an agent name, or `BINDING.AGENT' for an imported one.
    (unless (and (string? template)
                 (let ((parts (string-split template #\.)))
                   (and (<= 1 (length parts) 2)
                        (every gascity-name? parts))))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'template' must match \
[a-zA-Z0-9][a-zA-Z0-9_-]* or binding.agent, got ~s")
              record template)))))

(define-gascity-record gascity-named-session-configuration
  (validate validate-named-session))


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


(define-configuration gascity-rig-configuration
  (name
   required-string
   "The `name' key.")
  (path
   maybe-string-or-gexp
   "The `path' key.")
  (prefix
   maybe-string
   "The `prefix' key.")
  (default-branch
   maybe-string
   "The `default_branch' key.")
  (default-merge-strategy
   maybe-string
   "The merge strategy `gc sling' stamps on beads routed into the rig,
\"direct\", \"mr\" or \"local\"."
   (serializer (gascity-enum-serializer %gascity-merge-strategies)))
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (suspended-on-start?
   maybe-boolean
   "The `suspended_on_start' key.")
  (formulas-dir
   maybe-string
   "The `formulas_dir' key.")
  (includes
   maybe-list-of-strings
   "The `includes' key.")
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.NAME]' tables, by name.")
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key.")
  (overrides
   maybe-list-of-gascity-agent-override-configuration
   "Emitted as `[[overrides]]'.")
  (patches
   maybe-list-of-gascity-agent-override-configuration
   "Emitted as `[[patches]]'.")
  (default-sling-target
   maybe-string
   "The `default_sling_target' key.")
  (default-sling-targets
   maybe-list-of-strings
   "The `default_sling_targets' key.")
  (federation
   maybe-string
   "Which agents may act on the rig's bead store, \"city\" (the default) or
\"rig\"."
   (serializer (gascity-enum-serializer '("city" "rig"))))
  (namespace
   maybe-string
   "Whether another city may serve this rig's namespace, \"shared\" (the
default) or \"exclusive\" (which requires federation \"rig\")."
   (serializer (gascity-enum-serializer '("shared" "exclusive"))))
  (session-sleep
   maybe-gascity-session-sleep-configuration
   "The `[session_sleep]' table.")
  (dolt-host
   maybe-string
   "The `dolt_host' key.")
  (dolt-port
   maybe-string
   "The `dolt_port' key.")
  (formula-vars
   maybe-string-map
   "The `formula_vars' key.")
  (beads-proxied-idle-timeout
   maybe-string
   "Overrides `[beads] proxied_idle_timeout' for this rig."
   (serializer (gascity-field-serializer gascity-serialize-proxied-idle-timeout)))
  (prefix gascity-))

(define (validate-rig config)
  "Raise, for CONFIG, a <gascity-rig-configuration>, when CONFIG breaks a
rule gc enforces."
  (define record "gascity-rig-configuration")
  (match-record config <gascity-rig-configuration>
    (name path prefix default-branch default-merge-strategy suspended?
          suspended-on-start? formulas-dir includes imports
          max-active-sessions overrides patches default-sling-target
          default-sling-targets federation namespace session-sleep dolt-host
          dolt-port formula-vars beads-proxied-idle-timeout)
    (when (equal? name "*")
      (raise (formatted-message
              (G_ "gascity: ~a: field 'name' may not be \"*\", which gc \
reserves as the wildcard of [[orders.overrides]]")
              record)))
    (gascity-validate-default-branch record default-branch)
    (when (and (equal? namespace "exclusive")
               (not (equal? federation "rig")))
      (raise (formatted-message
              (G_ "gascity: gascity-rig-configuration: field 'namespace' set \
to \"exclusive\" requires field 'federation' set to \"rig\", got ~s")
              federation)))))

(define-gascity-record gascity-rig-configuration
  (validate validate-rig))


(define (gascity-rig-configuration->city-toml config)
  "Return the `[[rigs]]' body of CONFIG, a <gascity-rig-configuration>,
with the schema-2 machine-local `path' omitted.  The path belongs in
`.gc/site.toml' (see `gascity-rig-site->toml'); emitting it in `city.toml'
makes `gc init' reject the whole city as a pre-1.0 site binding."
  (remove (lambda (node)
            (and (toml-field? node)
                 (string=? (toml-field-key node) "path")))
          (gascity-rig-configuration->toml config)))

(define-configuration gascity-rig-patch-configuration
  (name
   required-string
   "The `name' key.")
  (path
   maybe-string-or-gexp
   "The `path' key.")
  (prefix
   maybe-string
   "The `prefix' key.")
  (default-branch
   maybe-string
   "The `default_branch' key.")
  (default-merge-strategy
   maybe-string
   "\"direct\", \"mr\" or \"local\"; \"\" clears the rig's merge strategy."
   (serializer (gascity-enum-serializer %gascity-merge-strategies)))
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (suspended-on-start?
   maybe-boolean
   "The `suspended_on_start' key.")
  (formula-vars
   maybe-string-map
   "The `formula_vars' key.")
  (beads-proxied-idle-timeout
   maybe-string
   "The `beads_proxied_idle_timeout' key."
   (serializer (gascity-field-serializer gascity-serialize-proxied-idle-timeout)))
  (prefix gascity-))

(define (validate-rig-patch config)
  "Raise, for CONFIG, a <gascity-rig-patch-configuration>, when CONFIG breaks
a rule gc enforces."
  (define record "gascity-rig-patch-configuration")
  (match-record config <gascity-rig-patch-configuration>
    (name path prefix default-branch default-merge-strategy suspended?
          suspended-on-start? formula-vars beads-proxied-idle-timeout)
    (gascity-validate-default-branch record default-branch)))

(define-gascity-record gascity-rig-patch-configuration
  (validate validate-rig-patch))


;;;
;;; Named-session patch, storage binding, bead policy and session provider
;;; records.
;;;

;; One `[[patches.named_session]]' entry.  `dir', `name' and `template' pick
;; the named session to patch; one of `name' and `template' is required.
(define-configuration gascity-named-session-patch-configuration
  (dir
   maybe-string
   "The target's rig directory; unset targets a city-scoped session.")
  (name
   maybe-string
   "The `name' key.")
  (template
   maybe-string
   "Used when `name' is unset.")
  (mode
   maybe-string
   "\"on_demand\" or \"always\"."
   (serializer (gascity-enum-serializer '("on_demand" "always"))))
  (prefix gascity-))

(define (validate-named-session-patch config)
  "Raise, for CONFIG, a <gascity-named-session-patch-configuration>, an error
when neither `name' nor `template' is set, or on an unknown mode."
  (match-record config <gascity-named-session-patch-configuration>
    (dir name template mode)
    (when (and (or (toml-unset? name) (equal? name ""))
               (or (toml-unset? template) (equal? template "")))
      (raise (formatted-message
              (G_ "gascity: gascity-named-session-patch-configuration: one \
of the fields 'name' and 'template' must be set"))))))

(define-gascity-record gascity-named-session-patch-configuration
  (validate validate-named-session-patch))


;; The `[patches]' table of `city.toml'.
(define-configuration gascity-patches-configuration
  (agents
   maybe-list-of-gascity-agent-patch-configuration
   "Emitted as `[[agent]]'.")
  (named-sessions
   maybe-list-of-gascity-named-session-patch-configuration
   "Emitted as `[[patches.named_session]]'.")
  (rigs
   maybe-list-of-gascity-rig-patch-configuration
   "Emitted as `[[rigs]]'.")
  (providers
   maybe-list-of-gascity-provider-patch-configuration
   "Emitted as `[[providers]]'.")
  (github-pr-monitors
   maybe-list-of-gascity-github-pr-monitor-patch-configuration
   "Emitted as `[[patches.github_pr_monitor]]'.")
  (prefix gascity-))

(define-gascity-record gascity-patches-configuration)


(define-configuration gascity-pack-rig-defaults-configuration
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.NAME]' tables, by name.")
  (prefix gascity-))

(define-gascity-record gascity-pack-rig-defaults-configuration)


(define-configuration gascity-pack-defaults-configuration
  (rig
   maybe-gascity-pack-rig-defaults-configuration
   "The `[rig]' table.")
  (prefix gascity-))

(define-gascity-record gascity-pack-defaults-configuration)



;;;
;;; Daemon, dolt, storage, beads and session records.
;;;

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


(define-configuration gascity-upstream-configuration
  (description
   maybe-string
   "The `description' key.")
  (base-url
   maybe-string
   "The `base_url' key.")
  (api-key
   maybe-string
   "The `api_key' key.")
  (auth-token
   maybe-string
   "The `auth_token' key.")
  (base-url-env
   maybe-string
   "The `base_url_env' key.")
  (api-key-env
   maybe-string
   "The `api_key_env' key.")
  (auth-token-env
   maybe-string
   "The `auth_token_env' key.")
  (env
   maybe-string-map
   "The `env' key.")
  (prefix gascity-))

(define-gascity-record gascity-upstream-configuration)


;; The `[pricing.tier]' table, in US dollars per million tokens.  A rate is a
;; non-negative real (an exact one is written as a float); a missing one is
;; 0, although the schema says the rates are required.
(define (pricing-rate record key value)
  "Return a field node for KEY with VALUE, a rate in US dollars per million
tokens, or nothing when VALUE is unset.  Raise on a rate that is negative."
  (unless (or (toml-unset? value)
              (and (real? value) (>= value 0)))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must be a number that is not \
negative, got ~s")
            record key value)))
  (gascity-serialize-maybe-real key value))

(define-configuration gascity-pricing-tier-configuration
  (prompt-usd-per-1m
   maybe-real
   "The price of the prompt tokens.  Unset: 0."
   (serializer (gascity-field-serializer pricing-rate)))
  (completion-usd-per-1m
   maybe-real
   "The price of the completion tokens.  Unset: 0."
   (serializer (gascity-field-serializer pricing-rate)))
  (cache-read-usd-per-1m
   maybe-real
   "The price of the tokens read from the cache.  Unset: 0."
   (serializer (gascity-field-serializer pricing-rate)))
  (cache-creation-usd-per-1m
   maybe-real
   "The price of the tokens written to the cache.  Unset: 0."
   (serializer (gascity-field-serializer pricing-rate)))
  (prefix gascity-))

(define-gascity-record gascity-pricing-tier-configuration)

(define-configuration gascity-model-pricing-configuration
  (provider
   required-string
   "The `provider' key.")
  (model
   required-string
   "The `model' key.")
  (tier
   maybe-gascity-pricing-tier-configuration
   "Unset prices everything at 0.")
  (last-verified
   maybe-string
   "YYYY-MM-DD, when the price was last checked.  Optional although the
schema says required: gc then reports the entry as stale.")
  (prefix gascity-))

(define (validate-model-pricing config)
  "Raise, for CONFIG, a <gascity-model-pricing-configuration>, when
`last-verified' is not a date."
  (define record "gascity-model-pricing-configuration")
  (match-record config <gascity-model-pricing-configuration>
    (provider model tier last-verified)
    (unless (or (gascity-blank? last-verified) (gascity-date? last-verified))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'last_verified' must be a date as \
YYYY-MM-DD, got ~s")
              record last-verified)))))

(define-gascity-record gascity-model-pricing-configuration
  (validate validate-model-pricing))

(define (gascity-date? value)
  "Return #t if VALUE is a string of the shape YYYY-MM-DD with a month from 01
to 12 and a day from 01 to 31."
  (and (string? value)
       (= 10 (string-length value))
       (char=? #\- (string-ref value 4))
       (char=? #\- (string-ref value 7))
       (let ((year (string->number (substring value 0 4)))
             (month (string->number (substring value 5 7)))
             (day (string->number (substring value 8 10))))
         (and (string-every char-numeric? (substring value 0 4))
              (string-every char-numeric? (substring value 5 7))
              (string-every char-numeric? (substring value 8 10))
              year
              (<= 1 month 12)
              (<= 1 day 31)))))



;;;
;;; Pack leaf records.
;;;

(define-configuration gascity-pack-requirement-configuration
  (scope
   string
   "The `scope' key."
   (serializer (gascity-enum-serializer '("city" "rig") #:allow-empty? #f)))
  (agent
   required-string
   "The `agent' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-requirement-configuration)  ;string


;; The `[patches]' table of `pack.toml', which only holds agent patches.
(define-configuration gascity-pack-patches-configuration
  (agents
   maybe-list-of-gascity-agent-patch-configuration
   "Emitted as `[[agent]]'.")
  (prefix gascity-))

(define-gascity-record gascity-pack-patches-configuration)


(define-configuration gascity-pack-global-configuration
  (session-live
   maybe-list-of-strings-or-gexps
   "The `session_live' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-global-configuration)


(define-configuration gascity-pack-runtime-entry-configuration
  (command
   required-string-or-gexp
   "The `command' key.")
  (protocol
   maybe-integer
   "The `protocol' key.")
  (prompt-delivery
   maybe-string
   "The `prompt_delivery' key."
   (serializer (gascity-enum-serializer '("nudge-fallback"))))
  (prefix gascity-))

(define-gascity-record gascity-pack-runtime-entry-configuration)


(define-configuration gascity-pack-doctor-entry-configuration
  (name
   required-string
   "The `name' key.")
  (script
   required-string-or-gexp
   "The `script' key.")
  (description
   maybe-string
   "The `description' key.")
  (fix
   maybe-string-or-gexp
   "The `fix' key.")
  (warmup?
   maybe-boolean
   "The `warmup' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-doctor-entry-configuration)


(define-configuration gascity-pack-command-entry-configuration
  (name
   required-string
   "The `name' key.")
  (description
   string
   "The `description' key.")
  (long-description
   string
   "The `long_description' key.")
  (script
   required-string-or-gexp
   "The `script' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-command-entry-configuration) ;string


;;; records.scm ends here
