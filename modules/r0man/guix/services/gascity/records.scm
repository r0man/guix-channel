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
;;; The hand-written records for the tables of `city.toml' and `pack.toml'
;;; below the document roots: one `define-record-type*' record per Gas City
;;; configuration type, each with a `->toml' procedure.  The root records
;;; (supervisor, city, pack) and the service live in
;;; `(r0man guix services gascity)', which re-exports everything here.
;;;
;;; The conventions and the serializer helpers are documented in
;;; `(r0man guix services gascity fields)'.  The Gas City JSON schemas under
;;; docs/reference/schema/ are the reference; the schema coverage test
;;; (tests/r0man/guix/services/gascity-records.scm) checks every record
;;; against them.
;;;
;;; Code:

(define-module (r0man guix services gascity records)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module ((r0man guix services gascity records operations)
                #:select (gascity-github-pr-monitor-patch-configuration->toml))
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

;; The merge strategies `gc sling' knows (`KnownMergeStrategies' in Gas
;; City's internal/beadmeta); the schemas do not enumerate them.
(define %gascity-merge-strategies
  '("direct" "mr" "local"))

(define %gascity-branch-characters
  ;; What gc accepts in a rig's `default_branch'.
  (string->char-set
   (string-append "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
                  "0123456789._/@+=-")))

(define (gascity-validate-name record key value)
  "Raise unless VALUE is `unset', the empty string or a name gc accepts for an
agent or a named session (see `gascity-name?').  Return VALUE."
  (unless (or (eq? value 'unset) (equal? value "") (gascity-name? value))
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
  ;; The key is a `*string' in gc: an empty string is not "unset" but an
  ;; unparseable timeout, with which the scope fails to initialise.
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

(define-record-type* <gascity-workspace-configuration>
  gascity-workspace-configuration
  make-gascity-workspace-configuration
  gascity-workspace-configuration?
  (name                gascity-workspace-configuration-name
                       (default 'unset))
  (prefix              gascity-workspace-configuration-prefix
                       (default 'unset))
  (provider            gascity-workspace-configuration-provider
                       (default 'unset))
  (timezone            gascity-workspace-configuration-timezone
                       (default 'unset))
  ;; Deprecated: gc warns about `[workspace] start_command'; set the
  ;; `start-command' of each agent instead.
  (start-command       gascity-workspace-configuration-start-command
                       (default 'unset))
  ;; Deprecated: gc warns whenever `[workspace] suspended' is present, also
  ;; for an explicit #f (it will move to `.gc/site.toml').
  (suspended?          gascity-workspace-configuration-suspended?
                       (default 'unset))
  (suspended-on-start? gascity-workspace-configuration-suspended-on-start?
                       (default 'unset))
  (max-active-sessions gascity-workspace-configuration-max-active-sessions
                       (default 'unset))
  (session-template    gascity-workspace-configuration-session-template
                       (default 'unset))
  ;; Deprecated: gc warns; set `install-agent-hooks' per agent.
  (install-agent-hooks gascity-workspace-configuration-install-agent-hooks
                       (default 'unset))
  ;; Deprecated: gc warns; use `append-fragments' of the agent defaults.
  (global-fragments    gascity-workspace-configuration-global-fragments
                       (default 'unset))
  ;; PackV1 only.  gc does not load a schema-2 city with an entry here other
  ;; than a builtin system pack (`.gc/system/packs/NAME'), and the service
  ;; refuses it; import packs with the `imports' of the city.
  (includes            gascity-workspace-configuration-includes
                       (default 'unset))
  ;; PackV1 only.  gc does not load a schema-2 city that sets it, and the
  ;; service refuses it; use the `defaults' of the city
  ;; (`[defaults.rig.imports]').
  (default-rig-includes gascity-workspace-configuration-default-rig-includes
                        (default 'unset))
  (env                 gascity-workspace-configuration-env
                       (default 'unset)))

(define (gascity-workspace-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-workspace-configuration>."
  (match-record config <gascity-workspace-configuration>
    (name prefix provider timezone start-command suspended? suspended-on-start?
          max-active-sessions session-template install-agent-hooks
          global-fragments includes default-rig-includes env)
    (append
     (gascity-serialize-maybe-string "name" name)
     (gascity-serialize-maybe-string "prefix" prefix)
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-maybe-string "timezone" timezone)
     (gascity-serialize-string-or-gexp "start_command" start-command)
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-maybe-boolean "suspended_on_start" suspended-on-start?)
     (gascity-serialize-maybe-integer "max_active_sessions" max-active-sessions)
     (gascity-serialize-maybe-string "session_template" session-template)
     (gascity-serialize-list-of-strings "install_agent_hooks"
                                        install-agent-hooks)
     (gascity-serialize-list-of-strings "global_fragments" global-fragments)
     (gascity-serialize-list-of-strings "includes" includes)
     (gascity-serialize-list-of-strings "default_rig_includes"
                                        default-rig-includes)
     (gascity-serialize-string-map "env" env))))

(define-record-type* <gascity-provider-configuration>
  gascity-provider-configuration
  make-gascity-provider-configuration
  gascity-provider-configuration?
  (base                    gascity-provider-configuration-base
                           (default 'unset))
  (display-name            gascity-provider-configuration-display-name
                           (default 'unset))
  (command                 gascity-provider-configuration-command
                           (default 'unset))
  (args                    gascity-provider-configuration-args
                           (default 'unset))
  (args-append             gascity-provider-configuration-args-append
                           (default 'unset))
  (options-schema-merge    gascity-provider-configuration-options-schema-merge
                           (default 'unset))
  (prompt-mode             gascity-provider-configuration-prompt-mode
                           (default 'unset))
  (prompt-flag             gascity-provider-configuration-prompt-flag
                           (default 'unset))
  (ready-delay-ms          gascity-provider-configuration-ready-delay-ms
                           (default 'unset))
  (ready-prompt-prefix     gascity-provider-configuration-ready-prompt-prefix
                           (default 'unset))
  ;; List of strings: text the provider prints when it discards a prompt
  ;; submitted before it was ready; a runtime that sees one after the startup
  ;; prompt delivers the prompt again.  Unset declares none.
  (not-ready-markers
   gascity-provider-configuration-not-ready-markers
   (default 'unset))
  (process-names           gascity-provider-configuration-process-names
                           (default 'unset))
  (emits-permission-warning
   gascity-provider-configuration-emits-permission-warning
   (default 'unset))
  (accept-startup-dialogs?
   gascity-provider-configuration-accept-startup-dialogs?
   (default 'unset))
  (env                     gascity-provider-configuration-env
                           (default 'unset))
  (path-check              gascity-provider-configuration-path-check
                           (default 'unset))
  (supports-acp?           gascity-provider-configuration-supports-acp?
                           (default 'unset))
  (supports-hooks?         gascity-provider-configuration-supports-hooks?
                           (default 'unset))
  (instructions-file       gascity-provider-configuration-instructions-file
                           (default 'unset))
  (resume-flag             gascity-provider-configuration-resume-flag
                           (default 'unset))
  (resume-style            gascity-provider-configuration-resume-style
                           (default 'unset))
  (resume-command          gascity-provider-configuration-resume-command
                           (default 'unset))
  (session-id-flag         gascity-provider-configuration-session-id-flag
                           (default 'unset))
  (fork-flag               gascity-provider-configuration-fork-flag
                           (default 'unset))
  ;; Alist of permission mode name to CLI flags, a lookup table for external
  ;; clients; unset declares none.
  (permission-modes
   gascity-provider-configuration-permission-modes
   (default 'unset))
  (option-defaults         gascity-provider-configuration-option-defaults
                           (default 'unset))
  ;; List of <gascity-provider-option-configuration>: the options this provider
  ;; supports; unset declares none (or inherits those of `base').
  (options-schema
   gascity-provider-configuration-options-schema
   (default 'unset))
  ;; A <gascity-upstream-env-binding-configuration>: the environment variable
  ;; names this harness reads for its upstream; unset inherits those of `base'.
  (upstream-env
   gascity-provider-configuration-upstream-env
   (default 'unset))
  ;; A <gascity-program-status-binding-configuration>: how the harness reports
  ;; its state over OSC 7501; unset inherits the declaration of `base'.
  (program-status
   gascity-provider-configuration-program-status
   (default 'unset))
  (print-args              gascity-provider-configuration-print-args
                           (default 'unset))
  (title-model             gascity-provider-configuration-title-model
                           (default 'unset))
  (acp-command             gascity-provider-configuration-acp-command
                           (default 'unset))
  (acp-args                gascity-provider-configuration-acp-args
                           (default 'unset)))

(define (gascity-provider-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-provider-configuration>."
  (define record "gascity-provider-configuration")
  (match-record config <gascity-provider-configuration>
    (base display-name command args args-append options-schema-merge prompt-mode
          prompt-flag ready-delay-ms ready-prompt-prefix not-ready-markers
          process-names
          emits-permission-warning accept-startup-dialogs? env path-check
          supports-acp? supports-hooks? instructions-file resume-flag
          resume-style resume-command session-id-flag fork-flag
          permission-modes option-defaults options-schema upstream-env
          program-status print-args title-model acp-command acp-args)
    (append
     (gascity-serialize-maybe-string "base" base)
     (gascity-serialize-maybe-string "display_name" display-name)
     (gascity-serialize-string-or-gexp "command" command)
     (gascity-serialize-list-of-strings "args" args)
     (gascity-serialize-list-of-strings "args_append" args-append)
     (gascity-serialize-enum record "options_schema_merge" options-schema-merge
                             '("replace" "by_key"))
     (gascity-serialize-enum record "prompt_mode" prompt-mode
                             '("arg" "flag" "none"))
     (gascity-serialize-maybe-string "prompt_flag" prompt-flag)
     (gascity-serialize-bounded-integer
      record "ready_delay_ms" ready-delay-ms 0 #f)
     (gascity-serialize-maybe-string "ready_prompt_prefix" ready-prompt-prefix)
     (gascity-serialize-list-of-strings "not_ready_markers" not-ready-markers)
     (gascity-serialize-list-of-strings "process_names" process-names)
     (gascity-serialize-tri-state "emits_permission_warning"
                                  emits-permission-warning)
     (gascity-serialize-maybe-boolean "accept_startup_dialogs"
                                      accept-startup-dialogs?)
     (gascity-serialize-string-map "env" env)
     (gascity-serialize-string-or-gexp "path_check" path-check)
     (gascity-serialize-maybe-boolean "supports_acp" supports-acp?)
     (gascity-serialize-maybe-boolean "supports_hooks" supports-hooks?)
     (gascity-serialize-maybe-string "instructions_file" instructions-file)
     (gascity-serialize-maybe-string "resume_flag" resume-flag)
     (gascity-serialize-maybe-string "resume_style" resume-style)
     (gascity-serialize-string-or-gexp "resume_command" resume-command)
     (gascity-serialize-maybe-string "session_id_flag" session-id-flag)
     (gascity-serialize-maybe-string "fork_flag" fork-flag)
     (gascity-serialize-string-map "permission_modes" permission-modes)
     (gascity-serialize-string-map "option_defaults" option-defaults)
     (gascity-serialize-subtables "options_schema" options-schema
                                  gascity-provider-option-configuration->toml)
     (gascity-serialize-subtable
      "upstream_env" upstream-env
      gascity-upstream-env-binding-configuration->toml)
     (gascity-serialize-subtable
      "program_status" program-status
      gascity-program-status-binding-configuration->toml)
     (gascity-serialize-list-of-strings "print_args" print-args)
     (gascity-serialize-maybe-string "title_model" title-model)
     (gascity-serialize-string-or-gexp "acp_command" acp-command)
     (gascity-serialize-list-of-strings "acp_args" acp-args))))

(define-record-type* <gascity-provider-patch-configuration>
  gascity-provider-patch-configuration
  make-gascity-provider-patch-configuration
  gascity-provider-patch-configuration?
  (name                    gascity-provider-patch-configuration-name) ;string
  (base                    gascity-provider-patch-configuration-base
                           (default 'unset))
  (command                 gascity-provider-patch-configuration-command
                           (default 'unset))
  (acp-command             gascity-provider-patch-configuration-acp-command
                           (default 'unset))
  (args                    gascity-provider-patch-configuration-args
                           (default 'unset))
  (acp-args                gascity-provider-patch-configuration-acp-args
                           (default 'unset))
  (args-append             gascity-provider-patch-configuration-args-append
                           (default 'unset))
  (options-schema-merge
   gascity-provider-patch-configuration-options-schema-merge
   (default 'unset))
  (prompt-mode             gascity-provider-patch-configuration-prompt-mode
                           (default 'unset))
  (prompt-flag             gascity-provider-patch-configuration-prompt-flag
                           (default 'unset))
  (ready-delay-ms          gascity-provider-patch-configuration-ready-delay-ms
                           (default 'unset))
  (accept-startup-dialogs?
   gascity-provider-patch-configuration-accept-startup-dialogs?
   (default 'unset))
  (env                     gascity-provider-patch-configuration-env
                           (default 'unset))
  (env-remove              gascity-provider-patch-configuration-env-remove
                           (default 'unset))
  (replace?                gascity-provider-patch-configuration-replace?
                           (default 'unset)))

(define (gascity-provider-patch-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-provider-patch-configuration>."
  (define record "gascity-provider-patch-configuration")
  (match-record config <gascity-provider-patch-configuration>
    (name base command acp-command args acp-args args-append
          options-schema-merge prompt-mode prompt-flag ready-delay-ms
          accept-startup-dialogs? env env-remove replace?)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-maybe-string "base" base)
     (gascity-serialize-string-or-gexp "command" command)
     (gascity-serialize-string-or-gexp "acp_command" acp-command)
     (gascity-serialize-list-of-strings "args" args)
     (gascity-serialize-list-of-strings "acp_args" acp-args)
     (gascity-serialize-list-of-strings "args_append" args-append)
     (gascity-serialize-enum record "options_schema_merge"
                             options-schema-merge '("replace" "by_key"))
     (gascity-serialize-enum record "prompt_mode" prompt-mode
                             '("arg" "flag" "none"))
     (gascity-serialize-maybe-string "prompt_flag" prompt-flag)
     (gascity-serialize-bounded-integer
      record "ready_delay_ms" ready-delay-ms 0 #f)
     (gascity-serialize-maybe-boolean "accept_startup_dialogs"
                                      accept-startup-dialogs?)
     (gascity-serialize-string-map "env" env)
     (gascity-serialize-list-of-strings "env_remove" env-remove)
     (gascity-serialize-maybe-boolean "_replace" replace?))))


;;;
;;; Import record.
;;;

(define-record-type* <gascity-import-configuration>
  gascity-import-configuration
  make-gascity-import-configuration
  gascity-import-configuration?
  (source  gascity-import-configuration-source)          ;string
  (version gascity-import-configuration-version
           (default 'unset))
  ;; List of strings: agent templates, by their local name, to leave out of
  ;; this import; unset imports every agent.
  (agents-exclude
   gascity-import-configuration-agents-exclude
   (default 'unset)))

(define (gascity-import-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-import-configuration>."
  (match-record config <gascity-import-configuration>
    (source version agents-exclude)
    (append
     (gascity-serialize-required-string "source" source)
     (gascity-serialize-maybe-string "version" version)
     (gascity-serialize-list-of-strings "agents_exclude" agents-exclude))))


;;;
;;; Agent records.
;;;

(define-record-type* <gascity-agent-configuration>
  gascity-agent-configuration
  make-gascity-agent-configuration
  gascity-agent-configuration?
  (name                  gascity-agent-configuration-name)  ;string
  (description           gascity-agent-configuration-description
                         (default 'unset))
  (dir                   gascity-agent-configuration-dir
                         (default 'unset))
  (work-dir              gascity-agent-configuration-work-dir
                         (default 'unset))
  (tmux-alias            gascity-agent-configuration-tmux-alias
                         (default 'unset))
  (scope                 gascity-agent-configuration-scope
                         (default 'unset))
  (suspended?            gascity-agent-configuration-suspended?
                         (default 'unset))
  (pre-start             gascity-agent-configuration-pre-start
                         (default 'unset))
  (prompt-template       gascity-agent-configuration-prompt-template
                         (default 'unset))
  (nudge                 gascity-agent-configuration-nudge
                         (default 'unset))
  (session               gascity-agent-configuration-session
                         (default 'unset))
  (provider              gascity-agent-configuration-provider
                         (default 'unset))
  ;; A <gascity-context-advisory-configuration>: context-pressure guidance
  ;; for this agent; unset inherits `[agent_defaults]'.
  (context-advisory
   gascity-agent-configuration-context-advisory
   (default 'unset))
  (upstream              gascity-agent-configuration-upstream
                         (default 'unset))
  (start-command         gascity-agent-configuration-start-command
                         (default 'unset))
  (lifecycle             gascity-agent-configuration-lifecycle
                         (default 'unset))
  (args                  gascity-agent-configuration-args
                         (default 'unset))
  (prompt-mode           gascity-agent-configuration-prompt-mode
                         (default 'unset))
  (prompt-flag           gascity-agent-configuration-prompt-flag
                         (default 'unset))
  (ready-delay-ms        gascity-agent-configuration-ready-delay-ms
                         (default 'unset))
  (ready-prompt-prefix   gascity-agent-configuration-ready-prompt-prefix
                         (default 'unset))
  (process-names         gascity-agent-configuration-process-names
                         (default 'unset))
  (emits-permission-warning gascity-agent-configuration-emits-permission-warning
                            (default 'unset))
  (env                   gascity-agent-configuration-env
                         (default 'unset))
  (option-defaults       gascity-agent-configuration-option-defaults
                         (default 'unset))
  (max-active-sessions   gascity-agent-configuration-max-active-sessions
                         (default 'unset))
  (min-active-sessions   gascity-agent-configuration-min-active-sessions
                         (default 'unset))
  (scale-check           gascity-agent-configuration-scale-check
                         (default 'unset))
  ;; Boolean: #t makes `scale-check' the last word on new demand, its zeros
  ;; included, instead of merging it with gc's own count of routed work; unset
  ;; means #f.
  (scale-check-authoritative?
   gascity-agent-configuration-scale-check-authoritative?
   (default 'unset))
  (drain-timeout         gascity-agent-configuration-drain-timeout
                         (default 'unset))
  (on-boot               gascity-agent-configuration-on-boot
                         (default 'unset))
  (on-death              gascity-agent-configuration-on-death
                         (default 'unset))
  (namepool              gascity-agent-configuration-namepool
                         (default 'unset))
  (work-query            gascity-agent-configuration-work-query
                         (default 'unset))
  (sling-query           gascity-agent-configuration-sling-query
                         (default 'unset))
  (idle-timeout          gascity-agent-configuration-idle-timeout
                         (default 'unset))
  (max-session-age       gascity-agent-configuration-max-session-age
                         (default 'unset))
  (max-session-age-jitter gascity-agent-configuration-max-session-age-jitter
                          (default 'unset))
  (assigned-work-defer-limit
   gascity-agent-configuration-assigned-work-defer-limit
   (default 'unset))
  (sleep-after-idle      gascity-agent-configuration-sleep-after-idle
                         (default 'unset))
  (auto-reclaim-stale-claims?
   gascity-agent-configuration-auto-reclaim-stale-claims?
   (default 'unset))
  (install-agent-hooks   gascity-agent-configuration-install-agent-hooks
                         (default 'unset))
  (skills                gascity-agent-configuration-skills
                         (default 'unset))
  (mcp                   gascity-agent-configuration-mcp
                         (default 'unset))
  (hooks-installed?      gascity-agent-configuration-hooks-installed?
                         (default 'unset))
  (session-setup         gascity-agent-configuration-session-setup
                         (default 'unset))
  (session-setup-script  gascity-agent-configuration-session-setup-script
                         (default 'unset))
  (session-live          gascity-agent-configuration-session-live
                         (default 'unset))
  (overlay-dir           gascity-agent-configuration-overlay-dir
                         (default 'unset))
  (default-sling-formula gascity-agent-configuration-default-sling-formula
                         (default 'unset))
  (inject-fragments      gascity-agent-configuration-inject-fragments
                         (default 'unset))
  (append-fragments      gascity-agent-configuration-append-fragments
                         (default 'unset))
  (inject-assigned-skills gascity-agent-configuration-inject-assigned-skills
                          (default 'unset))
  (attach?               gascity-agent-configuration-attach?
                         (default 'unset))
  (depends-on            gascity-agent-configuration-depends-on
                         (default 'unset))
  (resume-command        gascity-agent-configuration-resume-command
                         (default 'unset))
  (wake-mode             gascity-agent-configuration-wake-mode
                         (default 'unset))
  (mouse-mode            gascity-agent-configuration-mouse-mode
                         (default 'unset)))

(define (gascity-agent-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-agent-configuration>."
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
    ;; gc: "prompt_flag is required when prompt_mode = \"flag\"".
    (when (and (equal? prompt-mode "flag")
               (gascity-blank? prompt-flag))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'prompt_flag' is required when field \
'prompt_mode' is \"flag\"")
              record)))
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-maybe-string "description" description)
     (gascity-serialize-maybe-string "dir" dir)
     (gascity-serialize-maybe-string "work_dir" work-dir)
     (gascity-serialize-maybe-string "tmux_alias" tmux-alias)
     (gascity-serialize-enum record "scope" scope
                             '("city" "rig"))
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-list-of-strings "pre_start" pre-start)
     (gascity-serialize-maybe-string "prompt_template" prompt-template)
     (gascity-serialize-maybe-string "nudge" nudge)
     (gascity-serialize-enum record "session" session
                             '("acp" "tmux"))
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-subtable "context_advisory" context-advisory
                                 gascity-context-advisory-configuration->toml)
     (gascity-serialize-maybe-string "upstream" upstream)
     (gascity-serialize-string-or-gexp "start_command" start-command)
     (gascity-serialize-enum record "lifecycle" lifecycle
                             '("one_shot"))
     (gascity-serialize-list-of-strings "args" args)
     (gascity-serialize-enum record "prompt_mode" prompt-mode
                             '("arg" "flag" "none"))
     (gascity-serialize-maybe-string "prompt_flag" prompt-flag)
     (gascity-serialize-bounded-integer
      record "ready_delay_ms" ready-delay-ms 0 #f)
     (gascity-serialize-maybe-string "ready_prompt_prefix" ready-prompt-prefix)
     (gascity-serialize-list-of-strings "process_names" process-names)
     (gascity-serialize-tri-state "emits_permission_warning"
                                  emits-permission-warning)
     (gascity-serialize-string-map "env" env)
     (gascity-serialize-string-map "option_defaults" option-defaults)
     (gascity-serialize-bounded-integer
      record "max_active_sessions" max-active-sessions -1 #f)
     (gascity-serialize-bounded-integer
      record "min_active_sessions" min-active-sessions 0 #f)
     (gascity-serialize-string-or-gexp "scale_check" scale-check)
     (gascity-serialize-tri-state "scale_check_authoritative"
                                  scale-check-authoritative?)
     (gascity-serialize-duration record "drain_timeout"
      drain-timeout)
     (gascity-serialize-string-or-gexp "on_boot" on-boot)
     (gascity-serialize-string-or-gexp "on_death" on-death)
     (gascity-serialize-maybe-string "namepool" namepool)
     (gascity-serialize-string-or-gexp "work_query" work-query)
     (gascity-serialize-string-or-gexp "sling_query" sling-query)
     (gascity-serialize-duration record "idle_timeout"
      idle-timeout)
     (gascity-serialize-duration record "max_session_age"
      max-session-age)
     (gascity-serialize-duration record "max_session_age_jitter"
      max-session-age-jitter)
     (gascity-serialize-maybe-integer "assigned_work_defer_limit"
                                      assigned-work-defer-limit)
     (gascity-serialize-duration record "sleep_after_idle"
      sleep-after-idle #:off? #t)
     (gascity-serialize-maybe-boolean "auto_reclaim_stale_claims"
                                      auto-reclaim-stale-claims?)
     (gascity-serialize-list-of-strings "install_agent_hooks"
                                        install-agent-hooks)
     (gascity-serialize-list-of-strings "skills" skills)
     (gascity-serialize-list-of-strings "mcp" mcp)
     (gascity-serialize-maybe-boolean "hooks_installed" hooks-installed?)
     (gascity-serialize-list-of-strings "session_setup" session-setup)
     (gascity-serialize-string-or-gexp "session_setup_script"
                                       session-setup-script)
     (gascity-serialize-list-of-strings "session_live" session-live)
     (gascity-serialize-maybe-string "overlay_dir" overlay-dir)
     (gascity-serialize-maybe-string "default_sling_formula"
                                     default-sling-formula)
     (gascity-serialize-list-of-strings "inject_fragments" inject-fragments)
     (gascity-serialize-list-of-strings "append_fragments" append-fragments)
     (gascity-serialize-tri-state "inject_assigned_skills"
                                  inject-assigned-skills)
     (gascity-serialize-maybe-boolean "attach" attach?)
     (gascity-serialize-list-of-strings "depends_on" depends-on)
     (gascity-serialize-string-or-gexp "resume_command" resume-command)
     (gascity-serialize-enum record "wake_mode" wake-mode
                             '("resume" "fresh"))
     (gascity-serialize-enum record "mouse_mode" mouse-mode
                             '("on" "off")))))

(define-record-type* <gascity-agent-defaults-configuration>
  gascity-agent-defaults-configuration
  make-gascity-agent-defaults-configuration
  gascity-agent-defaults-configuration?
  ;; A <gascity-context-advisory-configuration>: the city-wide default
  ;; context-pressure guidance; unset uses gc's built-in advisory.
  (context-advisory
   gascity-agent-defaults-configuration-context-advisory
   (default 'unset))
  (provider             gascity-agent-defaults-configuration-provider
                        (default 'unset))
  (model                gascity-agent-defaults-configuration-model
                        (default 'unset))
  (upstream             gascity-agent-defaults-configuration-upstream
                        (default 'unset))
  (wake-mode            gascity-agent-defaults-configuration-wake-mode
                        (default 'unset))
  (default-sling-formula
   gascity-agent-defaults-configuration-default-sling-formula
   (default 'unset))
  (allow-overlay        gascity-agent-defaults-configuration-allow-overlay
                        (default 'unset))
  (allow-env-override   gascity-agent-defaults-configuration-allow-env-override
                        (default 'unset))
  (append-fragments     gascity-agent-defaults-configuration-append-fragments
                        (default 'unset))
  (skills               gascity-agent-defaults-configuration-skills
                        (default 'unset))
  (mcp                  gascity-agent-defaults-configuration-mcp
                        (default 'unset)))

(define (gascity-agent-defaults-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-agent-defaults-configuration>."
  (define record "gascity-agent-defaults-configuration")
  (match-record config <gascity-agent-defaults-configuration>
    (context-advisory provider model upstream wake-mode default-sling-formula
                      allow-overlay allow-env-override append-fragments skills
                      mcp)
    (append
     (gascity-serialize-subtable "context_advisory" context-advisory
                                 gascity-context-advisory-configuration->toml)
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-maybe-string "model" model)
     (gascity-serialize-maybe-string "upstream" upstream)
     (gascity-serialize-enum record "wake_mode" wake-mode
                             '("resume" "fresh"))
     (gascity-serialize-maybe-string "default_sling_formula"
                                     default-sling-formula)
     (gascity-serialize-list-of-strings "allow_overlay" allow-overlay)
     (gascity-serialize-list-of-strings "allow_env_override"
                                        allow-env-override)
     (gascity-serialize-list-of-strings "append_fragments" append-fragments)
     (gascity-serialize-list-of-strings "skills" skills)
     (gascity-serialize-list-of-strings "mcp" mcp))))

(define-record-type* <gascity-agent-override-configuration>
  gascity-agent-override-configuration
  make-gascity-agent-override-configuration
  gascity-agent-override-configuration?
  (agent                 gascity-agent-override-configuration-agent) ;string
  (dir                   gascity-agent-override-configuration-dir
                         (default 'unset))
  (work-dir              gascity-agent-override-configuration-work-dir
                         (default 'unset))
  (tmux-alias            gascity-agent-override-configuration-tmux-alias
                         (default 'unset))
  (scope                 gascity-agent-override-configuration-scope
                         (default 'unset))
  (suspended?            gascity-agent-override-configuration-suspended?
                         (default 'unset))
  ;; A <gascity-pool-override-configuration>: the legacy `[pool]' overrides,
  ;; which map to session scaling; unset overrides nothing.
  (pool
   gascity-agent-override-configuration-pool
   (default 'unset))
  (env                   gascity-agent-override-configuration-env
                         (default 'unset))
  (env-remove            gascity-agent-override-configuration-env-remove
                         (default 'unset))
  (pre-start             gascity-agent-override-configuration-pre-start
                         (default 'unset))
  (prompt-template       gascity-agent-override-configuration-prompt-template
                         (default 'unset))
  (session               gascity-agent-override-configuration-session
                         (default 'unset))
  (provider              gascity-agent-override-configuration-provider
                         (default 'unset))
  ;; A <gascity-context-advisory-configuration>: context-pressure guidance
  ;; for this agent; unset inherits `[agent_defaults]'.
  (context-advisory
   gascity-agent-override-configuration-context-advisory
   (default 'unset))
  (upstream              gascity-agent-override-configuration-upstream
                         (default 'unset))
  (args                  gascity-agent-override-configuration-args
                         (default 'unset))
  (start-command         gascity-agent-override-configuration-start-command
                         (default 'unset))
  (lifecycle             gascity-agent-override-configuration-lifecycle
                         (default 'unset))
  (nudge                 gascity-agent-override-configuration-nudge
                         (default 'unset))
  (idle-timeout          gascity-agent-override-configuration-idle-timeout
                         (default 'unset))
  (max-session-age       gascity-agent-override-configuration-max-session-age
                         (default 'unset))
  (max-session-age-jitter
   gascity-agent-override-configuration-max-session-age-jitter
   (default 'unset))
  (assigned-work-defer-limit
   gascity-agent-override-configuration-assigned-work-defer-limit
   (default 'unset))
  (sleep-after-idle      gascity-agent-override-configuration-sleep-after-idle
                         (default 'unset))
  (auto-reclaim-stale-claims?
   gascity-agent-override-configuration-auto-reclaim-stale-claims?
   (default 'unset))
  (install-agent-hooks
   gascity-agent-override-configuration-install-agent-hooks
   (default 'unset))
  (skills                gascity-agent-override-configuration-skills
                         (default 'unset))
  (mcp                   gascity-agent-override-configuration-mcp
                         (default 'unset))
  (hooks-installed?      gascity-agent-override-configuration-hooks-installed?
                         (default 'unset))
  (inject-assigned-skills
   gascity-agent-override-configuration-inject-assigned-skills
   (default 'unset))
  (session-setup         gascity-agent-override-configuration-session-setup
                         (default 'unset))
  (session-setup-script
   gascity-agent-override-configuration-session-setup-script
   (default 'unset))
  (session-live          gascity-agent-override-configuration-session-live
                         (default 'unset))
  (overlay-dir           gascity-agent-override-configuration-overlay-dir
                         (default 'unset))
  (default-sling-formula
   gascity-agent-override-configuration-default-sling-formula
   (default 'unset))
  (inject-fragments      gascity-agent-override-configuration-inject-fragments
                         (default 'unset))
  (append-fragments      gascity-agent-override-configuration-append-fragments
                         (default 'unset))
  (pre-start-append      gascity-agent-override-configuration-pre-start-append
                         (default 'unset))
  (session-setup-append
   gascity-agent-override-configuration-session-setup-append
   (default 'unset))
  (session-live-append
   gascity-agent-override-configuration-session-live-append
   (default 'unset))
  (install-agent-hooks-append
   gascity-agent-override-configuration-install-agent-hooks-append
   (default 'unset))
  (skills-append         gascity-agent-override-configuration-skills-append
                         (default 'unset))
  (mcp-append            gascity-agent-override-configuration-mcp-append
                         (default 'unset))
  (inject-fragments-append
   gascity-agent-override-configuration-inject-fragments-append
   (default 'unset))
  (attach?               gascity-agent-override-configuration-attach?
                         (default 'unset))
  (depends-on            gascity-agent-override-configuration-depends-on
                         (default 'unset))
  (resume-command        gascity-agent-override-configuration-resume-command
                         (default 'unset))
  (wake-mode             gascity-agent-override-configuration-wake-mode
                         (default 'unset))
  (mouse-mode            gascity-agent-override-configuration-mouse-mode
                         (default 'unset))
  (max-active-sessions
   gascity-agent-override-configuration-max-active-sessions
   (default 'unset))
  (min-active-sessions
   gascity-agent-override-configuration-min-active-sessions
   (default 'unset))
  (scale-check           gascity-agent-override-configuration-scale-check
                         (default 'unset))
  ;; Boolean: #t makes `scale-check' the last word on new demand, its zeros
  ;; included, instead of merging it with gc's own count of routed work; unset
  ;; leaves the agent's setting alone.
  (scale-check-authoritative?
   gascity-agent-override-configuration-scale-check-authoritative?
   (default 'unset))
  (option-defaults       gascity-agent-override-configuration-option-defaults
                         (default 'unset)))

(define (gascity-agent-override-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-agent-override-configuration>."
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
                                     max-active-sessions)
    (append
     (gascity-serialize-required-string "agent" agent)
     (gascity-serialize-maybe-string "dir" dir)
     (gascity-serialize-maybe-string "work_dir" work-dir)
     (gascity-serialize-maybe-string "tmux_alias" tmux-alias)
     (gascity-serialize-maybe-string "scope" scope)
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-subtable "pool" pool
                                 gascity-pool-override-configuration->toml)
     (gascity-serialize-string-map "env" env)
     (gascity-serialize-list-of-strings "env_remove" env-remove)
     (gascity-serialize-list-of-strings "pre_start" pre-start)
     (gascity-serialize-maybe-string "prompt_template" prompt-template)
     (gascity-serialize-enum record "session" session '("acp" "tmux"))
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-subtable "context_advisory" context-advisory
                                 gascity-context-advisory-configuration->toml)
     (gascity-serialize-maybe-string "upstream" upstream)
     (gascity-serialize-list-of-strings "args" args)
     (gascity-serialize-string-or-gexp "start_command" start-command)
     (gascity-serialize-enum record "lifecycle" lifecycle
                             '("one_shot"))
     (gascity-serialize-maybe-string "nudge" nudge)
     (gascity-serialize-duration record "idle_timeout"
      idle-timeout)
     (gascity-serialize-duration record "max_session_age"
      max-session-age)
     (gascity-serialize-duration record "max_session_age_jitter"
      max-session-age-jitter)
     (gascity-serialize-maybe-integer "assigned_work_defer_limit"
                                      assigned-work-defer-limit)
     (gascity-serialize-duration record "sleep_after_idle"
      sleep-after-idle #:off? #t)
     (gascity-serialize-maybe-boolean "auto_reclaim_stale_claims"
                                      auto-reclaim-stale-claims?)
     (gascity-serialize-list-of-strings "install_agent_hooks"
                                        install-agent-hooks)
     (gascity-serialize-list-of-strings "skills" skills)
     (gascity-serialize-list-of-strings "mcp" mcp)
     (gascity-serialize-maybe-boolean "hooks_installed" hooks-installed?)
     (gascity-serialize-tri-state "inject_assigned_skills"
                                  inject-assigned-skills)
     (gascity-serialize-list-of-strings "session_setup" session-setup)
     (gascity-serialize-string-or-gexp "session_setup_script"
                                       session-setup-script)
     (gascity-serialize-list-of-strings "session_live" session-live)
     (gascity-serialize-maybe-string "overlay_dir" overlay-dir)
     (gascity-serialize-maybe-string "default_sling_formula"
                                     default-sling-formula)
     (gascity-serialize-list-of-strings "inject_fragments" inject-fragments)
     (gascity-serialize-list-of-strings "append_fragments" append-fragments)
     (gascity-serialize-list-of-strings "pre_start_append" pre-start-append)
     (gascity-serialize-list-of-strings "session_setup_append"
                                        session-setup-append)
     (gascity-serialize-list-of-strings "session_live_append"
                                        session-live-append)
     (gascity-serialize-list-of-strings "install_agent_hooks_append"
                                        install-agent-hooks-append)
     (gascity-serialize-list-of-strings "skills_append" skills-append)
     (gascity-serialize-list-of-strings "mcp_append" mcp-append)
     (gascity-serialize-list-of-strings "inject_fragments_append"
                                        inject-fragments-append)
     (gascity-serialize-maybe-boolean "attach" attach?)
     (gascity-serialize-list-of-strings "depends_on" depends-on)
     (gascity-serialize-string-or-gexp "resume_command" resume-command)
     (gascity-serialize-enum record "wake_mode" wake-mode
                             '("resume" "fresh"))
     (gascity-serialize-enum record "mouse_mode" mouse-mode
                             '("on" "off"))
     (gascity-serialize-bounded-integer
      record "max_active_sessions" max-active-sessions -1 #f)
     (gascity-serialize-bounded-integer
      record "min_active_sessions" min-active-sessions 0 #f)
     (gascity-serialize-string-or-gexp "scale_check" scale-check)
     (gascity-serialize-tri-state "scale_check_authoritative"
                                  scale-check-authoritative?)
     (gascity-serialize-string-map "option_defaults" option-defaults))))

(define-record-type* <gascity-agent-patch-configuration>
  gascity-agent-patch-configuration
  make-gascity-agent-patch-configuration
  gascity-agent-patch-configuration?
  (name                  gascity-agent-patch-configuration-name)  ;string
  (dir                   gascity-agent-patch-configuration-dir
                         (default 'unset))
  (rig                   gascity-agent-patch-configuration-rig
                         (default 'unset))
  (work-dir              gascity-agent-patch-configuration-work-dir
                         (default 'unset))
  (tmux-alias            gascity-agent-patch-configuration-tmux-alias
                         (default 'unset))
  (scope                 gascity-agent-patch-configuration-scope
                         (default 'unset))
  (suspended?            gascity-agent-patch-configuration-suspended?
                         (default 'unset))
  ;; A <gascity-pool-override-configuration>: the legacy `[pool]' overrides,
  ;; which map to session scaling; unset overrides nothing.
  (pool
   gascity-agent-patch-configuration-pool
   (default 'unset))
  (env                   gascity-agent-patch-configuration-env
                         (default 'unset))
  (env-remove            gascity-agent-patch-configuration-env-remove
                         (default 'unset))
  (pre-start             gascity-agent-patch-configuration-pre-start
                         (default 'unset))
  (prompt-template       gascity-agent-patch-configuration-prompt-template
                         (default 'unset))
  (session               gascity-agent-patch-configuration-session
                         (default 'unset))
  (provider              gascity-agent-patch-configuration-provider
                         (default 'unset))
  ;; A <gascity-context-advisory-configuration>: context-pressure guidance
  ;; for this agent; unset inherits `[agent_defaults]'.
  (context-advisory
   gascity-agent-patch-configuration-context-advisory
   (default 'unset))
  (upstream              gascity-agent-patch-configuration-upstream
                         (default 'unset))
  (args                  gascity-agent-patch-configuration-args
                         (default 'unset))
  (start-command         gascity-agent-patch-configuration-start-command
                         (default 'unset))
  (lifecycle             gascity-agent-patch-configuration-lifecycle
                         (default 'unset))
  (nudge                 gascity-agent-patch-configuration-nudge
                         (default 'unset))
  (idle-timeout          gascity-agent-patch-configuration-idle-timeout
                         (default 'unset))
  (max-session-age       gascity-agent-patch-configuration-max-session-age
                         (default 'unset))
  (max-session-age-jitter
   gascity-agent-patch-configuration-max-session-age-jitter
   (default 'unset))
  (assigned-work-defer-limit
   gascity-agent-patch-configuration-assigned-work-defer-limit
   (default 'unset))
  (sleep-after-idle      gascity-agent-patch-configuration-sleep-after-idle
                         (default 'unset))
  (auto-reclaim-stale-claims?
   gascity-agent-patch-configuration-auto-reclaim-stale-claims?
   (default 'unset))
  (install-agent-hooks   gascity-agent-patch-configuration-install-agent-hooks
                         (default 'unset))
  (skills                gascity-agent-patch-configuration-skills
                         (default 'unset))
  (mcp                   gascity-agent-patch-configuration-mcp
                         (default 'unset))
  (skills-append         gascity-agent-patch-configuration-skills-append
                         (default 'unset))
  (mcp-append            gascity-agent-patch-configuration-mcp-append
                         (default 'unset))
  (hooks-installed?      gascity-agent-patch-configuration-hooks-installed?
                         (default 'unset))
  (inject-assigned-skills
   gascity-agent-patch-configuration-inject-assigned-skills
   (default 'unset))
  (session-setup         gascity-agent-patch-configuration-session-setup
                         (default 'unset))
  (session-setup-script  gascity-agent-patch-configuration-session-setup-script
                         (default 'unset))
  (session-live          gascity-agent-patch-configuration-session-live
                         (default 'unset))
  (overlay-dir           gascity-agent-patch-configuration-overlay-dir
                         (default 'unset))
  (default-sling-formula gascity-agent-patch-configuration-default-sling-formula
                         (default 'unset))
  (inject-fragments      gascity-agent-patch-configuration-inject-fragments
                         (default 'unset))
  (append-fragments      gascity-agent-patch-configuration-append-fragments
                         (default 'unset))
  (attach?               gascity-agent-patch-configuration-attach?
                         (default 'unset))
  (depends-on            gascity-agent-patch-configuration-depends-on
                         (default 'unset))
  (resume-command        gascity-agent-patch-configuration-resume-command
                         (default 'unset))
  (wake-mode             gascity-agent-patch-configuration-wake-mode
                         (default 'unset))
  (mouse-mode            gascity-agent-patch-configuration-mouse-mode
                         (default 'unset))
  (pre-start-append      gascity-agent-patch-configuration-pre-start-append
                         (default 'unset))
  (session-setup-append  gascity-agent-patch-configuration-session-setup-append
                         (default 'unset))
  (session-live-append   gascity-agent-patch-configuration-session-live-append
                         (default 'unset))
  (install-agent-hooks-append
   gascity-agent-patch-configuration-install-agent-hooks-append
   (default 'unset))
  (inject-fragments-append
   gascity-agent-patch-configuration-inject-fragments-append
   (default 'unset))
  (max-active-sessions   gascity-agent-patch-configuration-max-active-sessions
                         (default 'unset))
  (min-active-sessions   gascity-agent-patch-configuration-min-active-sessions
                         (default 'unset))
  (scale-check           gascity-agent-patch-configuration-scale-check
                         (default 'unset))
  ;; Boolean: #t makes `scale-check' the last word on new demand, its zeros
  ;; included, instead of merging it with gc's own count of routed work; unset
  ;; leaves the agent's setting alone.
  (scale-check-authoritative?
   gascity-agent-patch-configuration-scale-check-authoritative?
   (default 'unset))
  (option-defaults       gascity-agent-patch-configuration-option-defaults
                         (default 'unset)))

(define (gascity-agent-patch-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-agent-patch-configuration>."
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
    ;; gc: "agent patch NAME: use only one of dir or rig".
    (unless (or (gascity-blank? dir) (gascity-blank? rig))
      (raise (formatted-message
              (G_ "gascity: ~a: the fields 'dir' and 'rig' exclude each \
other, got ~s and ~s")
              record dir rig)))
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-maybe-string "dir" dir)
     (gascity-serialize-maybe-string "rig" rig)
     (gascity-serialize-maybe-string "work_dir" work-dir)
     (gascity-serialize-maybe-string "tmux_alias" tmux-alias)
     (gascity-serialize-maybe-string "scope" scope)
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-subtable "pool" pool
                                 gascity-pool-override-configuration->toml)
     (gascity-serialize-string-map "env" env)
     (gascity-serialize-list-of-strings "env_remove" env-remove)
     (gascity-serialize-list-of-strings "pre_start" pre-start)
     (gascity-serialize-maybe-string "prompt_template" prompt-template)
     (gascity-serialize-enum record "session" session '("acp" "tmux"))
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-subtable "context_advisory" context-advisory
                                 gascity-context-advisory-configuration->toml)
     (gascity-serialize-maybe-string "upstream" upstream)
     (gascity-serialize-list-of-strings "args" args)
     (gascity-serialize-string-or-gexp "start_command" start-command)
     (gascity-serialize-enum record "lifecycle" lifecycle
                             '("one_shot"))
     (gascity-serialize-maybe-string "nudge" nudge)
     (gascity-serialize-duration record "idle_timeout"
      idle-timeout)
     (gascity-serialize-duration record "max_session_age"
      max-session-age)
     (gascity-serialize-duration record "max_session_age_jitter"
      max-session-age-jitter)
     (gascity-serialize-maybe-integer "assigned_work_defer_limit"
                                      assigned-work-defer-limit)
     (gascity-serialize-duration record "sleep_after_idle"
      sleep-after-idle #:off? #t)
     (gascity-serialize-maybe-boolean "auto_reclaim_stale_claims"
                                      auto-reclaim-stale-claims?)
     (gascity-serialize-list-of-strings "install_agent_hooks"
                                        install-agent-hooks)
     (gascity-serialize-list-of-strings "skills" skills)
     (gascity-serialize-list-of-strings "mcp" mcp)
     (gascity-serialize-list-of-strings "skills_append" skills-append)
     (gascity-serialize-list-of-strings "mcp_append" mcp-append)
     (gascity-serialize-maybe-boolean "hooks_installed" hooks-installed?)
     (gascity-serialize-tri-state "inject_assigned_skills"
                                  inject-assigned-skills)
     (gascity-serialize-list-of-strings "session_setup" session-setup)
     (gascity-serialize-string-or-gexp "session_setup_script"
                                       session-setup-script)
     (gascity-serialize-list-of-strings "session_live" session-live)
     (gascity-serialize-maybe-string "overlay_dir" overlay-dir)
     (gascity-serialize-maybe-string "default_sling_formula"
                                     default-sling-formula)
     (gascity-serialize-list-of-strings "inject_fragments" inject-fragments)
     (gascity-serialize-list-of-strings "append_fragments" append-fragments)
     (gascity-serialize-maybe-boolean "attach" attach?)
     (gascity-serialize-list-of-strings "depends_on" depends-on)
     (gascity-serialize-string-or-gexp "resume_command" resume-command)
     (gascity-serialize-enum record "wake_mode" wake-mode
                             '("resume" "fresh"))
     (gascity-serialize-enum record "mouse_mode" mouse-mode
                             '("on" "off"))
     (gascity-serialize-list-of-strings "pre_start_append" pre-start-append)
     (gascity-serialize-list-of-strings "session_setup_append"
                                        session-setup-append)
     (gascity-serialize-list-of-strings "session_live_append"
                                        session-live-append)
     (gascity-serialize-list-of-strings "install_agent_hooks_append"
                                        install-agent-hooks-append)
     (gascity-serialize-list-of-strings "inject_fragments_append"
                                        inject-fragments-append)
     (gascity-serialize-bounded-integer
      record "max_active_sessions" max-active-sessions -1 #f)
     (gascity-serialize-bounded-integer
      record "min_active_sessions" min-active-sessions 0 #f)
     (gascity-serialize-string-or-gexp "scale_check" scale-check)
     (gascity-serialize-tri-state "scale_check_authoritative"
                                  scale-check-authoritative?)
     (gascity-serialize-string-map "option_defaults" option-defaults))))


;;;
;;; Named-session, rig, patches and defaults records.
;;;

(define-record-type* <gascity-named-session-configuration>
  gascity-named-session-configuration
  make-gascity-named-session-configuration
  gascity-named-session-configuration?
  (name     gascity-named-session-configuration-name
            (default 'unset))
  (template gascity-named-session-configuration-template)      ;string
  (scope    gascity-named-session-configuration-scope
            (default 'unset))
  (dir      gascity-named-session-configuration-dir
            (default 'unset))
  (mode     gascity-named-session-configuration-mode
            (default 'unset)))

(define (gascity-named-session-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-named-session-configuration>."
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
              record template)))
    (append
     (gascity-serialize-maybe-string "name" name)
     (gascity-serialize-required-string "template" template)
     (gascity-serialize-enum record "scope" scope
                             '("city" "rig"))
     (gascity-serialize-maybe-string "dir" dir)
     (gascity-serialize-enum record "mode" mode
                             '("on_demand" "always")))))

(define-record-type* <gascity-rig-configuration>
  gascity-rig-configuration
  make-gascity-rig-configuration
  gascity-rig-configuration?
  (name                  gascity-rig-configuration-name)    ;string
  (path                  gascity-rig-configuration-path
                         (default 'unset))
  (prefix                gascity-rig-configuration-prefix
                         (default 'unset))
  (default-branch        gascity-rig-configuration-default-branch
                         (default 'unset))
  ;; String: the merge strategy `gc sling' stamps on beads routed into the
  ;; rig, "direct", "mr" or "local"; unset leaves beads unstamped.
  (default-merge-strategy
   gascity-rig-configuration-default-merge-strategy
   (default 'unset))
  (suspended?            gascity-rig-configuration-suspended?
                         (default 'unset))
  (suspended-on-start?   gascity-rig-configuration-suspended-on-start?
                         (default 'unset))
  (formulas-dir          gascity-rig-configuration-formulas-dir
                         (default 'unset))
  (includes              gascity-rig-configuration-includes
                         (default 'unset))
  (imports               gascity-rig-configuration-imports
                         (default 'unset))
  (max-active-sessions   gascity-rig-configuration-max-active-sessions
                         (default 'unset))
  (overrides             gascity-rig-configuration-overrides
                         (default 'unset))
  (patches               gascity-rig-configuration-patches
                         (default 'unset))
  (default-sling-target  gascity-rig-configuration-default-sling-target
                         (default 'unset))
  (default-sling-targets gascity-rig-configuration-default-sling-targets
                         (default 'unset))
  ;; String: which of the city's agents may act on the rig's bead store,
  ;; "city" or "rig"; unset means "city".
  (federation
   gascity-rig-configuration-federation
   (default 'unset))
  ;; String: whether another city may serve this rig's namespace, "shared" or
  ;; "exclusive" (which requires federation "rig"); unset means "shared".
  (namespace
   gascity-rig-configuration-namespace
   (default 'unset))
  (session-sleep         gascity-rig-configuration-session-sleep
                         (default 'unset))
  (dolt-host             gascity-rig-configuration-dolt-host
                         (default 'unset))
  (dolt-port             gascity-rig-configuration-dolt-port
                         (default 'unset))
  (formula-vars          gascity-rig-configuration-formula-vars
                         (default 'unset))
  ;; Duration string: overrides `[beads] proxied_idle_timeout' for this rig,
  ;; "0" meaning never; unset inherits the city value.
  (beads-proxied-idle-timeout
   gascity-rig-configuration-beads-proxied-idle-timeout
   (default 'unset)))

(define (gascity-rig-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-rig-configuration>."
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
    ;; gc refuses the rest: the value is interpolated into prompts, formula
    ;; variables and shell commands.
    (unless (or (gascity-blank? default-branch)
                (and (string? default-branch)
                     (string-every %gascity-branch-characters
                                   default-branch)))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'default_branch' may only contain \
[A-Za-z0-9._/@+=-], got ~s")
              record default-branch)))
    (when (and (equal? namespace "exclusive")
               (not (equal? federation "rig")))
      (raise (formatted-message
              (G_ "gascity: gascity-rig-configuration: field 'namespace' set \
to \"exclusive\" requires field 'federation' set to \"rig\", got ~s")
              federation)))
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-string-or-gexp "path" path)
     (gascity-serialize-maybe-string "prefix" prefix)
     (gascity-serialize-maybe-string "default_branch" default-branch)
     (gascity-serialize-enum
      record "default_merge_strategy" default-merge-strategy
                             %gascity-merge-strategies)
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-maybe-boolean "suspended_on_start" suspended-on-start?)
     (gascity-serialize-maybe-string "formulas_dir" formulas-dir)
     (gascity-serialize-list-of-strings "includes" includes)
     (gascity-serialize-alist-subtables "imports" imports
                                        gascity-import-configuration->toml)
     (gascity-serialize-maybe-integer "max_active_sessions" max-active-sessions)
     (gascity-serialize-subtables "overrides" overrides
                                  gascity-agent-override-configuration->toml)
     (gascity-serialize-subtables "patches" patches
                                  gascity-agent-override-configuration->toml)
     (gascity-serialize-maybe-string
      "default_sling_target" default-sling-target)
     (gascity-serialize-list-of-strings "default_sling_targets"
                                        default-sling-targets)
     (gascity-serialize-enum record "federation" federation
                             '("city" "rig"))
     (gascity-serialize-enum record "namespace" namespace
                             '("shared" "exclusive"))
     (gascity-serialize-subtable "session_sleep" session-sleep
                                 gascity-session-sleep-configuration->toml)
     (gascity-serialize-maybe-string "dolt_host" dolt-host)
     (gascity-serialize-maybe-string "dolt_port" dolt-port)
     (gascity-serialize-string-map "formula_vars" formula-vars)
     (gascity-serialize-proxied-idle-timeout record "beads_proxied_idle_timeout"
      beads-proxied-idle-timeout))))

(define (gascity-rig-configuration->city-toml config)
  "Return the `[[rigs]]' body of CONFIG, a <gascity-rig-configuration>,
with the schema-2 machine-local `path' omitted.  The path belongs in
`.gc/site.toml' (see `gascity-rig-site->toml'); emitting it in `city.toml'
makes `gc init' reject the whole city as a pre-1.0 site binding."
  (remove (lambda (node)
            (and (toml-field? node)
                 (string=? (toml-field-key node) "path")))
          (gascity-rig-configuration->toml config)))

(define-record-type* <gascity-rig-patch-configuration>
  gascity-rig-patch-configuration
  make-gascity-rig-patch-configuration
  gascity-rig-patch-configuration?
  (name                gascity-rig-patch-configuration-name)   ;string
  (path                gascity-rig-patch-configuration-path
                       (default 'unset))
  (prefix              gascity-rig-patch-configuration-prefix
                       (default 'unset))
  (default-branch      gascity-rig-patch-configuration-default-branch
                       (default 'unset))
  ;; String: overrides the rig's default merge strategy, "direct", "mr" or
  ;; "local"; "" clears it; unset leaves it alone.
  (default-merge-strategy
   gascity-rig-patch-configuration-default-merge-strategy
   (default 'unset))
  (suspended?          gascity-rig-patch-configuration-suspended?
                       (default 'unset))
  (suspended-on-start? gascity-rig-patch-configuration-suspended-on-start?
                       (default 'unset))
  (formula-vars        gascity-rig-patch-configuration-formula-vars
                       (default 'unset))
  ;; Duration string: overrides the rig's beads_proxied_idle_timeout; unset
  ;; leaves it alone.
  (beads-proxied-idle-timeout
   gascity-rig-patch-configuration-beads-proxied-idle-timeout
   (default 'unset)))

(define (gascity-rig-patch-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-rig-patch-configuration>."
  (define record "gascity-rig-patch-configuration")
  (match-record config <gascity-rig-patch-configuration>
    (name path prefix default-branch default-merge-strategy suspended?
          suspended-on-start? formula-vars beads-proxied-idle-timeout)
    ;; gc refuses the rest: the value is interpolated into prompts, formula
    ;; variables and shell commands.
    (unless (or (gascity-blank? default-branch)
                (and (string? default-branch)
                     (string-every %gascity-branch-characters
                                   default-branch)))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'default_branch' may only contain \
[A-Za-z0-9._/@+=-], got ~s")
              record default-branch)))
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-string-or-gexp "path" path)
     (gascity-serialize-maybe-string "prefix" prefix)
     (gascity-serialize-maybe-string "default_branch" default-branch)
     (gascity-serialize-enum
      record "default_merge_strategy" default-merge-strategy
                             %gascity-merge-strategies)
     (gascity-serialize-maybe-boolean "suspended" suspended?)
     (gascity-serialize-maybe-boolean "suspended_on_start" suspended-on-start?)
     (gascity-serialize-string-map "formula_vars" formula-vars)
     (gascity-serialize-proxied-idle-timeout record "beads_proxied_idle_timeout"
      beads-proxied-idle-timeout))))

;; The `[patches]' table of `city.toml'.  The record of a
;; `[[patches.github_pr_monitor]]' entry is defined with the other GitHub
;; records, in `(r0man guix services gascity records operations)'.
(define-record-type* <gascity-patches-configuration>
  gascity-patches-configuration
  make-gascity-patches-configuration
  gascity-patches-configuration?
  (agents    gascity-patches-configuration-agents
             (default 'unset))
  ;; List of <gascity-named-session-patch-configuration>, emitted as
  ;; `[[patches.named_session]]'; unset patches no named session.
  (named-sessions
   gascity-patches-configuration-named-sessions
   (default 'unset))
  (rigs      gascity-patches-configuration-rigs
             (default 'unset))
  (providers gascity-patches-configuration-providers
             (default 'unset))
  ;; List of <gascity-github-pr-monitor-patch-configuration>, emitted as
  ;; `[[patches.github_pr_monitor]]'; unset patches no monitor.
  (github-pr-monitors
   gascity-patches-configuration-github-pr-monitors
   (default 'unset)))

(define (gascity-patches-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-patches-configuration>."
  (match-record config <gascity-patches-configuration>
    (agents named-sessions rigs providers github-pr-monitors)
    (append
     (gascity-serialize-subtables "agent" agents
                                  gascity-agent-patch-configuration->toml)
     (gascity-serialize-subtables
      "named_session" named-sessions
      gascity-named-session-patch-configuration->toml)
     (gascity-serialize-subtables "rigs" rigs
                                  gascity-rig-patch-configuration->toml)
     (gascity-serialize-subtables "providers" providers
                                  gascity-provider-patch-configuration->toml)
     (gascity-serialize-subtables
      "github_pr_monitor" github-pr-monitors
      gascity-github-pr-monitor-patch-configuration->toml))))

(define-record-type* <gascity-pack-defaults-configuration>
  gascity-pack-defaults-configuration
  make-gascity-pack-defaults-configuration
  gascity-pack-defaults-configuration?
  (rig gascity-pack-defaults-configuration-rig
       (default 'unset)))

(define (gascity-pack-defaults-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-defaults-configuration>."
  (match-record config <gascity-pack-defaults-configuration> (rig)
    (gascity-serialize-subtable "rig" rig
                                gascity-pack-rig-defaults-configuration->toml)))

(define-record-type* <gascity-pack-rig-defaults-configuration>
  gascity-pack-rig-defaults-configuration
  make-gascity-pack-rig-defaults-configuration
  gascity-pack-rig-defaults-configuration?
  (imports gascity-pack-rig-defaults-configuration-imports
           (default 'unset)))

(define (gascity-pack-rig-defaults-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-rig-defaults-configuration>."
  (match-record config <gascity-pack-rig-defaults-configuration> (imports)
    (gascity-serialize-alist-subtables "imports" imports
                                       gascity-import-configuration->toml)))


;;;
;;; Daemon, dolt, storage, beads and session records.
;;;

(define-record-type* <gascity-daemon-configuration>
  gascity-daemon-configuration
  make-gascity-daemon-configuration
  gascity-daemon-configuration?
  (formula-v2            gascity-daemon-configuration-formula-v2
                         (default 'unset))
  (graph-workflows?      gascity-daemon-configuration-graph-workflows?
                         (default 'unset))
  (patrol-interval       gascity-daemon-configuration-patrol-interval
                         (default 'unset))
  (max-restarts          gascity-daemon-configuration-max-restarts
                         (default 'unset))
  (restart-window        gascity-daemon-configuration-restart-window
                         (default 'unset))
  (session-circuit-breaker?
   gascity-daemon-configuration-session-circuit-breaker?
   (default 'unset))
  (session-circuit-breaker-max-restarts
   gascity-daemon-configuration-session-circuit-breaker-max-restarts
   (default 'unset))
  (session-circuit-breaker-window
   gascity-daemon-configuration-session-circuit-breaker-window
   (default 'unset))
  (session-circuit-breaker-reset-after
   gascity-daemon-configuration-session-circuit-breaker-reset-after
   (default 'unset))
  (shutdown-timeout      gascity-daemon-configuration-shutdown-timeout
                         (default 'unset))
  (dolt-stop-timeout     gascity-daemon-configuration-dolt-stop-timeout
                         (default 'unset))
  (dolt-start-address-in-use-retry-window
   gascity-daemon-configuration-dolt-start-address-in-use-retry-window
   (default 'unset))
  (wisp-gc-interval      gascity-daemon-configuration-wisp-gc-interval
                         (default 'unset))
  (wisp-ttl              gascity-daemon-configuration-wisp-ttl
                         (default 'unset))
  (drift-drain-timeout   gascity-daemon-configuration-drift-drain-timeout
                         (default 'unset))
  ;; Duration string: how long a config-drift restart may stay deferred before
  ;; the controller emits one escalation event; unset means "1h".
  (drift-deferral-escalate-after
   gascity-daemon-configuration-drift-deferral-escalate-after
   (default 'unset))
  (observe-paths         gascity-daemon-configuration-observe-paths
                         (default 'unset))
  (probe-concurrency     gascity-daemon-configuration-probe-concurrency
                         (default 'unset))
  (max-wakes-per-tick    gascity-daemon-configuration-max-wakes-per-tick
                         (default 'unset))
  (nudge-dispatcher      gascity-daemon-configuration-nudge-dispatcher
                         (default 'unset))
  ;; String: the controller's session reconciler, "legacy" or "v2" ("off",
  ;; "auto" and "require" are deprecated aliases of "legacy"); unset runs
  ;; "v2" when the city can and falls back to "legacy" otherwise.
  (session-reconciler
   gascity-daemon-configuration-session-reconciler
   (default 'unset))
  ;; String: how the v2 reconciler paces outstanding work on pool seats, "on"
  ;; or "off"; unset means "on".
  (work-ladder
   gascity-daemon-configuration-work-ladder
   (default 'unset))
  (auto-restart-on-drift? gascity-daemon-configuration-auto-restart-on-drift?
                          (default 'unset))
  (auto-reap-closed-bead-worktrees?
   gascity-daemon-configuration-auto-reap-closed-bead-worktrees?
   (default 'unset))
  (auto-reap-closed-bead-worktrees-dry-run?
   gascity-daemon-configuration-auto-reap-closed-bead-worktrees-dry-run?
   (default 'unset))
  (auto-reap-closed-bead-worktrees-min-age-minutes
   gascity-daemon-configuration-auto-reap-closed-bead-worktrees-min-age-minutes
   (default 'unset))
  (start-ready-timeout   gascity-daemon-configuration-start-ready-timeout
                         (default 'unset))
  (tick-debounce         gascity-daemon-configuration-tick-debounce
                         (default 'unset))
  (auto-prune-worker-dir? gascity-daemon-configuration-auto-prune-worker-dir?
                          (default 'unset)))

(define (gascity-daemon-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-daemon-configuration>.  `formula_v2' is tri-state."
  (define record "gascity-daemon-configuration")
  (match-record config <gascity-daemon-configuration>
    (formula-v2 graph-workflows? patrol-interval max-restarts restart-window
                session-circuit-breaker? session-circuit-breaker-max-restarts
                session-circuit-breaker-window
                session-circuit-breaker-reset-after shutdown-timeout
                dolt-stop-timeout dolt-start-address-in-use-retry-window
                wisp-gc-interval wisp-ttl drift-drain-timeout
                drift-deferral-escalate-after observe-paths
                probe-concurrency max-wakes-per-tick nudge-dispatcher
                session-reconciler work-ladder
                auto-restart-on-drift? auto-reap-closed-bead-worktrees?
                auto-reap-closed-bead-worktrees-dry-run?
                auto-reap-closed-bead-worktrees-min-age-minutes
                start-ready-timeout tick-debounce auto-prune-worker-dir?)
    (append
     (gascity-serialize-tri-state "formula_v2" formula-v2)
     (gascity-serialize-maybe-boolean "graph_workflows" graph-workflows?)
     (gascity-serialize-duration record "patrol_interval"
      patrol-interval)
     (gascity-serialize-maybe-integer "max_restarts" max-restarts)
     (gascity-serialize-duration record "restart_window"
      restart-window)
     (gascity-serialize-maybe-boolean "session_circuit_breaker"
                                      session-circuit-breaker?)
     (gascity-serialize-maybe-integer "session_circuit_breaker_max_restarts"
                                      session-circuit-breaker-max-restarts)
     (gascity-serialize-duration record "session_circuit_breaker_window"
      session-circuit-breaker-window)
     (gascity-serialize-duration record "session_circuit_breaker_reset_after"
      session-circuit-breaker-reset-after)
     (gascity-serialize-duration record "shutdown_timeout"
      shutdown-timeout)
     (gascity-serialize-duration record "dolt_stop_timeout"
      dolt-stop-timeout #:sign 'non-negative)
     (gascity-serialize-duration record "dolt_start_address_in_use_retry_window"
      dolt-start-address-in-use-retry-window #:sign 'non-negative)
     (gascity-serialize-duration record "wisp_gc_interval"
      wisp-gc-interval)
     (gascity-serialize-duration record "wisp_ttl"
      wisp-ttl)
     (gascity-serialize-duration record "drift_drain_timeout"
      drift-drain-timeout)
     (gascity-serialize-duration record "drift_deferral_escalate_after"
      drift-deferral-escalate-after)
     (gascity-serialize-list-of-strings "observe_paths" observe-paths)
     (gascity-serialize-maybe-integer "probe_concurrency" probe-concurrency)
     (gascity-serialize-maybe-integer "max_wakes_per_tick" max-wakes-per-tick)
     (gascity-serialize-enum record "nudge_dispatcher" nudge-dispatcher
                             '("legacy" "supervisor"))
     (gascity-serialize-enum record "session_reconciler" session-reconciler
                             '("legacy" "v2" "off" "auto" "require"))
     (gascity-serialize-enum record "work_ladder" work-ladder
                             '("on" "off"))
     (gascity-serialize-maybe-boolean "auto_restart_on_drift"
                                      auto-restart-on-drift?)
     (gascity-serialize-maybe-boolean "auto_reap_closed_bead_worktrees"
                                      auto-reap-closed-bead-worktrees?)
     (gascity-serialize-maybe-boolean "auto_reap_closed_bead_worktrees_dry_run"
                                      auto-reap-closed-bead-worktrees-dry-run?)
     (gascity-serialize-maybe-integer
      "auto_reap_closed_bead_worktrees_min_age_minutes"
      auto-reap-closed-bead-worktrees-min-age-minutes)
     (gascity-serialize-duration record "start_ready_timeout"
      start-ready-timeout)
     (gascity-serialize-duration record "tick_debounce"
      tick-debounce)
     (gascity-serialize-maybe-boolean "auto_prune_worker_dir"
                                      auto-prune-worker-dir?))))

(define-record-type* <gascity-dolt-configuration>
  gascity-dolt-configuration
  make-gascity-dolt-configuration
  gascity-dolt-configuration?
  (port                  gascity-dolt-configuration-port
                         (default 'unset))
  (host                  gascity-dolt-configuration-host
                         (default 'unset))
  (archive-level         gascity-dolt-configuration-archive-level
                         (default 'unset))
  (auto-gc-enabled?      gascity-dolt-configuration-auto-gc-enabled?
                         (default 'unset))
  (max-connections       gascity-dolt-configuration-max-connections
                         (default 'unset))
  (read-timeout-millis   gascity-dolt-configuration-read-timeout-millis
                         (default 'unset))
  (write-timeout-millis  gascity-dolt-configuration-write-timeout-millis
                         (default 'unset))
  (wait-timeout-seconds  gascity-dolt-configuration-wait-timeout-seconds
                         (default 'unset))
  (dolt-lock-release-timeout
   gascity-dolt-configuration-dolt-lock-release-timeout
   (default 'unset)))

(define (gascity-dolt-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-dolt-configuration>."
  (define record "gascity-dolt-configuration")
  (match-record config <gascity-dolt-configuration>
    (port host archive-level auto-gc-enabled? max-connections
          read-timeout-millis write-timeout-millis wait-timeout-seconds
          dolt-lock-release-timeout)
    (append
     (gascity-serialize-maybe-integer "port" port)
     (gascity-serialize-maybe-string "host" host)
     (gascity-serialize-maybe-integer "archive_level" archive-level)
     (gascity-serialize-maybe-boolean "auto_gc_enabled" auto-gc-enabled?)
     (gascity-serialize-maybe-integer "max_connections" max-connections)
     (gascity-serialize-maybe-integer "read_timeout_millis" read-timeout-millis)
     (gascity-serialize-maybe-integer "write_timeout_millis"
                                      write-timeout-millis)
     (gascity-serialize-maybe-integer "wait_timeout_seconds"
                                      wait-timeout-seconds)
     (gascity-serialize-duration record "dolt_lock_release_timeout"
      dolt-lock-release-timeout #:sign 'non-negative))))

;; gc requires all six `classes' whenever `[storage]' is present, but checks
;; that on the composed configuration: an included fragment may supply part
;; of the table, so the records do not insist on it.
(define-record-type* <gascity-storage-configuration>
  gascity-storage-configuration
  make-gascity-storage-configuration
  gascity-storage-configuration?
  (classes gascity-storage-configuration-classes
           (default 'unset))
  ;; Alist of binding name to <gascity-storage-binding-configuration>, emitted
  ;; as `[storage.bindings.NAME]'; unset defines none.  The reserved "work"
  ;; binding is synthesized by gc and must not appear.
  (bindings
   gascity-storage-configuration-bindings
   (default 'unset)))

(define (gascity-storage-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-storage-configuration>."
  (define record "gascity-storage-configuration")
  (match-record config <gascity-storage-configuration> (classes bindings)
    (unless (eq? bindings 'unset)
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
       bindings))
    (append
     (gascity-serialize-subtable "classes" classes
                                 gascity-storage-classes-configuration->toml)
     (gascity-serialize-alist-subtables
      "bindings" bindings gascity-storage-binding-configuration->toml))))

(define-record-type* <gascity-storage-classes-configuration>
  gascity-storage-classes-configuration
  make-gascity-storage-classes-configuration
  gascity-storage-classes-configuration?
  (work       gascity-storage-classes-configuration-work
              (default 'unset))
  (graph      gascity-storage-classes-configuration-graph
              (default 'unset))
  (sessions   gascity-storage-classes-configuration-sessions
              (default 'unset))
  (messaging  gascity-storage-classes-configuration-messaging
              (default 'unset))
  (orders     gascity-storage-classes-configuration-orders
              (default 'unset))
  (nudges     gascity-storage-classes-configuration-nudges
              (default 'unset)))

(define (gascity-storage-classes-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-storage-classes-configuration>."
  (match-record config <gascity-storage-classes-configuration>
    (work graph sessions messaging orders nudges)
    (append
     (gascity-serialize-maybe-string "work" work)
     (gascity-serialize-maybe-string "graph" graph)
     (gascity-serialize-maybe-string "sessions" sessions)
     (gascity-serialize-maybe-string "messaging" messaging)
     (gascity-serialize-maybe-string "orders" orders)
     (gascity-serialize-maybe-string "nudges" nudges))))

(define-record-type* <gascity-beads-configuration>
  gascity-beads-configuration
  make-gascity-beads-configuration
  gascity-beads-configuration?
  (provider           gascity-beads-configuration-provider
                      (default 'unset))
  (backend            gascity-beads-configuration-backend
                      (default 'unset))
  (event-hooks?       gascity-beads-configuration-event-hooks?
                      (default 'unset))
  (bd-compatibility   gascity-beads-configuration-bd-compatibility
                      (default 'unset))
  (conditional-writes gascity-beads-configuration-conditional-writes
                      (default 'unset))
  (guarded-release    gascity-beads-configuration-guarded-release
                      (default 'unset))
  ;; Tri-state: #t lets the linked beads library migrate a database whose
  ;; schema trails it; unset means #f (a behind schema fails the preflight).
  (allow-schema-behind-migrate?
   gascity-beads-configuration-allow-schema-behind-migrate?
   (default 'unset))
  ;; Duration string: how long an idle bd-owned proxy and its Dolt child stay
  ;; up, "0" meaning never, otherwise at least "1m"; unset means "30m".
  ;; String or gexp: the command gc's notices name for migrating a bd database
  ;; whose schema is behind, a one-line Go template; gc never runs it.  Unset
  ;; names the migration of the city's own bd.
  (migrate-command
   gascity-beads-configuration-migrate-command
   (default 'unset))
  (proxied-idle-timeout
   gascity-beads-configuration-proxied-idle-timeout
   (default 'unset))
  ;; String: whether bead stores may open the native Dolt store, "auto" or
  ;; "off"; unset means "auto".
  (native-transport
   gascity-beads-configuration-native-transport
   (default 'unset))
  ;; String: whether the controller tails each bead scope's mutation journal,
  ;; "off" or "auto"; unset means "off".
  (ledger-feed
   gascity-beads-configuration-ledger-feed
   (default 'unset))
  ;; Alist of policy name to <gascity-bead-policy-configuration>, emitted as
  ;; `[beads.policies.NAME]'; unset uses gc's built-in policies.
  (policies
   gascity-beads-configuration-policies
   (default 'unset)))

(define (gascity-beads-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-beads-configuration>."
  (define record "gascity-beads-configuration")
  (match-record config <gascity-beads-configuration>
    (provider backend event-hooks? bd-compatibility conditional-writes
              guarded-release allow-schema-behind-migrate? migrate-command
              proxied-idle-timeout
              native-transport ledger-feed policies)
    (append
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-maybe-string "backend" backend)
     (gascity-serialize-maybe-boolean "event_hooks" event-hooks?)
     (gascity-serialize-enum record "bd_compatibility" bd-compatibility
                             '("bd-1.0.4" "bd-1.0.5"))
     (gascity-serialize-enum record "conditional_writes" conditional-writes
                             '("off" "auto" "require"))
     (gascity-serialize-enum record "guarded_release" guarded-release
                             '("off" "auto" "require"))
     (gascity-serialize-tri-state "allow_schema_behind_migrate"
                                  allow-schema-behind-migrate?)
     (gascity-serialize-string-or-gexp "migrate_command" migrate-command)
     (gascity-serialize-proxied-idle-timeout record "proxied_idle_timeout"
      proxied-idle-timeout)
     (gascity-serialize-enum record "native_transport" native-transport
                             '("auto" "off"))
     (gascity-serialize-enum record "ledger_feed" ledger-feed
                             '("off" "auto"))
     (gascity-serialize-alist-subtables
      "policies" policies gascity-bead-policy-configuration->toml))))

(define-record-type* <gascity-session-configuration>
  gascity-session-configuration
  make-gascity-session-configuration
  gascity-session-configuration?
  (provider              gascity-session-configuration-provider
                         (default 'unset))
  ;; A <gascity-k8s-configuration>: settings of the native Kubernetes session
  ;; provider; unset uses gc's defaults.
  (k8s
   gascity-session-configuration-k8s
   (default 'unset))
  ;; A <gascity-acp-session-configuration>: settings of the ACP session
  ;; provider; unset uses gc's defaults.
  (acp
   gascity-session-configuration-acp
   (default 'unset))
  (setup-timeout         gascity-session-configuration-setup-timeout
                         (default 'unset))
  (setup-max-timeout     gascity-session-configuration-setup-max-timeout
                         (default 'unset))
  (nudge-ready-timeout   gascity-session-configuration-nudge-ready-timeout
                         (default 'unset))
  (nudge-retry-interval  gascity-session-configuration-nudge-retry-interval
                         (default 'unset))
  (nudge-poll-interval   gascity-session-configuration-nudge-poll-interval
                         (default 'unset))
  (nudge-lock-timeout    gascity-session-configuration-nudge-lock-timeout
                         (default 'unset))
  (debounce-ms           gascity-session-configuration-debounce-ms
                         (default 'unset))
  (display-ms            gascity-session-configuration-display-ms
                         (default 'unset))
  (startup-timeout       gascity-session-configuration-startup-timeout
                         (default 'unset))
  (progress-stall-timeout gascity-session-configuration-progress-stall-timeout
                          (default 'unset))
  (claim-holder-stall-timeout
   gascity-session-configuration-claim-holder-stall-timeout
   (default 'unset))
  (socket                gascity-session-configuration-socket
                         (default 'unset))
  (remote-match          gascity-session-configuration-remote-match
                         (default 'unset))
  ;; String: the city switch for OSC 7501 program status, "off", "shadow" or
  ;; "on"; unset means "off".
  (program-status
   gascity-session-configuration-program-status
   (default 'unset)))

(define (gascity-session-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-session-configuration>."
  (define record "gascity-session-configuration")
  (match-record config <gascity-session-configuration>
    (provider k8s acp setup-timeout setup-max-timeout nudge-ready-timeout
              nudge-retry-interval nudge-poll-interval nudge-lock-timeout
              debounce-ms display-ms startup-timeout progress-stall-timeout
              claim-holder-stall-timeout socket remote-match program-status)
    (append
     (gascity-serialize-maybe-string "provider" provider)
     (gascity-serialize-subtable "k8s" k8s gascity-k8s-configuration->toml)
     (gascity-serialize-subtable "acp" acp
                                 gascity-acp-session-configuration->toml)
     (gascity-serialize-duration record "setup_timeout"
      setup-timeout)
     (gascity-serialize-duration record "setup_max_timeout"
      setup-max-timeout)
     (gascity-serialize-duration record "nudge_ready_timeout"
      nudge-ready-timeout)
     (gascity-serialize-duration record "nudge_retry_interval"
      nudge-retry-interval)
     (gascity-serialize-duration record "nudge_poll_interval"
      nudge-poll-interval)
     (gascity-serialize-duration record "nudge_lock_timeout"
      nudge-lock-timeout)
     (gascity-serialize-maybe-integer "debounce_ms" debounce-ms)
     (gascity-serialize-maybe-integer "display_ms" display-ms)
     (gascity-serialize-duration record "startup_timeout"
      startup-timeout)
     (gascity-serialize-duration record "progress_stall_timeout"
      progress-stall-timeout)
     (gascity-serialize-duration record "claim_holder_stall_timeout"
      claim-holder-stall-timeout)
     (gascity-serialize-maybe-string "socket" socket)
     (gascity-serialize-maybe-string "remote_match" remote-match)
     (gascity-serialize-enum record "program_status" program-status
                             '("off" "shadow" "on")))))

(define-record-type* <gascity-session-sleep-configuration>
  gascity-session-sleep-configuration
  make-gascity-session-sleep-configuration
  gascity-session-sleep-configuration?
  (interactive-resume gascity-session-sleep-configuration-interactive-resume
                      (default 'unset))
  (interactive-fresh  gascity-session-sleep-configuration-interactive-fresh
                      (default 'unset))
  (noninteractive     gascity-session-sleep-configuration-noninteractive
                      (default 'unset)))

(define (gascity-session-sleep-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-session-sleep-configuration>."
  (define record "gascity-session-sleep-configuration")
  (match-record config <gascity-session-sleep-configuration>
    (interactive-resume interactive-fresh noninteractive)
    (append
     (gascity-serialize-duration record "interactive_resume"
      interactive-resume #:off? #t)
     (gascity-serialize-duration record "interactive_fresh"
      interactive-fresh #:off? #t)
     (gascity-serialize-duration record "noninteractive"
      noninteractive #:off? #t))))

(define-record-type* <gascity-upstream-configuration>
  gascity-upstream-configuration
  make-gascity-upstream-configuration
  gascity-upstream-configuration?
  (description     gascity-upstream-configuration-description
                   (default 'unset))
  (base-url        gascity-upstream-configuration-base-url
                   (default 'unset))
  (api-key         gascity-upstream-configuration-api-key
                   (default 'unset))
  (auth-token      gascity-upstream-configuration-auth-token
                   (default 'unset))
  (base-url-env    gascity-upstream-configuration-base-url-env
                   (default 'unset))
  (api-key-env     gascity-upstream-configuration-api-key-env
                   (default 'unset))
  (auth-token-env  gascity-upstream-configuration-auth-token-env
                   (default 'unset))
  (env             gascity-upstream-configuration-env
                   (default 'unset)))

(define (gascity-upstream-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-upstream-configuration>."
  (match-record config <gascity-upstream-configuration>
    (description base-url api-key auth-token base-url-env api-key-env
                 auth-token-env env)
    (append
     (gascity-serialize-maybe-string "description" description)
     (gascity-serialize-maybe-string "base_url" base-url)
     (gascity-serialize-maybe-string "api_key" api-key)
     (gascity-serialize-maybe-string "auth_token" auth-token)
     (gascity-serialize-maybe-string "base_url_env" base-url-env)
     (gascity-serialize-maybe-string "api_key_env" api-key-env)
     (gascity-serialize-maybe-string "auth_token_env" auth-token-env)
     (gascity-serialize-string-map "env" env))))

(define-record-type* <gascity-model-pricing-configuration>
  gascity-model-pricing-configuration
  make-gascity-model-pricing-configuration
  gascity-model-pricing-configuration?
  ;; String, required and not blank: the provider the price is for.
  (provider      gascity-model-pricing-configuration-provider)
  ;; String, required and not blank: the model the price is for.
  (model         gascity-model-pricing-configuration-model)
  ;; A <gascity-pricing-tier-configuration>; unset prices everything at 0.
  (tier          gascity-model-pricing-configuration-tier
                 (default 'unset))
  ;; String, a date as YYYY-MM-DD: when the price was last checked.  The
  ;; schema lists it as required, but gc reads a missing one as "never" and
  ;; reports the entry as stale; unset emits nothing.
  (last-verified gascity-model-pricing-configuration-last-verified
                 (default 'unset)))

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

(define (gascity-model-pricing-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-model-pricing-configuration>.  Raise when `last-verified' is not a
date."
  (define record "gascity-model-pricing-configuration")
  (match-record config <gascity-model-pricing-configuration>
    (provider model tier last-verified)
    (unless (or (gascity-blank? last-verified) (gascity-date? last-verified))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'last_verified' must be a date as \
YYYY-MM-DD, got ~s")
              record last-verified)))
    (append
     (gascity-serialize-required-string "provider" provider)
     (gascity-serialize-required-string "model" model)
     (gascity-serialize-subtable "tier" tier
                                 gascity-pricing-tier-configuration->toml)
     (gascity-serialize-maybe-string "last_verified" last-verified))))

;; The `[pricing.tier]' table: US dollars per million tokens.  The schema
;; lists the four rates as required, but gc reads a missing one as 0; unset
;; emits nothing.  A rate may be any real number that is not negative: an
;; exact one (15, 3/10) is written as a TOML float.
(define-record-type* <gascity-pricing-tier-configuration>
  gascity-pricing-tier-configuration
  make-gascity-pricing-tier-configuration
  gascity-pricing-tier-configuration?
  (prompt-usd-per-1m
   gascity-pricing-tier-configuration-prompt-usd-per-1m
   (default 'unset))
  (completion-usd-per-1m
   gascity-pricing-tier-configuration-completion-usd-per-1m
   (default 'unset))
  (cache-read-usd-per-1m
   gascity-pricing-tier-configuration-cache-read-usd-per-1m
   (default 'unset))
  (cache-creation-usd-per-1m
   gascity-pricing-tier-configuration-cache-creation-usd-per-1m
   (default 'unset)))

(define (gascity-pricing-tier-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pricing-tier-configuration>.  Raise on a rate that is negative or
not a number."
  (define record "gascity-pricing-tier-configuration")
  (define (rate key value)
    (unless (or (eq? value 'unset)
                (and (real? value) (>= value 0)))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be a number that is not \
negative, got ~s")
              record key value)))
    (gascity-serialize-maybe-real key value))
  (match-record config <gascity-pricing-tier-configuration>
    (prompt-usd-per-1m completion-usd-per-1m cache-read-usd-per-1m
                       cache-creation-usd-per-1m)
    (append
     (rate "prompt_usd_per_1m" prompt-usd-per-1m)
     (rate "completion_usd_per_1m" completion-usd-per-1m)
     (rate "cache_read_usd_per_1m" cache-read-usd-per-1m)
     (rate "cache_creation_usd_per_1m" cache-creation-usd-per-1m))))



;;;
;;; Context advisory and pool override records (agent tables).
;;;

;; One `[[….context_advisory.tiers]]' entry: a threshold and the message an
;; agent is shown once its context window is that full.
(define-record-type* <gascity-context-advisory-tier-configuration>
  gascity-context-advisory-tier-configuration
  make-gascity-context-advisory-tier-configuration
  gascity-context-advisory-tier-configuration?
  ;; Integer from 0 to 100: the percentage of the context window at which the
  ;; tier applies.  Required: the schema does not say so, but gc rejects a
  ;; tier without a threshold.
  (threshold gascity-context-advisory-tier-configuration-threshold)
  ;; String: the advisory text, a Go template.  Required and not blank, for
  ;; the same reason.
  (message   gascity-context-advisory-tier-configuration-message)
  ;; Tri-state: #f switches the tier off; unset means enabled.
  (enabled?  gascity-context-advisory-tier-configuration-enabled?
             (default 'unset)))

(define (gascity-context-advisory-tier-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-context-advisory-tier-configuration>.  Raise an error when the
threshold is not an integer from 0 to 100 or the message is blank."
  (define record "gascity-context-advisory-tier-configuration")
  (match-record config <gascity-context-advisory-tier-configuration>
    (threshold message enabled?)
    (gascity-validate-required-string record "message" message)
    (append
     (gascity-serialize-bounded-integer record "threshold" threshold
      0 100)
     (gascity-serialize-string "message" message)
     (gascity-serialize-tri-state "enabled" enabled?))))

;; The `[agent_defaults.context_advisory]' table and the `context_advisory'
;; table of an agent, an agent override or an agent patch.  Every field
;; inherits separately from the wider scope.
(define-record-type* <gascity-context-advisory-configuration>
  gascity-context-advisory-configuration
  make-gascity-context-advisory-configuration
  gascity-context-advisory-configuration?
  ;; Tri-state: whether agents get context-pressure guidance; unset inherits
  ;; the wider scope (gc's default policy at the top).
  (enabled?      gascity-context-advisory-configuration-enabled?
                 (default 'unset))
  ;; Non-negative integer: the size of the context window in tokens the
  ;; percentages are taken of; unset inherits.
  (window-tokens gascity-context-advisory-configuration-window-tokens
                 (default 'unset))
  ;; List of <gascity-context-advisory-tier-configuration> with ascending
  ;; thresholds, replacing the inherited tiers as a whole; the empty list
  ;; emits `tiers = []', which clears them; unset inherits.
  (tiers         gascity-context-advisory-configuration-tiers
                 (default 'unset)))

(define (gascity-context-advisory-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-context-advisory-configuration>.  Raise an error when the window is
negative or the thresholds of the tiers do not strictly ascend."
  (define record "gascity-context-advisory-configuration")
  (match-record config <gascity-context-advisory-configuration>
    (enabled? window-tokens tiers)
    (unless (eq? tiers 'unset)
      (let ((thresholds
             (map gascity-context-advisory-tier-configuration-threshold
                  tiers)))
        (unless (or (null? thresholds)
                    (not (every real? thresholds))
                    (apply < thresholds))
          (raise (formatted-message
                  (G_ "gascity: gascity-context-advisory-configuration: the \
thresholds of field 'tiers' must ascend, got ~s")
                  thresholds)))))
    (append
     (gascity-serialize-tri-state "enabled" enabled?)
     (gascity-serialize-bounded-integer record "window_tokens" window-tokens
      0 #f)
     (if (null? tiers)
         (list (toml-field "tiers" (toml-array)))
         (gascity-serialize-subtables
          "tiers" tiers gascity-context-advisory-tier-configuration->toml)))))

;; The `pool' table of an agent override or an agent patch: the legacy
;; `[pool]' spelling of the session scaling fields.  An unset field overrides
;; nothing.
(define-record-type* <gascity-pool-override-configuration>
  gascity-pool-override-configuration
  make-gascity-pool-override-configuration
  gascity-pool-override-configuration?
  ;; Non-negative integer: the minimum number of sessions
  ;; (`min_active_sessions').
  (min           gascity-pool-override-configuration-min
                 (default 'unset))
  ;; Integer: the maximum number of sessions (`max_active_sessions'); 0 means
  ;; no session can claim routed work, -1 means unlimited.
  (max           gascity-pool-override-configuration-max
                 (default 'unset))
  ;; String or gexp: the scale check command template (`scale_check').
  (check         gascity-pool-override-configuration-check
                 (default 'unset))
  ;; Duration string such as "5m": the drain timeout.
  (drain-timeout gascity-pool-override-configuration-drain-timeout
                 (default 'unset))
  ;; String or gexp: the `on_death' command template.
  (on-death      gascity-pool-override-configuration-on-death
                 (default 'unset))
  ;; String or gexp: the `on_boot' command template.
  (on-boot       gascity-pool-override-configuration-on-boot
                 (default 'unset)))

(define (gascity-pool-override-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pool-override-configuration>.  Raise an error when `min' is negative
or `max' is below -1."
  (define record "gascity-pool-override-configuration")
  (match-record config <gascity-pool-override-configuration>
    (min max check drain-timeout on-death on-boot)
    (append
     (gascity-serialize-bounded-integer record "min" min 0 #f)
     (gascity-serialize-bounded-integer record "max" max -1 #f)
     (gascity-serialize-string-or-gexp "check" check)
     (gascity-serialize-duration record "drain_timeout"
      drain-timeout)
     (gascity-serialize-string-or-gexp "on_death" on-death)
     (gascity-serialize-string-or-gexp "on_boot" on-boot))))

;;;
;;; Provider option, upstream binding and program status records.
;;;

;; One `[[providers.NAME.options_schema.choices]]' entry.
(define-record-type* <gascity-option-choice-configuration>
  gascity-option-choice-configuration
  make-gascity-option-choice-configuration
  gascity-option-choice-configuration?
  ;; String: the identifier of the choice, matched against the default of the
  ;; option and the selection of the user.  Required.
  (value        gascity-option-choice-configuration-value)
  ;; String: the name shown in tooling.  The schema lists it and `flag_args'
  ;; as required because the Go fields lack `omitempty'; gc reads a missing
  ;; one as empty, so unset emits nothing here.
  (label        gascity-option-choice-configuration-label
                (default 'unset))
  ;; List of strings: the CLI arguments injected when the choice is selected;
  ;; unset injects none.
  (flag-args    gascity-option-choice-configuration-flag-args
                (default 'unset))
  ;; List of lists of strings: equivalent argument sequences stripped from
  ;; legacy provider args; unset declares none.
  (flag-aliases gascity-option-choice-configuration-flag-aliases
                (default 'unset)))

(define (gascity-option-choice-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-option-choice-configuration>."
  (match-record config <gascity-option-choice-configuration>
    (value label flag-args flag-aliases)
    (append
     (gascity-serialize-required-string "value" value)
     (gascity-serialize-maybe-string "label" label)
     (gascity-serialize-list-of-strings "flag_args" flag-args)
     (gascity-serialize-list-of-string-lists "flag_aliases" flag-aliases))))

;; One `[[providers.NAME.options_schema]]' entry: an option the provider
;; supports and how each of its choices renders to CLI arguments.
(define-record-type* <gascity-provider-option-configuration>
  gascity-provider-option-configuration
  make-gascity-provider-option-configuration
  gascity-provider-option-configuration?
  ;; String: the identifier of the option, such as "model"; also the merge key
  ;; for `options_schema_merge = "by_key"'.  Required.
  (key           gascity-provider-option-configuration-key)
  ;; String: the name shown in tooling.  The schema lists this and the next
  ;; three keys as required because the Go fields lack `omitempty'; gc reads a
  ;; missing one as empty, and an entry that only removes an inherited option
  ;; (`omit?') carries nothing but its key, so unset emits nothing here.
  (label         gascity-provider-option-configuration-label
                 (default 'unset))
  ;; String: the kind of option; gc knows "select" only.
  (type          gascity-provider-option-configuration-type
                 (default 'unset))
  ;; String: the value of the choice selected when the user makes none; unset
  ;; selects none.
  (default       gascity-provider-option-configuration-default
                 (default 'unset))
  ;; List of <gascity-option-choice-configuration>: the allowed values.
  (choices       gascity-provider-option-configuration-choices
                 (default 'unset))
  ;; List of strings: the arguments a value outside `choices' renders to, the
  ;; value replacing gc's option value placeholder; unset closes the option to
  ;; undeclared values.
  (flag-template gascity-provider-option-configuration-flag-template
                 (default 'unset))
  ;; Boolean: #t removes the option of the same key inherited from a parent
  ;; layer under `options_schema_merge = "by_key"'; unset means #f.
  (omit?         gascity-provider-option-configuration-omit?
                 (default 'unset)))

(define (gascity-provider-option-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-provider-option-configuration>."
  (match-record config <gascity-provider-option-configuration>
    (key label type default choices flag-template omit?)
    (append
     (gascity-serialize-required-string "key" key)
     (gascity-serialize-maybe-string "label" label)
     (gascity-serialize-maybe-string "type" type)
     (gascity-serialize-maybe-string "default" default)
     (gascity-serialize-subtables "choices" choices
                                  gascity-option-choice-configuration->toml)
     (gascity-serialize-list-of-strings "flag_template" flag-template)
     (gascity-serialize-maybe-boolean "omit" omit?))))

;; The `[providers.NAME.upstream_env]' table.  Every field is the NAME of an
;; environment variable the harness reads, never a value.
(define-record-type* <gascity-upstream-env-binding-configuration>
  gascity-upstream-env-binding-configuration
  make-gascity-upstream-env-binding-configuration
  gascity-upstream-env-binding-configuration?
  ;; String: the variable read for the serving base URL, such as
  ;; "ANTHROPIC_BASE_URL"; unset inherits.
  (base-url   gascity-upstream-env-binding-configuration-base-url
              (default 'unset))
  ;; String: the variable read for the API key; unset inherits.
  (api-key    gascity-upstream-env-binding-configuration-api-key
              (default 'unset))
  ;; String: the variable read for a bearer auth token; unset inherits.
  (auth-token gascity-upstream-env-binding-configuration-auth-token
              (default 'unset)))

(define (gascity-upstream-env-binding-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-upstream-env-binding-configuration>."
  (match-record config <gascity-upstream-env-binding-configuration>
    (base-url api-key auth-token)
    (append
     (gascity-serialize-maybe-string "base_url" base-url)
     (gascity-serialize-maybe-string "api_key" api-key)
     (gascity-serialize-maybe-string "auth_token" auth-token))))

;; The `[providers.NAME.program_status]' table: whether the program of the
;; harness reports its own state over the OSC 7501 Program Status Protocol.
;; Inert unless `[session] program_status' is "shadow" or "on".
(define-record-type* <gascity-program-status-binding-configuration>
  gascity-program-status-binding-configuration
  make-gascity-program-status-binding-configuration
  gascity-program-status-binding-configuration?
  ;; String: "osc7501" declares the protocol, "none" undeclares an inherited
  ;; declaration; unset inherits.
  (protocol       gascity-program-status-binding-configuration-protocol
                  (default 'unset))
  ;; String: the program name reports are accepted from; unset accepts any.
  (app            gascity-program-status-binding-configuration-app
                  (default 'unset))
  ;; Tri-state: wrap the agent in the relay that answers the support probe of
  ;; the program; unset inherits.
  (relay?         gascity-program-status-binding-configuration-relay?
                  (default 'unset))
  ;; Tri-state: the program aborts its running turn when input is typed
  ;; mid-turn; unset inherits.
  (hold-mid-turn? gascity-program-status-binding-configuration-hold-mid-turn?
                  (default 'unset))
  ;; Tri-state: let the record of the program decide the startup ladder;
  ;; unset inherits.
  (decide-startup? gascity-program-status-binding-configuration-decide-startup?
                  (default 'unset))
  ;; Tri-state: let the record of the program decide the interrupt settle;
  ;; unset inherits.
  (decide-settle? gascity-program-status-binding-configuration-decide-settle?
                  (default 'unset))
  ;; Alist of variable name to value forced into the session environment when
  ;; capture is armed; unset adds none.  gc sets GC_*, BEADS_*, BD_* and
  ;; GT_ROOT itself and rejects them here.
  (env            gascity-program-status-binding-configuration-env
                  (default 'unset)))

(define (gascity-program-status-env-key? key)
  "Return #t if KEY is an environment variable name that a program status
binding may set: any but the names gc sets itself."
  (and (gascity-identifier? key)
       (not (any (lambda (prefix) (string-prefix? prefix key))
                 '("GC_" "BEADS_" "BD_")))
       (not (string=? key "GT_ROOT"))))

(define (gascity-program-status-binding-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-program-status-binding-configuration>.  Raise an error on an unknown
protocol and on an `env' key that is not a variable name or that gc reserves."
  (define record "gascity-program-status-binding-configuration")
  (match-record config <gascity-program-status-binding-configuration>
    (protocol app relay? hold-mid-turn? decide-startup? decide-settle? env)
    (unless (eq? env 'unset)
      (for-each
       (lambda (entry)
         (unless (gascity-program-status-env-key? (car entry))
           (raise (formatted-message
                   (G_ "gascity: gascity-program-status-binding-configuration: \
field 'env' has the key ~s, which is not an environment variable name or is \
one gc sets itself (GC_*, BEADS_*, BD_*, GT_ROOT)")
                   (car entry)))))
       env))
    ;; The app name of the status protocol: [A-Za-z0-9_.+-]{1,32}.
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
              record app)))
    (append
     (gascity-serialize-enum record "protocol" protocol
                             '("osc7501" "none"))
     (gascity-serialize-maybe-string "app" app)
     (gascity-serialize-tri-state "relay" relay?)
     (gascity-serialize-tri-state "hold_mid_turn" hold-mid-turn?)
     (gascity-serialize-tri-state "decide_startup" decide-startup?)
     (gascity-serialize-tri-state "decide_settle" decide-settle?)
     (gascity-serialize-string-map "env" env))))

;;;
;;; Named-session patch, storage binding, bead policy and session provider
;;; records.
;;;

;; One `[[patches.named_session]]' entry.  `dir', `name' and `template' pick
;; the named session to patch; gc requires `name' or `template'.
(define-record-type* <gascity-named-session-patch-configuration>
  gascity-named-session-patch-configuration
  make-gascity-named-session-patch-configuration
  gascity-named-session-patch-configuration?
  ;; String: the rig directory of the target; unset targets a city-scoped
  ;; named session.
  (dir      gascity-named-session-patch-configuration-dir
            (default 'unset))
  ;; String: the identity of the target named session; unset targets by
  ;; `template'.
  (name     gascity-named-session-patch-configuration-name
            (default 'unset))
  ;; String: the template of the target, used when `name' is unset.
  (template gascity-named-session-patch-configuration-template
            (default 'unset))
  ;; String: the controller mode to set, "on_demand" or "always"; unset
  ;; leaves the mode alone.
  (mode     gascity-named-session-patch-configuration-mode
            (default 'unset)))

(define (gascity-named-session-patch-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-named-session-patch-configuration>.  Raise an error when neither
`name' nor `template' is set, or on an unknown mode."
  (define record "gascity-named-session-patch-configuration")
  (match-record config <gascity-named-session-patch-configuration>
    (dir name template mode)
    (when (and (member name '(unset ""))
               (member template '(unset "")))
      (raise (formatted-message
              (G_ "gascity: gascity-named-session-patch-configuration: one \
of the fields 'name' and 'template' must be set"))))
    (append
     (gascity-serialize-maybe-string "dir" dir)
     (gascity-serialize-maybe-string "name" name)
     (gascity-serialize-maybe-string "template" template)
     (gascity-serialize-enum record "mode" mode
                             '("on_demand" "always")))))

;; One `[storage.bindings.NAME]' table: a storage provider compiled into gc
;; and its secret-free configuration.
(define-record-type* <gascity-storage-binding-configuration>
  gascity-storage-binding-configuration
  make-gascity-storage-binding-configuration
  gascity-storage-binding-configuration?
  ;; String: the exact identifier of a provider compiled into the gc binary.
  ;; Required.
  (provider   gascity-storage-binding-configuration-provider)
  ;; String: the root of an SQLite binding, relative to the city unless
  ;; absolute; unset means ".gc/store".  Excludes `config-ref'.
  (path       gascity-storage-binding-configuration-path
              (default 'unset))
  ;; String: an opaque reference the provider resolves within the city, for
  ;; every provider but SQLite; unset gives none.  Excludes `path'.
  (config-ref gascity-storage-binding-configuration-config-ref
              (default 'unset))
  ;; String: the http or https endpoint a remote beads workspace is served
  ;; from, without credentials, query or fragment; unset means the workspace
  ;; of `config-ref' is local.
  (url        gascity-storage-binding-configuration-url
              (default 'unset))
  ;; String: a reference to the credential for `url', never the credential:
  ;; "gasworks" (minted by the credential-provider command) or "env:NAME" (read
  ;; from the environment variable NAME); unset sends none.
  (auth       gascity-storage-binding-configuration-auth
              (default 'unset)))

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

(define (gascity-storage-binding-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-storage-binding-configuration>.  Raise an error when `path' and
`config-ref' are both set, when `url' lacks `config-ref', when `auth' lacks
`url', or when `auth' is not a credential reference."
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
              record provider)))
    (append
     (gascity-serialize-required-string "provider" provider)
     (gascity-serialize-maybe-string "path" path)
     (gascity-serialize-maybe-string "config_ref" config-ref)
     (gascity-serialize-maybe-string "url" url)
     (gascity-serialize-maybe-string "auth" auth))))

;; One `[beads.policies.NAME]' table: storage and retention defaults for a
;; named use of beads.  gc keeps policy names it does not know.
(define-record-type* <gascity-bead-policy-configuration>
  gascity-bead-policy-configuration
  make-gascity-bead-policy-configuration
  gascity-bead-policy-configuration?
  ;; String: the persistence tier, "history", "no_history" or "ephemeral";
  ;; unset leaves the tier to gc.
  (storage            gascity-bead-policy-configuration-storage
                      (default 'unset))
  ;; Duration string, with whole-day "d" units allowed ("7d", "1d12h"): delete
  ;; matching gc-owned beads this long after they closed; unset uses gc's
  ;; default for the policy, if it has one.
  (delete-after-close gascity-bead-policy-configuration-delete-after-close
                      (default 'unset)))

(define (gascity-bead-policy-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-bead-policy-configuration>.  Raise an error on an unknown storage
tier."
  (define record "gascity-bead-policy-configuration")
  (match-record config <gascity-bead-policy-configuration>
    (storage delete-after-close)
    (append
     (gascity-serialize-enum record "storage" storage
                             '("history" "no_history" "ephemeral"))
     (gascity-serialize-duration record "delete_after_close"
      delete-after-close #:days? #t #:sign 'positive))))

;; The `[session.k8s]' table: settings of the native Kubernetes session
;; provider.
(define-record-type* <gascity-k8s-configuration>
  gascity-k8s-configuration
  make-gascity-k8s-configuration
  gascity-k8s-configuration?
  ;; String: the namespace of the agent pods; unset means "gc".
  (namespace   gascity-k8s-configuration-namespace
               (default 'unset))
  ;; String: the container image of the agents; unset gives none.
  (image       gascity-k8s-configuration-image
               (default 'unset))
  ;; String: the kubeconfig context; unset means the current one.
  (context     gascity-k8s-configuration-context
               (default 'unset))
  ;; String: the pod CPU request; unset means "500m".
  (cpu-request gascity-k8s-configuration-cpu-request
               (default 'unset))
  ;; String: the pod memory request; unset means "1Gi".
  (mem-request gascity-k8s-configuration-mem-request
               (default 'unset))
  ;; String: the pod CPU limit; unset means "2".
  (cpu-limit   gascity-k8s-configuration-cpu-limit
               (default 'unset))
  ;; String: the pod memory limit; unset means "4Gi".
  (mem-limit   gascity-k8s-configuration-mem-limit
               (default 'unset))
  ;; Boolean: #t skips init container staging, for images built by
  ;; `gc build-image' with the city baked in; unset means #f.
  (prebaked?   gascity-k8s-configuration-prebaked?
               (default 'unset)))

(define (gascity-k8s-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-k8s-configuration>."
  (match-record config <gascity-k8s-configuration>
    (namespace image context cpu-request mem-request cpu-limit mem-limit
               prebaked?)
    (append
     (gascity-serialize-maybe-string "namespace" namespace)
     (gascity-serialize-maybe-string "image" image)
     (gascity-serialize-maybe-string "context" context)
     (gascity-serialize-maybe-string "cpu_request" cpu-request)
     (gascity-serialize-maybe-string "mem_request" mem-request)
     (gascity-serialize-maybe-string "cpu_limit" cpu-limit)
     (gascity-serialize-maybe-string "mem_limit" mem-limit)
     (gascity-serialize-maybe-boolean "prebaked" prebaked?))))

;; The `[session.acp]' table: settings of the ACP (Agent Client Protocol)
;; session provider.
(define-record-type* <gascity-acp-session-configuration>
  gascity-acp-session-configuration
  make-gascity-acp-session-configuration
  gascity-acp-session-configuration?
  ;; Duration string: how long to wait for the ACP handshake; unset means
  ;; "30s".
  (handshake-timeout   gascity-acp-session-configuration-handshake-timeout
                       (default 'unset))
  ;; Duration string: how long to wait for an agent to become idle before
  ;; sending a new prompt; unset means "60s".
  (nudge-busy-timeout  gascity-acp-session-configuration-nudge-busy-timeout
                       (default 'unset))
  ;; Integer: the number of output lines kept for peeking; unset means 1000.
  (output-buffer-lines gascity-acp-session-configuration-output-buffer-lines
                       (default 'unset))
  ;; Duration string: how long a stop waits after SIGTERM before SIGKILL;
  ;; unset means "5s".
  (stop-grace          gascity-acp-session-configuration-stop-grace
                       (default 'unset))
  ;; Duration string: how long an interrupt waits for the agent to end its
  ;; turn before falling back to SIGINT; unset means "10s".
  (cancel-timeout      gascity-acp-session-configuration-cancel-timeout
                       (default 'unset)))

(define (gascity-acp-session-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-acp-session-configuration>."
  (define record "gascity-acp-session-configuration")
  (match-record config <gascity-acp-session-configuration>
    (handshake-timeout nudge-busy-timeout output-buffer-lines stop-grace
                       cancel-timeout)
    (append
     (gascity-serialize-duration record "handshake_timeout"
      handshake-timeout)
     (gascity-serialize-duration record "nudge_busy_timeout"
      nudge-busy-timeout)
     (gascity-serialize-maybe-integer "output_buffer_lines"
                                      output-buffer-lines)
     (gascity-serialize-duration record "stop_grace"
      stop-grace)
     (gascity-serialize-duration record "cancel_timeout"
      cancel-timeout))))


;;;
;;; Pack leaf records.
;;;

(define-record-type* <gascity-pack-requirement-configuration>
  gascity-pack-requirement-configuration
  make-gascity-pack-requirement-configuration
  gascity-pack-requirement-configuration?
  (scope gascity-pack-requirement-configuration-scope)   ;string
  (agent gascity-pack-requirement-configuration-agent))  ;string

(define (gascity-pack-requirement-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-requirement-configuration>."
  (define record "gascity-pack-requirement-configuration")
  (match-record config <gascity-pack-requirement-configuration> (scope agent)
    (append
     (gascity-serialize-enum record "scope" scope '("city" "rig")
                             ;; gc: scope must be "city" or "rig".
                             #:allow-empty? #f)
     (gascity-serialize-required-string "agent" agent))))

;; The pack `[patches]' table holds only `[[patches.agent]]' entries; the
;; city `<gascity-patches-configuration>' is the richer container.
(define-record-type* <gascity-pack-patches-configuration>
  gascity-pack-patches-configuration
  make-gascity-pack-patches-configuration
  gascity-pack-patches-configuration?
  (agents gascity-pack-patches-configuration-agents
          (default 'unset)))

(define (gascity-pack-patches-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-patches-configuration>."
  (match-record config <gascity-pack-patches-configuration> (agents)
    (gascity-serialize-subtables "agent" agents
                                 gascity-agent-patch-configuration->toml)))

(define-record-type* <gascity-pack-global-configuration>
  gascity-pack-global-configuration
  make-gascity-pack-global-configuration
  gascity-pack-global-configuration?
  (session-live gascity-pack-global-configuration-session-live
                (default 'unset)))

(define (gascity-pack-global-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-global-configuration>."
  (match-record config <gascity-pack-global-configuration> (session-live)
    (gascity-serialize-list-of-strings "session_live" session-live)))

(define-record-type* <gascity-pack-runtime-entry-configuration>
  gascity-pack-runtime-entry-configuration
  make-gascity-pack-runtime-entry-configuration
  gascity-pack-runtime-entry-configuration?
  (command         gascity-pack-runtime-entry-configuration-command)  ;string
  (protocol        gascity-pack-runtime-entry-configuration-protocol
                   (default 'unset))
  (prompt-delivery gascity-pack-runtime-entry-configuration-prompt-delivery
                   (default 'unset)))

(define (gascity-pack-runtime-entry-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-runtime-entry-configuration>."
  (define record "gascity-pack-runtime-entry-configuration")
  (match-record config <gascity-pack-runtime-entry-configuration>
    (command protocol prompt-delivery)
    (append
     (gascity-serialize-required-string-or-gexp "command" command)
     (gascity-serialize-maybe-integer "protocol" protocol)
     (gascity-serialize-enum record "prompt_delivery" prompt-delivery
                             '("nudge-fallback")))))

(define-record-type* <gascity-pack-doctor-entry-configuration>
  gascity-pack-doctor-entry-configuration
  make-gascity-pack-doctor-entry-configuration
  gascity-pack-doctor-entry-configuration?
  (name        gascity-pack-doctor-entry-configuration-name)   ;string
  (script      gascity-pack-doctor-entry-configuration-script)  ;string
  (description gascity-pack-doctor-entry-configuration-description
               (default 'unset))
  (fix         gascity-pack-doctor-entry-configuration-fix
               (default 'unset))
  (warmup?     gascity-pack-doctor-entry-configuration-warmup?
               (default 'unset)))

(define (gascity-pack-doctor-entry-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-doctor-entry-configuration>."
  (match-record config <gascity-pack-doctor-entry-configuration>
    (name script description fix warmup?)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-required-string-or-gexp "script" script)
     (gascity-serialize-maybe-string "description" description)
     (gascity-serialize-string-or-gexp "fix" fix)
     (gascity-serialize-maybe-boolean "warmup" warmup?))))

(define-record-type* <gascity-pack-command-entry-configuration>
  gascity-pack-command-entry-configuration
  make-gascity-pack-command-entry-configuration
  gascity-pack-command-entry-configuration?
  (name             gascity-pack-command-entry-configuration-name)  ;string
  (description
   gascity-pack-command-entry-configuration-description) ;string
  (long-description
   gascity-pack-command-entry-configuration-long-description) ;string
  (script           gascity-pack-command-entry-configuration-script)) ;string

(define (gascity-pack-command-entry-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-command-entry-configuration>."
  (match-record config <gascity-pack-command-entry-configuration>
    (name description long-description script)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-string "description" description)
     (gascity-serialize-string "long_description" long-description)
     (gascity-serialize-required-string-or-gexp "script" script))))

;;; records.scm ends here
