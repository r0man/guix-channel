;;; gascity.scm --- Gas City service, root records and TOML documents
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
;;; The Gas City system service: the validation of its value, the activation
;;; and provision programs, the Shepherd services and the service type.  The
;;; records are in the modules below `(r0man guix services gascity records)';
;;; the supervisor, city and pack records and the `city.toml' and `pack.toml'
;;; document builders are in `(… records root)'.  This module re-exports them
;;; all, and the helpers of `(r0man guix services gascity fields)', so
;;; importing it alone gives a record field for every key of `city.toml' and
;;; `pack.toml'.
;;;
;;; Escape hatches for what the records do not cover:
;;;
;;;   - `extra-config', TOML IR nodes merged over the generated document: a
;;;     field at the same key replaces the generated one, tables merge;
;;;   - `extra-toml', a string or file-like appended verbatim, which can only
;;;     add whole new tables;
;;;   - `files' and `rig-files', `(destination . file-like)' pairs copied into
;;;     the city and rig directories at activation.
;;;
;;; Secrets must not appear literally in a record, the generated TOML,
;;; `files' or `environment-variables'; the document builders reject values
;;; that look like tokens.  Refer to them as `$VAR' and provide the values
;;; through `secrets-file'.
;;;
;;; Code:

(define-module (r0man guix services gascity)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services configuration)
  #:use-module ((gnu services) #:hide (delete))
  #:use-module (gnu services shepherd)
  #:use-module (gnu system accounts)
  #:use-module (gnu system shadow)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module (r0man guix packages task-management)
  #:use-module (r0man guix services gascity activation)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records)
  #:use-module (r0man guix services gascity records operations)
  #:use-module (r0man guix services gascity records services)
  #:use-module (r0man guix services gascity records root)
  #:use-module (r0man guix services gascity script)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-34)
  #:export (gascity-git-config-text
            gascity-symlink
            gascity-symlink?
            gascity-symlink-target
            gascity-service-config
            gascity-service-type
            gascity-supervisor-configurations
            gascity-supervisor-provision
            gascity-supervisor-shepherd-service-name
            gascity-supervisor-shepherd-services
            gascity-supervisor-profile
            gascity-supervisor-id-suffix
            gascity-supervisor-user
            gascity-supervisor-group
            gascity-supervisor-state-directory
            gascity-supervisor-home-directory
            gascity-supervisor-log-directory
            gascity-supervisor-gc-home
            gascity-supervisor-bind
            gascity-supervisor-port
            gascity-supervisor-secrets-file
            gascity-supervisor-dolt-user-name
            gascity-supervisor-dolt-user-email
            gascity-supervisor-dolt-config-file
            gascity-supervisor-dolt-settings
            gascity-supervisor-dolt-defaults
            gascity-supervisor-log-file
            gascity-supervisor-static-environment
            gascity-supervisor-environment
            gascity-city-directory
            gascity-city-site->toml-string
            gascity-supervisor-activation-program
            gascity-supervisor-activation-failure-file
            gascity-supervisor-activation-gexp
            gascity-supervisor-provision-program
            gascity-supervisor-provision-stamp-file
            gascity-supervisor-program
            gascity-supervisor-command
            gascity-supervisor-stop-command
            gascity-supervisor-stop
            gascity-supervisor-stop-all-action
            gascity-home-file-name
            gascity-state-home-file-name
            gascity-file-name-append
            gascity-file-name->gexp)
  #:re-export (%gascity-branch-characters
               <gascity-acp-session-configuration>
               <gascity-agent-configuration>
               <gascity-agent-defaults-configuration>
               <gascity-agent-override-configuration>
               <gascity-agent-patch-configuration>
               <gascity-api-configuration>
               <gascity-bead-policy-configuration>
               <gascity-beads-configuration>
               <gascity-chat-sessions-configuration>
               <gascity-city-configuration>
               <gascity-context-advisory-configuration>
               <gascity-context-advisory-tier-configuration>
               <gascity-convergence-configuration>
               <gascity-daemon-configuration>
               <gascity-doctor-configuration>
               <gascity-dolt-configuration>
               <gascity-dolt-maintenance-configuration>
               <gascity-events-configuration>
               <gascity-events-rotation-configuration>
               <gascity-extmsg-configuration>
               <gascity-extmsg-default-route-configuration>
               <gascity-formulas-configuration>
               <gascity-github-configuration>
               <gascity-github-pr-monitor-configuration>
               <gascity-github-pr-monitor-patch-configuration>
               <gascity-import-configuration>
               <gascity-k8s-configuration>
               <gascity-local-doctor-check-configuration>
               <gascity-mail-configuration>
               <gascity-maintenance-configuration>
               <gascity-model-pricing-configuration>
               <gascity-named-session-configuration>
               <gascity-named-session-patch-configuration>
               <gascity-option-choice-configuration>
               <gascity-order-override-configuration>
               <gascity-orders-configuration>
               <gascity-pack-command-entry-configuration>
               <gascity-pack-configuration>
               <gascity-pack-defaults-configuration>
               <gascity-pack-doctor-entry-configuration>
               <gascity-pack-global-configuration>
               <gascity-pack-patches-configuration>
               <gascity-pack-requirement-configuration>
               <gascity-pack-rig-defaults-configuration>
               <gascity-pack-runtime-entry-configuration>
               <gascity-patches-configuration>
               <gascity-pool-override-configuration>
               <gascity-pricing-tier-configuration>
               <gascity-provider-configuration>
               <gascity-provider-option-configuration>
               <gascity-provider-patch-configuration>
               <gascity-rig-configuration>
               <gascity-rig-patch-configuration>
               <gascity-runtime-file-name>
               <gascity-service-configuration>
               <gascity-service-process-configuration>
               <gascity-service-publication-configuration>
               <gascity-service-workflow-configuration>
               <gascity-session-configuration>
               <gascity-session-sleep-configuration>
               <gascity-storage-binding-configuration>
               <gascity-storage-classes-configuration>
               <gascity-storage-configuration>
               <gascity-supervisor-dolt-configuration>
               <gascity-upstream-configuration>
               <gascity-upstream-env-binding-configuration>
               <gascity-usage-configuration>
               <gascity-webhook-allow-public-configuration>
               <gascity-webhook-configuration>
               <gascity-webhook-jwt-policy-configuration>
               <gascity-webhook-policy-configuration>
               <gascity-webhook-rate-limit-configuration>
               <gascity-webhook-rate-limit-override-configuration>
               <gascity-webhook-rule-configuration>
               <gascity-webhook-verify-configuration>
               <gascity-workspace-configuration>
               alist-of-gascity-acp-session-configuration?
               alist-of-gascity-agent-configuration?
               alist-of-gascity-agent-defaults-configuration?
               alist-of-gascity-agent-override-configuration?
               alist-of-gascity-agent-patch-configuration?
               alist-of-gascity-api-configuration?
               alist-of-gascity-bead-policy-configuration?
               alist-of-gascity-beads-configuration?
               alist-of-gascity-chat-sessions-configuration?
               alist-of-gascity-city-configuration?
               alist-of-gascity-context-advisory-configuration?
               alist-of-gascity-context-advisory-tier-configuration?
               alist-of-gascity-convergence-configuration?
               alist-of-gascity-daemon-configuration?
               alist-of-gascity-doctor-configuration?
               alist-of-gascity-dolt-configuration?
               alist-of-gascity-dolt-maintenance-configuration?
               alist-of-gascity-events-configuration?
               alist-of-gascity-events-rotation-configuration?
               alist-of-gascity-extmsg-configuration?
               alist-of-gascity-extmsg-default-route-configuration?
               alist-of-gascity-formulas-configuration?
               alist-of-gascity-github-configuration?
               alist-of-gascity-github-pr-monitor-configuration?
               alist-of-gascity-github-pr-monitor-patch-configuration?
               alist-of-gascity-import-configuration?
               alist-of-gascity-k8s-configuration?
               alist-of-gascity-local-doctor-check-configuration?
               alist-of-gascity-mail-configuration?
               alist-of-gascity-maintenance-configuration?
               alist-of-gascity-model-pricing-configuration?
               alist-of-gascity-named-session-configuration?
               alist-of-gascity-named-session-patch-configuration?
               alist-of-gascity-option-choice-configuration?
               alist-of-gascity-order-override-configuration?
               alist-of-gascity-orders-configuration?
               alist-of-gascity-pack-command-entry-configuration?
               alist-of-gascity-pack-configuration?
               alist-of-gascity-pack-defaults-configuration?
               alist-of-gascity-pack-doctor-entry-configuration?
               alist-of-gascity-pack-global-configuration?
               alist-of-gascity-pack-patches-configuration?
               alist-of-gascity-pack-requirement-configuration?
               alist-of-gascity-pack-rig-defaults-configuration?
               alist-of-gascity-pack-runtime-entry-configuration?
               alist-of-gascity-patches-configuration?
               alist-of-gascity-pool-override-configuration?
               alist-of-gascity-pricing-tier-configuration?
               alist-of-gascity-provider-configuration?
               alist-of-gascity-provider-option-configuration?
               alist-of-gascity-provider-patch-configuration?
               alist-of-gascity-rig-configuration?
               alist-of-gascity-rig-patch-configuration?
               alist-of-gascity-service-configuration?
               alist-of-gascity-service-process-configuration?
               alist-of-gascity-service-publication-configuration?
               alist-of-gascity-service-workflow-configuration?
               alist-of-gascity-session-configuration?
               alist-of-gascity-session-sleep-configuration?
               alist-of-gascity-storage-binding-configuration?
               alist-of-gascity-storage-classes-configuration?
               alist-of-gascity-storage-configuration?
               alist-of-gascity-supervisor-settings-configuration?
               alist-of-gascity-upstream-configuration?
               alist-of-gascity-upstream-env-binding-configuration?
               alist-of-gascity-usage-configuration?
               alist-of-gascity-webhook-allow-public-configuration?
               alist-of-gascity-webhook-configuration?
               alist-of-gascity-webhook-jwt-policy-configuration?
               alist-of-gascity-webhook-policy-configuration?
               alist-of-gascity-webhook-rate-limit-configuration?
               alist-of-gascity-webhook-rate-limit-override-configuration?
               alist-of-gascity-webhook-rule-configuration?
               alist-of-gascity-webhook-verify-configuration?
               alist-of-gascity-workspace-configuration?
               define-gascity-enumeration
               define-gascity-record
               gascity-absolute-file-name?
               gascity-acp-session-configuration
               gascity-acp-session-configuration->toml
               gascity-acp-session-configuration-fields
               gascity-acp-session-configuration-handshake-timeout
               gascity-acp-session-configuration-nudge-busy-timeout
               gascity-acp-session-configuration-output-buffer-lines
               gascity-acp-session-configuration?
               gascity-agent-configuration
               gascity-agent-configuration->toml
               gascity-agent-configuration-append-fragments
               gascity-agent-configuration-args
               gascity-agent-configuration-assigned-work-defer-limit
               gascity-agent-configuration-attach?
               gascity-agent-configuration-auto-reclaim-stale-claims?
               gascity-agent-configuration-context-advisory
               gascity-agent-configuration-default-sling-formula
               gascity-agent-configuration-depends-on
               gascity-agent-configuration-description
               gascity-agent-configuration-dir
               gascity-agent-configuration-drain-timeout
               gascity-agent-configuration-emits-permission-warning
               gascity-agent-configuration-env
               gascity-agent-configuration-fields
               gascity-agent-configuration-hooks-installed?
               gascity-agent-configuration-idle-timeout
               gascity-agent-configuration-inject-assigned-skills
               gascity-agent-configuration-inject-fragments
               gascity-agent-configuration-install-agent-hooks
               gascity-agent-configuration-lifecycle
               gascity-agent-configuration-max-active-sessions
               gascity-agent-configuration-max-session-age
               gascity-agent-configuration-max-session-age-jitter
               gascity-agent-configuration-mcp
               gascity-agent-configuration-min-active-sessions
               gascity-agent-configuration-mouse-mode
               gascity-agent-configuration-name
               gascity-agent-configuration-namepool
               gascity-agent-configuration-nudge
               gascity-agent-configuration-on-boot
               gascity-agent-configuration-on-death
               gascity-agent-configuration-option-defaults
               gascity-agent-configuration-overlay-dir
               gascity-agent-configuration-pre-start
               gascity-agent-configuration-process-names
               gascity-agent-configuration-prompt-flag
               gascity-agent-configuration-prompt-mode
               gascity-agent-configuration-prompt-template
               gascity-agent-configuration-provider
               gascity-agent-configuration-ready-delay-ms
               gascity-agent-configuration-ready-prompt-prefix
               gascity-agent-configuration-resume-command
               gascity-agent-configuration-scale-check
               gascity-agent-configuration-scope
               gascity-agent-configuration-session
               gascity-agent-configuration-session-live
               gascity-agent-configuration-session-setup
               gascity-agent-configuration-session-setup-script
               gascity-agent-configuration-skills
               gascity-agent-configuration-sleep-after-idle
               gascity-agent-configuration-sling-query
               gascity-agent-configuration-start-command
               gascity-agent-configuration-suspended?
               gascity-agent-configuration-tmux-alias
               gascity-agent-configuration-upstream
               gascity-agent-configuration-wake-mode
               gascity-agent-configuration-work-dir
               gascity-agent-configuration-work-query
               gascity-agent-configuration?
               gascity-agent-defaults-configuration
               gascity-agent-defaults-configuration->toml
               gascity-agent-defaults-configuration-allow-env-override
               gascity-agent-defaults-configuration-allow-overlay
               gascity-agent-defaults-configuration-append-fragments
               gascity-agent-defaults-configuration-context-advisory
               gascity-agent-defaults-configuration-default-sling-formula
               gascity-agent-defaults-configuration-fields
               gascity-agent-defaults-configuration-mcp
               gascity-agent-defaults-configuration-model
               gascity-agent-defaults-configuration-provider
               gascity-agent-defaults-configuration-skills
               gascity-agent-defaults-configuration-upstream
               gascity-agent-defaults-configuration-wake-mode
               gascity-agent-defaults-configuration?
               gascity-agent-override-configuration
               gascity-agent-override-configuration->toml
               gascity-agent-override-configuration-agent
               gascity-agent-override-configuration-append-fragments
               gascity-agent-override-configuration-args
               gascity-agent-override-configuration-assigned-work-defer-limit
               gascity-agent-override-configuration-attach?
               gascity-agent-override-configuration-auto-reclaim-stale-claims?
               gascity-agent-override-configuration-context-advisory
               gascity-agent-override-configuration-default-sling-formula
               gascity-agent-override-configuration-depends-on
               gascity-agent-override-configuration-dir
               gascity-agent-override-configuration-env
               gascity-agent-override-configuration-env-remove
               gascity-agent-override-configuration-fields
               gascity-agent-override-configuration-hooks-installed?
               gascity-agent-override-configuration-idle-timeout
               gascity-agent-override-configuration-inject-assigned-skills
               gascity-agent-override-configuration-inject-fragments
               gascity-agent-override-configuration-inject-fragments-append
               gascity-agent-override-configuration-install-agent-hooks
               gascity-agent-override-configuration-install-agent-hooks-append
               gascity-agent-override-configuration-lifecycle
               gascity-agent-override-configuration-max-active-sessions
               gascity-agent-override-configuration-max-session-age
               gascity-agent-override-configuration-max-session-age-jitter
               gascity-agent-override-configuration-mcp
               gascity-agent-override-configuration-mcp-append
               gascity-agent-override-configuration-min-active-sessions
               gascity-agent-override-configuration-mouse-mode
               gascity-agent-override-configuration-nudge
               gascity-agent-override-configuration-option-defaults
               gascity-agent-override-configuration-overlay-dir
               gascity-agent-override-configuration-pool
               gascity-agent-override-configuration-pre-start
               gascity-agent-override-configuration-pre-start-append
               gascity-agent-override-configuration-prompt-template
               gascity-agent-override-configuration-provider
               gascity-agent-override-configuration-resume-command
               gascity-agent-override-configuration-scale-check
               gascity-agent-override-configuration-scope
               gascity-agent-override-configuration-session
               gascity-agent-override-configuration-session-live
               gascity-agent-override-configuration-session-live-append
               gascity-agent-override-configuration-session-setup
               gascity-agent-override-configuration-session-setup-append
               gascity-agent-override-configuration-session-setup-script
               gascity-agent-override-configuration-skills
               gascity-agent-override-configuration-skills-append
               gascity-agent-override-configuration-sleep-after-idle
               gascity-agent-override-configuration-start-command
               gascity-agent-override-configuration-suspended?
               gascity-agent-override-configuration-tmux-alias
               gascity-agent-override-configuration-upstream
               gascity-agent-override-configuration-wake-mode
               gascity-agent-override-configuration-work-dir
               gascity-agent-override-configuration?
               gascity-agent-patch-configuration
               gascity-agent-patch-configuration->toml
               gascity-agent-patch-configuration-append-fragments
               gascity-agent-patch-configuration-args
               gascity-agent-patch-configuration-assigned-work-defer-limit
               gascity-agent-patch-configuration-attach?
               gascity-agent-patch-configuration-auto-reclaim-stale-claims?
               gascity-agent-patch-configuration-context-advisory
               gascity-agent-patch-configuration-default-sling-formula
               gascity-agent-patch-configuration-depends-on
               gascity-agent-patch-configuration-dir
               gascity-agent-patch-configuration-env
               gascity-agent-patch-configuration-env-remove
               gascity-agent-patch-configuration-fields
               gascity-agent-patch-configuration-hooks-installed?
               gascity-agent-patch-configuration-idle-timeout
               gascity-agent-patch-configuration-inject-assigned-skills
               gascity-agent-patch-configuration-inject-fragments
               gascity-agent-patch-configuration-inject-fragments-append
               gascity-agent-patch-configuration-install-agent-hooks
               gascity-agent-patch-configuration-install-agent-hooks-append
               gascity-agent-patch-configuration-lifecycle
               gascity-agent-patch-configuration-max-active-sessions
               gascity-agent-patch-configuration-max-session-age
               gascity-agent-patch-configuration-max-session-age-jitter
               gascity-agent-patch-configuration-mcp
               gascity-agent-patch-configuration-mcp-append
               gascity-agent-patch-configuration-min-active-sessions
               gascity-agent-patch-configuration-mouse-mode
               gascity-agent-patch-configuration-name
               gascity-agent-patch-configuration-nudge
               gascity-agent-patch-configuration-option-defaults
               gascity-agent-patch-configuration-overlay-dir
               gascity-agent-patch-configuration-pool
               gascity-agent-patch-configuration-pre-start
               gascity-agent-patch-configuration-pre-start-append
               gascity-agent-patch-configuration-prompt-template
               gascity-agent-patch-configuration-provider
               gascity-agent-patch-configuration-resume-command
               gascity-agent-patch-configuration-rig
               gascity-agent-patch-configuration-scale-check
               gascity-agent-patch-configuration-scope
               gascity-agent-patch-configuration-session
               gascity-agent-patch-configuration-session-live
               gascity-agent-patch-configuration-session-live-append
               gascity-agent-patch-configuration-session-setup
               gascity-agent-patch-configuration-session-setup-append
               gascity-agent-patch-configuration-session-setup-script
               gascity-agent-patch-configuration-skills
               gascity-agent-patch-configuration-skills-append
               gascity-agent-patch-configuration-sleep-after-idle
               gascity-agent-patch-configuration-start-command
               gascity-agent-patch-configuration-suspended?
               gascity-agent-patch-configuration-tmux-alias
               gascity-agent-patch-configuration-upstream
               gascity-agent-patch-configuration-wake-mode
               gascity-agent-patch-configuration-work-dir
               gascity-agent-patch-configuration?
               gascity-api-configuration
               gascity-api-configuration->toml
               gascity-api-configuration-allow-mutations?
               gascity-api-configuration-bind
               gascity-api-configuration-fields
               gascity-api-configuration-port
               gascity-api-configuration-read-auth-required?
               gascity-api-configuration-read-auth-verify-key
               gascity-api-configuration-write-auth-allow-unverified?
               gascity-api-configuration-write-auth-required?
               gascity-api-configuration-write-auth-verify-key
               gascity-api-configuration?
               gascity-bead-policy-configuration
               gascity-bead-policy-configuration->toml
               gascity-bead-policy-configuration-delete-after-close
               gascity-bead-policy-configuration-fields
               gascity-bead-policy-configuration-storage
               gascity-bead-policy-configuration?
               gascity-beads-configuration
               gascity-beads-configuration->toml
               gascity-beads-configuration-backend
               gascity-beads-configuration-bd-compatibility
               gascity-beads-configuration-conditional-writes
               gascity-beads-configuration-event-hooks?
               gascity-beads-configuration-fields
               gascity-beads-configuration-guarded-release
               gascity-beads-configuration-policies
               gascity-beads-configuration-provider
               gascity-beads-configuration?
               gascity-blank?
               gascity-call-with-context
               gascity-chat-sessions-configuration
               gascity-chat-sessions-configuration->toml
               gascity-chat-sessions-configuration-fields
               gascity-chat-sessions-configuration-grace-period
               gascity-chat-sessions-configuration-idle-timeout
               gascity-chat-sessions-configuration?
               gascity-cities-toml-merge
               gascity-city->toml-document
               gascity-city->toml-string
               gascity-city-configuration
               gascity-city-configuration->toml
               gascity-city-configuration-agent-defaults
               gascity-city-configuration-agents
               gascity-city-configuration-api
               gascity-city-configuration-beads
               gascity-city-configuration-chat-sessions
               gascity-city-configuration-convergence
               gascity-city-configuration-daemon
               gascity-city-configuration-defaults
               gascity-city-configuration-directory
               gascity-city-configuration-doctor
               gascity-city-configuration-dolt
               gascity-city-configuration-enabled?
               gascity-city-configuration-events
               gascity-city-configuration-extmsg
               gascity-city-configuration-extra-config
               gascity-city-configuration-extra-toml
               gascity-city-configuration-fields
               gascity-city-configuration-files
               gascity-city-configuration-formulas
               gascity-city-configuration-genesis?
               gascity-city-configuration-github
               gascity-city-configuration-imports
               gascity-city-configuration-include
               gascity-city-configuration-install-packs?
               gascity-city-configuration-mail
               gascity-city-configuration-maintenance
               gascity-city-configuration-name
               gascity-city-configuration-named-sessions
               gascity-city-configuration-orders
               gascity-city-configuration-pack
               gascity-city-configuration-patches
               gascity-city-configuration-pricing
               gascity-city-configuration-providers
               gascity-city-configuration-register?
               gascity-city-configuration-rig-files
               gascity-city-configuration-rigs
               gascity-city-configuration-services
               gascity-city-configuration-session
               gascity-city-configuration-session-sleep
               gascity-city-configuration-soft-reload?
               gascity-city-configuration-storage
               gascity-city-configuration-upstreams
               gascity-city-configuration-usage
               gascity-city-configuration-webhook-policy
               gascity-city-configuration-webhooks
               gascity-city-configuration-workspace
               gascity-city-configuration?
               gascity-city-files
               gascity-context-advisory-configuration
               gascity-context-advisory-configuration->toml
               gascity-context-advisory-configuration-enabled?
               gascity-context-advisory-configuration-fields
               gascity-context-advisory-configuration-tiers
               gascity-context-advisory-configuration-window-tokens
               gascity-context-advisory-configuration?
               gascity-context-advisory-tier-configuration
               gascity-context-advisory-tier-configuration->toml
               gascity-context-advisory-tier-configuration-enabled?
               gascity-context-advisory-tier-configuration-fields
               gascity-context-advisory-tier-configuration-message
               gascity-context-advisory-tier-configuration-threshold
               gascity-context-advisory-tier-configuration?
               gascity-conventions
               gascity-convergence-configuration
               gascity-convergence-configuration->toml
               gascity-convergence-configuration-fields
               gascity-convergence-configuration-max-per-agent
               gascity-convergence-configuration-max-total
               gascity-convergence-configuration?
               gascity-daemon-configuration
               gascity-daemon-configuration->toml
               gascity-daemon-configuration-auto-prune-worker-dir?
               gascity-daemon-configuration-auto-reap-closed-bead-worktrees-dry-run?
               gascity-daemon-configuration-auto-reap-closed-bead-worktrees-min-age-minutes
               gascity-daemon-configuration-auto-reap-closed-bead-worktrees?
               gascity-daemon-configuration-auto-restart-on-drift?
               gascity-daemon-configuration-dolt-start-address-in-use-retry-window
               gascity-daemon-configuration-dolt-stop-timeout
               gascity-daemon-configuration-drift-drain-timeout
               gascity-daemon-configuration-fields
               gascity-daemon-configuration-formula-v2
               gascity-daemon-configuration-graph-workflows?
               gascity-daemon-configuration-max-restarts
               gascity-daemon-configuration-max-wakes-per-tick
               gascity-daemon-configuration-nudge-dispatcher
               gascity-daemon-configuration-observe-paths
               gascity-daemon-configuration-patrol-interval
               gascity-daemon-configuration-probe-concurrency
               gascity-daemon-configuration-restart-window
               gascity-daemon-configuration-session-circuit-breaker-max-restarts
               gascity-daemon-configuration-session-circuit-breaker-reset-after
               gascity-daemon-configuration-session-circuit-breaker-window
               gascity-daemon-configuration-session-circuit-breaker?
               gascity-daemon-configuration-shutdown-timeout
               gascity-daemon-configuration-start-ready-timeout
               gascity-daemon-configuration-tick-debounce
               gascity-daemon-configuration-wisp-gc-interval
               gascity-daemon-configuration-wisp-ttl
               gascity-daemon-configuration?
               gascity-dns-label?
               gascity-doctor-configuration
               gascity-doctor-configuration->toml
               gascity-doctor-configuration-checks
               gascity-doctor-configuration-fields
               gascity-doctor-configuration-nested-worktree-prune?
               gascity-doctor-configuration-worktree-rig-error-size
               gascity-doctor-configuration-worktree-rig-warn-size
               gascity-doctor-configuration?
               gascity-document->string
               gascity-dolt-configuration
               gascity-dolt-configuration->toml
               gascity-dolt-configuration-archive-level
               gascity-dolt-configuration-auto-gc-enabled?
               gascity-dolt-configuration-dolt-lock-release-timeout
               gascity-dolt-configuration-fields
               gascity-dolt-configuration-host
               gascity-dolt-configuration-max-connections
               gascity-dolt-configuration-port
               gascity-dolt-configuration-read-timeout-millis
               gascity-dolt-configuration-wait-timeout-seconds
               gascity-dolt-configuration-write-timeout-millis
               gascity-dolt-configuration?
               gascity-dolt-maintenance-configuration
               gascity-dolt-maintenance-configuration->toml
               gascity-dolt-maintenance-configuration-alert-to
               gascity-dolt-maintenance-configuration-enabled?
               gascity-dolt-maintenance-configuration-fields
               gascity-dolt-maintenance-configuration-gc-timeout
               gascity-dolt-maintenance-configuration-interval
               gascity-dolt-maintenance-configuration?
               gascity-duration-serializer
               gascity-empty-serializer
               gascity-enum-list-serializer
               gascity-enum-serializer
               gascity-environment-variable-name-serializer
               gascity-events-configuration
               gascity-events-configuration->toml
               gascity-events-configuration-fields
               gascity-events-configuration-provider
               gascity-events-configuration-rotation
               gascity-events-configuration?
               gascity-events-rotation-configuration
               gascity-events-rotation-configuration->toml
               gascity-events-rotation-configuration-archive-retain-age
               gascity-events-rotation-configuration-check-interval-records
               gascity-events-rotation-configuration-check-interval-seconds
               gascity-events-rotation-configuration-enabled?
               gascity-events-rotation-configuration-fields
               gascity-events-rotation-configuration-max-size-bytes
               gascity-events-rotation-configuration?
               gascity-extmsg-configuration
               gascity-extmsg-configuration->toml
               gascity-extmsg-configuration-default-routes
               gascity-extmsg-configuration-fields
               gascity-extmsg-configuration?
               gascity-extmsg-default-route-configuration
               gascity-extmsg-default-route-configuration->toml
               gascity-extmsg-default-route-configuration-account-id
               gascity-extmsg-default-route-configuration-agent
               gascity-extmsg-default-route-configuration-fields
               gascity-extmsg-default-route-configuration-provider
               gascity-extmsg-default-route-configuration?
               gascity-field-serializer
               gascity-find-duplicates
               gascity-formulas-configuration
               gascity-formulas-configuration->toml
               gascity-formulas-configuration-fields
               gascity-formulas-configuration?
               gascity-gc-init-supports?
               gascity-github-configuration
               gascity-github-configuration->toml
               gascity-github-configuration-fields
               gascity-github-configuration-pr-monitors
               gascity-github-configuration?
               gascity-github-pr-monitor-configuration
               gascity-github-pr-monitor-configuration->toml
               gascity-github-pr-monitor-configuration-base-branches
               gascity-github-pr-monitor-configuration-fields
               gascity-github-pr-monitor-configuration-merge-queue
               gascity-github-pr-monitor-configuration-name
               gascity-github-pr-monitor-configuration-notify
               gascity-github-pr-monitor-configuration-owner
               gascity-github-pr-monitor-configuration-poll-interval
               gascity-github-pr-monitor-configuration-repair-route
               gascity-github-pr-monitor-configuration-repair-workflow
               gascity-github-pr-monitor-configuration-repo
               gascity-github-pr-monitor-configuration-rig
               gascity-github-pr-monitor-configuration-webhook-secret-env
               gascity-github-pr-monitor-configuration-webhook-secret-key
               gascity-github-pr-monitor-configuration?
               gascity-github-pr-monitor-patch-configuration
               gascity-github-pr-monitor-patch-configuration->toml
               gascity-github-pr-monitor-patch-configuration-base-branches
               gascity-github-pr-monitor-patch-configuration-fields
               gascity-github-pr-monitor-patch-configuration-merge-queue
               gascity-github-pr-monitor-patch-configuration-name
               gascity-github-pr-monitor-patch-configuration-notify
               gascity-github-pr-monitor-patch-configuration-notify-append
               gascity-github-pr-monitor-patch-configuration-owner
               gascity-github-pr-monitor-patch-configuration-poll-interval
               gascity-github-pr-monitor-patch-configuration-repair-route
               gascity-github-pr-monitor-patch-configuration-repair-workflow
               gascity-github-pr-monitor-patch-configuration-repo
               gascity-github-pr-monitor-patch-configuration-rig
               gascity-github-pr-monitor-patch-configuration-webhook-secret-env
               gascity-github-pr-monitor-patch-configuration-webhook-secret-key
               gascity-github-pr-monitor-patch-configuration?
               gascity-identifier?
               gascity-import-configuration
               gascity-import-configuration->toml
               gascity-import-configuration-fields
               gascity-import-configuration-source
               gascity-import-configuration-version
               gascity-import-configuration?
               gascity-integer-serializer
               gascity-k8s-configuration
               gascity-k8s-configuration->toml
               gascity-k8s-configuration-context
               gascity-k8s-configuration-cpu-limit
               gascity-k8s-configuration-cpu-request
               gascity-k8s-configuration-fields
               gascity-k8s-configuration-image
               gascity-k8s-configuration-mem-limit
               gascity-k8s-configuration-mem-request
               gascity-k8s-configuration-namespace
               gascity-k8s-configuration-prebaked?
               gascity-k8s-configuration?
               gascity-key-description
               gascity-local-doctor-check-configuration
               gascity-local-doctor-check-configuration->toml
               gascity-local-doctor-check-configuration-description
               gascity-local-doctor-check-configuration-fields
               gascity-local-doctor-check-configuration-fix
               gascity-local-doctor-check-configuration-name
               gascity-local-doctor-check-configuration-script
               gascity-local-doctor-check-configuration?
               gascity-mail-configuration
               gascity-mail-configuration->toml
               gascity-mail-configuration-fields
               gascity-mail-configuration-provider
               gascity-mail-configuration-retention-ttl
               gascity-mail-configuration?
               gascity-maintenance-configuration
               gascity-maintenance-configuration->toml
               gascity-maintenance-configuration-dolt
               gascity-maintenance-configuration-fields
               gascity-maintenance-configuration?
               gascity-merge-extra-config
               gascity-model-pricing-configuration
               gascity-model-pricing-configuration->toml
               gascity-model-pricing-configuration-fields
               gascity-model-pricing-configuration-last-verified
               gascity-model-pricing-configuration-model
               gascity-model-pricing-configuration-provider
               gascity-model-pricing-configuration-tier
               gascity-model-pricing-configuration?
               gascity-name?
               gascity-named-session-configuration
               gascity-named-session-configuration->toml
               gascity-named-session-configuration-dir
               gascity-named-session-configuration-fields
               gascity-named-session-configuration-mode
               gascity-named-session-configuration-name
               gascity-named-session-configuration-scope
               gascity-named-session-configuration-template
               gascity-named-session-configuration?
               gascity-named-session-patch-configuration
               gascity-named-session-patch-configuration->toml
               gascity-named-session-patch-configuration-dir
               gascity-named-session-patch-configuration-fields
               gascity-named-session-patch-configuration-mode
               gascity-named-session-patch-configuration-name
               gascity-named-session-patch-configuration-template
               gascity-named-session-patch-configuration?
               gascity-option-choice-configuration
               gascity-option-choice-configuration->toml
               gascity-option-choice-configuration-fields
               gascity-option-choice-configuration-flag-aliases
               gascity-option-choice-configuration-flag-args
               gascity-option-choice-configuration-label
               gascity-option-choice-configuration-value
               gascity-option-choice-configuration?
               gascity-order-override-configuration
               gascity-order-override-configuration->toml
               gascity-order-override-configuration-check
               gascity-order-override-configuration-check-timeout
               gascity-order-override-configuration-enabled?
               gascity-order-override-configuration-env
               gascity-order-override-configuration-fields
               gascity-order-override-configuration-gate
               gascity-order-override-configuration-idempotent?
               gascity-order-override-configuration-interval
               gascity-order-override-configuration-name
               gascity-order-override-configuration-on
               gascity-order-override-configuration-pool
               gascity-order-override-configuration-rig
               gascity-order-override-configuration-schedule
               gascity-order-override-configuration-timeout
               gascity-order-override-configuration-trigger
               gascity-order-override-configuration?
               gascity-orders-configuration
               gascity-orders-configuration->toml
               gascity-orders-configuration-fields
               gascity-orders-configuration-max-dispatches-per-tick
               gascity-orders-configuration-max-timeout
               gascity-orders-configuration-overrides
               gascity-orders-configuration-skip
               gascity-orders-configuration?
               gascity-pack->toml-document
               gascity-pack->toml-string
               gascity-pack-agent-documents
               gascity-pack-agent-files?
               gascity-pack-command-entry-configuration
               gascity-pack-command-entry-configuration->toml
               gascity-pack-command-entry-configuration-description
               gascity-pack-command-entry-configuration-fields
               gascity-pack-command-entry-configuration-long-description
               gascity-pack-command-entry-configuration-name
               gascity-pack-command-entry-configuration-script
               gascity-pack-command-entry-configuration?
               gascity-pack-configuration
               gascity-pack-configuration->toml
               gascity-pack-configuration-agent-defaults
               gascity-pack-configuration-agents
               gascity-pack-configuration-commands
               gascity-pack-configuration-description
               gascity-pack-configuration-doctor
               gascity-pack-configuration-fields
               gascity-pack-configuration-global
               gascity-pack-configuration-imports
               gascity-pack-configuration-includes
               gascity-pack-configuration-name
               gascity-pack-configuration-named-sessions
               gascity-pack-configuration-patches
               gascity-pack-configuration-pricing
               gascity-pack-configuration-providers
               gascity-pack-configuration-requires
               gascity-pack-configuration-requires-gc
               gascity-pack-configuration-runtimes
               gascity-pack-configuration-schema
               gascity-pack-configuration-services
               gascity-pack-configuration-upstreams
               gascity-pack-configuration-version
               gascity-pack-configuration-webhooks
               gascity-pack-configuration?
               gascity-pack-defaults-configuration
               gascity-pack-defaults-configuration->toml
               gascity-pack-defaults-configuration-fields
               gascity-pack-defaults-configuration-rig
               gascity-pack-defaults-configuration?
               gascity-pack-doctor-entry-configuration
               gascity-pack-doctor-entry-configuration->toml
               gascity-pack-doctor-entry-configuration-description
               gascity-pack-doctor-entry-configuration-fields
               gascity-pack-doctor-entry-configuration-fix
               gascity-pack-doctor-entry-configuration-name
               gascity-pack-doctor-entry-configuration-script
               gascity-pack-doctor-entry-configuration-warmup?
               gascity-pack-doctor-entry-configuration?
               gascity-pack-global-configuration
               gascity-pack-global-configuration->toml
               gascity-pack-global-configuration-fields
               gascity-pack-global-configuration-session-live
               gascity-pack-global-configuration?
               gascity-pack-patches-configuration
               gascity-pack-patches-configuration->toml
               gascity-pack-patches-configuration-agents
               gascity-pack-patches-configuration-fields
               gascity-pack-patches-configuration?
               gascity-pack-requirement-configuration
               gascity-pack-requirement-configuration->toml
               gascity-pack-requirement-configuration-agent
               gascity-pack-requirement-configuration-fields
               gascity-pack-requirement-configuration-scope
               gascity-pack-requirement-configuration?
               gascity-pack-rig-defaults-configuration
               gascity-pack-rig-defaults-configuration->toml
               gascity-pack-rig-defaults-configuration-fields
               gascity-pack-rig-defaults-configuration-imports
               gascity-pack-rig-defaults-configuration?
               gascity-pack-runtime-entry-configuration
               gascity-pack-runtime-entry-configuration->toml
               gascity-pack-runtime-entry-configuration-command
               gascity-pack-runtime-entry-configuration-fields
               gascity-pack-runtime-entry-configuration-prompt-delivery
               gascity-pack-runtime-entry-configuration-protocol
               gascity-pack-runtime-entry-configuration?
               gascity-parse-duration
               gascity-parse-duration-with-days
               gascity-patches-configuration
               gascity-patches-configuration->toml
               gascity-patches-configuration-agents
               gascity-patches-configuration-fields
               gascity-patches-configuration-github-pr-monitors
               gascity-patches-configuration-named-sessions
               gascity-patches-configuration-providers
               gascity-patches-configuration-rigs
               gascity-patches-configuration?
               gascity-pool-override-configuration
               gascity-pool-override-configuration->toml
               gascity-pool-override-configuration-check
               gascity-pool-override-configuration-drain-timeout
               gascity-pool-override-configuration-fields
               gascity-pool-override-configuration-max
               gascity-pool-override-configuration-min
               gascity-pool-override-configuration-on-boot
               gascity-pool-override-configuration-on-death
               gascity-pool-override-configuration?
               gascity-pricing-tier-configuration
               gascity-pricing-tier-configuration->toml
               gascity-pricing-tier-configuration-cache-creation-usd-per-1m
               gascity-pricing-tier-configuration-cache-read-usd-per-1m
               gascity-pricing-tier-configuration-completion-usd-per-1m
               gascity-pricing-tier-configuration-fields
               gascity-pricing-tier-configuration-prompt-usd-per-1m
               gascity-pricing-tier-configuration?
               gascity-provider-configuration
               gascity-provider-configuration->toml
               gascity-provider-configuration-accept-startup-dialogs?
               gascity-provider-configuration-acp-args
               gascity-provider-configuration-acp-command
               gascity-provider-configuration-args
               gascity-provider-configuration-args-append
               gascity-provider-configuration-base
               gascity-provider-configuration-command
               gascity-provider-configuration-display-name
               gascity-provider-configuration-emits-permission-warning
               gascity-provider-configuration-env
               gascity-provider-configuration-fields
               gascity-provider-configuration-fork-flag
               gascity-provider-configuration-instructions-file
               gascity-provider-configuration-option-defaults
               gascity-provider-configuration-options-schema
               gascity-provider-configuration-options-schema-merge
               gascity-provider-configuration-path-check
               gascity-provider-configuration-permission-modes
               gascity-provider-configuration-print-args
               gascity-provider-configuration-process-names
               gascity-provider-configuration-prompt-flag
               gascity-provider-configuration-prompt-mode
               gascity-provider-configuration-ready-delay-ms
               gascity-provider-configuration-ready-prompt-prefix
               gascity-provider-configuration-resume-command
               gascity-provider-configuration-resume-flag
               gascity-provider-configuration-resume-style
               gascity-provider-configuration-session-id-flag
               gascity-provider-configuration-supports-acp?
               gascity-provider-configuration-supports-hooks?
               gascity-provider-configuration-title-model
               gascity-provider-configuration-upstream-env
               gascity-provider-configuration?
               gascity-provider-option-configuration
               gascity-provider-option-configuration->toml
               gascity-provider-option-configuration-choices
               gascity-provider-option-configuration-default
               gascity-provider-option-configuration-fields
               gascity-provider-option-configuration-flag-template
               gascity-provider-option-configuration-key
               gascity-provider-option-configuration-label
               gascity-provider-option-configuration-omit?
               gascity-provider-option-configuration-type
               gascity-provider-option-configuration?
               gascity-provider-patch-configuration
               gascity-provider-patch-configuration->toml
               gascity-provider-patch-configuration-accept-startup-dialogs?
               gascity-provider-patch-configuration-acp-args
               gascity-provider-patch-configuration-acp-command
               gascity-provider-patch-configuration-args
               gascity-provider-patch-configuration-args-append
               gascity-provider-patch-configuration-base
               gascity-provider-patch-configuration-command
               gascity-provider-patch-configuration-env
               gascity-provider-patch-configuration-env-remove
               gascity-provider-patch-configuration-fields
               gascity-provider-patch-configuration-name
               gascity-provider-patch-configuration-options-schema-merge
               gascity-provider-patch-configuration-prompt-flag
               gascity-provider-patch-configuration-prompt-mode
               gascity-provider-patch-configuration-ready-delay-ms
               gascity-provider-patch-configuration-replace?
               gascity-provider-patch-configuration?
               gascity-rig-configuration
               gascity-rig-configuration->city-toml
               gascity-rig-configuration->toml
               gascity-rig-configuration-default-branch
               gascity-rig-configuration-default-sling-target
               gascity-rig-configuration-default-sling-targets
               gascity-rig-configuration-dolt-host
               gascity-rig-configuration-dolt-port
               gascity-rig-configuration-fields
               gascity-rig-configuration-formula-vars
               gascity-rig-configuration-formulas-dir
               gascity-rig-configuration-imports
               gascity-rig-configuration-includes
               gascity-rig-configuration-max-active-sessions
               gascity-rig-configuration-name
               gascity-rig-configuration-overrides
               gascity-rig-configuration-patches
               gascity-rig-configuration-path
               gascity-rig-configuration-prefix
               gascity-rig-configuration-session-sleep
               gascity-rig-configuration-suspended-on-start?
               gascity-rig-configuration-suspended?
               gascity-rig-configuration?
               gascity-rig-patch-configuration
               gascity-rig-patch-configuration->toml
               gascity-rig-patch-configuration-default-branch
               gascity-rig-patch-configuration-fields
               gascity-rig-patch-configuration-formula-vars
               gascity-rig-patch-configuration-name
               gascity-rig-patch-configuration-path
               gascity-rig-patch-configuration-prefix
               gascity-rig-patch-configuration-suspended-on-start?
               gascity-rig-patch-configuration-suspended?
               gascity-rig-patch-configuration?
               gascity-runtime-file-name-base
               gascity-runtime-file-name-suffix
               gascity-runtime-file-name?
               gascity-sanitize-and-validate
               gascity-secret-value?
               gascity-serialize-alist-of-gascity-acp-session-configuration
               gascity-serialize-alist-of-gascity-agent-configuration
               gascity-serialize-alist-of-gascity-agent-defaults-configuration
               gascity-serialize-alist-of-gascity-agent-override-configuration
               gascity-serialize-alist-of-gascity-agent-patch-configuration
               gascity-serialize-alist-of-gascity-api-configuration
               gascity-serialize-alist-of-gascity-bead-policy-configuration
               gascity-serialize-alist-of-gascity-beads-configuration
               gascity-serialize-alist-of-gascity-chat-sessions-configuration
               gascity-serialize-alist-of-gascity-city-configuration
               gascity-serialize-alist-of-gascity-context-advisory-configuration
               gascity-serialize-alist-of-gascity-context-advisory-tier-configuration
               gascity-serialize-alist-of-gascity-convergence-configuration
               gascity-serialize-alist-of-gascity-daemon-configuration
               gascity-serialize-alist-of-gascity-doctor-configuration
               gascity-serialize-alist-of-gascity-dolt-configuration
               gascity-serialize-alist-of-gascity-dolt-maintenance-configuration
               gascity-serialize-alist-of-gascity-events-configuration
               gascity-serialize-alist-of-gascity-events-rotation-configuration
               gascity-serialize-alist-of-gascity-extmsg-configuration
               gascity-serialize-alist-of-gascity-extmsg-default-route-configuration
               gascity-serialize-alist-of-gascity-formulas-configuration
               gascity-serialize-alist-of-gascity-github-configuration
               gascity-serialize-alist-of-gascity-github-pr-monitor-configuration
               gascity-serialize-alist-of-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-alist-of-gascity-import-configuration
               gascity-serialize-alist-of-gascity-k8s-configuration
               gascity-serialize-alist-of-gascity-local-doctor-check-configuration
               gascity-serialize-alist-of-gascity-mail-configuration
               gascity-serialize-alist-of-gascity-maintenance-configuration
               gascity-serialize-alist-of-gascity-model-pricing-configuration
               gascity-serialize-alist-of-gascity-named-session-configuration
               gascity-serialize-alist-of-gascity-named-session-patch-configuration
               gascity-serialize-alist-of-gascity-option-choice-configuration
               gascity-serialize-alist-of-gascity-order-override-configuration
               gascity-serialize-alist-of-gascity-orders-configuration
               gascity-serialize-alist-of-gascity-pack-command-entry-configuration
               gascity-serialize-alist-of-gascity-pack-configuration
               gascity-serialize-alist-of-gascity-pack-defaults-configuration
               gascity-serialize-alist-of-gascity-pack-doctor-entry-configuration
               gascity-serialize-alist-of-gascity-pack-global-configuration
               gascity-serialize-alist-of-gascity-pack-patches-configuration
               gascity-serialize-alist-of-gascity-pack-requirement-configuration
               gascity-serialize-alist-of-gascity-pack-rig-defaults-configuration
               gascity-serialize-alist-of-gascity-pack-runtime-entry-configuration
               gascity-serialize-alist-of-gascity-patches-configuration
               gascity-serialize-alist-of-gascity-pool-override-configuration
               gascity-serialize-alist-of-gascity-pricing-tier-configuration
               gascity-serialize-alist-of-gascity-provider-configuration
               gascity-serialize-alist-of-gascity-provider-option-configuration
               gascity-serialize-alist-of-gascity-provider-patch-configuration
               gascity-serialize-alist-of-gascity-rig-configuration
               gascity-serialize-alist-of-gascity-rig-patch-configuration
               gascity-serialize-alist-of-gascity-service-configuration
               gascity-serialize-alist-of-gascity-service-process-configuration
               gascity-serialize-alist-of-gascity-service-publication-configuration
               gascity-serialize-alist-of-gascity-service-workflow-configuration
               gascity-serialize-alist-of-gascity-session-configuration
               gascity-serialize-alist-of-gascity-session-sleep-configuration
               gascity-serialize-alist-of-gascity-storage-binding-configuration
               gascity-serialize-alist-of-gascity-storage-classes-configuration
               gascity-serialize-alist-of-gascity-storage-configuration
               gascity-serialize-alist-of-gascity-supervisor-settings-configuration
               gascity-serialize-alist-of-gascity-upstream-configuration
               gascity-serialize-alist-of-gascity-upstream-env-binding-configuration
               gascity-serialize-alist-of-gascity-usage-configuration
               gascity-serialize-alist-of-gascity-webhook-allow-public-configuration
               gascity-serialize-alist-of-gascity-webhook-configuration
               gascity-serialize-alist-of-gascity-webhook-jwt-policy-configuration
               gascity-serialize-alist-of-gascity-webhook-policy-configuration
               gascity-serialize-alist-of-gascity-webhook-rate-limit-configuration
               gascity-serialize-alist-of-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-alist-of-gascity-webhook-rule-configuration
               gascity-serialize-alist-of-gascity-webhook-verify-configuration
               gascity-serialize-alist-of-gascity-workspace-configuration
               gascity-serialize-alist-subtables
               gascity-serialize-boolean
               gascity-serialize-gascity-acp-session-configuration
               gascity-serialize-gascity-agent-configuration
               gascity-serialize-gascity-agent-defaults-configuration
               gascity-serialize-gascity-agent-override-configuration
               gascity-serialize-gascity-agent-patch-configuration
               gascity-serialize-gascity-api-configuration
               gascity-serialize-gascity-bead-policy-configuration
               gascity-serialize-gascity-beads-configuration
               gascity-serialize-gascity-chat-sessions-configuration
               gascity-serialize-gascity-city-configuration
               gascity-serialize-gascity-context-advisory-configuration
               gascity-serialize-gascity-context-advisory-tier-configuration
               gascity-serialize-gascity-convergence-configuration
               gascity-serialize-gascity-daemon-configuration
               gascity-serialize-gascity-doctor-configuration
               gascity-serialize-gascity-dolt-configuration
               gascity-serialize-gascity-dolt-maintenance-configuration
               gascity-serialize-gascity-events-configuration
               gascity-serialize-gascity-events-rotation-configuration
               gascity-serialize-gascity-extmsg-configuration
               gascity-serialize-gascity-extmsg-default-route-configuration
               gascity-serialize-gascity-formulas-configuration
               gascity-serialize-gascity-github-configuration
               gascity-serialize-gascity-github-pr-monitor-configuration
               gascity-serialize-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-gascity-import-configuration
               gascity-serialize-gascity-k8s-configuration
               gascity-serialize-gascity-local-doctor-check-configuration
               gascity-serialize-gascity-mail-configuration
               gascity-serialize-gascity-maintenance-configuration
               gascity-serialize-gascity-model-pricing-configuration
               gascity-serialize-gascity-named-session-configuration
               gascity-serialize-gascity-named-session-patch-configuration
               gascity-serialize-gascity-option-choice-configuration
               gascity-serialize-gascity-order-override-configuration
               gascity-serialize-gascity-orders-configuration
               gascity-serialize-gascity-pack-command-entry-configuration
               gascity-serialize-gascity-pack-configuration
               gascity-serialize-gascity-pack-defaults-configuration
               gascity-serialize-gascity-pack-doctor-entry-configuration
               gascity-serialize-gascity-pack-global-configuration
               gascity-serialize-gascity-pack-patches-configuration
               gascity-serialize-gascity-pack-requirement-configuration
               gascity-serialize-gascity-pack-rig-defaults-configuration
               gascity-serialize-gascity-pack-runtime-entry-configuration
               gascity-serialize-gascity-patches-configuration
               gascity-serialize-gascity-pool-override-configuration
               gascity-serialize-gascity-pricing-tier-configuration
               gascity-serialize-gascity-provider-configuration
               gascity-serialize-gascity-provider-option-configuration
               gascity-serialize-gascity-provider-patch-configuration
               gascity-serialize-gascity-rig-configuration
               gascity-serialize-gascity-rig-patch-configuration
               gascity-serialize-gascity-service-configuration
               gascity-serialize-gascity-service-process-configuration
               gascity-serialize-gascity-service-publication-configuration
               gascity-serialize-gascity-service-workflow-configuration
               gascity-serialize-gascity-session-configuration
               gascity-serialize-gascity-session-sleep-configuration
               gascity-serialize-gascity-storage-binding-configuration
               gascity-serialize-gascity-storage-classes-configuration
               gascity-serialize-gascity-storage-configuration
               gascity-serialize-gascity-supervisor-settings-configuration
               gascity-serialize-gascity-upstream-configuration
               gascity-serialize-gascity-upstream-env-binding-configuration
               gascity-serialize-gascity-usage-configuration
               gascity-serialize-gascity-webhook-allow-public-configuration
               gascity-serialize-gascity-webhook-configuration
               gascity-serialize-gascity-webhook-jwt-policy-configuration
               gascity-serialize-gascity-webhook-policy-configuration
               gascity-serialize-gascity-webhook-rate-limit-configuration
               gascity-serialize-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-gascity-webhook-rule-configuration
               gascity-serialize-gascity-webhook-verify-configuration
               gascity-serialize-gascity-workspace-configuration
               gascity-serialize-integer
               gascity-serialize-list-of-gascity-acp-session-configuration
               gascity-serialize-list-of-gascity-agent-configuration
               gascity-serialize-list-of-gascity-agent-defaults-configuration
               gascity-serialize-list-of-gascity-agent-override-configuration
               gascity-serialize-list-of-gascity-agent-patch-configuration
               gascity-serialize-list-of-gascity-api-configuration
               gascity-serialize-list-of-gascity-bead-policy-configuration
               gascity-serialize-list-of-gascity-beads-configuration
               gascity-serialize-list-of-gascity-chat-sessions-configuration
               gascity-serialize-list-of-gascity-city-configuration
               gascity-serialize-list-of-gascity-context-advisory-configuration
               gascity-serialize-list-of-gascity-context-advisory-tier-configuration
               gascity-serialize-list-of-gascity-convergence-configuration
               gascity-serialize-list-of-gascity-daemon-configuration
               gascity-serialize-list-of-gascity-doctor-configuration
               gascity-serialize-list-of-gascity-dolt-configuration
               gascity-serialize-list-of-gascity-dolt-maintenance-configuration
               gascity-serialize-list-of-gascity-events-configuration
               gascity-serialize-list-of-gascity-events-rotation-configuration
               gascity-serialize-list-of-gascity-extmsg-configuration
               gascity-serialize-list-of-gascity-extmsg-default-route-configuration
               gascity-serialize-list-of-gascity-formulas-configuration
               gascity-serialize-list-of-gascity-github-configuration
               gascity-serialize-list-of-gascity-github-pr-monitor-configuration
               gascity-serialize-list-of-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-list-of-gascity-import-configuration
               gascity-serialize-list-of-gascity-k8s-configuration
               gascity-serialize-list-of-gascity-local-doctor-check-configuration
               gascity-serialize-list-of-gascity-mail-configuration
               gascity-serialize-list-of-gascity-maintenance-configuration
               gascity-serialize-list-of-gascity-model-pricing-configuration
               gascity-serialize-list-of-gascity-named-session-configuration
               gascity-serialize-list-of-gascity-named-session-patch-configuration
               gascity-serialize-list-of-gascity-option-choice-configuration
               gascity-serialize-list-of-gascity-order-override-configuration
               gascity-serialize-list-of-gascity-orders-configuration
               gascity-serialize-list-of-gascity-pack-command-entry-configuration
               gascity-serialize-list-of-gascity-pack-configuration
               gascity-serialize-list-of-gascity-pack-defaults-configuration
               gascity-serialize-list-of-gascity-pack-doctor-entry-configuration
               gascity-serialize-list-of-gascity-pack-global-configuration
               gascity-serialize-list-of-gascity-pack-patches-configuration
               gascity-serialize-list-of-gascity-pack-requirement-configuration
               gascity-serialize-list-of-gascity-pack-rig-defaults-configuration
               gascity-serialize-list-of-gascity-pack-runtime-entry-configuration
               gascity-serialize-list-of-gascity-patches-configuration
               gascity-serialize-list-of-gascity-pool-override-configuration
               gascity-serialize-list-of-gascity-pricing-tier-configuration
               gascity-serialize-list-of-gascity-provider-configuration
               gascity-serialize-list-of-gascity-provider-option-configuration
               gascity-serialize-list-of-gascity-provider-patch-configuration
               gascity-serialize-list-of-gascity-rig-configuration
               gascity-serialize-list-of-gascity-rig-patch-configuration
               gascity-serialize-list-of-gascity-service-configuration
               gascity-serialize-list-of-gascity-service-process-configuration
               gascity-serialize-list-of-gascity-service-publication-configuration
               gascity-serialize-list-of-gascity-service-workflow-configuration
               gascity-serialize-list-of-gascity-session-configuration
               gascity-serialize-list-of-gascity-session-sleep-configuration
               gascity-serialize-list-of-gascity-storage-binding-configuration
               gascity-serialize-list-of-gascity-storage-classes-configuration
               gascity-serialize-list-of-gascity-storage-configuration
               gascity-serialize-list-of-gascity-supervisor-settings-configuration
               gascity-serialize-list-of-gascity-upstream-configuration
               gascity-serialize-list-of-gascity-upstream-env-binding-configuration
               gascity-serialize-list-of-gascity-usage-configuration
               gascity-serialize-list-of-gascity-webhook-allow-public-configuration
               gascity-serialize-list-of-gascity-webhook-configuration
               gascity-serialize-list-of-gascity-webhook-jwt-policy-configuration
               gascity-serialize-list-of-gascity-webhook-policy-configuration
               gascity-serialize-list-of-gascity-webhook-rate-limit-configuration
               gascity-serialize-list-of-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-list-of-gascity-webhook-rule-configuration
               gascity-serialize-list-of-gascity-webhook-verify-configuration
               gascity-serialize-list-of-gascity-workspace-configuration
               gascity-serialize-list-of-string-lists
               gascity-serialize-list-of-strings
               gascity-serialize-list-of-strings-or-gexps
               gascity-serialize-maybe-alist-of-gascity-acp-session-configuration
               gascity-serialize-maybe-alist-of-gascity-agent-configuration
               gascity-serialize-maybe-alist-of-gascity-agent-defaults-configuration
               gascity-serialize-maybe-alist-of-gascity-agent-override-configuration
               gascity-serialize-maybe-alist-of-gascity-agent-patch-configuration
               gascity-serialize-maybe-alist-of-gascity-api-configuration
               gascity-serialize-maybe-alist-of-gascity-bead-policy-configuration
               gascity-serialize-maybe-alist-of-gascity-beads-configuration
               gascity-serialize-maybe-alist-of-gascity-chat-sessions-configuration
               gascity-serialize-maybe-alist-of-gascity-city-configuration
               gascity-serialize-maybe-alist-of-gascity-context-advisory-configuration
               gascity-serialize-maybe-alist-of-gascity-context-advisory-tier-configuration
               gascity-serialize-maybe-alist-of-gascity-convergence-configuration
               gascity-serialize-maybe-alist-of-gascity-daemon-configuration
               gascity-serialize-maybe-alist-of-gascity-doctor-configuration
               gascity-serialize-maybe-alist-of-gascity-dolt-configuration
               gascity-serialize-maybe-alist-of-gascity-dolt-maintenance-configuration
               gascity-serialize-maybe-alist-of-gascity-events-configuration
               gascity-serialize-maybe-alist-of-gascity-events-rotation-configuration
               gascity-serialize-maybe-alist-of-gascity-extmsg-configuration
               gascity-serialize-maybe-alist-of-gascity-extmsg-default-route-configuration
               gascity-serialize-maybe-alist-of-gascity-formulas-configuration
               gascity-serialize-maybe-alist-of-gascity-github-configuration
               gascity-serialize-maybe-alist-of-gascity-github-pr-monitor-configuration
               gascity-serialize-maybe-alist-of-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-maybe-alist-of-gascity-import-configuration
               gascity-serialize-maybe-alist-of-gascity-k8s-configuration
               gascity-serialize-maybe-alist-of-gascity-local-doctor-check-configuration
               gascity-serialize-maybe-alist-of-gascity-mail-configuration
               gascity-serialize-maybe-alist-of-gascity-maintenance-configuration
               gascity-serialize-maybe-alist-of-gascity-model-pricing-configuration
               gascity-serialize-maybe-alist-of-gascity-named-session-configuration
               gascity-serialize-maybe-alist-of-gascity-named-session-patch-configuration
               gascity-serialize-maybe-alist-of-gascity-option-choice-configuration
               gascity-serialize-maybe-alist-of-gascity-order-override-configuration
               gascity-serialize-maybe-alist-of-gascity-orders-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-command-entry-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-defaults-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-doctor-entry-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-global-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-patches-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-requirement-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-rig-defaults-configuration
               gascity-serialize-maybe-alist-of-gascity-pack-runtime-entry-configuration
               gascity-serialize-maybe-alist-of-gascity-patches-configuration
               gascity-serialize-maybe-alist-of-gascity-pool-override-configuration
               gascity-serialize-maybe-alist-of-gascity-pricing-tier-configuration
               gascity-serialize-maybe-alist-of-gascity-provider-configuration
               gascity-serialize-maybe-alist-of-gascity-provider-option-configuration
               gascity-serialize-maybe-alist-of-gascity-provider-patch-configuration
               gascity-serialize-maybe-alist-of-gascity-rig-configuration
               gascity-serialize-maybe-alist-of-gascity-rig-patch-configuration
               gascity-serialize-maybe-alist-of-gascity-service-configuration
               gascity-serialize-maybe-alist-of-gascity-service-process-configuration
               gascity-serialize-maybe-alist-of-gascity-service-publication-configuration
               gascity-serialize-maybe-alist-of-gascity-service-workflow-configuration
               gascity-serialize-maybe-alist-of-gascity-session-configuration
               gascity-serialize-maybe-alist-of-gascity-session-sleep-configuration
               gascity-serialize-maybe-alist-of-gascity-storage-binding-configuration
               gascity-serialize-maybe-alist-of-gascity-storage-classes-configuration
               gascity-serialize-maybe-alist-of-gascity-storage-configuration
               gascity-serialize-maybe-alist-of-gascity-supervisor-settings-configuration
               gascity-serialize-maybe-alist-of-gascity-upstream-configuration
               gascity-serialize-maybe-alist-of-gascity-upstream-env-binding-configuration
               gascity-serialize-maybe-alist-of-gascity-usage-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-allow-public-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-jwt-policy-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-policy-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-rate-limit-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-rule-configuration
               gascity-serialize-maybe-alist-of-gascity-webhook-verify-configuration
               gascity-serialize-maybe-alist-of-gascity-workspace-configuration
               gascity-serialize-maybe-boolean
               gascity-serialize-maybe-duration
               gascity-serialize-maybe-gascity-acp-session-configuration
               gascity-serialize-maybe-gascity-agent-configuration
               gascity-serialize-maybe-gascity-agent-defaults-configuration
               gascity-serialize-maybe-gascity-agent-override-configuration
               gascity-serialize-maybe-gascity-agent-patch-configuration
               gascity-serialize-maybe-gascity-api-configuration
               gascity-serialize-maybe-gascity-bead-policy-configuration
               gascity-serialize-maybe-gascity-beads-configuration
               gascity-serialize-maybe-gascity-chat-sessions-configuration
               gascity-serialize-maybe-gascity-city-configuration
               gascity-serialize-maybe-gascity-context-advisory-configuration
               gascity-serialize-maybe-gascity-context-advisory-tier-configuration
               gascity-serialize-maybe-gascity-convergence-configuration
               gascity-serialize-maybe-gascity-daemon-configuration
               gascity-serialize-maybe-gascity-doctor-configuration
               gascity-serialize-maybe-gascity-dolt-configuration
               gascity-serialize-maybe-gascity-dolt-maintenance-configuration
               gascity-serialize-maybe-gascity-events-configuration
               gascity-serialize-maybe-gascity-events-rotation-configuration
               gascity-serialize-maybe-gascity-extmsg-configuration
               gascity-serialize-maybe-gascity-extmsg-default-route-configuration
               gascity-serialize-maybe-gascity-formulas-configuration
               gascity-serialize-maybe-gascity-github-configuration
               gascity-serialize-maybe-gascity-github-pr-monitor-configuration
               gascity-serialize-maybe-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-maybe-gascity-import-configuration
               gascity-serialize-maybe-gascity-k8s-configuration
               gascity-serialize-maybe-gascity-local-doctor-check-configuration
               gascity-serialize-maybe-gascity-mail-configuration
               gascity-serialize-maybe-gascity-maintenance-configuration
               gascity-serialize-maybe-gascity-model-pricing-configuration
               gascity-serialize-maybe-gascity-named-session-configuration
               gascity-serialize-maybe-gascity-named-session-patch-configuration
               gascity-serialize-maybe-gascity-option-choice-configuration
               gascity-serialize-maybe-gascity-order-override-configuration
               gascity-serialize-maybe-gascity-orders-configuration
               gascity-serialize-maybe-gascity-pack-command-entry-configuration
               gascity-serialize-maybe-gascity-pack-configuration
               gascity-serialize-maybe-gascity-pack-defaults-configuration
               gascity-serialize-maybe-gascity-pack-doctor-entry-configuration
               gascity-serialize-maybe-gascity-pack-global-configuration
               gascity-serialize-maybe-gascity-pack-patches-configuration
               gascity-serialize-maybe-gascity-pack-requirement-configuration
               gascity-serialize-maybe-gascity-pack-rig-defaults-configuration
               gascity-serialize-maybe-gascity-pack-runtime-entry-configuration
               gascity-serialize-maybe-gascity-patches-configuration
               gascity-serialize-maybe-gascity-pool-override-configuration
               gascity-serialize-maybe-gascity-pricing-tier-configuration
               gascity-serialize-maybe-gascity-provider-configuration
               gascity-serialize-maybe-gascity-provider-option-configuration
               gascity-serialize-maybe-gascity-provider-patch-configuration
               gascity-serialize-maybe-gascity-rig-configuration
               gascity-serialize-maybe-gascity-rig-patch-configuration
               gascity-serialize-maybe-gascity-service-configuration
               gascity-serialize-maybe-gascity-service-process-configuration
               gascity-serialize-maybe-gascity-service-publication-configuration
               gascity-serialize-maybe-gascity-service-workflow-configuration
               gascity-serialize-maybe-gascity-session-configuration
               gascity-serialize-maybe-gascity-session-sleep-configuration
               gascity-serialize-maybe-gascity-storage-binding-configuration
               gascity-serialize-maybe-gascity-storage-classes-configuration
               gascity-serialize-maybe-gascity-storage-configuration
               gascity-serialize-maybe-gascity-supervisor-settings-configuration
               gascity-serialize-maybe-gascity-upstream-configuration
               gascity-serialize-maybe-gascity-upstream-env-binding-configuration
               gascity-serialize-maybe-gascity-usage-configuration
               gascity-serialize-maybe-gascity-webhook-allow-public-configuration
               gascity-serialize-maybe-gascity-webhook-configuration
               gascity-serialize-maybe-gascity-webhook-jwt-policy-configuration
               gascity-serialize-maybe-gascity-webhook-policy-configuration
               gascity-serialize-maybe-gascity-webhook-rate-limit-configuration
               gascity-serialize-maybe-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-maybe-gascity-webhook-rule-configuration
               gascity-serialize-maybe-gascity-webhook-verify-configuration
               gascity-serialize-maybe-gascity-workspace-configuration
               gascity-serialize-maybe-integer
               gascity-serialize-maybe-list-of-gascity-acp-session-configuration
               gascity-serialize-maybe-list-of-gascity-agent-configuration
               gascity-serialize-maybe-list-of-gascity-agent-defaults-configuration
               gascity-serialize-maybe-list-of-gascity-agent-override-configuration
               gascity-serialize-maybe-list-of-gascity-agent-patch-configuration
               gascity-serialize-maybe-list-of-gascity-api-configuration
               gascity-serialize-maybe-list-of-gascity-bead-policy-configuration
               gascity-serialize-maybe-list-of-gascity-beads-configuration
               gascity-serialize-maybe-list-of-gascity-chat-sessions-configuration
               gascity-serialize-maybe-list-of-gascity-city-configuration
               gascity-serialize-maybe-list-of-gascity-context-advisory-configuration
               gascity-serialize-maybe-list-of-gascity-context-advisory-tier-configuration
               gascity-serialize-maybe-list-of-gascity-convergence-configuration
               gascity-serialize-maybe-list-of-gascity-daemon-configuration
               gascity-serialize-maybe-list-of-gascity-doctor-configuration
               gascity-serialize-maybe-list-of-gascity-dolt-configuration
               gascity-serialize-maybe-list-of-gascity-dolt-maintenance-configuration
               gascity-serialize-maybe-list-of-gascity-events-configuration
               gascity-serialize-maybe-list-of-gascity-events-rotation-configuration
               gascity-serialize-maybe-list-of-gascity-extmsg-configuration
               gascity-serialize-maybe-list-of-gascity-extmsg-default-route-configuration
               gascity-serialize-maybe-list-of-gascity-formulas-configuration
               gascity-serialize-maybe-list-of-gascity-github-configuration
               gascity-serialize-maybe-list-of-gascity-github-pr-monitor-configuration
               gascity-serialize-maybe-list-of-gascity-github-pr-monitor-patch-configuration
               gascity-serialize-maybe-list-of-gascity-import-configuration
               gascity-serialize-maybe-list-of-gascity-k8s-configuration
               gascity-serialize-maybe-list-of-gascity-local-doctor-check-configuration
               gascity-serialize-maybe-list-of-gascity-mail-configuration
               gascity-serialize-maybe-list-of-gascity-maintenance-configuration
               gascity-serialize-maybe-list-of-gascity-model-pricing-configuration
               gascity-serialize-maybe-list-of-gascity-named-session-configuration
               gascity-serialize-maybe-list-of-gascity-named-session-patch-configuration
               gascity-serialize-maybe-list-of-gascity-option-choice-configuration
               gascity-serialize-maybe-list-of-gascity-order-override-configuration
               gascity-serialize-maybe-list-of-gascity-orders-configuration
               gascity-serialize-maybe-list-of-gascity-pack-command-entry-configuration
               gascity-serialize-maybe-list-of-gascity-pack-configuration
               gascity-serialize-maybe-list-of-gascity-pack-defaults-configuration
               gascity-serialize-maybe-list-of-gascity-pack-doctor-entry-configuration
               gascity-serialize-maybe-list-of-gascity-pack-global-configuration
               gascity-serialize-maybe-list-of-gascity-pack-patches-configuration
               gascity-serialize-maybe-list-of-gascity-pack-requirement-configuration
               gascity-serialize-maybe-list-of-gascity-pack-rig-defaults-configuration
               gascity-serialize-maybe-list-of-gascity-pack-runtime-entry-configuration
               gascity-serialize-maybe-list-of-gascity-patches-configuration
               gascity-serialize-maybe-list-of-gascity-pool-override-configuration
               gascity-serialize-maybe-list-of-gascity-pricing-tier-configuration
               gascity-serialize-maybe-list-of-gascity-provider-configuration
               gascity-serialize-maybe-list-of-gascity-provider-option-configuration
               gascity-serialize-maybe-list-of-gascity-provider-patch-configuration
               gascity-serialize-maybe-list-of-gascity-rig-configuration
               gascity-serialize-maybe-list-of-gascity-rig-patch-configuration
               gascity-serialize-maybe-list-of-gascity-service-configuration
               gascity-serialize-maybe-list-of-gascity-service-process-configuration
               gascity-serialize-maybe-list-of-gascity-service-publication-configuration
               gascity-serialize-maybe-list-of-gascity-service-workflow-configuration
               gascity-serialize-maybe-list-of-gascity-session-configuration
               gascity-serialize-maybe-list-of-gascity-session-sleep-configuration
               gascity-serialize-maybe-list-of-gascity-storage-binding-configuration
               gascity-serialize-maybe-list-of-gascity-storage-classes-configuration
               gascity-serialize-maybe-list-of-gascity-storage-configuration
               gascity-serialize-maybe-list-of-gascity-supervisor-settings-configuration
               gascity-serialize-maybe-list-of-gascity-upstream-configuration
               gascity-serialize-maybe-list-of-gascity-upstream-env-binding-configuration
               gascity-serialize-maybe-list-of-gascity-usage-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-allow-public-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-jwt-policy-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-policy-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-rate-limit-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-rate-limit-override-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-rule-configuration
               gascity-serialize-maybe-list-of-gascity-webhook-verify-configuration
               gascity-serialize-maybe-list-of-gascity-workspace-configuration
               gascity-serialize-maybe-list-of-string-lists
               gascity-serialize-maybe-list-of-strings
               gascity-serialize-maybe-list-of-strings-or-gexps
               gascity-serialize-maybe-real
               gascity-serialize-maybe-string
               gascity-serialize-maybe-string-map
               gascity-serialize-maybe-string-or-gexp
               gascity-serialize-real
               gascity-serialize-required-string
               gascity-serialize-required-string-or-gexp
               gascity-serialize-string
               gascity-serialize-string-map
               gascity-serialize-string-or-gexp
               gascity-serialize-subtable
               gascity-serialize-subtables
               gascity-serialize-toml-extra-config
               gascity-service-configuration
               gascity-service-configuration->toml
               gascity-service-configuration-fields
               gascity-service-configuration-kind
               gascity-service-configuration-name
               gascity-service-configuration-process
               gascity-service-configuration-publication
               gascity-service-configuration-publish-mode
               gascity-service-configuration-state-root
               gascity-service-configuration-workflow
               gascity-service-configuration?
               gascity-service-process-configuration
               gascity-service-process-configuration->toml
               gascity-service-process-configuration-command
               gascity-service-process-configuration-fields
               gascity-service-process-configuration-health-path
               gascity-service-process-configuration?
               gascity-service-publication-configuration
               gascity-service-publication-configuration->toml
               gascity-service-publication-configuration-allow-websockets?
               gascity-service-publication-configuration-fields
               gascity-service-publication-configuration-hostname
               gascity-service-publication-configuration-visibility
               gascity-service-publication-configuration?
               gascity-service-workflow-configuration
               gascity-service-workflow-configuration->toml
               gascity-service-workflow-configuration-contract
               gascity-service-workflow-configuration-fields
               gascity-service-workflow-configuration?
               gascity-session-configuration
               gascity-session-configuration->toml
               gascity-session-configuration-acp
               gascity-session-configuration-claim-holder-stall-timeout
               gascity-session-configuration-debounce-ms
               gascity-session-configuration-display-ms
               gascity-session-configuration-fields
               gascity-session-configuration-k8s
               gascity-session-configuration-nudge-lock-timeout
               gascity-session-configuration-nudge-poll-interval
               gascity-session-configuration-nudge-ready-timeout
               gascity-session-configuration-nudge-retry-interval
               gascity-session-configuration-progress-stall-timeout
               gascity-session-configuration-provider
               gascity-session-configuration-remote-match
               gascity-session-configuration-setup-max-timeout
               gascity-session-configuration-setup-timeout
               gascity-session-configuration-socket
               gascity-session-configuration-startup-timeout
               gascity-session-configuration?
               gascity-session-sleep-configuration
               gascity-session-sleep-configuration->toml
               gascity-session-sleep-configuration-fields
               gascity-session-sleep-configuration-interactive-fresh
               gascity-session-sleep-configuration-interactive-resume
               gascity-session-sleep-configuration-noninteractive
               gascity-session-sleep-configuration?
               gascity-set?
               gascity-soft-reload
               gascity-storage-binding-configuration
               gascity-storage-binding-configuration->toml
               gascity-storage-binding-configuration-auth
               gascity-storage-binding-configuration-config-ref
               gascity-storage-binding-configuration-fields
               gascity-storage-binding-configuration-path
               gascity-storage-binding-configuration-provider
               gascity-storage-binding-configuration-url
               gascity-storage-binding-configuration?
               gascity-storage-classes-configuration
               gascity-storage-classes-configuration->toml
               gascity-storage-classes-configuration-fields
               gascity-storage-classes-configuration-graph
               gascity-storage-classes-configuration-messaging
               gascity-storage-classes-configuration-nudges
               gascity-storage-classes-configuration-orders
               gascity-storage-classes-configuration-sessions
               gascity-storage-classes-configuration-work
               gascity-storage-classes-configuration?
               gascity-storage-configuration
               gascity-storage-configuration->toml
               gascity-storage-configuration-bindings
               gascity-storage-configuration-classes
               gascity-storage-configuration-fields
               gascity-storage-configuration?
               gascity-supervisor-configuration
               gascity-supervisor-configuration-bind
               gascity-supervisor-configuration-cities
               gascity-supervisor-configuration-create-account?
               gascity-supervisor-configuration-dolt
               gascity-supervisor-configuration-environment-variables
               gascity-supervisor-configuration-gc-home
               gascity-supervisor-configuration-git-config
               gascity-supervisor-configuration-group
               gascity-supervisor-configuration-id
               gascity-supervisor-configuration-log-directory
               gascity-supervisor-configuration-package
               gascity-supervisor-configuration-packages
               gascity-supervisor-configuration-path-directories
               gascity-supervisor-configuration-port
               gascity-supervisor-configuration-preserve-sessions-on-stop?
               gascity-supervisor-configuration-secrets-file
               gascity-supervisor-configuration-settings
               gascity-supervisor-configuration-shepherd-requirement
               gascity-supervisor-configuration-state-directory
               gascity-supervisor-configuration-stop-timeout
               gascity-supervisor-configuration-user
               gascity-supervisor-configuration?
               gascity-supervisor-dolt-configuration
               gascity-supervisor-dolt-configuration-extra-settings
               gascity-supervisor-dolt-configuration-user-email
               gascity-supervisor-dolt-configuration-user-name
               gascity-supervisor-dolt-configuration?
               gascity-supervisor-settings->toml-document
               gascity-supervisor-settings->toml-string
               gascity-supervisor-settings-configuration
               gascity-supervisor-settings-configuration->toml
               gascity-supervisor-settings-configuration-allow-mutations?
               gascity-supervisor-settings-configuration-allowed-hosts
               gascity-supervisor-settings-configuration-allowed-origins
               gascity-supervisor-settings-configuration-bind
               gascity-supervisor-settings-configuration-events-export-actor-salt
               gascity-supervisor-settings-configuration-events-export-batch-interval
               gascity-supervisor-settings-configuration-events-export-batch-max-events
               gascity-supervisor-settings-configuration-events-export-cities
               gascity-supervisor-settings-configuration-events-export-endpoint
               gascity-supervisor-settings-configuration-events-export-export-ref
               gascity-supervisor-settings-configuration-events-export-token
               gascity-supervisor-settings-configuration-events-export-token-file
               gascity-supervisor-settings-configuration-fields
               gascity-supervisor-settings-configuration-patrol-interval
               gascity-supervisor-settings-configuration-port
               gascity-supervisor-settings-configuration-publication-provider
               gascity-supervisor-settings-configuration-publication-public-base-domain
               gascity-supervisor-settings-configuration-publication-tenant-auth-policy-ref
               gascity-supervisor-settings-configuration-publication-tenant-base-domain
               gascity-supervisor-settings-configuration-publication-tenant-slug
               gascity-supervisor-settings-configuration-read-auth-required?
               gascity-supervisor-settings-configuration-read-auth-verify-key
               gascity-supervisor-settings-configuration-write-auth-allow-unverified?
               gascity-supervisor-settings-configuration-write-auth-required?
               gascity-supervisor-settings-configuration-write-auth-verify-key
               gascity-supervisor-settings-configuration?
               gascity-sync-packs
               gascity-upstream-configuration
               gascity-upstream-configuration->toml
               gascity-upstream-configuration-api-key
               gascity-upstream-configuration-api-key-env
               gascity-upstream-configuration-auth-token
               gascity-upstream-configuration-auth-token-env
               gascity-upstream-configuration-base-url
               gascity-upstream-configuration-base-url-env
               gascity-upstream-configuration-description
               gascity-upstream-configuration-env
               gascity-upstream-configuration-fields
               gascity-upstream-configuration?
               gascity-upstream-env-binding-configuration
               gascity-upstream-env-binding-configuration->toml
               gascity-upstream-env-binding-configuration-api-key
               gascity-upstream-env-binding-configuration-auth-token
               gascity-upstream-env-binding-configuration-base-url
               gascity-upstream-env-binding-configuration-fields
               gascity-upstream-env-binding-configuration?
               gascity-usage-configuration
               gascity-usage-configuration->toml
               gascity-usage-configuration-fields
               gascity-usage-configuration-provider
               gascity-usage-configuration?
               gascity-validate-default-branch
               gascity-validate-duration
               gascity-validate-enum
               gascity-validate-enum-list
               gascity-validate-environment-variable-name
               gascity-validate-integer
               gascity-validate-name
               gascity-validate-required-string
               gascity-validate-session-bounds
               gascity-webhook-allow-public-configuration
               gascity-webhook-allow-public-configuration->toml
               gascity-webhook-allow-public-configuration-digest
               gascity-webhook-allow-public-configuration-fields
               gascity-webhook-allow-public-configuration-name
               gascity-webhook-allow-public-configuration-source
               gascity-webhook-allow-public-configuration?
               gascity-webhook-configuration
               gascity-webhook-configuration->toml
               gascity-webhook-configuration-fields
               gascity-webhook-configuration-max-per-minute
               gascity-webhook-configuration-name
               gascity-webhook-configuration-publication
               gascity-webhook-configuration-rig
               gascity-webhook-configuration-rules
               gascity-webhook-configuration-scope
               gascity-webhook-configuration-verify
               gascity-webhook-configuration?
               gascity-webhook-jwt-policy-configuration
               gascity-webhook-jwt-policy-configuration->toml
               gascity-webhook-jwt-policy-configuration-audience
               gascity-webhook-jwt-policy-configuration-fields
               gascity-webhook-jwt-policy-configuration-issuer
               gascity-webhook-jwt-policy-configuration-jwks-url
               gascity-webhook-jwt-policy-configuration-name
               gascity-webhook-jwt-policy-configuration?
               gascity-webhook-policy-configuration
               gascity-webhook-policy-configuration->toml
               gascity-webhook-policy-configuration-allow-public
               gascity-webhook-policy-configuration-fields
               gascity-webhook-policy-configuration-jwt-policies
               gascity-webhook-policy-configuration-rate-limit
               gascity-webhook-policy-configuration?
               gascity-webhook-rate-limit-configuration
               gascity-webhook-rate-limit-configuration->toml
               gascity-webhook-rate-limit-configuration-burst
               gascity-webhook-rate-limit-configuration-fields
               gascity-webhook-rate-limit-configuration-overrides
               gascity-webhook-rate-limit-configuration-per-minute
               gascity-webhook-rate-limit-configuration?
               gascity-webhook-rate-limit-override-configuration
               gascity-webhook-rate-limit-override-configuration->toml
               gascity-webhook-rate-limit-override-configuration-burst
               gascity-webhook-rate-limit-override-configuration-fields
               gascity-webhook-rate-limit-override-configuration-name
               gascity-webhook-rate-limit-override-configuration-per-minute
               gascity-webhook-rate-limit-override-configuration?
               gascity-webhook-rule-configuration
               gascity-webhook-rule-configuration->toml
               gascity-webhook-rule-configuration-args
               gascity-webhook-rule-configuration-event
               gascity-webhook-rule-configuration-fields
               gascity-webhook-rule-configuration-match
               gascity-webhook-rule-configuration-order
               gascity-webhook-rule-configuration-rig
               gascity-webhook-rule-configuration-target
               gascity-webhook-rule-configuration?
               gascity-webhook-verify-configuration
               gascity-webhook-verify-configuration->toml
               gascity-webhook-verify-configuration-allowed-cidrs
               gascity-webhook-verify-configuration-audience
               gascity-webhook-verify-configuration-bearer-env
               gascity-webhook-verify-configuration-dedup-header
               gascity-webhook-verify-configuration-event-header
               gascity-webhook-verify-configuration-fields
               gascity-webhook-verify-configuration-issuer
               gascity-webhook-verify-configuration-jwks-url
               gascity-webhook-verify-configuration-replay-window
               gascity-webhook-verify-configuration-scheme
               gascity-webhook-verify-configuration-secret-env
               gascity-webhook-verify-configuration-secret-key
               gascity-webhook-verify-configuration-signature-header
               gascity-webhook-verify-configuration-timestamp-header
               gascity-webhook-verify-configuration?
               gascity-workspace-configuration
               gascity-workspace-configuration->toml
               gascity-workspace-configuration-default-rig-includes
               gascity-workspace-configuration-env
               gascity-workspace-configuration-fields
               gascity-workspace-configuration-global-fragments
               gascity-workspace-configuration-includes
               gascity-workspace-configuration-install-agent-hooks
               gascity-workspace-configuration-max-active-sessions
               gascity-workspace-configuration-name
               gascity-workspace-configuration-prefix
               gascity-workspace-configuration-provider
               gascity-workspace-configuration-session-template
               gascity-workspace-configuration-start-command
               gascity-workspace-configuration-suspended-on-start?
               gascity-workspace-configuration-suspended?
               gascity-workspace-configuration-timezone
               gascity-workspace-configuration?
               list-of-gascity-acp-session-configuration?
               list-of-gascity-agent-configuration?
               list-of-gascity-agent-defaults-configuration?
               list-of-gascity-agent-override-configuration?
               list-of-gascity-agent-patch-configuration?
               list-of-gascity-api-configuration?
               list-of-gascity-bead-policy-configuration?
               list-of-gascity-beads-configuration?
               list-of-gascity-chat-sessions-configuration?
               list-of-gascity-city-configuration?
               list-of-gascity-context-advisory-configuration?
               list-of-gascity-context-advisory-tier-configuration?
               list-of-gascity-convergence-configuration?
               list-of-gascity-daemon-configuration?
               list-of-gascity-doctor-configuration?
               list-of-gascity-dolt-configuration?
               list-of-gascity-dolt-maintenance-configuration?
               list-of-gascity-events-configuration?
               list-of-gascity-events-rotation-configuration?
               list-of-gascity-extmsg-configuration?
               list-of-gascity-extmsg-default-route-configuration?
               list-of-gascity-formulas-configuration?
               list-of-gascity-github-configuration?
               list-of-gascity-github-pr-monitor-configuration?
               list-of-gascity-github-pr-monitor-patch-configuration?
               list-of-gascity-import-configuration?
               list-of-gascity-k8s-configuration?
               list-of-gascity-local-doctor-check-configuration?
               list-of-gascity-mail-configuration?
               list-of-gascity-maintenance-configuration?
               list-of-gascity-model-pricing-configuration?
               list-of-gascity-named-session-configuration?
               list-of-gascity-named-session-patch-configuration?
               list-of-gascity-option-choice-configuration?
               list-of-gascity-order-override-configuration?
               list-of-gascity-orders-configuration?
               list-of-gascity-pack-command-entry-configuration?
               list-of-gascity-pack-configuration?
               list-of-gascity-pack-defaults-configuration?
               list-of-gascity-pack-doctor-entry-configuration?
               list-of-gascity-pack-global-configuration?
               list-of-gascity-pack-patches-configuration?
               list-of-gascity-pack-requirement-configuration?
               list-of-gascity-pack-rig-defaults-configuration?
               list-of-gascity-pack-runtime-entry-configuration?
               list-of-gascity-patches-configuration?
               list-of-gascity-pool-override-configuration?
               list-of-gascity-pricing-tier-configuration?
               list-of-gascity-provider-configuration?
               list-of-gascity-provider-option-configuration?
               list-of-gascity-provider-patch-configuration?
               list-of-gascity-rig-configuration?
               list-of-gascity-rig-patch-configuration?
               list-of-gascity-service-configuration?
               list-of-gascity-service-process-configuration?
               list-of-gascity-service-publication-configuration?
               list-of-gascity-service-workflow-configuration?
               list-of-gascity-session-configuration?
               list-of-gascity-session-sleep-configuration?
               list-of-gascity-storage-binding-configuration?
               list-of-gascity-storage-classes-configuration?
               list-of-gascity-storage-configuration?
               list-of-gascity-supervisor-settings-configuration?
               list-of-gascity-upstream-configuration?
               list-of-gascity-upstream-env-binding-configuration?
               list-of-gascity-usage-configuration?
               list-of-gascity-webhook-allow-public-configuration?
               list-of-gascity-webhook-configuration?
               list-of-gascity-webhook-jwt-policy-configuration?
               list-of-gascity-webhook-policy-configuration?
               list-of-gascity-webhook-rate-limit-configuration?
               list-of-gascity-webhook-rate-limit-override-configuration?
               list-of-gascity-webhook-rule-configuration?
               list-of-gascity-webhook-verify-configuration?
               list-of-gascity-workspace-configuration?
               list-of-string-lists?
               list-of-strings-or-gexps?
               list-of-strings?
               make-gascity-acp-session-configuration
               make-gascity-api-configuration
               make-gascity-bead-policy-configuration
               make-gascity-chat-sessions-configuration
               make-gascity-context-advisory-configuration
               make-gascity-context-advisory-tier-configuration
               make-gascity-convergence-configuration
               make-gascity-doctor-configuration
               make-gascity-dolt-maintenance-configuration
               make-gascity-events-configuration
               make-gascity-events-rotation-configuration
               make-gascity-extmsg-configuration
               make-gascity-extmsg-default-route-configuration
               make-gascity-formulas-configuration
               make-gascity-github-configuration
               make-gascity-github-pr-monitor-configuration
               make-gascity-github-pr-monitor-patch-configuration
               make-gascity-k8s-configuration
               make-gascity-local-doctor-check-configuration
               make-gascity-mail-configuration
               make-gascity-maintenance-configuration
               make-gascity-named-session-patch-configuration
               make-gascity-option-choice-configuration
               make-gascity-order-override-configuration
               make-gascity-orders-configuration
               make-gascity-pool-override-configuration
               make-gascity-provider-option-configuration
               make-gascity-runtime-file-name
               make-gascity-service-configuration
               make-gascity-service-process-configuration
               make-gascity-service-publication-configuration
               make-gascity-service-workflow-configuration
               make-gascity-storage-binding-configuration
               make-gascity-supervisor-dolt-configuration
               make-gascity-upstream-env-binding-configuration
               make-gascity-usage-configuration
               make-gascity-webhook-allow-public-configuration
               make-gascity-webhook-configuration
               make-gascity-webhook-jwt-policy-configuration
               make-gascity-webhook-policy-configuration
               make-gascity-webhook-rate-limit-configuration
               make-gascity-webhook-rate-limit-override-configuration
               make-gascity-webhook-rule-configuration
               make-gascity-webhook-verify-configuration
               maybe-alist-of-gascity-acp-session-configuration?
               maybe-alist-of-gascity-agent-configuration?
               maybe-alist-of-gascity-agent-defaults-configuration?
               maybe-alist-of-gascity-agent-override-configuration?
               maybe-alist-of-gascity-agent-patch-configuration?
               maybe-alist-of-gascity-api-configuration?
               maybe-alist-of-gascity-bead-policy-configuration?
               maybe-alist-of-gascity-beads-configuration?
               maybe-alist-of-gascity-chat-sessions-configuration?
               maybe-alist-of-gascity-city-configuration?
               maybe-alist-of-gascity-context-advisory-configuration?
               maybe-alist-of-gascity-context-advisory-tier-configuration?
               maybe-alist-of-gascity-convergence-configuration?
               maybe-alist-of-gascity-daemon-configuration?
               maybe-alist-of-gascity-doctor-configuration?
               maybe-alist-of-gascity-dolt-configuration?
               maybe-alist-of-gascity-dolt-maintenance-configuration?
               maybe-alist-of-gascity-events-configuration?
               maybe-alist-of-gascity-events-rotation-configuration?
               maybe-alist-of-gascity-extmsg-configuration?
               maybe-alist-of-gascity-extmsg-default-route-configuration?
               maybe-alist-of-gascity-formulas-configuration?
               maybe-alist-of-gascity-github-configuration?
               maybe-alist-of-gascity-github-pr-monitor-configuration?
               maybe-alist-of-gascity-github-pr-monitor-patch-configuration?
               maybe-alist-of-gascity-import-configuration?
               maybe-alist-of-gascity-k8s-configuration?
               maybe-alist-of-gascity-local-doctor-check-configuration?
               maybe-alist-of-gascity-mail-configuration?
               maybe-alist-of-gascity-maintenance-configuration?
               maybe-alist-of-gascity-model-pricing-configuration?
               maybe-alist-of-gascity-named-session-configuration?
               maybe-alist-of-gascity-named-session-patch-configuration?
               maybe-alist-of-gascity-option-choice-configuration?
               maybe-alist-of-gascity-order-override-configuration?
               maybe-alist-of-gascity-orders-configuration?
               maybe-alist-of-gascity-pack-command-entry-configuration?
               maybe-alist-of-gascity-pack-configuration?
               maybe-alist-of-gascity-pack-defaults-configuration?
               maybe-alist-of-gascity-pack-doctor-entry-configuration?
               maybe-alist-of-gascity-pack-global-configuration?
               maybe-alist-of-gascity-pack-patches-configuration?
               maybe-alist-of-gascity-pack-requirement-configuration?
               maybe-alist-of-gascity-pack-rig-defaults-configuration?
               maybe-alist-of-gascity-pack-runtime-entry-configuration?
               maybe-alist-of-gascity-patches-configuration?
               maybe-alist-of-gascity-pool-override-configuration?
               maybe-alist-of-gascity-pricing-tier-configuration?
               maybe-alist-of-gascity-provider-configuration?
               maybe-alist-of-gascity-provider-option-configuration?
               maybe-alist-of-gascity-provider-patch-configuration?
               maybe-alist-of-gascity-rig-configuration?
               maybe-alist-of-gascity-rig-patch-configuration?
               maybe-alist-of-gascity-service-configuration?
               maybe-alist-of-gascity-service-process-configuration?
               maybe-alist-of-gascity-service-publication-configuration?
               maybe-alist-of-gascity-service-workflow-configuration?
               maybe-alist-of-gascity-session-configuration?
               maybe-alist-of-gascity-session-sleep-configuration?
               maybe-alist-of-gascity-storage-binding-configuration?
               maybe-alist-of-gascity-storage-classes-configuration?
               maybe-alist-of-gascity-storage-configuration?
               maybe-alist-of-gascity-supervisor-settings-configuration?
               maybe-alist-of-gascity-upstream-configuration?
               maybe-alist-of-gascity-upstream-env-binding-configuration?
               maybe-alist-of-gascity-usage-configuration?
               maybe-alist-of-gascity-webhook-allow-public-configuration?
               maybe-alist-of-gascity-webhook-configuration?
               maybe-alist-of-gascity-webhook-jwt-policy-configuration?
               maybe-alist-of-gascity-webhook-policy-configuration?
               maybe-alist-of-gascity-webhook-rate-limit-configuration?
               maybe-alist-of-gascity-webhook-rate-limit-override-configuration?
               maybe-alist-of-gascity-webhook-rule-configuration?
               maybe-alist-of-gascity-webhook-verify-configuration?
               maybe-alist-of-gascity-workspace-configuration?
               maybe-boolean?
               maybe-duration?
               maybe-gascity-acp-session-configuration?
               maybe-gascity-agent-configuration?
               maybe-gascity-agent-defaults-configuration?
               maybe-gascity-agent-override-configuration?
               maybe-gascity-agent-patch-configuration?
               maybe-gascity-api-configuration?
               maybe-gascity-bead-policy-configuration?
               maybe-gascity-beads-configuration?
               maybe-gascity-chat-sessions-configuration?
               maybe-gascity-city-configuration?
               maybe-gascity-context-advisory-configuration?
               maybe-gascity-context-advisory-tier-configuration?
               maybe-gascity-convergence-configuration?
               maybe-gascity-daemon-configuration?
               maybe-gascity-doctor-configuration?
               maybe-gascity-dolt-configuration?
               maybe-gascity-dolt-maintenance-configuration?
               maybe-gascity-events-configuration?
               maybe-gascity-events-rotation-configuration?
               maybe-gascity-extmsg-configuration?
               maybe-gascity-extmsg-default-route-configuration?
               maybe-gascity-formulas-configuration?
               maybe-gascity-github-configuration?
               maybe-gascity-github-pr-monitor-configuration?
               maybe-gascity-github-pr-monitor-patch-configuration?
               maybe-gascity-import-configuration?
               maybe-gascity-k8s-configuration?
               maybe-gascity-local-doctor-check-configuration?
               maybe-gascity-mail-configuration?
               maybe-gascity-maintenance-configuration?
               maybe-gascity-model-pricing-configuration?
               maybe-gascity-named-session-configuration?
               maybe-gascity-named-session-patch-configuration?
               maybe-gascity-option-choice-configuration?
               maybe-gascity-order-override-configuration?
               maybe-gascity-orders-configuration?
               maybe-gascity-pack-command-entry-configuration?
               maybe-gascity-pack-configuration?
               maybe-gascity-pack-defaults-configuration?
               maybe-gascity-pack-doctor-entry-configuration?
               maybe-gascity-pack-global-configuration?
               maybe-gascity-pack-patches-configuration?
               maybe-gascity-pack-requirement-configuration?
               maybe-gascity-pack-rig-defaults-configuration?
               maybe-gascity-pack-runtime-entry-configuration?
               maybe-gascity-patches-configuration?
               maybe-gascity-pool-override-configuration?
               maybe-gascity-pricing-tier-configuration?
               maybe-gascity-provider-configuration?
               maybe-gascity-provider-option-configuration?
               maybe-gascity-provider-patch-configuration?
               maybe-gascity-rig-configuration?
               maybe-gascity-rig-patch-configuration?
               maybe-gascity-service-configuration?
               maybe-gascity-service-process-configuration?
               maybe-gascity-service-publication-configuration?
               maybe-gascity-service-workflow-configuration?
               maybe-gascity-session-configuration?
               maybe-gascity-session-sleep-configuration?
               maybe-gascity-storage-binding-configuration?
               maybe-gascity-storage-classes-configuration?
               maybe-gascity-storage-configuration?
               maybe-gascity-supervisor-settings-configuration?
               maybe-gascity-upstream-configuration?
               maybe-gascity-upstream-env-binding-configuration?
               maybe-gascity-usage-configuration?
               maybe-gascity-webhook-allow-public-configuration?
               maybe-gascity-webhook-configuration?
               maybe-gascity-webhook-jwt-policy-configuration?
               maybe-gascity-webhook-policy-configuration?
               maybe-gascity-webhook-rate-limit-configuration?
               maybe-gascity-webhook-rate-limit-override-configuration?
               maybe-gascity-webhook-rule-configuration?
               maybe-gascity-webhook-verify-configuration?
               maybe-gascity-workspace-configuration?
               maybe-integer?
               maybe-list-of-gascity-acp-session-configuration?
               maybe-list-of-gascity-agent-configuration?
               maybe-list-of-gascity-agent-defaults-configuration?
               maybe-list-of-gascity-agent-override-configuration?
               maybe-list-of-gascity-agent-patch-configuration?
               maybe-list-of-gascity-api-configuration?
               maybe-list-of-gascity-bead-policy-configuration?
               maybe-list-of-gascity-beads-configuration?
               maybe-list-of-gascity-chat-sessions-configuration?
               maybe-list-of-gascity-city-configuration?
               maybe-list-of-gascity-context-advisory-configuration?
               maybe-list-of-gascity-context-advisory-tier-configuration?
               maybe-list-of-gascity-convergence-configuration?
               maybe-list-of-gascity-daemon-configuration?
               maybe-list-of-gascity-doctor-configuration?
               maybe-list-of-gascity-dolt-configuration?
               maybe-list-of-gascity-dolt-maintenance-configuration?
               maybe-list-of-gascity-events-configuration?
               maybe-list-of-gascity-events-rotation-configuration?
               maybe-list-of-gascity-extmsg-configuration?
               maybe-list-of-gascity-extmsg-default-route-configuration?
               maybe-list-of-gascity-formulas-configuration?
               maybe-list-of-gascity-github-configuration?
               maybe-list-of-gascity-github-pr-monitor-configuration?
               maybe-list-of-gascity-github-pr-monitor-patch-configuration?
               maybe-list-of-gascity-import-configuration?
               maybe-list-of-gascity-k8s-configuration?
               maybe-list-of-gascity-local-doctor-check-configuration?
               maybe-list-of-gascity-mail-configuration?
               maybe-list-of-gascity-maintenance-configuration?
               maybe-list-of-gascity-model-pricing-configuration?
               maybe-list-of-gascity-named-session-configuration?
               maybe-list-of-gascity-named-session-patch-configuration?
               maybe-list-of-gascity-option-choice-configuration?
               maybe-list-of-gascity-order-override-configuration?
               maybe-list-of-gascity-orders-configuration?
               maybe-list-of-gascity-pack-command-entry-configuration?
               maybe-list-of-gascity-pack-configuration?
               maybe-list-of-gascity-pack-defaults-configuration?
               maybe-list-of-gascity-pack-doctor-entry-configuration?
               maybe-list-of-gascity-pack-global-configuration?
               maybe-list-of-gascity-pack-patches-configuration?
               maybe-list-of-gascity-pack-requirement-configuration?
               maybe-list-of-gascity-pack-rig-defaults-configuration?
               maybe-list-of-gascity-pack-runtime-entry-configuration?
               maybe-list-of-gascity-patches-configuration?
               maybe-list-of-gascity-pool-override-configuration?
               maybe-list-of-gascity-pricing-tier-configuration?
               maybe-list-of-gascity-provider-configuration?
               maybe-list-of-gascity-provider-option-configuration?
               maybe-list-of-gascity-provider-patch-configuration?
               maybe-list-of-gascity-rig-configuration?
               maybe-list-of-gascity-rig-patch-configuration?
               maybe-list-of-gascity-service-configuration?
               maybe-list-of-gascity-service-process-configuration?
               maybe-list-of-gascity-service-publication-configuration?
               maybe-list-of-gascity-service-workflow-configuration?
               maybe-list-of-gascity-session-configuration?
               maybe-list-of-gascity-session-sleep-configuration?
               maybe-list-of-gascity-storage-binding-configuration?
               maybe-list-of-gascity-storage-classes-configuration?
               maybe-list-of-gascity-storage-configuration?
               maybe-list-of-gascity-supervisor-settings-configuration?
               maybe-list-of-gascity-upstream-configuration?
               maybe-list-of-gascity-upstream-env-binding-configuration?
               maybe-list-of-gascity-usage-configuration?
               maybe-list-of-gascity-webhook-allow-public-configuration?
               maybe-list-of-gascity-webhook-configuration?
               maybe-list-of-gascity-webhook-jwt-policy-configuration?
               maybe-list-of-gascity-webhook-policy-configuration?
               maybe-list-of-gascity-webhook-rate-limit-configuration?
               maybe-list-of-gascity-webhook-rate-limit-override-configuration?
               maybe-list-of-gascity-webhook-rule-configuration?
               maybe-list-of-gascity-webhook-verify-configuration?
               maybe-list-of-gascity-workspace-configuration?
               maybe-list-of-string-lists?
               maybe-list-of-strings-or-gexps?
               maybe-list-of-strings?
               maybe-real?
               maybe-string-map?
               maybe-string-or-gexp?
               maybe-string?
               required-string-or-gexp?
               required-string?
               serialize-toml-configuration
               string-map?
               string-or-gexp?
               toml-extra-config?
               toml-unset?))


;;;
;;; System service type and lifecycle.
;;;
;;; The value of `gascity-service-type' is a list of
;;; <gascity-supervisor-configuration> records, one per supervisor process.
;;; Gas City isolates supervisors by `GC_HOME', so instances must not share a
;;; `gc-home' or an effective bind address and port.  Enabled cities must not
;;; share a directory anywhere in the service, and enabled cities of
;;; supervisors running as the same user must not share an effective tmux
;;; socket.  Paths are compared lexically after normalizing repeated slashes,
;;; `.` and `..` components and trailing slashes; symbolic links are not
;;; resolved.
;;;
;;; Each instance is a Shepherd service running `gc supervisor run' plus a
;;; one-shot provision service that runs genesis, fetches packs and updates
;;; the registry as the service user (activation runs as root).  Shepherd
;;; re-runs that one-shot whenever the supervisor starts, so the provision
;;; program skips its work when a stamp shows its inputs are unchanged.

(define %gascity-user
  ;; The account every instance runs as, unless it overrides `user'.
  "gascity")

(define %gascity-group
  "gascity")

(define %gascity-state-directory
  ;; The account's home, and the parent of the derived city directories.
  "/var/lib/gascity")

(define %gascity-log-directory
  "/var/log/gascity")

(define %gascity-default-bind
  ;; The address the API listens on when neither the instance nor its
  ;; settings sets one.
  "127.0.0.1")

(define %gascity-default-port
  ;; The API port a lone instance binds; Gas City resolves any `<= 0' value to
  ;; it, so it is never "disabled" and a second instance must set its own.
  8372)

(define %gascity-default-dolt-user-name
  ;; `gc init' fails without a Dolt commit identity; this is the fallback.
  "Gas City")

(define %gascity-default-dolt-user-email
  "gascity@localhost")


;;;
;;; File names resolved where the service runs.
;;;
;;; A Home environment may be built by another account than the one it runs
;;; for (root, `guix deploy'), so the Home service's default paths are
;;; resolved at runtime: a base (the account's home directory from its passwd
;;; entry, or its XDG state directory) plus a suffix.  The passwd entry is
;;; used rather than $HOME because the generated programs set HOME
;;; themselves.  The record is defined in `(r0man guix services gascity
;;; records root)', whose path fields accept it.

(define (gascity-runtime-file-name-display name)
  "Return a human-readable rendering of the runtime file name NAME, such as
`~/.gc' or `$XDG_STATE_HOME/gascity'."
  (string-append (case (gascity-runtime-file-name-base name)
                   ((home) "~")
                   ((state-home) "$XDG_STATE_HOME"))
                 (gascity-runtime-file-name-suffix name)))

(set-record-type-printer! <gascity-runtime-file-name>
  (lambda (name port)
    (format port "#<gascity-runtime-file-name ~a>"
            (gascity-runtime-file-name-display name))))

(define (gascity-runtime-file-name-suffix-for who name)
  (unless (and (string? name)
               (not (string-prefix? "/" name)))
    (raise (formatted-message
            (G_ "~a: expected a file name relative to the base directory, \
got ~s")
            who name)))
  (if (string-null? name) "" (string-append "/" name)))

(define* (gascity-home-file-name #:optional (name ""))
  "Return the file name NAME below the home directory of the account the
service runs as, resolved where the service runs rather than when it is
built.  NAME is relative; the empty string stands for the home directory
itself.  Only the Home service accepts such a file name."
  (make-gascity-runtime-file-name
   'home (gascity-runtime-file-name-suffix-for 'gascity-home-file-name name)))

(define* (gascity-state-home-file-name #:optional (name ""))
  "Return the file name NAME below the XDG state directory of the account the
service runs as ($XDG_STATE_HOME, or ~/.local/state), resolved where the
service runs rather than when it is built.  NAME is relative; the empty
string stands for the state directory itself.  Only the Home service accepts
such a file name."
  (make-gascity-runtime-file-name
   'state-home
   (gascity-runtime-file-name-suffix-for 'gascity-state-home-file-name name)))

(define (gascity-file-name-append name . parts)
  "Return the file name NAME, a string or a runtime file name, with the
strings PARTS appended, of the same kind as NAME."
  (if (gascity-runtime-file-name? name)
      (make-gascity-runtime-file-name
       (gascity-runtime-file-name-base name)
       (apply string-append (gascity-runtime-file-name-suffix name) parts))
      (apply string-append name parts)))

(define (gascity-normalize-absolute-file-name path)
  "Return PATH, an absolute file name string, normalized lexically for
comparison: repeated slashes and `.' components are dropped, `..' removes the
preceding component but never escapes above `/`, and a trailing slash is
dropped except for `/` itself.  Symbolic links are not resolved."
  (let loop ((components (string-split path #\/))
             (normalized '()))
    (cond
     ((null? components)
      (if (null? normalized)
          "/"
          (string-append "/" (string-join (reverse normalized) "/"))))
     ((member (car components) '("" "."))
      (loop (cdr components) normalized))
     ((string=? ".." (car components))
      (loop (cdr components)
            (if (null? normalized) '() (cdr normalized))))
     (else
      (loop (cdr components)
            (cons (car components) normalized))))))

(define (gascity-normalize-file-name name)
  "Return NAME, an absolute file name string or a runtime file name,
normalized lexically for comparison.  The base of a runtime file name counts
as its root, so a suffix cannot escape above it.  Symbolic links are not
resolved: the comparison is lexical."
  (if (gascity-runtime-file-name? name)
      (let* ((base (gascity-runtime-file-name-base name))
             (suffix (gascity-runtime-file-name-suffix name))
             (normalized (if (string-null? suffix)
                             ""
                             (let ((path (gascity-normalize-absolute-file-name
                                          suffix)))
                               (if (string=? path "/") "" path)))))
        (make-gascity-runtime-file-name base normalized))
      (gascity-normalize-absolute-file-name name)))

(define (gascity-file-name-key name)
  "Return a string that identifies the file name NAME, a string or a runtime
file name, for comparisons and messages.  Aliases that differ only in
repeated slashes, `.', `..' or a trailing slash have the same key.  The key
keeps the human-readable display of a runtime file name; symbolic links are
not resolved."
  (let ((name (gascity-normalize-file-name name)))
    (if (gascity-runtime-file-name? name)
        (gascity-runtime-file-name-display name)
        name)))

(define %gascity-runtime-home
  ;; Guile core only: this runs in Shepherd as well as in the programs.
  #~(passwd:dir (getpwuid (getuid))))

(define %gascity-runtime-state-home
  #~(let ((state (getenv "XDG_STATE_HOME")))
      (if (and state (string-prefix? "/" state))
          state
          (string-append #$%gascity-runtime-home "/.local/state"))))

(define (gascity-file-name->gexp name)
  "Return what a gexp should splice for the file name NAME: NAME itself when
it is not a runtime file name, otherwise a gexp that resolves it where it is
evaluated."
  (if (gascity-runtime-file-name? name)
      (let ((base (case (gascity-runtime-file-name-base name)
                    ((home) %gascity-runtime-home)
                    ((state-home) %gascity-runtime-state-home)))
            (suffix (gascity-runtime-file-name-suffix name)))
        (if (string-null? suffix)
            base
            #~(string-append #$base #$suffix)))
      name))

(define (gascity-uses-state-home? name)
  "Return #t when NAME is a runtime file name below the XDG state
directory."
  (and (gascity-runtime-file-name? name)
       (eq? 'state-home (gascity-runtime-file-name-base name))))

(define (gascity-supervisor-user config)
  "Return the user name the supervisor instance CONFIG runs as."
  (let ((user (gascity-supervisor-configuration-user config)))
    (if (toml-unset? user) %gascity-user user)))

(define (gascity-supervisor-user-name config)
  "Return the name of the user the supervisor instance CONFIG runs as, for
the programs and the environment the service generates: a string, or, for a
`user' of `current' (the Home service), a gexp that looks up the name of the
running process's uid."
  (let ((user (gascity-supervisor-user config)))
    (if (eq? user 'current)
        #~(passwd:name (getpwuid (getuid)))
        user)))

(define (gascity-supervisor-group config)
  "Return the group name the supervisor instance CONFIG runs as."
  (let ((group (gascity-supervisor-configuration-group config)))
    (if (toml-unset? group) %gascity-group group)))

(define (gascity-supervisor-state-directory config)
  "Return the state directory of the supervisor instance CONFIG, the home of
its account and the parent of its derived city directories."
  (let ((directory (gascity-supervisor-configuration-state-directory config)))
    (if (toml-unset? directory) %gascity-state-directory directory)))

(define (gascity-supervisor-home-directory config)
  "Return the HOME of the supervisor instance CONFIG, the home of the account
it runs as: the state directory for the system service, the user's own home
for the Home service (a `user' of `current')."
  (if (eq? (gascity-supervisor-configuration-user config) 'current)
      (gascity-home-file-name)
      (gascity-supervisor-state-directory config)))

(define (gascity-supervisor-log-directory config)
  "Return the log directory of the supervisor instance CONFIG."
  (let ((directory (gascity-supervisor-configuration-log-directory config)))
    (if (toml-unset? directory) %gascity-log-directory directory)))

(define (gascity-supervisor-gc-home config)
  "Return the GC_HOME of the supervisor instance CONFIG: its `gc-home' field,
`<state-directory>/.gc' otherwise.  The registry, settings, control socket
and instance lock all live under it."
  (let ((home (gascity-supervisor-configuration-gc-home config)))
    (if (toml-unset? home)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/.gc")
        home)))

(define (gascity-supervisor-bind config)
  "Return the API bind address of the supervisor instance CONFIG: its `bind'
field, falling back to the bind of its settings record, or \"127.0.0.1\".  A
settings bind that is unset or blank counts as absent, as Gas City defaults a
blank bind to 127.0.0.1."
  (let ((bind (gascity-supervisor-configuration-bind config)))
    (if (toml-unset? bind)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (toml-unset? settings)
              %gascity-default-bind
              (let ((settings-bind
                     (gascity-supervisor-settings-configuration-bind settings)))
                (if (gascity-blank? settings-bind)
                    %gascity-default-bind
                    settings-bind))))
        bind)))

(define (gascity-supervisor-port config)
  "Return the API port the supervisor instance CONFIG binds (an integer), or
`unset': its `port' field, falling back to the port of its settings record.  A
settings port `<= 0' counts as unset, as Gas City resolves it to the default."
  (let ((port (gascity-supervisor-configuration-port config)))
    (if (toml-unset? port)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (toml-unset? settings)
              'unset
              (let ((settings-port
                     (gascity-supervisor-settings-configuration-port settings)))
                (if (or (toml-unset? settings-port) (<= settings-port 0))
                    'unset
                    settings-port))))
        port)))

(define (gascity-supervisor-secrets-file config)
  "Return the dotenv file the supervisor instance CONFIG loads into its
environment, `<gc-home>/secrets.env' by default.  The file holds the values
of the `$VAR' references of the generated TOML and is read only at runtime,
so it never enters the store."
  (let ((file (gascity-supervisor-configuration-secrets-file config)))
    (if (toml-unset? file)
        (gascity-file-name-append (gascity-supervisor-gc-home config)
                                  "/secrets.env")
        file)))

(define (gascity-supervisor-dolt-user-name config)
  "Return the effective Dolt `user.name' of the supervisor instance CONFIG:
the `user-name' of its `dolt' record, or the default identity when
unset."
  (let ((name (gascity-supervisor-dolt-configuration-user-name
               (gascity-supervisor-configuration-dolt config))))
    (if (toml-unset? name) %gascity-default-dolt-user-name name)))

(define (gascity-supervisor-dolt-user-email config)
  "Return the effective Dolt `user.email' of the supervisor instance CONFIG:
the `user-email' of its `dolt' record, or the default identity when
unset."
  (let ((email (gascity-supervisor-dolt-configuration-user-email
                (gascity-supervisor-configuration-dolt config))))
    (if (toml-unset? email) %gascity-default-dolt-user-email email)))

(define (gascity-supervisor-dolt-config-file config)
  "Return the path of the Dolt global configuration file of the supervisor
instance CONFIG: `$HOME/.dolt/config_global.json', where Dolt looks for it."
  (gascity-file-name-append (gascity-supervisor-home-directory config)
                            "/.dolt/config_global.json"))

(define (gascity-supervisor-dolt-settings config)
  "Return what the activation merges into the Dolt global configuration file
of the supervisor instance CONFIG, as an alist of `config_global.json' keys
and values: the identity, then the `extra-settings' of its `dolt' record."
  `(("user.name" . ,(gascity-supervisor-dolt-user-name config))
    ("user.email" . ,(gascity-supervisor-dolt-user-email config))
    ,@(gascity-supervisor-dolt-configuration-extra-settings
       (gascity-supervisor-configuration-dolt config))))

(define (gascity-supervisor-dolt-defaults config)
  "Return the keys of `gascity-supervisor-dolt-settings' that are only
defaults for the supervisor instance CONFIG, i.e. the identity fields left
unset: the activation sets them only when `config_global.json' has no value
yet, while every other key is always set."
  (let ((dolt (gascity-supervisor-configuration-dolt config)))
    (append
     (if (toml-unset? (gascity-supervisor-dolt-configuration-user-name dolt))
         '("user.name")
         '())
     (if (toml-unset? (gascity-supervisor-dolt-configuration-user-email dolt))
         '("user.email")
         '()))))

(define (gascity-supervisor-id-suffix config)
  "Return the suffix that tells the names of the supervisor instance CONFIG
apart from those of other instances: `-ID' when it has an id, the empty
string otherwise."
  (let ((id (gascity-supervisor-configuration-id config)))
    (if (toml-unset? id) "" (string-append "-" id))))

(define (gascity-supervisor-log-directory-file config extension)
  "Return `<log-directory>/supervisor<id-suffix>EXTENSION' for the supervisor
instance CONFIG."
  (gascity-file-name-append (gascity-supervisor-log-directory config)
                            "/supervisor"
                            (gascity-supervisor-id-suffix config)
                            extension))

(define (gascity-supervisor-log-file config)
  "Return the log file of the supervisor instance CONFIG, named after its id."
  (gascity-supervisor-log-directory-file config ".log"))

(define (gascity-city-directory config city)
  "Return the directory of CITY under the supervisor instance CONFIG: its
`directory' field, `<state-directory>/<name>' otherwise."
  (let ((directory (gascity-city-configuration-directory city)))
    (if (toml-unset? directory)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/" (gascity-city-configuration-name city))
        directory)))

(define (gascity-city-effective-socket city)
  "Return the tmux socket name of CITY: its `[session].socket' when that is
set to a non-blank string, its name otherwise."
  (let ((session (gascity-city-configuration-session city)))
    (if (toml-unset? session)
        (gascity-city-configuration-name city)
        (let ((socket (gascity-session-configuration-socket session)))
          (if (gascity-blank? socket)
              (gascity-city-configuration-name city)
              socket)))))

(define* (gascity-supervisor-service-symbol base config #:key home?)
  "Return the Shepherd service name BASE of the supervisor instance CONFIG,
suffixed with its id and, with HOME?, prefixed with `home-'."
  (string->symbol (string-append (if home? "home-" "") base
                                 (gascity-supervisor-id-suffix config))))

(define* (gascity-supervisor-provision config #:key home?)
  "Return the Shepherd service name of the provision one-shot of the
supervisor instance CONFIG: `gascity-provision' (`home-gascity-provision'
with HOME?), suffixed with its id."
  (gascity-supervisor-service-symbol "gascity-provision" config #:home? home?))

(define* (gascity-supervisor-shepherd-service-name config #:key home?)
  "Return the Shepherd service name of the supervisor instance CONFIG:
`gascity-supervisor' (`home-gascity-supervisor' with HOME?), suffixed with
its id."
  (gascity-supervisor-service-symbol "gascity-supervisor" config #:home? home?))

(define (gascity-supervisor-cities config)
  "Return the enabled cities of the supervisor instance CONFIG."
  (filter gascity-city-configuration-enabled?
          (gascity-supervisor-configuration-cities config)))


;;;
;;; `files' and `rig-files' entries.
;;;
;;; Each entry is `(DESTINATION . SOURCE)'.  SOURCE is a file-like object or
;;; an absolute file name (a file, or a directory installed below
;;; DESTINATION), or a `gascity-symlink'.  The activation records what it
;;; installed in a manifest and removes what a later generation drops.

(define-record-type <gascity-symlink>
  (gascity-symlink target)
  gascity-symlink?
  ;; A string, or a file-like object or `file-append' lowering to a file name.
  (target gascity-symlink-target))

;; Defined in `(r0man guix services gascity activation)' so the validation
;; here and the activation program share one list.
(define %gascity-files-manifest gascity-files-manifest)

(define %gascity-reserved-destinations gascity-reserved-destinations)

(define (gascity-valid-destination? destination)
  "Return true when DESTINATION is `.' (the root itself, for a directory
source) or a non-empty relative file name whose components are neither empty,
`.' nor `..', so it cannot escape its root."
  (or (equal? destination ".")
      (gascity-relative-file-name? destination)))

(define (gascity-validate-files city field entries)
  "Raise a `formatted-message' unless ENTRIES, the FIELD (`files' or
`rig-files') of CITY, is a list of (DESTINATION . SOURCE) pairs with valid,
distinct, non-reserved destinations and a file-like, absolute file name or
`gascity-symlink' source."
  (define name (gascity-city-configuration-name city))
  (for-each
   (lambda (entry)
     (let ((destination (car entry))
           (source (cdr entry)))
       (unless (gascity-valid-destination? destination)
         (raise (formatted-message
                 (G_ "gascity: city ~s: '~a' destination ~s must be \".\" or \
a relative file name without empty, '.' or '..' components")
                 name field destination)))
       (when (member destination %gascity-reserved-destinations)
         (raise (formatted-message
                 (G_ "gascity: city ~s: '~a' destination ~s is written by the \
service itself")
                 name field destination)))
       (unless (or (file-like? source)
                   (gexp? source)
                   (and (string? source) (string-prefix? "/" source))
                   (and (gascity-symlink? source)
                        (let ((target (gascity-symlink-target source)))
                          (or (and (string? target)
                                   (not (string-null? target)))
                              (file-like? target)
                              (gexp? target)))))
         (raise (formatted-message
                 (G_ "gascity: city ~s: '~a' source for ~s must be a \
file-like object, an absolute file name or a gascity-symlink, got ~s")
                 name field destination source)))))
   entries)
  (let ((duplicates (gascity-find-duplicates (map car entries))))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: city ~s: '~a' declares ~s more than once")
              name field (car duplicates))))))

(define (gascity-files-entry->gexp entry)
  "Return a gexp lowering to the (DESTINATION KIND SOURCE) list the
activation program installs for ENTRY, a `files'/`rig-files' pair."
  (let ((destination (car entry))
        (source (cdr entry)))
    (if (gascity-symlink? source)
        #~(list #$destination 'symlink #$(gascity-symlink-target source))
        #~(list #$destination 'file #$source))))


;;;
;;; Validation and normalization.
;;;

(define %gascity-id-char-set
  ;; Characters allowed in a supervisor id: it becomes a Shepherd service
  ;; name, part of the log file name and part of the gc-home socket path.
  (char-set-intersection char-set:ascii
                         (char-set-union char-set:letter+digit
                                         (string->char-set "._-"))))

(define (gascity-valid-id? id)
  (and (string? id)
       (not (string-null? id))
       (string-every %gascity-id-char-set id)))

(define (gascity-describe-value value)
  "Return a short description of VALUE for an error message: the type of a
record instead of all its fields (a city record prints as hundreds of
characters), the first elements of a list, and anything else as `write'
shows it, cut at 60 characters."
  (cond
   ((and (record? value)
         (not (file-like? value)))
    (format #f "a ~a record"
            (record-type-name (record-type-descriptor value))))
   ((and (list? value) (pair? value))
    (string-append
     "a list of "
     (string-join (map gascity-describe-value (take value (min 3 (length value))))
                  ", ")
     (if (> (length value) 3) ", ..." "")))
   (else
    (let ((text (format #f "~s" value)))
      (if (> (string-length text) 60)
          (string-append (string-take text 57) "...")
          text)))))

(define (gascity-duplicate-owners owners key)
  "Return `(KEY OWNER ...)' for the first repeated key of OWNERS according to
KEY, or #f when all keys are distinct.  OWNER ... are the elements of OWNERS
whose key is KEY, in their original order."
  (let* ((keyed (map (lambda (owner) (cons (key owner) owner)) owners))
         (duplicates (gascity-find-duplicates (map car keyed))))
    (and (pair? duplicates)
         (let ((duplicate (car duplicates)))
           (cons duplicate
                 (map cdr (filter (lambda (entry)
                                    (equal? duplicate (car entry)))
                                  keyed)))))))

(define* (gascity-supervisor-configurations value
                                            #:key (runtime-file-names? #f))
  "Return the normalized list of <gascity-supervisor-configuration> records
the service VALUE stands for, validating it and filling in derived values.
The path fields may hold runtime file names (see `gascity-home-file-name')
only when RUNTIME-FILE-NAMES? is true, which is what the Home service passes.

Raise a `formatted-message' when VALUE is not a list of records, when an id
is invalid or two instances would provide the same Shepherd service, when a
multi-instance service leaves an effective `port' implicit, when two
instances share a `gc-home' or an effective `(bind, port)', when two enabled
cities share a directory, or when two enabled cities of supervisors running
as the same user share an effective tmux socket.  Paths are compared lexically
after normalizing repeated slashes, `.` and `..` components and trailing
slashes; symbolic links are not resolved.  A lone instance defaults to
port 8372; blank settings binds and non-positive settings ports count as
unset."
  (unless (and (list? value)
               (every gascity-supervisor-configuration? value))
    (raise (formatted-message
            (G_ "gascity: the service value must be a list of \
<gascity-supervisor-configuration> records, got ~a; write (list \
(gascity-supervisor-configuration ...)) or use gascity-service-config")
            (gascity-describe-value value))))

  (define configs
    (map (lambda (config)
           (let ((id (gascity-supervisor-configuration-id config)))
             (unless (or (toml-unset? id) (gascity-valid-id? id))
               (raise (formatted-message
                       (G_ "gascity: invalid supervisor id ~s (expected a \
non-empty string of letters, digits, '.', '_', and '-')")
                       id)))
             (gascity-supervisor-configuration
              (inherit config)
              (id (if (toml-unset? id) 'unset id)))))
         value))

  (define normalized
    (if (= (length configs) 1)
        (let ((config (car configs)))
          (if (toml-unset? (gascity-supervisor-port config))
              (list (gascity-supervisor-configuration
                     (inherit config) (port %gascity-default-port)))
              configs))
        (begin
          (for-each
           (lambda (config)
             (when (toml-unset? (gascity-supervisor-port config))
               (raise (formatted-message
                       (G_ "gascity: every supervisor instance must set \
'port' explicitly when the service has more than one; ~a does not")
                       (gascity-supervisor-provision config)))))
           configs)
          configs)))

  (for-each (lambda (config)
              (gascity-validate-supervisor
               config #:runtime-file-names? runtime-file-names?))
            normalized)

  (let ((duplicate (gascity-duplicate-owners
                    normalized gascity-supervisor-provision)))
    (when duplicate
      (raise (formatted-message
              (G_ "gascity: more than one supervisor instance would provide \
the Shepherd service '~a'; give each instance a distinct 'id'")
              (car duplicate)))))

  (let ((duplicate (gascity-duplicate-owners
                    normalized
                    (lambda (config)
                      (gascity-file-name-key
                       (gascity-supervisor-gc-home config))))))
    (when duplicate
      (raise (formatted-message
              (G_ "gascity: more than one supervisor instance uses 'gc-home' \
~s; each instance needs its own gc-home so it has its own socket and lock")
              (car duplicate)))))

  (let ((duplicate (gascity-duplicate-owners
                    normalized
                    (lambda (config)
                      (cons (gascity-supervisor-bind config)
                            (gascity-supervisor-port config))))))
    (when duplicate
      (let ((key (car duplicate)))
        (raise (formatted-message
                (G_ "gascity: more than one supervisor instance binds \
~a:~a; each instance needs a distinct (bind, port)")
                (car key) (cdr key))))))

  (let* ((cities
          (append-map (lambda (config)
                        (map (lambda (city) (cons config city))
                             (gascity-supervisor-cities config)))
                      normalized))
         (duplicate
          (gascity-duplicate-owners
           cities
           (lambda (entry)
             (gascity-file-name-key
              (gascity-city-directory (car entry) (cdr entry)))))))
    (when duplicate
      (let ((directory (car duplicate))
            (owners (cdr duplicate)))
        (raise (formatted-message
                (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
share the directory ~s; each enabled city needs its own directory")
                (gascity-city-configuration-name (cdr (car owners)))
                (gascity-supervisor-shepherd-service-name (car (car owners)))
                (gascity-city-configuration-name (cdr (cadr owners)))
                (gascity-supervisor-shepherd-service-name (car (cadr owners)))
                directory))))
    (let ((duplicate
           (gascity-duplicate-owners
            cities
            (lambda (entry)
              (cons (gascity-supervisor-user (car entry))
                    (gascity-city-effective-socket (cdr entry)))))))
      (when duplicate
        (let* ((key (car duplicate))
               (user (car key))
               (user-label (if (eq? user 'current)
                               "the current user"
                               user))
               (socket (cdr key))
               (owners (cdr duplicate)))
          (raise (formatted-message
                  (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
run as the same user (~a) and would share the tmux socket ~s; set a distinct \
[session].socket or city name")
                  (gascity-city-configuration-name (cdr (car owners)))
                  (gascity-supervisor-shepherd-service-name (car (car owners)))
                  (gascity-city-configuration-name (cdr (cadr owners)))
                  (gascity-supervisor-shepherd-service-name (car (cadr owners)))
                  user-label socket)))))
    ;; Each city converges the files of its rigs, so two cities sharing a
    ;; rig would keep deleting each other's files.
    (let ((duplicate
           (gascity-duplicate-owners
            (append-map
             (lambda (entry)
               (let ((rigs (gascity-city-configuration-rigs (cdr entry))))
                 (filter-map
                  (lambda (rig)
                    (let ((path (gascity-rig-configuration-path rig)))
                      (and (not (toml-unset? path))
                           (cons path entry))))
                  (if (toml-unset? rigs) '() rigs))))
             cities)
            (lambda (rig) (gascity-file-name-key (car rig))))))
      (when duplicate
        (let ((owners (cdr duplicate)))
          (raise (formatted-message
                  (G_ "gascity: the enabled cities ~s of ~a and ~s of ~a \
share the rig ~s; a rig belongs to one city")
                  (gascity-city-configuration-name (cddr (car owners)))
                  (gascity-supervisor-shepherd-service-name
                   (cadr (car owners)))
                  (gascity-city-configuration-name (cddr (cadr owners)))
                  (gascity-supervisor-shepherd-service-name
                   (cadr (cadr owners)))
                  (car duplicate)))))))

  normalized)

(define %gascity-privileged-groups
  ;; Groups that hand their members root, devices or other users' data.  The
  ;; agents run anything their account can, so a Gas City account never
  ;; joins one.
  '("root" "wheel" "sudo" "docker" "libvirt" "kvm" "video" "input" "netdev"
    "disk"))

(define %gascity-reserved-environment-variables
  ;; Variables `environment-variables' may not set, with the field that
  ;; controls each instead.
  '(("HOME" . "the account's home (for the system service, \
'state-directory')")
    ("GC_HOME" . "'gc-home'")
    ("PATH" . "'packages' and 'path-directories'")
    ("GIT_CONFIG_GLOBAL" . "'git-config'")
    ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"
     . "'preserve-sessions-on-stop?'")))

(define (gascity-environment-variable-name entry)
  "Return the name of ENTRY, a `NAME=value' string."
  (substring entry 0 (string-index entry #\=)))

(define %gascity-city-name-start-char-set
  ;; ASCII letters and digits.
  (char-set-intersection char-set:ascii char-set:letter+digit))

(define (gascity-city-name? name)
  "Return #t when NAME can be the registry name of a city and the last
component of its default directory: a non-empty string matching
^[a-zA-Z0-9][a-zA-Z0-9._-]*$."
  (and (string? name)
       (not (string-null? name))
       (char-set-contains? %gascity-city-name-start-char-set
                           (string-ref name 0))
       (string-every %gascity-id-char-set name)))

(define (gascity-validate-supervisor-dolt supervisor dolt)
  "Raise a `formatted-message' when the `extra-settings' of DOLT, the
<gascity-supervisor-dolt-configuration> of the supervisor instance named
SUPERVISOR, has a key twice or sets an identity key."
  (let ((settings (gascity-supervisor-dolt-configuration-extra-settings
                   dolt)))
    (for-each
     (lambda (entry)
       (when (member (car entry) '("user.name" "user.email"))
         (raise (formatted-message
                 (G_ "gascity: ~a: dolt: field 'extra-settings' may \
not set ~s; use the field '~a' of the record instead")
                 supervisor (car entry)
                 (if (string=? (car entry) "user.name")
                     'user-name
                     'user-email)))))
     settings)
    (let ((duplicates (gascity-find-duplicates (map car settings))))
      (unless (null? duplicates)
        (raise (formatted-message
                (G_ "gascity: ~a: dolt: field 'extra-settings' has \
the key ~s more than once")
                supervisor (car duplicates)))))))

(define* (gascity-validate-supervisor config #:key (runtime-file-names? #f))
  "Raise a `formatted-message' unless the supervisor instance CONFIG and its
cities are well formed beyond the field types the records check.  The path
fields may be runtime file names only when RUNTIME-FILE-NAMES? is true, and
`user' may be `current' only then.  The `city.toml' and `pack.toml' fields
are left to the TOML emitter."
  (define name (gascity-supervisor-shepherd-service-name config))

  (let* ((settings (gascity-supervisor-configuration-settings config))
         (port (if (toml-unset? settings)
                   'unset
                   (gascity-supervisor-settings-configuration-port settings))))
    (unless (toml-unset? port)
      (when (> port 65535)
        (raise (formatted-message
                (G_ "gascity: ~a: the settings port ~a is out of range; a \
port is an integer from 1 to 65535 (a value <= 0 means the default)")
                name port)))))

  ;; What only the Home service may use.
  (unless runtime-file-names?
    (when (eq? 'current (gascity-supervisor-configuration-user config))
      (raise (formatted-message
              (G_ "gascity: ~a: 'user' must be a user name, got current")
              name)))
    (for-each
     (lambda (field value)
       (when (gascity-runtime-file-name? value)
         (raise (formatted-message
                 (G_ "gascity: ~a: '~a' must be an absolute file name, got ~a")
                 name field (gascity-file-name-key value)))))
     '(gc-home state-directory log-directory secrets-file)
     (list (gascity-supervisor-configuration-gc-home config)
           (gascity-supervisor-configuration-state-directory config)
           (gascity-supervisor-configuration-log-directory config)
           (gascity-supervisor-configuration-secrets-file config))))

  (let ((names (map gascity-environment-variable-name
                    (gascity-supervisor-configuration-environment-variables
                     config))))
    ;; Overriding a variable a field controls would make the activation and
    ;; the supervisor disagree on where things are.
    (for-each
     (lambda (variable)
       (let ((owner (assoc-ref %gascity-reserved-environment-variables
                               variable)))
         (when owner
           (raise (formatted-message
                   (G_ "gascity: ~a: 'environment-variables' must not set \
~a, which the service derives from ~a; set that instead")
                   name variable owner)))))
     names)
    ;; Runtime paths below XDG_STATE_HOME would move if the generated
    ;; programs changed the variable half-way through.
    (when (and (member "XDG_STATE_HOME" names)
               (any gascity-uses-state-home?
                    (cons (gascity-supervisor-configuration-secrets-file config)
                          (append
                           (list (gascity-supervisor-state-directory config)
                                 (gascity-supervisor-home-directory config)
                                 (gascity-supervisor-log-directory config)
                                 (gascity-supervisor-gc-home config))
                           (map gascity-city-configuration-directory
                                (gascity-supervisor-configuration-cities
                                 config))))))
      (raise (formatted-message
              (G_ "gascity: ~a: 'environment-variables' must not set \
XDG_STATE_HOME, which a path of the service is resolved from; set the path \
explicitly instead")
              name)))
    (let ((duplicates (gascity-find-duplicates names)))
      (unless (null? duplicates)
        (raise (formatted-message
                (G_ "gascity: ~a: 'environment-variables' sets ~a more than \
once")
                name (car duplicates))))))
  ;; The environment ends up in the store, so it must not hold a literal
  ;; secret.
  (gascity-sanitize-and-validate
   (gascity-supervisor-configuration-environment-variables config))
  (gascity-validate-supervisor-dolt
   name (gascity-supervisor-configuration-dolt config))

  (let ((group (gascity-supervisor-group config)))
    ;; The Home service runs as the current user and ignores 'group'.
    (when (and (member group %gascity-privileged-groups)
               (not (member (gascity-supervisor-user config)
                            '(current "root"))))
      (raise (formatted-message
              (G_ "gascity: ~a runs its agents in the privileged group ~s; \
give it a group of its own")
              name group))))

  ;; The system activation gives the log directory to root, so it must not
  ;; be the state directory the service user owns.
  (when (and (not runtime-file-names?)
             (equal? (gascity-file-name-key
                      (gascity-supervisor-log-directory config))
                     (gascity-file-name-key
                      (gascity-supervisor-state-directory config))))
    (raise (formatted-message
            (G_ "gascity: ~a: 'log-directory' must not be the \
'state-directory' ~a")
            name (gascity-file-name-key
                  (gascity-supervisor-log-directory config)))))

  (gascity-validate-path-packages config)

  (for-each (lambda (city)
              (gascity-validate-city
               config city #:runtime-file-names? runtime-file-names?)
              (gascity-validate-city-providers city))
            (gascity-supervisor-configuration-cities config))

  (let ((duplicates
         (gascity-find-duplicates
          (map gascity-city-configuration-name
               (gascity-supervisor-configuration-cities config)))))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: ~a: the city ~s is declared more than once; \
city names must be unique per supervisor")
              name (car duplicates))))))

(define (gascity-validate-path-packages config)
  "Raise a `formatted-message' when the `packages' of the supervisor instance
CONFIG list another build of a tool its `package' already puts on PATH: such
a package would be shadowed and never run.  Packages are compared by home
page, since variants of a project share it but not their names."
  (let* ((name (gascity-supervisor-shepherd-service-name config))
         (package (gascity-supervisor-configuration-package config))
         (own (cons package
                    (filter-map gascity-input-package
                                (package-transitive-propagated-inputs
                                 package)))))
    (for-each
     (lambda (extra)
       (when (and (package? extra)
                  (not (memq extra own))
                  (package-home-page extra))
         (let ((shadowing (find (lambda (candidate)
                                  (equal? (package-home-page candidate)
                                          (package-home-page extra)))
                                own)))
           (when shadowing
             (raise (formatted-message
                     (G_ "gascity: ~a: 'packages' lists ~a, but 'package' \
(~a) already puts ~a first on PATH, so ~a would never run; drop it from \
'packages' (the service adds 'package' and what it propagates itself), or \
choose the 'package' that propagates the version you want")
                     name
                     (package-full-name extra "@")
                     (package-full-name package "@")
                     (package-full-name shadowing "@")
                     (package-full-name extra "@")))))))
     (gascity-supervisor-configuration-packages config))))

(define (gascity-validate-city-providers city)
  "Raise a `formatted-message' when CITY, a <gascity-city-configuration>,
names a provider that nothing declares, which makes `gc init' fail.  Even a
builtin provider needs a `[providers.NAME]' table.  The check only applies to
a city without `pack', `imports', `include' or `extra-toml', since those can
declare providers too."
  (define name (gascity-city-configuration-name city))

  (define (unset-or-empty? value)
    (or (toml-unset? value) (null? value)))

  (define declared
    (append
     (let ((providers (gascity-city-configuration-providers city)))
       (if (toml-unset? providers) '() (map car providers)))
     ;; `extra-config' may add `[providers.NAME]' tables.
     (append-map
      (lambda (node)
        (if (and (toml-table? node)
                 (string=? "providers" (toml-table-key node)))
            (filter-map (lambda (child)
                          (and (toml-table? child) (toml-table-key child)))
                        (toml-table-nodes node))
            '()))
      (gascity-city-configuration-extra-config city))))

  (define (check what provider)
    (when (and (string? provider)
               (not (string-null? (string-trim-both provider)))
               (not (member provider declared)))
      (raise (formatted-message
              (G_ "gascity: city '~a': ~a names the provider ~s, which \
'providers' does not declare; gc refuses such a city.  Add (providers (list \
(cons ~s (gascity-provider-configuration (base \"builtin:~a\"))))) for a \
provider gc ships, or a record with its 'command'")
              name what provider provider provider))))

  (when (and (toml-unset? (gascity-city-configuration-pack city))
             (unset-or-empty? (gascity-city-configuration-imports city))
             (unset-or-empty? (gascity-city-configuration-include city))
             (not (gascity-city-configuration-extra-toml city)))
    ;; Such a city has no agents of its own (see `gascity-validate-city').
    (let ((workspace (gascity-city-configuration-workspace city)))
      (when (gascity-workspace-configuration? workspace)
        (check "'workspace'"
               (gascity-workspace-configuration-provider workspace))))))

(define (gascity-builtin-system-pack-include? include)
  "Return #t if INCLUDE, an entry of the workspace `includes', names a builtin
system pack, `.gc/system/packs/NAME': the one kind of entry gc still loads
from a schema-2 city."
  (and (string? include)
       (let ((components (remove (lambda (component)
                                   (member component '("" ".")))
                                 (string-split (string-trim-both include)
                                               #\/))))
         (and (= 4 (length components))
              (equal? (take components 3) '(".gc" "system" "packs"))
              (not (string=? ".." (last components)))))))

(define* (gascity-validate-city config city #:key (runtime-file-names? #f))
  "Raise a `formatted-message' unless the service-level fields of CITY, a
<gascity-city-configuration> of the supervisor instance CONFIG, are well
formed beyond their types.  Its `directory' may be a runtime file name only
when RUNTIME-FILE-NAMES? is true."
  (define supervisor (gascity-supervisor-shepherd-service-name config))
  (define name (gascity-city-configuration-name city))

  (unless (gascity-city-name? name)
    (raise (formatted-message
            (G_ "gascity: ~a: city ~s: 'name' must be a non-empty string of \
ASCII letters, digits, '.', '_' and '-', starting with a letter or digit")
            supervisor name)))
  (let ((directory (gascity-city-configuration-directory city)))
    (when (and (not runtime-file-names?)
               (gascity-runtime-file-name? directory))
      (raise (formatted-message
              (G_ "gascity: ~a: city ~s: 'directory' must be an absolute \
file name, got ~a")
              supervisor name (gascity-file-name-key directory)))))

  (let ((rigs (gascity-city-configuration-rigs city)))
    (unless (toml-unset? rigs)
      (for-each
       (lambda (rig)
         (let ((rig-name (gascity-rig-configuration-name rig)))
           (unless (and (string? rig-name) (not (string-null? rig-name)))
             (raise (formatted-message
                     (G_ "gascity: ~a: city ~s: a rig 'name' must be a \
non-empty string, got ~s")
                     supervisor name rig-name)))
           (let ((path (gascity-rig-configuration-path rig)))
             (when (toml-unset? path)
               (raise (formatted-message
                       (G_ "gascity: ~a: city ~s: rig ~s: 'path' is \
required: gc does not start a city with a rig that has no path")
                       supervisor name rig-name)))
             (unless (gascity-absolute-file-name? path)
               (raise (formatted-message
                       (G_ "gascity: ~a: city ~s: rig ~s: 'path' must be \
an absolute file name, got ~s")
                       supervisor name rig-name path))))))
       rigs)
      (let ((duplicates (gascity-find-duplicates
                         (map gascity-rig-configuration-name rigs))))
        (unless (null? duplicates)
          (raise (formatted-message
                  (G_ "gascity: ~a: city ~s: the rig ~s is declared more \
than once")
                  supervisor name (car duplicates)))))
      ;; gc refuses rig prefixes that collide ignoring case.  Only explicit
      ;; prefixes are checked; gc derives the others from the rig names.
      (let ((duplicates
             (gascity-find-duplicates
              (filter-map (lambda (rig)
                            (let ((prefix
                                   (gascity-rig-configuration-prefix rig)))
                              (and (string? prefix)
                                   (not (string-null? prefix))
                                   (string-downcase prefix))))
                          rigs))))
        (unless (null? duplicates)
          (raise (formatted-message
                  (G_ "gascity: ~a: city ~s: two rigs have the prefix ~s; \
gc requires distinct prefixes")
                  supervisor name (car duplicates)))))))

  ;; gc refuses the PackV1 surfaces of `city.toml' unless the city's pack
  ;; has schema 1; `gc init' writes a schema-2 pack.
  (let* ((pack (gascity-city-configuration-pack city))
         (schema-1? (and (gascity-pack-configuration? pack)
                         (eqv? 1 (gascity-pack-configuration-schema pack))))
         (workspace (gascity-city-configuration-workspace city))
         (set-list (lambda (value)
                     (if (and (list? value) (pair? value)) value '()))))
    (unless schema-1?
      (unless (null? (set-list (gascity-city-configuration-agents city)))
        (raise (formatted-message
                (G_ "gascity: ~a: city ~s: 'agents' emits [[agent]] tables \
into city.toml, a PackV1 surface gc no longer loads; declare the agents in \
the 'agents' field of the city's 'pack' record instead")
                supervisor name)))
      (when (gascity-workspace-configuration? workspace)
        (let ((legacy
               (remove gascity-builtin-system-pack-include?
                       (set-list
                        (gascity-workspace-configuration-includes workspace)))))
          (unless (null? legacy)
            (raise (formatted-message
                    (G_ "gascity: ~a: city ~s: the workspace 'includes' ~s \
are a PackV1 surface gc no longer loads; import the packs with the 'imports' \
field of the city instead")
                    supervisor name legacy))))
        (unless (null? (set-list
                        (gascity-workspace-configuration-default-rig-includes
                         workspace)))
          (raise (formatted-message
                  (G_ "gascity: ~a: city ~s: the workspace \
'default-rig-includes' is a PackV1 surface gc no longer loads; use the \
'imports' of the city's 'defaults' record (defaults.rig.imports) instead")
                  supervisor name))))))

  (gascity-validate-files city "files" (gascity-city-configuration-files city))
  ;; An `agent.toml' the pack's agents generate may not be given as a file
  ;; too.
  (gascity-validate-files city "files" (gascity-city-files city))
  (gascity-validate-files city "rig-files"
                          (gascity-city-configuration-rig-files city))

  ;; A string `extra-toml' bypasses the document builders' secret check.
  (let ((extra-toml (gascity-city-configuration-extra-toml city)))
    (when (string? extra-toml)
      (gascity-sanitize-and-validate extra-toml))))

(define-syntax-rule (gascity-service-config field ...)
  "Return a service value holding a single
<gascity-supervisor-configuration>, so the common one-instance case is not a
one-element list."
  (list (gascity-supervisor-configuration field ...)))


;;;
;;; `.gc/site.toml': the machine-local workspace identity and rig paths.
;;;

(define (gascity-rig-site->toml rig)
  "Return the TOML nodes of RIG, a <gascity-rig-configuration>, as a
`.gc/site.toml' `[[rig]]' element."
  (append
   (gascity-serialize-string "name" (gascity-rig-configuration-name rig))
   (gascity-serialize-maybe-string "path" (gascity-rig-configuration-path rig))))

(define (gascity-city-site->toml-string city)
  "Return a gexp lowering to the `.gc/site.toml' text of CITY, a
<gascity-city-configuration>: its workspace name and prefix and one `[[rig]]'
entry per declared rig (name and path)."
  (let* ((workspace (gascity-city-configuration-workspace city))
         (nodes
          (append
           (if (toml-unset? workspace)
               '()
               (append
                (gascity-serialize-maybe-string
                 "workspace_name"
                 (gascity-workspace-configuration-name workspace))
                (gascity-serialize-maybe-string
                 "workspace_prefix"
                 (gascity-workspace-configuration-prefix workspace))))
           (gascity-serialize-subtables
            "rig" (gascity-city-configuration-rigs city) gascity-rig-site->toml))))
    (gascity-document->string (apply toml-document nodes) #f)))


;;;
;;; supervisor.toml.
;;;

(define (gascity-supervisor-effective-settings config)
  "Return the settings record whose `supervisor.toml' text the supervisor
instance CONFIG owns: its `settings' field, with the effective listener
`bind' and `port' of CONFIG layered over it.
CONFIG is normalized (see `gascity-supervisor-configurations'), so its port
is set."
  (let ((settings (gascity-supervisor-configuration-settings config)))
    (gascity-supervisor-settings-configuration
     (inherit (if (toml-unset? settings)
                  (gascity-supervisor-settings-configuration)
                  settings))
     (port (gascity-supervisor-port config))
     (bind (gascity-supervisor-bind config)))))

(define (gascity-supervisor-toml-string config)
  "Return a gexp lowering to the `supervisor.toml' text of the supervisor
instance CONFIG."
  (gascity-supervisor-settings->toml-string
   (gascity-supervisor-effective-settings config)))


;;;
;;; PATH.
;;;

(define (gascity-input-package input)
  "Return the package INPUT stands for, or #f when INPUT is not a package
input (transitive inputs are (LABEL PACKAGE OUTPUTS...) lists)."
  (cond ((package? input) input)
        ((and (pair? input) (package? (cadr input))) (cadr input))
        ((and (pair? input) (package? (car input))) (car input))
        (else #f)))

(define (gascity-supervisor-path-packages config)
  "Return the packages whose bin directories head the PATH of the supervisor
instance CONFIG: its `package' and the closure of the packages it propagates
(so every tool `gc' looks up by name is present), its `packages' field, plus
coreutils, git and the tools gc's bundled beads/dolt script runs by name."
  (let ((package (gascity-supervisor-configuration-package config)))
    (delete-duplicates
     (append
      (list package)
      (filter-map gascity-input-package
                  (package-transitive-propagated-inputs package))
      (gascity-supervisor-configuration-packages config)
      (list coreutils git sed gawk which bash sqlite netcat)))))

(define %gascity-resolved-environment
  ;; A gexp lowering to the (NAME . VALUE) pairs resolved when a process
  ;; starts: the CA bundle variables (git, gh, curl and Go each read a
  ;; different one).
  #~(let* ((bundle "/etc/ssl/certs/ca-certificates.crt")
           (file (or (getenv "SSL_CERT_FILE")
                     (and (file-exists? bundle) bundle)))
           (directory (or (getenv "SSL_CERT_DIR")
                          (and (file-exists? "/etc/ssl/certs")
                               "/etc/ssl/certs"))))
      (append
       (if file
           (list (cons "SSL_CERT_FILE" file)
                 (cons "GIT_SSL_CAINFO" file))
           '())
       (if directory
           (list (cons "SSL_CERT_DIR" directory))
           '()))))

(define %gascity-git-config-defaults
  ;; gc's bd script runs `git config --global beads.role maintainer' unless
  ;; it is set, which fails when GIT_CONFIG_GLOBAL is read-only.
  "[beads]\n\trole = maintainer\n")

(define (gascity-git-config-quote-path path)
  "Return PATH, an absolute file name string, as a double-quoted value of
Git's configuration syntax.  Spaces and single quotes need no escape inside
double quotes; a backslash and a double quote are escaped so Git recovers
PATH."
  (let ((port (open-output-string)))
    (write-char #\" port)
    (string-for-each
     (lambda (char)
       (case char
         ((#\\) (display "\\\\" port))
         ((#\") (display "\\\"" port))
         (else (write-char char port))))
     path)
    (write-char #\" port)
    (get-output-string port)))

(define (gascity-git-config-text git-config)
  "Return the list of strings and file-likes whose concatenation is the
global git configuration of a supervisor whose `git-config' is GIT-CONFIG:
`%gascity-git-config-defaults' followed by an include of GIT-CONFIG, so a
value GIT-CONFIG sets wins.  A string GIT-CONFIG must be a safe absolute file
name; it is quoted and escaped in the include directive.  A file-like object
is spliced as its store file name, quoted the same way."
  (when (string? git-config)
    (unless (gascity-absolute-file-name? git-config)
      (raise (formatted-message
              (G_ "gascity: git-config must be a safe absolute file name, \
got ~s")
              git-config))))
  (append
   (list %gascity-git-config-defaults "[include]\n\tpath = ")
   (if (string? git-config)
       (list (gascity-git-config-quote-path git-config))
       (list "\"" git-config "\""))
   (list "\n")))

(define (gascity-supervisor-git-config-file config)
  "Return the read-only global git configuration (GIT_CONFIG_GLOBAL) of the
supervisor instance CONFIG, whose `git-config' must be set: its `git-config'
plus the settings `gc' would otherwise try to write there."
  (apply mixed-text-file "gascity-git-config"
         (gascity-git-config-text
          (gascity-supervisor-configuration-git-config config))))

(define (gascity-supervisor-static-environment config)
  "Return the ordered alist of the non-secret environment variables of the
supervisor instance CONFIG whose values are known when the service is built:
(NAME . VALUE) pairs, VALUE a string, a gexp or a file-like object.  Both
the Shepherd environment and the activation and provision programs use it,
so they always agree."
  (let ((home (gascity-file-name->gexp
               (gascity-supervisor-home-directory config)))
        (user (gascity-supervisor-user-name config))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (packages (gascity-supervisor-path-packages config))
        (directories (gascity-supervisor-configuration-path-directories config))
        (git-config (gascity-supervisor-configuration-git-config config)))
    `(("HOME" . ,home)
      ;; Shepherd passes no other environment; git and agents read these.
      ("USER" . ,user)
      ("LOGNAME" . ,user)
      ("GC_HOME" . ,gc-home)
      ,@(if (gascity-supervisor-configuration-preserve-sessions-on-stop? config)
            ;; SIGTERM then shuts gc down without stopping the sessions.
            '(("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL" . "1"))
            '())
      ("PATH" . ,#~(string-join
                    (list #$@(map (lambda (package)
                                    (file-append package "/bin"))
                                  packages)
                          #$@directories)
                    ":"))
      ,@(if (toml-unset? git-config)
            '()
            `(("GIT_CONFIG_GLOBAL"
               . ,(gascity-supervisor-git-config-file config)))))))

(define (gascity-supervisor-environment-entry entry)
  "Return ENTRY, a (NAME . VALUE) pair of `gascity-supervisor-static-environment',
as a gexp lowering to the `NAME=value' string the Shepherd environment wants."
  (let ((name (car entry))
        (value (cdr entry)))
    (if (string? value)
        (string-append name "=" value)
        #~(string-append #$name "=" #$value))))

(define (gascity-supervisor-extra-environment-names config)
  "Return the names the operator's `environment-variables' of the supervisor
instance CONFIG set; they replace the service's own entries of those names."
  (map gascity-environment-variable-name
       (gascity-supervisor-configuration-environment-variables config)))

(define (gascity-supervisor-own-environment config)
  "Return the entries of `gascity-supervisor-static-environment' for the
supervisor instance CONFIG that its `environment-variables' do not override."
  (let ((overridden (gascity-supervisor-extra-environment-names config)))
    (remove (lambda (entry) (member (car entry) overridden))
            (gascity-supervisor-static-environment config))))

(define* (gascity-supervisor-environment config #:key home?)
  "Return a gexp lowering to the Shepherd environment-variables list of the
supervisor instance CONFIG: `gascity-supervisor-static-environment', the
entries resolved at startup, and the operator's `environment-variables',
which replace the service's entries of the same name.  With HOME?, as other
Home services do, the list also holds the variables of the Home Shepherd,
the user's login environment, that none of those entries set."
  (let ((extra (gascity-supervisor-configuration-environment-variables config))
        (overridden (gascity-supervisor-extra-environment-names config)))
    #~(let ((own
             (append
              (list #$@(map gascity-supervisor-environment-entry
                            (gascity-supervisor-own-environment config)))
              ;; Guile core only: this runs in the Shepherd process.
              (map (lambda (entry)
                     (string-append (car entry) "=" (cdr entry)))
                   (filter (lambda (entry)
                             (not (member (car entry) '#$overridden)))
                           #$%gascity-resolved-environment))
              (list #$@extra))))
        #$(if home?
              #~(let ((names (map (lambda (entry)
                                    (substring entry 0
                                               (string-index entry #\=)))
                                  own)))
                  (append own
                          (filter (lambda (entry)
                                    (let ((equals (string-index entry #\=)))
                                      (not (and equals
                                                (member (substring entry 0
                                                                   equals)
                                                        names)))))
                                  (default-environment-variables))))
              #~own))))

(define (gascity-supervisor-program-environment config)
  "Return a gexp that sets up, in the program running it, the same
environment `gascity-supervisor-environment' hands the supervisor: the
entries of `gascity-supervisor-static-environment', the entries resolved at
startup (`%gascity-resolved-environment'), and the operator's
`environment-variables' over both."
  #~(begin
      #$@(map (lambda (entry)
                #~(setenv #$(car entry) #$(cdr entry)))
              (gascity-supervisor-static-environment config))
      (for-each (lambda (entry)
                  (setenv (car entry) (cdr entry)))
                #$%gascity-resolved-environment)
      ;; Last, so that they win.
      (for-each (lambda (entry)
                  (let ((equals (string-index entry #\=)))
                    (setenv (substring entry 0 equals)
                            (substring entry (+ equals 1)))))
                '#$(gascity-supervisor-configuration-environment-variables
                    config))))


;;;
;;; Programs.
;;;

(define (gascity-activation-city config city)
  "Return a gexp lowering to the city entry `gascity-activate' takes for
CITY, a city of the supervisor instance CONFIG."
  (let* ((directory (gascity-file-name->gexp
                     (gascity-city-directory config city)))
         (pack (gascity-city-configuration-pack city))
         (files (gascity-city-files city))
         (rig-files (gascity-city-configuration-rig-files city))
         (rigs (gascity-city-configuration-rigs city))
         (rig-directories
          (filter-map
           (lambda (rig)
             (let ((path (gascity-rig-configuration-path rig)))
               (and (not (toml-unset? path)) path)))
           (if (toml-unset? rigs) '() rigs))))
    #~(list #$directory
            #$(gascity-city-site->toml-string city)
            #$(gascity-city->toml-string city)
            #$(if (toml-unset? pack)
                  #f
                  (gascity-pack->toml-string
                   pack
                   #:inline-agents?
                   (not (gascity-pack-agent-files? pack))))
            (list #$@(map gascity-files-entry->gexp files))
            (list #$@(map gascity-files-entry->gexp rig-files))
            (list #$@rig-directories)
            #$(gascity-city-configuration-install-packs? city)
            #$(gascity-city-configuration-soft-reload? city))))

(define* (gascity-supervisor-activation-program config #:key (chown? #t))
  "Return a Guile program, as a file-like object, that materializes the
files of the supervisor instance CONFIG: its directories, `supervisor.toml',
and for each enabled city `.gc/site.toml', `city.toml', `pack.toml' and
`files'/`rig-files'.  Unchanged files are left alone so a no-op reconfigure
does not disturb a running controller; a running city whose files changed is
re-synced and soft-reloaded.  It never runs `gc init'; provisioning does.

When CHOWN? is true (system activation, as root), root only creates the
state and log directories and the provision log, then drops privileges to
the service user before writing anything below the state directory, where
the agents could plant symbolic links.  The Home activation passes CHOWN? #f
and writes everything as the user.

The program body lives in `(r0man guix services gascity activation)'."
  (let ((user (gascity-supervisor-user-name config))
        (group (gascity-supervisor-group config))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config)))
        (log-directory (gascity-file-name->gexp
                        (gascity-supervisor-log-directory config)))
        (provision-log-file (gascity-file-name->gexp
                             (gascity-supervisor-provision-log-file config)))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (home-directory (gascity-file-name->gexp
                         (gascity-supervisor-home-directory config)))
        (supervisor-toml (gascity-supervisor-toml-string config))
        (dolt-config-file (gascity-file-name->gexp
                           (gascity-supervisor-dolt-config-file config)))
        (dolt-settings
         (gascity-supervisor-dolt-settings config))
        (dolt-defaults
         (gascity-supervisor-dolt-defaults config))
        (cities (gascity-supervisor-cities config)))
    (program-file
     "gascity-activation"
     (with-extensions (list guile-json-4)
       (with-imported-modules '((guix build utils)
                                (r0man guix services gascity activation)
                                (r0man guix services gascity dolt-config)
                                (r0man guix services gascity script))
         #~(begin
             (use-modules (r0man guix services gascity activation))

             (define user #$user)
             (define group #$group)

             (define gc #$(file-append (gascity-supervisor-configuration-package
                                        config)
                                       "/bin/gc"))

             (gascity-activate
              #:user user
              #:group group
              #:chown? #$(and chown? #t)
              #:gc gc
              #:state-directory #$state-directory
              #:log-directory #$log-directory
              #:provision-log-file #$provision-log-file
              #:gc-home #$gc-home
              #:home-directory #$home-directory
              #:supervisor-toml #$supervisor-toml
              #:dolt-config-file #$dolt-config-file
              #:dolt-settings '#$dolt-settings
              #:dolt-defaults '#$dolt-defaults
              #:environment (lambda ()
                              #$(gascity-supervisor-program-environment config))
              #:cities (list #$@(map (lambda (city)
                                       (gascity-activation-city config city))
                                     cities)))))))))

(define (gascity-provision-city config city)
  "Return a gexp lowering to the city entry `gascity-provision' takes for
CITY, a city of the supervisor instance CONFIG."
  #~(list #$(gascity-file-name->gexp
              (gascity-city-directory config city))
          #$(gascity-city-site->toml-string city)
          #$(gascity-city-configuration-genesis? city)
          #$(gascity-city-configuration-install-packs? city)
          #$(gascity-city-configuration-register? city)
          #$(gascity-city-configuration-name city)))

(define (gascity-supervisor-provision-program config)
  "Return a Guile program, as a file-like object, that provisions the
supervisor instance CONFIG as the service user: for each enabled city it
writes `.gc/site.toml' and runs `gc init', then merges the cities into
`<gc-home>/cities.toml' under its lock, reloading a running supervisor when
the registry changed, and re-syncs the imports of `install-packs?' cities.
It needs network access only for `install-packs?'.

Every supervisor start re-runs this program, so it is idempotent: a stamp
under `<gc-home>' records the inputs of the last successful run and a rerun
with the same inputs does nothing.  The \"already initialized\" exit code 2
of `gc init' counts as success.

The program body lives in `(r0man guix services gascity provision)'."
  (let ((user (gascity-supervisor-user-name config))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (gc (file-append (gascity-supervisor-configuration-package config)
                         "/bin/gc"))
        (cities (gascity-supervisor-cities config)))
    (program-file
     "gascity-provision"
     (with-imported-modules '((guix build utils)
                              (guix build syscalls)
                              (r0man guix services gascity provision)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (r0man guix services gascity provision))

           (define gc #$gc)

           (gascity-provision
            #:user #$user
            #:gc gc
            #:gc-home #$gc-home
            #:log-file #$(gascity-file-name->gexp
                         (gascity-supervisor-provision-log-file config))
            #:failure-file #$(gascity-file-name->gexp
                             (gascity-supervisor-activation-failure-file config))
            #:stamp-file #$(gascity-file-name->gexp
                           (gascity-supervisor-provision-stamp-file config))
            #:environment (lambda ()
                            #$(gascity-supervisor-program-environment config))
            #:cities (list #$@(map (lambda (city)
                                     (gascity-provision-city config city))
                                   cities))))))))

(define (gascity-supervisor-program config)
  "Return a Guile program, as a file-like object, that loads the dotenv
`secrets-file' of the supervisor instance CONFIG into its environment (mode
0600, owned by the service user, or a decrypted path such as a sops-guix
output) and then execs `gc supervisor run', so no secret enters the store.
It takes the secrets file as its first argument, since it may be a runtime
file name that Shepherd resolves, and `default' as its second when that file
is the default one, which it creates empty when missing.  Parse errors are
logged by line number without line text or values; valid entries still load."
  (let ((package (gascity-supervisor-configuration-package config)))
    (program-file
     "gascity-supervisor"
     (with-imported-modules '((guix build utils)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (guix build utils)
                        (ice-9 textual-ports)
                        (r0man guix services gascity script))

           (define (log fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity-supervisor: " fmt "~%")
                    args)
             (force-output (current-error-port)))

           (define secrets-file (cadr (command-line)))
           (define default-secrets-file?
             (string=? (caddr (command-line)) "default"))

           ;; Variables the service controls: a secrets file setting one
           ;; would make the supervisor disagree with the activation.
           (define reserved-variables
             '#$(cons* "XDG_STATE_HOME" "USER" "LOGNAME"
                       (map car %gascity-reserved-environment-variables)))

           (define (load-secrets file)
             (call-with-values
                 (lambda ()
                   (gascity-parse-env-file
                    (call-with-input-file file get-string-all
                      #:encoding "UTF-8")))
               (lambda (entries errors)
                 (for-each (lambda (error)
                             (log "secrets file ~a: ~a" file error))
                           errors)
                 (for-each (lambda (entry)
                             (if (member (car entry) reserved-variables)
                                 (log "secrets file ~a: ignoring ~a, which \
the service sets itself" file (car entry))
                                 (setenv (car entry) (cdr entry))))
                           entries))))

           (cond
            ((file-exists? secrets-file)
             (log "loading secrets from ~a" secrets-file)
             (load-secrets secrets-file))
            (default-secrets-file?
             ;; An empty default file lets $VAR references resolve to empty
             ;; values; a non-default file is left to its provider.
             (log "creating empty secrets file ~a" secrets-file)
             (mkdir-p (dirname secrets-file))
             (call-with-output-file secrets-file (lambda (port) #t))
             (chmod secrets-file #o600))
            (else
             (log "secrets file ~a does not exist; continuing" secrets-file)))

           ;; A secret reaches agent sessions only when GC_SUPERVISOR_ENV,
           ;; gc's allowlist of forwarded variables, names it.
           (execl #$(file-append package "/bin/gc") "gc" "supervisor" "run"))))))


;;;
;;; Shepherd services.
;;;

(define (gascity-supervisor-command config)
  "Return a gexp lowering to the command line Shepherd starts the supervisor
instance CONFIG with: `gascity-supervisor-program', its secrets file,
resolved where Shepherd evaluates it, and `default' when that file is the
default one, `custom' otherwise."
  #~(list #$(gascity-supervisor-program config)
          #$(gascity-file-name->gexp (gascity-supervisor-secrets-file config))
          #$(if (toml-unset? (gascity-supervisor-configuration-secrets-file
                              config))
                "default"
                "custom")))

(define (gascity-supervisor-provision-log-file config)
  "Return the log file of the provision one-shot of the supervisor instance
CONFIG."
  (gascity-supervisor-log-directory-file config "-provision.log"))

(define (gascity-supervisor-provision-stamp-file config)
  "Return the file where the provision one-shot of the supervisor instance
CONFIG records the generated inputs of its last successful run."
  (gascity-file-name-append (gascity-supervisor-gc-home config)
                            "/.gascity-provision-stamp"))

(define* (gascity-supervisor-account-arguments config #:key home?)
  "Return the `#:user' and `#:group' arguments that run a process of the
supervisor instance CONFIG as its service user, or none with HOME?: a Home
service runs its processes as the current user."
  (if home?
      '()
      (list #:user (gascity-supervisor-user config)
            #:group (gascity-supervisor-group config))))

(define* (gascity-supervisor-provision-shepherd-service config #:key home?)
  "Return the one-shot Shepherd service of the supervisor instance CONFIG:
it runs the provision program as the service user and waits for it to exit,
so the supervisor does not start before genesis has finished.  With HOME?,
it is the Home service, run as the current user."
  (let ((account (gascity-supervisor-account-arguments config #:home? home?)))
    (shepherd-service
     (documentation
      (if home?
          "Provision a Gas City city as a user service: genesis, site binding, \
packs and registry."
          "Provision a Gas City city: genesis, site binding, packs and registry."))
     (provision (list (gascity-supervisor-provision config #:home? home?)))
     (requirement
      (append (if home? '() '(user-processes networking))
              (gascity-supervisor-configuration-shepherd-requirement config)))
     (one-shot? #t)
     (start #~(lambda args
                (zero? (spawn-command
                        (list #$(gascity-supervisor-provision-program config))
                        #$@account))))
     (stop #~(const #f)))))

(define (gascity-supervisor-stop-command config)
  "Return the command line that stops the supervisor instance CONFIG through
its control socket and waits up to its `stop-timeout' for every city, agent
and session to stop."
  (list (file-append (gascity-supervisor-configuration-package config)
                     "/bin/gc")
        "supervisor" "stop" "--wait" "--wait-timeout"
        (string-append (number->string
                        (gascity-supervisor-configuration-stop-timeout config))
                       "s")))

(define* (gascity-supervisor-stop config #:key (user #f) (group #f) home?)
  "Return a gexp lowering to the Shepherd stop procedure of the supervisor
instance CONFIG.  With `preserve-sessions-on-stop?', it sends SIGTERM and
SIGKILL after `stop-timeout' seconds.  Otherwise, and whenever it is passed
'stop-all, it runs `gascity-supervisor-stop-command' as USER and GROUP (#f:
the user running Shepherd) with the supervisor's environment (HOME?: that
of the Home service), so that it reaches the supervisor's socket, and kills what is left 10 seconds after
that."
  (let ((timeout (gascity-supervisor-configuration-stop-timeout config))
        (preserve? (gascity-supervisor-configuration-preserve-sessions-on-stop?
                    config)))
    #~(lambda (process . args)
        (define (alive?)
          (false-if-exception (begin (kill (process-id process) 0) #t)))
        (if (and #$preserve? (not (memq 'stop-all args)))
            ((make-kill-destructor #:grace-period #$timeout) process)
            (let ((status (spawn-command
                           (list #$@(gascity-supervisor-stop-command config))
                           #:user #$user
                           #:group #$group
                           #:directory #$(gascity-file-name->gexp
                                          (gascity-supervisor-state-directory
                                           config))
                           #:environment-variables
                           #$(gascity-supervisor-environment
                              config #:home? home?))))
              (unless (zero? status)
                (format #t "gc supervisor stop failed with status ~a~%"
                        status))
              (if (alive?)
                  ((make-kill-destructor #:grace-period 10) process)
                  #f))))))

(define (gascity-supervisor-stop-all-action stop-service-name)
  "Return the `stop-all' Shepherd action of the supervisor service
STOP-SERVICE-NAME: stop it with `gc supervisor stop --wait' even when
`preserve-sessions-on-stop?' would leave the sessions running."
  (shepherd-action
   (name 'stop-all)
   (documentation
    "Stop the supervisor, every city, its agents and their tmux sessions,
whatever preserve-sessions-on-stop? says.")
   (procedure
    #~(lambda (running . args)
        (stop-service (lookup-service '#$stop-service-name) 'stop-all)
        #t))))

(define* (gascity-supervisor-shepherd-service config #:key home?)
  "Return the long-running Shepherd service of the supervisor instance
CONFIG: the secrets-loading wrapper that execs `gc supervisor run'.  With
HOME?, it is the Home service, run as the current user."
  (let ((account (gascity-supervisor-account-arguments config #:home? home?))
        (name (gascity-supervisor-shepherd-service-name config #:home? home?))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config))))
    (shepherd-service
     (documentation
      (if home?
          "Run a Gas City supervisor as a user service (gc supervisor run)."
          "Run a Gas City machine-wide supervisor (gc supervisor run)."))
     (provision (list name))
     (requirement
      (append (if home? '() '(user-processes networking))
              (list (gascity-supervisor-provision config #:home? home?))
              (gascity-supervisor-configuration-shepherd-requirement config)))
     (start #~(make-forkexec-constructor
               #$(gascity-supervisor-command config)
               #$@account
               #:directory #$state-directory
               #:log-file #$(gascity-file-name->gexp
                             (gascity-supervisor-log-file config))
               #:environment-variables
               #$(gascity-supervisor-environment config #:home? home?)))
     (stop (apply gascity-supervisor-stop config #:home? home? account))
     (actions (list (gascity-supervisor-stop-all-action name)))
     (respawn? #t))))

(define* (gascity-supervisor-shepherd-services value
                                               #:key
                                               home?
                                               (configurations
                                                gascity-supervisor-configurations))
  "Return the Shepherd services of the supervisor instances of VALUE, as
normalized by CONFIGURATIONS: for each instance, the provision one-shot
followed by the supervisor, which requires it.  With HOME?, they are Home
services."
  (append-map (lambda (config)
                (list (gascity-supervisor-provision-shepherd-service
                       config #:home? home?)
                      (gascity-supervisor-shepherd-service
                       config #:home? home?)))
              (configurations value)))


;;;
;;; Accounts, activation and profile.
;;;

(define (gascity-supervisor-accounts value)
  "Return the accounts and groups of the supervisor instances of VALUE: one
system account per distinct user whose instances create it (see
`create-account?'), with the state directory of its first instance as home,
and one system group per distinct group such an account references.  A
shared account's primary group is that of its first instance and its
supplementary groups are those of the others.  Root is left to the
operator."
  (define configs
    (gascity-supervisor-configurations value))

  (define users
    (delete-duplicates (map gascity-supervisor-user configs)))

  (define (instances-of user)
    (filter (lambda (config)
              (string=? user (gascity-supervisor-user config)))
            configs))

  (define (creates-account? config)
    (gascity-supervisor-configuration-create-account? config))

  (define created-users
    (filter (lambda (user)
              (and (not (string=? user "root"))
                   (any creates-account? (instances-of user))))
            users))

  ;; Only the groups of created accounts, so as not to duplicate a group the
  ;; operator declares.
  (define created-groups
    (delete "root"
            (delete-duplicates
             (append-map (lambda (user)
                           (map gascity-supervisor-group
                                (instances-of user)))
                         created-users))))

  ;; Instances that share a user share every credential it can read.
  (for-each (lambda (user)
              (let ((instances (instances-of user)))
                (when (> (length instances) 1)
                  (warning (G_ "gascity: ~a supervisor instances run as the \
user ~s and share its credentials~%")
                           (length instances) user))))
            users)

  (append
   (map (lambda (name)
          (user-group (name name) (system? #t)))
        created-groups)
   (map
    (lambda (user)
      (let* ((instances (instances-of user))
             (first (car instances))
             (group (gascity-supervisor-group first)))
        (user-account
         (name user)
         (group group)
         (supplementary-groups
          (delete group
                  (delete-duplicates
                   (map gascity-supervisor-group instances))))
         (system? #t)
         (comment "Gas City supervisor")
         (home-directory (gascity-supervisor-state-directory first))
         ;; Not `nologin': agents run in tmux, which uses the login shell.
         ;; The account still has no password.
         (shell (file-append bash "/bin/bash")))))
    created-users)))

(define (gascity-supervisor-activation-failure-file config)
  "Return the file that records a failed activation of the supervisor
instance CONFIG.  The activation writes it when the instance's activation
program fails and removes it when the program succeeds; while it exists the
provision one-shot fails, so the supervisor does not start on files the
activation left half written.  It lives in the log directory, which stays
root's on the system, so the service user cannot forge or remove it."
  (gascity-supervisor-log-directory-file config "-activation-failed"))

(define* (gascity-supervisor-activation-gexp configs
                                             #:key
                                             (chown? #t)
                                             (service-name
                                              gascity-supervisor-shepherd-service-name)
                                             (create-state-directory? #f))
  "Return a gexp that runs the activation program of each supervisor
instance in CONFIGS, passing CHOWN? to `gascity-supervisor-activation-program'.
The system and the Home activation share it, so a failing instance is
handled the same way in both: it is reported on the error port, recorded in
its `gascity-supervisor-activation-failure-file', and skipped, so it cannot
abort the other instances or the rest of the activation.  SERVICE-NAME
returns the Shepherd service name the messages use.  With
CREATE-STATE-DIRECTORY?, each instance's state directory is created first."
  (with-imported-modules '((guix build utils))
    #~(begin
        (use-modules (guix build utils))

        (define (lstat-existing file)
          ;; Return the lstat of FILE, or #f when FILE does not exist.  Only
          ;; ENOENT and ENOTDIR mean absence.
          (catch 'system-error
            (lambda () (lstat file))
            (lambda args
              (if (memv (system-error-errno args) (list ENOENT ENOTDIR))
                  #f
                  (apply throw args)))))

        (define (ensure-home-failure-directory directory)
          ;; Return #t when DIRECTORY is a real directory, creating it with
          ;; mode 0700 when missing; return #f when it exists as anything else,
          ;; in particular a symbolic link.  Never follow a symbolic link in
          ;; place of DIRECTORY.
          (let ((st (lstat-existing directory)))
            (cond
             ((and st (eq? 'directory (stat:type st))) #t)
             (st #f)
             (else
              (mkdir-p (dirname directory))
              (catch 'system-error
                (lambda ()
                  (mkdir directory #o700))
                (lambda args
                  (unless (= EEXIST (system-error-errno args))
                    (apply throw args))))
              (let ((st (lstat-existing directory)))
                (and st (eq? 'directory (stat:type st))))))))

        (define (ensure-root-failure-directory directory)
          ;; Return #t when DIRECTORY and every ancestor are real root-owned
          ;; directories group and others cannot write, creating missing
          ;; components with mode 0755 and never following a symbolic link.
          ;; Return the first unsafe path, otherwise.
          (let loop ((components
                      (string-tokenize directory
                                       (char-set-complement
                                        (char-set #\/))))
                     (path ""))
            (if (null? components)
                #t
                (let* ((path (string-append path "/" (car components)))
                       (st (lstat-existing path)))
                  (unless st
                    (catch 'system-error
                      (lambda () (mkdir path #o755))
                      (lambda args
                        (unless (= EEXIST (system-error-errno args))
                          (apply throw args))))
                    (set! st (lstat-existing path)))
                  (if (and st
                           (eq? 'directory (stat:type st))
                           (zero? (stat:uid st))
                           (zero? (logand (stat:perms st) #o022)))
                      (loop (cdr components) path)
                      path)))))

        (define (activate-gascity-instance name program state-directory
                                           failure-file root?)
          ;; Run PROGRAM and return its status, or #f when it could not be
          ;; run at all.  Never raise.
          (define status
            (catch #t
              (lambda ()
                (when state-directory
                  (mkdir-p state-directory))
                (system* program))
              (lambda args
                (format (current-error-port)
                        "gascity: activation of ~a failed: ~s~%" name args)
                #f)))
          (define code
            ;; The exit code for the messages, or the raw status when the
            ;; program was killed by a signal.
            (and status (or (status:exit-val status) status)))
          (catch #t
            (lambda ()
              (if (and status (zero? status))
                  (when (file-exists? failure-file)
                    (delete-file failure-file))
                  (let ((directory (dirname failure-file)))
                    (format (current-error-port)
                            "gascity: activation of ~a failed~@[ (status ~a)~]; \
see the messages above.  ~a will not start until an activation succeeds.~%"
                            name code name)
                    ;; Never follow a symbolic link for the directory or the
                    ;; failure file: this may run as root.
                    (let ((problem
                           (if root?
                               (ensure-root-failure-directory directory)
                               (if (ensure-home-failure-directory directory)
                                   #t
                                   directory))))
                      (if (eq? problem #t)
                          (let ((fd (open-fdes failure-file
                                               (logior O_WRONLY O_CREAT O_TRUNC
                                                       O_NOFOLLOW O_CLOEXEC)
                                               #o600)))
                            (chmod fd #o600)
                            (let ((port (fdopen fd "w")))
                              (format port "activation of ~a failed at ~a~@[ \
with status ~a~]~%"
                                      name (current-time) code)
                              (close-port port)))
                          (format (current-error-port)
                                  (if root?
                                      "gascity: ~a is not a root-owned, \
non-writable directory; the failure of ~a is not recorded~%"
                                      "gascity: ~a is not a directory; the \
failure of ~a is not recorded~%")
                                  problem name))))))
            (lambda args
              (format (current-error-port)
                      "gascity: cannot record the activation result of ~a: ~s~%"
                      name args))))

        #$@(map (lambda (config)
                  #~(activate-gascity-instance
                     '#$(service-name config)
                     #$(gascity-supervisor-activation-program
                        config #:chown? chown?)
                     #$(and create-state-directory?
                            (gascity-file-name->gexp
                             (gascity-supervisor-state-directory config)))
                     #$(gascity-file-name->gexp
                        (gascity-supervisor-activation-failure-file config))
                     #$(and chown? #t)))
                configs))))

(define (gascity-supervisor-activation value)
  "Return the activation gexp of VALUE: run each instance's activation
program as root.  A failing instance is reported, recorded and skipped, so
it cannot abort the activation of the rest of the system."
  (gascity-supervisor-activation-gexp
   (gascity-supervisor-configurations value)))

(define* (gascity-supervisor-profile value
                                     #:key
                                     (configurations
                                      gascity-supervisor-configurations))
  "Return the packages of the supervisor instances of VALUE, as normalized
by CONFIGURATIONS."
  (delete-duplicates
   (map gascity-supervisor-configuration-package
        (configurations value))))


;;;
;;; Service type.
;;;

(define gascity-service-type
  (service-type
   (name 'gascity)
   (extensions
    (list (service-extension account-service-type
                             gascity-supervisor-accounts)
          (service-extension activation-service-type
                             gascity-supervisor-activation)
          (service-extension shepherd-root-service-type
                             gascity-supervisor-shepherd-services)
          (service-extension profile-service-type
                             gascity-supervisor-profile)))
   (compose concatenate)
   (extend append)
   (default-value (list (gascity-supervisor-configuration)))
   (description
    "Run machine-wide Gas City supervisors (gc supervisor run) as daemons.
The value is a list of @code{gascity-supervisor-configuration} records, one
per supervisor process.  Each instance has its own @code{gc-home} (the
registry, settings, control socket and instance lock live under it) and its
own API @code{port}, so several supervisors coexist on one machine: a lone
instance defaults to port 8372, and every instance of a multi-instance
service must set @code{port} explicitly.  A paired one-shot Shepherd service
provisions each instance's cities (genesis, site binding, optional pack
fetching and the @file{cities.toml} registry) as the service user before the
supervisor starts.  Use @code{gascity-service-config} to configure the common
single-instance case, and pass @code{'()} when only extending a configured
service with further instances.")))
