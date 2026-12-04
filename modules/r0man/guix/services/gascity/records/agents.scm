;;; agents.scm --- Gas City agent records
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
;;; Records for agents and named sessions: `[[agent]]', `[agent_defaults]',
;;; the context advisory and pool tables, the per-rig overrides, and the
;;; `[[patches.agent]]' and `[[patches.named_session]]' patches.
;;; The conventions are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records agents)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (<gascity-agent-configuration>
            <gascity-agent-defaults-configuration>
            <gascity-agent-override-configuration>
            <gascity-agent-patch-configuration>
            <gascity-named-session-configuration>
            <gascity-context-advisory-configuration>
            <gascity-context-advisory-tier-configuration>
            <gascity-pool-override-configuration>
            <gascity-named-session-patch-configuration>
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
            gascity-named-session-patch-configuration
            gascity-named-session-patch-configuration?
            make-gascity-named-session-patch-configuration
            gascity-named-session-patch-configuration-dir
            gascity-named-session-patch-configuration-name
            gascity-named-session-patch-configuration-template
            gascity-named-session-patch-configuration-mode
            gascity-named-session-patch-configuration->toml))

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

;;; agents.scm ends here
