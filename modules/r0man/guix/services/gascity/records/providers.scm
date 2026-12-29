;;; providers.scm --- Gas City provider records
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
;;; Records for the workspace, the providers with their options and bindings,
;;; the upstreams, the imports and the model prices: `[workspace]',
;;; `[providers.NAME]', `[upstreams.NAME]', `[imports.BINDING]' and
;;; `[[pricing]]', plus `[[patches.providers]]'.
;;; The conventions are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records providers)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (<gascity-workspace-configuration>
            <gascity-provider-configuration>
            <gascity-provider-patch-configuration>
            <gascity-import-configuration>
            <gascity-upstream-configuration>
            <gascity-model-pricing-configuration>
            <gascity-pricing-tier-configuration>
            <gascity-provider-option-configuration>
            <gascity-option-choice-configuration>
            <gascity-upstream-env-binding-configuration>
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
            gascity-upstream-env-binding-configuration-auth-token))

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


(define-configuration gascity-import-configuration
  (source
   required-string
   "The `source' key.")
  (version
   maybe-string
   "The `version' key.")
  (prefix gascity-))

(define-gascity-record gascity-import-configuration)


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

;;; providers.scm ends here
