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
;;; The Gas City system service: the supervisor, city and pack records, the
;;; `city.toml' and `pack.toml' document builders, and the service type with
;;; its activation and provision programs.  This module re-exports the
;;; records of `(r0man guix services gascity records)' and its submodules and
;;; the helpers of `(r0man guix services gascity fields)', so importing it
;;; alone gives a record field for every key of `city.toml' and `pack.toml'.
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
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records)
  #:use-module (r0man guix services gascity records operations)
  #:use-module (r0man guix services gascity records services)
  #:use-module (r0man guix services gascity script)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-34)
  #:export (;; Record types, for `match-record' and introspection.
            <gascity-city-configuration>
            <gascity-pack-configuration>

            gascity-supervisor-configuration
            gascity-supervisor-configuration?
            gascity-supervisor-configuration-id
            gascity-supervisor-configuration-package
            gascity-supervisor-configuration-user
            gascity-supervisor-configuration-group
            gascity-supervisor-configuration-create-account?
            gascity-supervisor-configuration-gc-home
            gascity-supervisor-configuration-state-directory
            gascity-supervisor-configuration-home-directory
            gascity-supervisor-configuration-log-directory
            gascity-supervisor-configuration-bind
            gascity-supervisor-configuration-port
            gascity-supervisor-configuration-settings
            gascity-supervisor-configuration-packages
            gascity-supervisor-configuration-path-directories
            gascity-supervisor-configuration-environment-variables
            gascity-supervisor-configuration-secrets-file
            gascity-supervisor-configuration-dolt

            <gascity-supervisor-dolt-configuration>
            gascity-supervisor-dolt-configuration
            make-gascity-supervisor-dolt-configuration
            gascity-supervisor-dolt-configuration?
            gascity-supervisor-dolt-configuration-user-name
            gascity-supervisor-dolt-configuration-user-email
            gascity-supervisor-dolt-configuration-extra-settings
            gascity-supervisor-configuration-cities
            gascity-supervisor-configuration-shepherd-requirement
            gascity-supervisor-configuration-git-config
            gascity-git-config-text

            gascity-supervisor-settings-configuration
            gascity-supervisor-settings-configuration?
            gascity-supervisor-settings-configuration-port
            gascity-supervisor-settings-configuration-bind
            gascity-supervisor-settings-configuration-patrol-interval
            gascity-supervisor-settings-configuration-allow-mutations?
            gascity-supervisor-settings-configuration-allowed-origins
            gascity-supervisor-settings-configuration-allowed-hosts
            gascity-supervisor-settings-configuration-write-auth-verify-key
            gascity-supervisor-settings-configuration-write-auth-required?
            gascity-supervisor-settings-configuration-write-auth-allow-unverified?
            gascity-supervisor-settings-configuration-read-auth-verify-key
            gascity-supervisor-settings-configuration-read-auth-required?
            gascity-supervisor-settings-configuration-publication-provider
            gascity-supervisor-settings-configuration-publication-tenant-slug
            gascity-supervisor-settings-configuration-publication-public-base-domain
            gascity-supervisor-settings-configuration-publication-tenant-base-domain
            gascity-supervisor-settings-configuration-publication-tenant-auth-policy-ref
            gascity-supervisor-settings-configuration-events-export-endpoint
            gascity-supervisor-settings-configuration-events-export-cities
            gascity-supervisor-settings-configuration-events-export-token
            gascity-supervisor-settings-configuration-events-export-token-file
            gascity-supervisor-settings-configuration-events-export-actor-salt
            gascity-supervisor-settings-configuration-events-export-batch-max-events
            gascity-supervisor-settings-configuration-events-export-batch-interval
            gascity-supervisor-settings-configuration-events-export-export-ref

            gascity-city-configuration
            gascity-city-configuration?
            gascity-city-configuration-name
            gascity-city-configuration-directory
            gascity-city-configuration-enabled?
            gascity-city-configuration-genesis?
            gascity-city-configuration-install-packs?
            gascity-city-configuration-register?
            gascity-city-configuration-pack
            gascity-city-configuration-workspace
            gascity-city-configuration-providers
            gascity-city-configuration-upstreams
            gascity-city-configuration-imports
            gascity-city-configuration-agents
            gascity-city-configuration-named-sessions
            gascity-city-configuration-rigs
            gascity-city-configuration-patches
            gascity-city-configuration-daemon
            gascity-city-configuration-dolt
            gascity-city-configuration-storage
            gascity-city-configuration-beads
            gascity-city-configuration-ops
            gascity-city-configuration-session
            gascity-city-configuration-mail
            gascity-city-configuration-events
            gascity-city-configuration-usage
            gascity-city-configuration-formulas
            gascity-city-configuration-orders
            gascity-city-configuration-api
            gascity-city-configuration-chat-sessions
            gascity-city-configuration-session-sleep
            gascity-city-configuration-convergence
            gascity-city-configuration-doctor
            gascity-city-configuration-maintenance
            gascity-city-configuration-services
            gascity-city-configuration-webhooks
            gascity-city-configuration-webhook-policy
            gascity-city-configuration-github
            gascity-city-configuration-extmsg
            gascity-city-configuration-defaults
            gascity-city-configuration-agent-defaults
            gascity-city-configuration-pricing
            gascity-city-configuration-files
            gascity-city-configuration-rig-files
            gascity-city-configuration-soft-reload?
            gascity-city-configuration-extra-config
            gascity-city-configuration-extra-toml
            gascity-city-configuration-include

            gascity-symlink
            gascity-symlink?
            gascity-symlink-target

            gascity-pack-configuration
            gascity-pack-configuration?
            gascity-pack-configuration-name
            gascity-pack-configuration-schema
            gascity-pack-configuration-version
            gascity-pack-configuration-requires-gc
            gascity-pack-configuration-description
            gascity-pack-configuration-includes
            gascity-pack-configuration-requires
            gascity-pack-configuration-imports
            gascity-pack-configuration-agent-defaults
            gascity-pack-configuration-agents
            gascity-pack-configuration-named-sessions
            gascity-pack-configuration-services
            gascity-pack-configuration-webhooks
            gascity-pack-configuration-providers
            gascity-pack-configuration-upstreams
            gascity-pack-configuration-runtimes
            gascity-pack-configuration-patches
            gascity-pack-configuration-doctor
            gascity-pack-configuration-commands
            gascity-pack-configuration-global
            gascity-pack-configuration-pricing

            gascity-supervisor-settings-configuration->toml
            gascity-city-configuration->toml
            gascity-pack-configuration->toml

            gascity-supervisor-settings->toml-document
            gascity-city->toml-document
            gascity-pack->toml-document
            gascity-supervisor-settings->toml-string
            gascity-city->toml-string
            gascity-pack->toml-string
            gascity-pack-agent-files?
            gascity-pack-agent-documents
            gascity-pack-agent-files
            gascity-city-files

            ;; System service type and lifecycle.
            gascity-service-config
            gascity-service-type
            gascity-supervisor-configurations
            gascity-supervisor-provision
            gascity-supervisor-shepherd-service-name
            gascity-supervisor-id-suffix
            gascity-supervisor-user
            gascity-supervisor-group
            gascity-supervisor-state-directory
            gascity-supervisor-home-directory
            gascity-supervisor-log-directory
            gascity-supervisor-gc-home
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
            gascity-supervisor-provision-program
            gascity-supervisor-provision-stamp-file
            gascity-supervisor-program
            gascity-supervisor-command

            ;; File names resolved where the service runs.
            gascity-home-file-name
            gascity-state-home-file-name
            gascity-runtime-file-name?
            gascity-file-name-append
            gascity-file-name->gexp)
  #:re-export (gascity-cities-toml-merge
               gascity-json-string
               gascity-json-object-merge
               gascity-install-json-object
               gascity-gc-init-supports?
               gascity-soft-reload
               gascity-sync-packs))

;; Re-export the field and record modules binding by binding (rather than
;; through the module interface's uses), because
;; `(r0man guix home services gascity)' derives its re-exports from the
;; bindings of this module's interface.
(eval-when (expand load eval)
  (for-each (lambda (name)
              (module-re-export! (current-module)
                                 (module-map (lambda (symbol variable) symbol)
                                             (resolve-interface name))))
            '((r0man guix services gascity fields)
              (r0man guix services gascity records)
              (r0man guix services gascity records operations)
              (r0man guix services gascity records services))))


;;;
;;; Supervisor records.
;;;

(define (anything? value)
  "Return #t: the type of a field the service validates itself, with a
message that says what to write instead (see `gascity-supervisor-configurations')."
  #t)

;; Keys the service maintains in Dolt's `config_global.json' under the state
;; directory.  Dolt writes to that file itself, so the service only sets the
;; keys declared here and preserves every other one.  (A city's `[dolt]' table
;; is <gascity-dolt-configuration>.)
(define-configuration/no-serialization gascity-supervisor-dolt-configuration
  (user-name
   maybe-string
   "The `user.name' of Dolt's commit author.  Unset: \"Gas City\", unless the
file has one.")
  (user-email
   maybe-string
   "The `user.email' of Dolt's commit author.  Unset: \"gascity@localhost\",
unless the file has one.")
  (extra-settings
   (anything '())
   "An alist of other keys of Dolt's global configuration to their values,
both strings, such as ((\"metrics.disabled\" . \"true\")).  It may not
contain `user.name' or `user.email'."))


(define-configuration/no-serialization gascity-supervisor-configuration
  (id
   anything
   "A string that is unique among the supervisors of the service; it suffixes
the Shepherd service, the log file and the socket.  Unset: none, for a lone
supervisor.")
  (package
   (file-like gascity-next)
   "The `gc' package.  It and everything it propagates come first on the
supervisor's PATH.")
  (user
   anything
   "The account the supervisor runs as (system service only).  Unset:
\"gascity\".")
  (group
   anything
   "The group the supervisor runs as (system service only).  Unset:
\"gascity\".")
  (create-account?
   (anything #t)
   "Whether the service declares the account and its groups.  Set it to #f
when the operating system already declares them.")
  (gc-home
   anything
   "GC_HOME and XDG_RUNTIME_DIR of the supervisor.  Unset: `.gc' below the
state directory.")
  (state-directory
   anything
   "The home of the account and the parent of the city directories that are
not given one.  Unset: \"/var/lib/gascity\".")
  (home-directory
   anything
   "HOME of the supervisor and its agents.  Unset: the state directory for
the system service, the user's own home for the Home service.")
  (log-directory
   anything
   "Where the supervisor and provision logs go.  Unset:
\"/var/log/gascity\".")
  (bind
   (anything "127.0.0.1")
   "The address the API listens on.")
  (port
   anything
   "The port the API listens on.  Unset: 8372 for a lone supervisor; every
supervisor of several must set one.")
  (settings
   anything
   "A <gascity-supervisor-settings-configuration>, the `supervisor.toml' of
the supervisor.  Unset: only `port' and `bind' are written.")
  (packages
   (anything '())
   "Extra packages on the supervisor's PATH, after `package'.  Do not list
gc, bd or dolt: `package' provides them.")
  (path-directories
   (anything '())
   "Absolute directories appended to PATH after the packages, such as
\"/run/current-system/profile/bin\" or \"/run/privileged/bin\".")
  (environment-variables
   (anything '())
   "Non-secret \"NAME=value\" strings added to the environment of the
supervisor, each name once.")
  (secrets-file
   anything
   "A dotenv file the supervisor's wrapper loads before it starts gc.
Unset: `secrets.env' below `gc-home'.")
  (dolt
   (anything (gascity-supervisor-dolt-configuration))
   "A <gascity-supervisor-dolt-configuration>: what the service keeps in
Dolt's global configuration file (not a city's `[dolt]' table).")
  (cities
   (anything '())
   "The list of <gascity-city-configuration> records the supervisor runs.")
  (shepherd-requirement
   (anything '())
   "Extra Shepherd services the provisioning and the supervisor require, such
as the one that decrypts the secrets file.")
  (git-config
   anything
   "A read-only git configuration, a file-like object or a file name, exported
as GIT_CONFIG_GLOBAL, so that agents cannot change the identity and the
credential helper they push with.  Unset: none."))

(define-configuration gascity-supervisor-settings-configuration
  (port
   maybe-integer
   "The port of the API listener, `[supervisor].port'.")
  (bind
   maybe-string
   "The address of the API listener, `[supervisor].bind'.")
  (patrol-interval
   maybe-string
   "How often the supervisor reconciles its cities, a Go duration;
`[supervisor].patrol_interval'.")
  (allow-mutations?
   maybe-boolean
   "Whether the API accepts requests that change state;
`[supervisor].allow_mutations'.")
  (allowed-origins
   maybe-list-of-strings
   "The origins a browser may call the API from; `[supervisor].allowed_origins'.")
  (allowed-hosts
   maybe-list-of-strings
   "The Host headers the API answers to; `[supervisor].allowed_hosts'.")
  (write-auth-verify-key
   maybe-string
   "The public key that verifies write requests;
`[supervisor].write_auth_verify_key'.")
  (write-auth-required?
   maybe-boolean
   "Whether a write request must be signed; `[supervisor].write_auth_required'.")
  (write-auth-allow-unverified?
   maybe-boolean
   "Whether an unsigned write request is let through while keys roll out;
`[supervisor].write_auth_allow_unverified'.")
  (read-auth-verify-key
   maybe-string
   "The public key that verifies read requests;
`[supervisor].read_auth_verify_key'.")
  (read-auth-required?
   maybe-boolean
   "Whether a read request must be signed; `[supervisor].read_auth_required'.")
  (publication-provider
   maybe-string
   "The publication provider; `[publication].provider'.")
  (publication-tenant-slug
   maybe-string
   "The tenant of published services; `[publication].tenant_slug'.")
  (publication-public-base-domain
   maybe-string
   "The domain of public routes; `[publication].public_base_domain'.")
  (publication-tenant-base-domain
   maybe-string
   "The domain of tenant routes; `[publication].tenant_base_domain'.")
  (publication-tenant-auth-policy-ref
   maybe-string
   "The tenant auth policy; `[publication.tenant_auth].policy_ref'.")
  (events-export-endpoint
   maybe-string
   "Where events are exported to; `[events.export].endpoint'.")
  (events-export-cities
   maybe-list-of-strings
   "The cities whose events are exported; `[events.export].cities'.")
  (events-export-token
   maybe-string
   "A `$VAR' reference to the export token, never the token;
`[events.export].token'.")
  (events-export-token-file
   maybe-string
   "A file that holds the export token; `[events.export].token_file'.")
  (events-export-actor-salt
   maybe-string
   "A `$VAR' reference to the salt that hashes actor names;
`[events.export].actor_salt'.")
  (events-export-batch-max-events
   maybe-integer
   "The most events sent in one batch; `[events.export].batch_max_events'.")
  (events-export-batch-interval
   maybe-string
   "The longest wait before a batch is sent, a Go duration;
`[events.export].batch_interval'.")
  (events-export-export-ref
   maybe-boolean
   "Whether the export reference is sent with each event;
`[events.export].export_ref'.")
  (prefix gascity-))

(define (gascity-supervisor-settings-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-supervisor-settings-configuration>: the `[supervisor]' and
`[publication]' tables and the `[events.export]' table."
  (match-record config <gascity-supervisor-settings-configuration>
    (port bind patrol-interval allow-mutations? allowed-origins allowed-hosts
          write-auth-verify-key write-auth-required?
          write-auth-allow-unverified? read-auth-verify-key read-auth-required?
          publication-provider publication-tenant-slug
          publication-public-base-domain publication-tenant-base-domain
          publication-tenant-auth-policy-ref events-export-endpoint
          events-export-cities events-export-token events-export-token-file
          events-export-actor-salt events-export-batch-max-events
          events-export-batch-interval events-export-export-ref)
    (append
     (gascity-serialize-subtable
      "supervisor"
      (append
       (gascity-serialize-maybe-integer "port" port)
       (gascity-serialize-maybe-string "bind" bind)
       (gascity-serialize-maybe-string "patrol_interval" patrol-interval)
       (gascity-serialize-maybe-boolean "allow_mutations" allow-mutations?)
       (gascity-serialize-list-of-strings "allowed_origins" allowed-origins)
       (gascity-serialize-list-of-strings "allowed_hosts" allowed-hosts)
       (gascity-serialize-maybe-string "write_auth_verify_key"
                                       write-auth-verify-key)
       (gascity-serialize-maybe-boolean "write_auth_required"
                                        write-auth-required?)
       (gascity-serialize-maybe-boolean "write_auth_allow_unverified"
                                        write-auth-allow-unverified?)
       (gascity-serialize-maybe-string "read_auth_verify_key"
                                       read-auth-verify-key)
       (gascity-serialize-maybe-boolean "read_auth_required"
                                        read-auth-required?))
      identity)
     (gascity-serialize-subtable
      "publication"
      (append
       (gascity-serialize-maybe-string "provider" publication-provider)
       (gascity-serialize-maybe-string "tenant_slug" publication-tenant-slug)
       (gascity-serialize-maybe-string "public_base_domain"
                                       publication-public-base-domain)
       (gascity-serialize-maybe-string "tenant_base_domain"
                                       publication-tenant-base-domain)
       (gascity-serialize-subtable
        "tenant_auth"
        (gascity-serialize-maybe-string "policy_ref"
                                        publication-tenant-auth-policy-ref)
        identity))
      identity)
     (gascity-serialize-subtable
      "events"
      (gascity-serialize-subtable
       "export"
       (append
        (gascity-serialize-maybe-string "endpoint" events-export-endpoint)
        (gascity-serialize-list-of-strings "cities" events-export-cities)
        (gascity-serialize-maybe-string "token" events-export-token)
        (gascity-serialize-maybe-string "token_file" events-export-token-file)
        (gascity-serialize-maybe-string "actor_salt" events-export-actor-salt)
        (gascity-serialize-maybe-integer "batch_max_events"
                                         events-export-batch-max-events)
        (gascity-serialize-maybe-string "batch_interval"
                                        events-export-batch-interval)
        (gascity-serialize-maybe-boolean "export_ref" events-export-export-ref))
       identity)
      identity))))

(define-gascity-record gascity-supervisor-settings-configuration
  (serializer gascity-supervisor-settings-configuration->toml))



;;;
;;; Pack record.
;;;

;; The fields from `name' to `requires' form the `[pack]' table of
;; `pack.toml'; the rest are root-level tables, in schema order.

(define-configuration gascity-pack-configuration
  (name
   maybe-string
   "The name of the pack; `[pack].name'.  Required in a `pack.toml'.")
  (schema
   maybe-integer
   "The pack schema, 1 or 2; `[pack].schema'.  Required in a `pack.toml'.")
  (version
   maybe-string
   "The version of the pack; `[pack].version'.")
  (requires-gc
   maybe-string
   "The gc versions the pack works with; `[pack].requires_gc'.")
  (description
   maybe-string
   "What the pack is for; `[pack].description'.")
  (includes
   maybe-list-of-strings
   "Packs merged into this one; `[pack].includes'.")
  (requires
   maybe-list-of-gascity-pack-requirement-configuration
   "Emitted as `[[pack.requires]]'.")
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.BINDING]' tables, by binding.")
  (agent-defaults
   maybe-gascity-agent-defaults-configuration
   "The `[agent_defaults]' table.")
  (agents
   maybe-list-of-gascity-agent-configuration
   "The agents of the pack.  Each is written to `agents/NAME/agent.toml', next
to its prompt; a schema-1 pack keeps them as `[[agent]]' tables.")
  (named-sessions
   maybe-list-of-gascity-named-session-configuration
   "Emitted as `[[named_session]]'.")
  (services
   maybe-list-of-gascity-service-configuration
   "Emitted as `[[service]]'; names are distinct.")
  (webhooks
   maybe-list-of-gascity-webhook-configuration
   "Emitted as `[[webhook]]'; names are distinct.")
  (providers
   maybe-alist-of-gascity-provider-configuration
   "The `[providers.NAME]' tables, by name.")
  (upstreams
   maybe-alist-of-gascity-upstream-configuration
   "The `[upstreams.NAME]' tables, by name.")
  (runtimes
   maybe-alist-of-gascity-pack-runtime-entry-configuration
   "The `[runtimes.NAME]' tables, by name.")
  (patches
   maybe-gascity-pack-patches-configuration
   "The `[patches]' table.")
  (doctor
   maybe-list-of-gascity-pack-doctor-entry-configuration
   "Emitted as `[[doctor]]'.")
  (commands
   maybe-list-of-gascity-pack-command-entry-configuration
   "Emitted as `[[commands]]'.")
  (global
   maybe-gascity-pack-global-configuration
   "The `[global]' table.")
  (pricing
   maybe-list-of-gascity-model-pricing-configuration
   "Emitted as `[[pricing]]'.")
  (prefix gascity-))

(define (gascity-pack-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-configuration>.  Raise when two services or two webhooks have
the same name."
  (match-record config <gascity-pack-configuration>
    (name schema version requires-gc description includes requires imports
          agent-defaults agents named-sessions services webhooks providers
          upstreams runtimes patches doctor commands global pricing)
    (gascity-validate-agents "gascity-pack-configuration" agents)
    (gascity-validate-named-sessions "gascity-pack-configuration"
                                     named-sessions)
    (gascity-validate-services "gascity-pack-configuration" services)
    (gascity-validate-webhooks "gascity-pack-configuration" webhooks)
    (append
     (gascity-serialize-subtable
      "pack"
      (append
       (gascity-serialize-maybe-string "name" name)
       (gascity-serialize-maybe-integer "schema" schema)
       (gascity-serialize-maybe-string "version" version)
       (gascity-serialize-maybe-string "requires_gc" requires-gc)
       (gascity-serialize-maybe-string "description" description)
       (gascity-serialize-list-of-strings "includes" includes)
       (gascity-serialize-subtables "requires" requires
                                    gascity-pack-requirement-configuration->toml))
      identity)
     (gascity-serialize-alist-subtables "imports" imports
                                        gascity-import-configuration->toml)
     (gascity-serialize-subtable "agent_defaults" agent-defaults
                                 gascity-agent-defaults-configuration->toml)
     (gascity-serialize-subtables "agent" agents
                                  gascity-agent-configuration->toml)
     (gascity-serialize-subtables "named_session" named-sessions
                                  gascity-named-session-configuration->toml)
     (gascity-serialize-subtables "service" services
                                  gascity-service-configuration->toml)
     (gascity-serialize-subtables "webhook" webhooks
                                  gascity-webhook-configuration->toml)
     (gascity-serialize-alist-subtables "providers" providers
                                        gascity-provider-configuration->toml)
     (gascity-serialize-alist-subtables "upstreams" upstreams
                                        gascity-upstream-configuration->toml)
     (gascity-serialize-alist-subtables "runtimes" runtimes
                                        gascity-pack-runtime-entry-configuration->toml)
     (gascity-serialize-subtable "patches" patches
                                 gascity-pack-patches-configuration->toml)
     (gascity-serialize-subtables "doctor" doctor
                                  gascity-pack-doctor-entry-configuration->toml)
     (gascity-serialize-subtables "commands" commands
                                  gascity-pack-command-entry-configuration->toml)
     (gascity-serialize-subtable "global" global
                                 gascity-pack-global-configuration->toml)
     (gascity-serialize-subtables "pricing" pricing
                                  gascity-model-pricing-configuration->toml))))

(define-gascity-record gascity-pack-configuration
  (serializer gascity-pack-configuration->toml))


;;;
;;; City record.
;;;

;; The fields from `name' to `soft-reload?' and `files', `rig-files',
;; `extra-config' and `extra-toml' configure the service; the others are the
;; `city.toml' schema, in schema order.  There is no per-city `package' or
;; `user': all cities of an instance run as its one account.

(define (serialize-city-rigs name value)
  "Return the `[[rigs]]' array of VALUE, the rigs of a city."
  (gascity-serialize-subtables name value
                               gascity-rig-configuration->city-toml))

(define (serialize-city-formulas name value)
  "Return the `[formulas]' table of VALUE, a formulas record.  The table has
no supported key, so it is empty, which `gascity-serialize-subtable' would
leave out."
  (if (toml-unset? value)
      '()
      (list (apply toml-table "formulas"
                   (gascity-formulas-configuration->toml value)))))

(define-configuration gascity-city-configuration
  (name
   anything
   "The name of the city in the supervisor's registry, and of its tmux socket;
unique among the cities of a supervisor.  Required."
   (serializer gascity-empty-serializer))
  (directory
   anything
   "The directory of the city.  Unset: NAME below the state directory."
   (serializer gascity-empty-serializer))
  (enabled?
   (boolean #t)
   "Whether the city is materialized and registered."
   (serializer gascity-empty-serializer))
  (genesis?
   (boolean #t)
   "Whether the provision one-shot runs `gc init --preserve-existing' for the
city."
   (serializer gascity-empty-serializer))
  (install-packs?
   (boolean #f)
   "Whether the installed imports are kept in step with the declaration: `gc
import check', then `gc import install' on drift.  It needs the network."
   (serializer gascity-empty-serializer))
  (register?
   (boolean #t)
   "Whether the city is in the `[[cities]]' set of the supervisor's registry."
   (serializer gascity-empty-serializer))
  (soft-reload?
   (boolean #t)
   "Whether an activation that changed the files of the running city asks its
controller for `gc reload --soft'."
   (serializer gascity-empty-serializer))
  (pack
   maybe-gascity-pack-configuration
   "The `pack.toml' of the city, a <gascity-pack-configuration>.  Unset: `gc
init' writes one."
   (serializer gascity-empty-serializer))
  (include
   maybe-list-of-strings
   "Configuration fragments merged into the city; the `include' key.")
  (workspace
   maybe-gascity-workspace-configuration
   "The `[workspace]' table.  Its `name' and `prefix' go to `.gc/site.toml'.")
  (providers
   maybe-alist-of-gascity-provider-configuration
   "The `[providers.NAME]' tables, by name.")
  (upstreams
   maybe-alist-of-gascity-upstream-configuration
   "The `[upstreams.NAME]' tables, by name.")
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.BINDING]' tables, by binding.")
  (agents
   maybe-list-of-gascity-agent-configuration
   "Emitted as `[[agent]]'.  PackV1 only: gc refuses it in a schema-2 city;
declare agents in the city's `pack' instead.")
  (named-sessions
   maybe-list-of-gascity-named-session-configuration
   "Emitted as `[[named_session]]'.")
  (rigs
   maybe-list-of-gascity-rig-configuration
   "Emitted as `[[rigs]]', without each rig's `path', which goes to
`.gc/site.toml'."
   (serializer serialize-city-rigs))
  (patches
   maybe-gascity-patches-configuration
   "The `[patches]' table.")
  (daemon
   maybe-gascity-daemon-configuration
   "The `[daemon]' table.")
  (dolt
   maybe-gascity-dolt-configuration
   "The `[dolt]' table.")
  (storage
   maybe-gascity-storage-configuration
   "The `[storage]' table.")
  (beads
   maybe-gascity-beads-configuration
   "The `[beads]' table.")
  (ops
   maybe-gascity-ops-configuration
   "The `[ops]' table.")
  (session
   maybe-gascity-session-configuration
   "The `[session]' table.")
  (mail
   maybe-gascity-mail-configuration
   "The `[mail]' table.")
  (events
   maybe-gascity-events-configuration
   "The `[events]' table.")
  (usage
   maybe-gascity-usage-configuration
   "The `[usage]' table.")
  (formulas
   maybe-gascity-formulas-configuration
   "The legacy `[formulas]' table, which has no key; a record emits the empty
table."
   (serializer serialize-city-formulas))
  (orders
   maybe-gascity-orders-configuration
   "The `[orders]' table.")
  (api
   maybe-gascity-api-configuration
   "The `[api]' table.")
  (chat-sessions
   maybe-gascity-chat-sessions-configuration
   "The `[chat_sessions]' table.")
  (session-sleep
   maybe-gascity-session-sleep-configuration
   "The `[session_sleep]' table.")
  (convergence
   maybe-gascity-convergence-configuration
   "The `[convergence]' table.")
  (doctor
   maybe-gascity-doctor-configuration
   "The `[doctor]' table.")
  (maintenance
   maybe-gascity-maintenance-configuration
   "The `[maintenance]' table.")
  (services
   maybe-list-of-gascity-service-configuration
   "Emitted as `[[service]]'; names and state roots are distinct.")
  (webhooks
   maybe-list-of-gascity-webhook-configuration
   "Emitted as `[[webhook]]'; names are distinct.")
  (webhook-policy
   maybe-gascity-webhook-policy-configuration
   "The `[webhooks]' table: the policy of the inbound webhooks.")
  (github
   maybe-gascity-github-configuration
   "The `[github]' table.")
  (extmsg
   maybe-gascity-extmsg-configuration
   "The `[extmsg]' table.")
  (defaults
   maybe-gascity-pack-defaults-configuration
   "The `[defaults]' table.")
  (agent-defaults
   maybe-gascity-agent-defaults-configuration
   "The `[agent_defaults]' table.")
  (pricing
   maybe-list-of-gascity-model-pricing-configuration
   "Emitted as `[[pricing]]'.")
  (files
   (anything '())
   "A list of (DESTINATION . SOURCE) pairs installed below the city root:
prompts, formulas, orders, scripts.  SOURCE is a file-like object or an
absolute file name, of a file or a directory, or a `gascity-symlink'."
   (serializer gascity-empty-serializer))
  (rig-files
   (anything '())
   "A list of (DESTINATION . SOURCE) pairs installed below the root of every
rig, like `files'."
   (serializer gascity-empty-serializer))
  (extra-config
   (anything '())
   "A list of TOML nodes layered over the generated `city.toml': a field
replaces the generated field of the same key, a table is merged."
   (serializer gascity-empty-serializer))
  (extra-toml
   (anything #f)
   "TOML text, a string or a file-like object, appended to the generated
`city.toml' as it is; #f for none."
   (serializer gascity-empty-serializer))
  (prefix gascity-))             ;string, file-like or #f

(define (gascity-validate-distinct record key values value-name)
  "Raise unless the strings VALUES, taken from the elements of the list under
KEY of RECORD, are distinct.  VALUE-NAME says what they are, for the message."
  (let ((duplicates (gascity-find-duplicates values)))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: ~a: field ~a has the ~a ~s more than once")
              record (gascity-key-description key) value-name
              (car duplicates))))))

(define (gascity-validate-agents record agents)
  "Raise unless AGENTS, the `[[agent]]' list of RECORD (or `unset'), has at
most one agent of a name in a directory: gc refuses a duplicate agent."
  (when (list? agents)
    (gascity-validate-distinct
     record "agent"
     (filter-map (lambda (agent)
                   (and (gascity-agent-configuration? agent)
                        (let ((dir (gascity-agent-configuration-dir agent))
                              (name (gascity-agent-configuration-name agent)))
                          (if (string? dir)
                              (format #f "~a/~a" dir name)
                              (format #f "~a" name)))))
                 agents)
     "agent")))

(define (gascity-validate-named-sessions record named-sessions)
  "Raise unless NAMED-SESSIONS, the `[[named_session]]' list of RECORD (or
`unset'), has distinct identities: gc refuses two named sessions of one
directory with the same name, or without a name and with the same template."
  (when (list? named-sessions)
    (gascity-validate-distinct
     record "named_session"
     (filter-map
      (lambda (session)
        (and (gascity-named-session-configuration? session)
             (let* ((dir (gascity-named-session-configuration-dir session))
                    (name (gascity-named-session-configuration-name session))
                    (identity
                     (if (and (string? name) (not (string-null? name)))
                         name
                         (gascity-named-session-configuration-template
                          session))))
               (if (and (string? dir) (not (string-null? dir)))
                   (format #f "~a/~a" dir identity)
                   (format #f "~a" identity)))))
      named-sessions)
     "identity")))

(define (gascity-validate-services record services)
  "Raise unless SERVICES, the `[[service]]' list of RECORD (or `unset'), has
distinct names, which gc requires of every service of a city."
  (unless (toml-unset? services)
    (gascity-validate-distinct record "service"
                               (map gascity-service-configuration-name services)
                               "name")))

(define (gascity-validate-webhooks record webhooks)
  "Raise unless WEBHOOKS, the `[[webhook]]' list of RECORD (or `unset'), has
distinct names, which gc requires of every webhook of a city."
  (unless (toml-unset? webhooks)
    (gascity-validate-distinct record "webhook"
                               (map gascity-webhook-configuration-name webhooks)
                               "name")))

(define (validate-city-records config)
  "Raise, for CONFIG, a <gascity-city-configuration>, when two agents, named
sessions, services or webhooks have the same name, or two services of
`city.toml' the same state root (gc lets only the services of one pack share
one)."
  (match-record config <gascity-city-configuration>
    (agents named-sessions services webhooks)
    (gascity-validate-agents "gascity-city-configuration" agents)
    (gascity-validate-named-sessions "gascity-city-configuration"
                                     named-sessions)
    (gascity-validate-services "gascity-city-configuration" services)
    (gascity-validate-webhooks "gascity-city-configuration" webhooks)
    (unless (toml-unset? services)
      (gascity-validate-distinct
       "gascity-city-configuration" "service"
       (filter string?
               (map gascity-service-configuration-state-root services))
       "state_root"))))

;; `gascity-city-configuration->toml' returns the nodes of the keys of
;; `city.toml'.  The fields that configure the service are not emitted, and
;; `extra-config' is layered over the result by `gascity-city->toml-document'.
(define-gascity-record gascity-city-configuration
  (validate validate-city-records))


;;;
;;; Documents.
;;;

(define (gascity-extra-toml-gexp extra-toml)
  "Return EXTRA-TOML as a gexp lowering to its verbatim TOML text: nothing
for #f, the string itself for a string, and the file's contents for a
file-like."
  (cond
   ((eq? extra-toml #f) #~"")
   ((string? extra-toml) extra-toml)
   ((file-like? extra-toml)
    #~(begin
        (use-modules (ice-9 textual-ports))
        (call-with-input-file #$(file-append extra-toml "") get-string-all)))
   (else
    (raise (formatted-message
            (G_ "gascity: extra-toml must be a string, a file-like or #f, got ~s")
            extra-toml)))))

(define (gascity-document->string document extra-toml)
  "Return a gexp lowering to DOCUMENT, a <toml-document>, followed verbatim
by EXTRA-TOML."
  #~(string-append #$(toml-document->string document)
                   #$(gascity-extra-toml-gexp extra-toml)))

(define (gascity-supervisor-settings->toml-document config)
  "Return the `supervisor.toml' <toml-document> of CONFIG, a
<gascity-supervisor-settings-configuration>."
  (let ((nodes (gascity-supervisor-settings-configuration->toml config)))
    (gascity-sanitize-and-validate nodes)
    (apply toml-document nodes)))

(define (gascity-supervisor-settings->toml-string config)
  "Return a gexp lowering to the `supervisor.toml' text of CONFIG."
  (gascity-document->string (gascity-supervisor-settings->toml-document config)
                            #f))

(define %gascity-site-workspace-fields
  ;; The `[workspace]' keys that identify a city on this machine; they go to
  ;; `.gc/site.toml', which takes precedence over `city.toml'.
  '("name" "prefix"))

(define (gascity-strip-workspace-identity nodes)
  "Return NODES, the generated nodes of a `city.toml', without the workspace
identity: the `name' and `prefix' fields of its `[workspace]' table, and the
table itself when nothing else is left in it.  gc warns about these fields
in a schema-2 `city.toml' and reads them from `.gc/site.toml' instead."
  (filter-map
   (lambda (node)
     (if (and (toml-table? node)
              (string=? "workspace" (toml-table-key node)))
         (let ((kept (remove (lambda (child)
                               (and (toml-field? child)
                                    (member (toml-field-key child)
                                            %gascity-site-workspace-fields)))
                             (toml-table-nodes node))))
           (and (pair? kept)
                (apply toml-table "workspace" kept)))
         node))
   nodes))

(define (gascity-city->toml-document config)
  "Return the `city.toml' <toml-document> of CONFIG, a
<gascity-city-configuration>, with its `extra-config' layered over the
generated nodes.  The workspace `name' and `prefix' are not part of it: they
go to `.gc/site.toml' (see `gascity-strip-workspace-identity').  An
`extra-config' `[workspace]' field is the operator's own text and is kept."
  (let* ((nodes (gascity-strip-workspace-identity
                 (gascity-call-with-context
                  (format #f "city '~a'"
                          (gascity-city-configuration-name config))
                  (lambda ()
                    (gascity-city-configuration->toml config)))))
         (nodes (gascity-merge-extra-config
                 nodes (gascity-city-configuration-extra-config config))))
    (gascity-sanitize-and-validate nodes)
    (apply toml-document nodes)))

(define (gascity-city->toml-string config)
  "Return a gexp lowering to the `city.toml' text of CONFIG, with its
`extra-toml' appended verbatim."
  (gascity-document->string (gascity-city->toml-document config)
                            (gascity-city-configuration-extra-toml config)))

(define* (gascity-pack->toml-document config #:key (inline-agents? #t))
  "Return the `pack.toml' <toml-document> of CONFIG, a
<gascity-pack-configuration>.  Unless INLINE-AGENTS? is true, the `[[agent]]'
tables are left out: the service writes each agent of a schema-2 pack to
`agents/NAME/agent.toml' instead (see `gascity-pack-agent-files')."
  (let ((nodes (gascity-call-with-context
                (let ((name (gascity-pack-configuration-name config)))
                  (if (string? name)
                      (format #f "pack '~a'" name)
                      "pack"))
                (lambda ()
                  ;; gc refuses a `[pack]' without a name or a known schema.
                  (gascity-validate-required-string
                   "gascity-pack-configuration" "name"
                   (gascity-pack-configuration-name config))
                  (let ((schema (gascity-pack-configuration-schema config)))
                    (unless (memv schema '(1 2))
                      (raise (formatted-message
                              (G_ "gascity: ~a: field 'schema' is required \
and must be 1 or 2, got ~s")
                              "gascity-pack-configuration" schema))))
                  (gascity-pack-configuration->toml config)))))
    (gascity-sanitize-and-validate nodes)
    (apply toml-document
           (if inline-agents?
               nodes
               (remove (lambda (node)
                         (and (toml-array-of-tables? node)
                              (string=? "agent"
                                        (toml-array-of-tables-key node))))
                       nodes)))))

(define* (gascity-pack->toml-string config #:key (inline-agents? #t))
  "Return a gexp lowering to the `pack.toml' text of CONFIG; INLINE-AGENTS?
is as for `gascity-pack->toml-document'."
  (gascity-document->string
   (gascity-pack->toml-document config #:inline-agents? inline-agents?)
   #f))

;; gc discovers the agents of a pack in `agents/NAME/': `agent.toml' holds
;; the settings, `prompt.template.md' next to it the prompt.  `[[agent]]'
;; tables in a `pack.toml' are the older layout, which gc still loads but
;; calls legacy.  The agents of a pack record are therefore written as
;; `agent.toml' files, unless the pack has schema 1.

(define (gascity-pack-agent-files? pack)
  "Return #t if the agents of PACK, the `pack' of a city (or unset), are
written as `agents/NAME/agent.toml' files: when PACK has agents and its
schema is not 1."
  (and (gascity-pack-configuration? pack)
       (not (eqv? 1 (gascity-pack-configuration-schema pack)))
       (let ((agents (gascity-pack-configuration-agents pack)))
         (and (gascity-set? agents) (pair? agents)))))

(define (gascity-pack-agent-documents pack)
  "Return the `agent.toml' files of PACK, a <gascity-pack-configuration>, as
an alist of the file name below the pack root, `agents/NAME/agent.toml', to a
gexp lowering to its text; the empty list when the agents stay in `pack.toml'
(see `gascity-pack-agent-files?').  The name of an agent is its directory, so
`agent.toml' has no `name' key.  Raise when two agents have the same name: a
directory holds one agent."
  (if (gascity-pack-agent-files? pack)
      (let* ((agents (gascity-pack-configuration-agents pack))
             (names (map gascity-agent-configuration-name agents))
             (duplicates (gascity-find-duplicates names)))
        (unless (null? duplicates)
          (raise (formatted-message
                  (G_ "gascity: gascity-pack-configuration: two agents are named ~s; a schema-2 pack keeps each agent in agents/NAME/, so the names must be distinct")
                  (car duplicates))))
        ;; Validates the pack, its agents included, and refuses a secret.
        (gascity-pack->toml-document pack)
        (map (lambda (agent name)
               (cons (string-append "agents/" name "/agent.toml")
                     (toml-document->string
                      (apply toml-document
                             (remove (lambda (node)
                                       (and (toml-field? node)
                                            (string=? "name"
                                                      (toml-field-key node))))
                                     (gascity-agent-configuration->toml
                                      agent))))))
             agents names))
      '()))

(define (gascity-pack-agent-files pack)
  "Return the `agent.toml' files of PACK as `files' entries, (DESTINATION .
FILE-LIKE) pairs (see `gascity-pack-agent-documents')."
  (map (lambda (entry)
         (cons (car entry)
               (computed-file "agent.toml"
                              #~(call-with-output-file #$output
                                  (lambda (port)
                                    (display #$(cdr entry) port))))))
       (gascity-pack-agent-documents pack)))

(define (gascity-city-files city)
  "Return the entries the service installs below the root of CITY: its
`files', then the `agent.toml' files of its pack."
  (let ((pack (gascity-city-configuration-pack city)))
    (append (gascity-city-configuration-files city)
            (if (gascity-pack-configuration? pack)
                (gascity-pack-agent-files pack)
                '()))))


;;;
;;; System service type and lifecycle.
;;;
;;; The value of `gascity-service-type' is a list of
;;; <gascity-supervisor-configuration> records, one per supervisor process.
;;; Gas City isolates supervisors by `GC_HOME', so instances must not share a
;;; `gc-home' or a bind address and port.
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
;;; themselves.

(define-record-type <gascity-runtime-file-name>
  (make-gascity-runtime-file-name base suffix)
  gascity-runtime-file-name?
  (base   gascity-runtime-file-name-base)       ;'home or 'state-home
  (suffix gascity-runtime-file-name-suffix))    ;"" or a string starting with /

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

(define (gascity-file-name-key name)
  "Return a string that identifies the file name NAME, a string or a runtime
file name, for comparisons and messages."
  (if (gascity-runtime-file-name? name)
      (gascity-runtime-file-name-display name)
      name))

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
  "Return the HOME of the supervisor instance CONFIG: its `home-directory'
field, the state directory (the account's home) otherwise."
  (let ((directory (gascity-supervisor-configuration-home-directory config)))
    (if (toml-unset? directory)
        (gascity-supervisor-state-directory config)
        directory)))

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

(define (gascity-supervisor-port config)
  "Return the API port the supervisor instance CONFIG binds (an integer), or
`unset': its `port' field, falling back to the port of its settings record."
  (let ((port (gascity-supervisor-configuration-port config)))
    (if (toml-unset? port)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (toml-unset? settings)
              'unset
              (gascity-supervisor-settings-configuration-port settings)))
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
instance CONFIG: `<state-directory>/.dolt/config_global.json'.  Dolt reads it
through `$DOLT_ROOT_PATH'/`$HOME', both pinned to the state directory."
  (gascity-file-name-append (gascity-supervisor-state-directory config)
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
apart from those of other instances: `-ID' when it has a non-empty id, the
empty string otherwise."
  (let ((id (gascity-supervisor-configuration-id config)))
    (if (and (string? id) (not (string-null? id)))
        (string-append "-" id)
        "")))

(define (gascity-supervisor-log-file config)
  "Return the log file of the supervisor instance CONFIG, named after its id."
  (gascity-file-name-append (gascity-supervisor-log-directory config)
                            "/supervisor"
                            (gascity-supervisor-id-suffix config)
                            ".log"))

(define (gascity-city-directory config city)
  "Return the directory of CITY under the supervisor instance CONFIG: its
`directory' field, `<state-directory>/<name>' otherwise."
  (let ((directory (gascity-city-configuration-directory city)))
    (if (toml-unset? directory)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/" (gascity-city-configuration-name city))
        directory)))

(define (gascity-supervisor-provision config)
  "Return the Shepherd service name of the provision one-shot of the
supervisor instance CONFIG: `gascity-provision', suffixed with its id."
  (string->symbol (string-append "gascity-provision"
                                 (gascity-supervisor-id-suffix config))))

(define (gascity-supervisor-shepherd-service-name config)
  "Return the Shepherd service name of the supervisor instance CONFIG:
`gascity-supervisor', suffixed with its id."
  (string->symbol (string-append "gascity-supervisor"
                                 (gascity-supervisor-id-suffix config))))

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

(define %gascity-files-manifest
  ;; Relative to a city or rig root.
  ".gc/gascity-files.manifest")

(define %gascity-reserved-destinations
  ;; Paths below a city root the service writes itself.
  (list "city.toml" "pack.toml" ".gc/site.toml" %gascity-files-manifest))

(define (gascity-valid-destination? destination)
  "Return true when DESTINATION is `.' (the root itself, for a directory
source) or a non-empty relative file name whose components are neither empty,
`.' nor `..', so it cannot escape its root."
  (and (string? destination)
       (or (string=? destination ".")
           (and (not (string-null? destination))
                (not (string-prefix? "/" destination))
                (every (lambda (component)
                         (not (member component '("" "." ".."))))
                       (string-split destination #\/))))))

(define (gascity-validate-files city field entries)
  "Raise a `formatted-message' unless ENTRIES, the FIELD (`files' or
`rig-files') of CITY, is a list of (DESTINATION . SOURCE) pairs with valid,
distinct, non-reserved destinations and a file-like, absolute file name or
`gascity-symlink' source."
  (define name (gascity-city-configuration-name city))
  (unless (and (list? entries) (every pair? entries))
    (raise (formatted-message
            (G_ "gascity: city ~s: '~a' must be a list of (destination . \
source) pairs, got ~s")
            name field entries)))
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

(define (gascity-find-duplicates items)
  "Return the elements of ITEMS that appear more than once, each once, in
order of first repetition."
  (let loop ((items items) (seen '()) (duplicates '()))
    (if (null? items)
        (reverse duplicates)
        (let ((head (car items)))
          (loop (cdr items)
                (cons head seen)
                (if (and (member head seen) (not (member head duplicates)))
                    (cons head duplicates)
                    duplicates))))))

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

(define* (gascity-supervisor-configurations value
                                            #:key (runtime-file-names? #f))
  "Return the normalized list of <gascity-supervisor-configuration> records
the service VALUE stands for, validating it and filling in derived values.
The path fields may hold runtime file names (see `gascity-home-file-name')
only when RUNTIME-FILE-NAMES? is true, which is what the Home service passes.

Raise a `formatted-message' when VALUE is not a list of records, when an id
is invalid or two instances would provide the same Shepherd service, when a
multi-instance service leaves a `port' implicit, or when two instances share
a `gc-home' or a `(bind, port)'.  A lone instance defaults to port 8372."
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
             (unless (or (toml-unset? id) (eq? id #f) (gascity-valid-id? id))
               (raise (formatted-message
                       (G_ "gascity: invalid supervisor id ~s (expected a \
non-empty string of letters, digits, '.', '_', and '-')")
                       id)))
             (gascity-supervisor-configuration
              (inherit config)
              (id (if (or (toml-unset? id) (eq? id #f)) 'unset id)))))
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

  (let ((duplicates (gascity-find-duplicates
                     (map gascity-supervisor-provision normalized))))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: more than one supervisor instance would provide \
the Shepherd service '~a'; give each instance a distinct 'id'")
              (car duplicates)))))

  (let ((duplicates (gascity-find-duplicates
                     (map (lambda (config)
                            (gascity-file-name-key
                             (gascity-supervisor-gc-home config)))
                          normalized))))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: more than one supervisor instance uses 'gc-home' \
~s; each instance needs its own gc-home so it has its own socket and lock")
              (car duplicates)))))

  (let ((duplicates (gascity-find-duplicates
                     (map (lambda (config)
                            (cons (gascity-supervisor-configuration-bind config)
                                  (gascity-supervisor-port config)))
                          normalized))))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: more than one supervisor instance binds \
~a:~a; each instance needs a distinct (bind, port)")
              (car (car duplicates)) (cdr (car duplicates))))))

  normalized)

(define %gascity-privileged-groups
  ;; Groups that hand their members root, devices or other users' data.  The
  ;; agents run anything their account can, so a Gas City account never
  ;; joins one.
  '("root" "wheel" "sudo" "docker" "libvirt" "kvm" "video" "input" "netdev"
    "disk"))

(define (gascity-absolute-file-name? value)
  "Return #t when VALUE is an absolute file name other than `/'.  The
activation and provision programs create and write these paths, so a
relative one would be resolved against the activation's current directory."
  (and (string? value)
       (string-prefix? "/" value)
       (not (string=? value "/"))))

(define (gascity-environment-variable-name? name)
  "Return #t when NAME is a shell identifier: a letter or `_' followed by
letters, digits and `_'."
  (and (string? name)
       (not (string-null? name))
       (let ((first (string-ref name 0)))
         (and (or (char-alphabetic? first) (char=? first #\_))
              (string-every (lambda (character)
                              (or (char-alphabetic? character)
                                  (char-numeric? character)
                                  (char=? character #\_)))
                            name)))))

(define %gascity-reserved-environment-variables
  ;; Variables `environment-variables' may not set, with the field that
  ;; controls each instead.
  '(("HOME" . "'home-directory'")
    ("GC_HOME" . "'gc-home'")
    ("XDG_RUNTIME_DIR" . "'gc-home'")
    ("DOLT_ROOT_PATH" . "'state-directory'")
    ("TMPDIR" . "'state-directory' (it is <state-directory>/tmp)")
    ("PATH" . "'packages' and 'path-directories'")
    ("GIT_CONFIG_GLOBAL" . "'git-config'")))

(define (gascity-environment-variable-name entry)
  "Return the name of ENTRY, a `NAME=value' string."
  (substring entry 0 (string-index entry #\=)))

(define (gascity-environment-variable? value)
  "Return #t when VALUE is a `NAME=value' environment-variable entry."
  (and (string? value)
       (let ((equals (string-index value #\=)))
         (and equals
              (gascity-environment-variable-name?
               (substring value 0 equals))))))

(define (gascity-city-name? name)
  "Return #t when NAME can be the registry name of a city and the last
component of its default directory."
  (and (string? name)
       (not (string-null? name))
       (not (member name '("." "..")))
       (not (string-contains name "/"))))

(define (gascity-validate-supervisor-dolt supervisor dolt)
  "Raise a `formatted-message' unless DOLT, the
<gascity-supervisor-dolt-configuration> of the supervisor instance named
SUPERVISOR, is well formed: the identity fields are non-empty strings or
`unset', and `extra-settings' is an alist of non-empty string keys to string
values, without a key twice and without the identity keys."
  (define (fail-field field value)
    (raise (formatted-message
            (G_ "gascity: ~a: dolt: field '~a' must be a non-empty \
string or 'unset, got ~s")
            supervisor field value)))
  (let ((user-name (gascity-supervisor-dolt-configuration-user-name dolt))
        (user-email (gascity-supervisor-dolt-configuration-user-email dolt))
        (settings (gascity-supervisor-dolt-configuration-extra-settings
                   dolt)))
    (unless (or (toml-unset? user-name)
                (and (string? user-name) (not (gascity-blank? user-name))))
      (fail-field 'user-name user-name))
    (unless (or (toml-unset? user-email)
                (and (string? user-email) (not (gascity-blank? user-email))))
      (fail-field 'user-email user-email))
    (unless (and (list? settings)
                 (every (lambda (entry)
                          (and (pair? entry)
                               (string? (car entry))
                               (not (string-null? (car entry)))
                               (string? (cdr entry))))
                        settings))
      (raise (formatted-message
              (G_ "gascity: ~a: dolt: field 'extra-settings' must be \
an alist of non-empty strings to strings, such as ((\"metrics.disabled\" . \
\"true\")), got ~s")
              supervisor settings)))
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
  "Raise a `formatted-message' unless the service-level fields of the
supervisor instance CONFIG have the type and shape the rest of the service
assumes, and unless the cities of CONFIG are well formed.  The path fields
may be runtime file names only when RUNTIME-FILE-NAMES? is true.  The
`city.toml' and `pack.toml' fields are left to the TOML emitter."
  (define name (gascity-supervisor-shepherd-service-name config))
  (define (check field value valid? expectation)
    (unless (valid? value)
      (raise (formatted-message
              (G_ "gascity: ~a: '~a' must be ~a, got ~a")
              name field expectation (gascity-describe-value value)))))
  (define (maybe valid?)
    (lambda (value) (or (toml-unset? value) (valid? value))))
  (define (non-empty-string? value)
    (and (string? value) (not (string-null? value))))
  (define (file-name? value)
    (or (gascity-absolute-file-name? value)
        (and runtime-file-names? (gascity-runtime-file-name? value))))
  (define file-name-expectation
    (if runtime-file-names?
        "an absolute file name or a runtime file name"
        "an absolute file name"))

  (check 'package (gascity-supervisor-configuration-package config)
         file-like? "a package or a file-like object")
  (check 'user (gascity-supervisor-configuration-user config)
         (maybe non-empty-string?) "a user name")
  (check 'group (gascity-supervisor-configuration-group config)
         (maybe non-empty-string?) "a group name")
  (check 'create-account?
         (gascity-supervisor-configuration-create-account? config)
         boolean? "a boolean")
  (check 'gc-home (gascity-supervisor-configuration-gc-home config)
         (maybe file-name?) file-name-expectation)
  (check 'state-directory
         (gascity-supervisor-configuration-state-directory config)
         (maybe file-name?) file-name-expectation)
  (check 'home-directory
         (gascity-supervisor-configuration-home-directory config)
         (maybe file-name?) file-name-expectation)
  (check 'log-directory
         (gascity-supervisor-configuration-log-directory config)
         (maybe file-name?) file-name-expectation)
  (check 'bind (gascity-supervisor-configuration-bind config)
         non-empty-string? "a host name or IP address")
  (check 'port (gascity-supervisor-configuration-port config)
         (maybe (lambda (port)
                  (and (exact-integer? port) (< 0 port) (<= port 65535))))
         "an integer between 1 and 65535")
  (check 'settings (gascity-supervisor-configuration-settings config)
         (maybe gascity-supervisor-settings-configuration?)
         "a <gascity-supervisor-settings-configuration>")
  (check 'packages (gascity-supervisor-configuration-packages config)
         (lambda (packages)
           (and (list? packages) (every file-like? packages)))
         "a list of packages or file-like objects")
  (check 'path-directories
         (gascity-supervisor-configuration-path-directories config)
         (lambda (directories)
           (and (list? directories)
                (every (lambda (directory)
                         ;; PATH has no way to quote its separator.
                         (and (gascity-absolute-file-name? directory)
                              (not (string-index directory #\:))))
                       directories)))
         "a list of absolute file names without ':'")
  (check 'environment-variables
         (gascity-supervisor-configuration-environment-variables config)
         (lambda (entries)
           (and (list? entries) (every gascity-environment-variable? entries)))
         "a list of \"NAME=value\" strings")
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
                           (map (lambda (city)
                                  (if (gascity-city-configuration? city)
                                      (gascity-city-configuration-directory city)
                                      'unset))
                                (let ((cities
                                       (gascity-supervisor-configuration-cities
                                        config)))
                                  (if (list? cities) cities '())))))))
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
  (check 'secrets-file (gascity-supervisor-configuration-secrets-file config)
         (maybe (lambda (file)
                  (or (file-name? file)
                      (file-like? file)
                      (gexp? file))))
         (string-append file-name-expectation ", a file-like object or a gexp"))
  (check 'dolt (gascity-supervisor-configuration-dolt config)
         gascity-supervisor-dolt-configuration?
         "a <gascity-supervisor-dolt-configuration> record")
  (gascity-validate-supervisor-dolt
   name (gascity-supervisor-configuration-dolt config))
  (check 'cities (gascity-supervisor-configuration-cities config)
         (lambda (cities)
           (and (list? cities) (every gascity-city-configuration? cities)))
         "a list of <gascity-city-configuration> records")
  (check 'shepherd-requirement
         (gascity-supervisor-configuration-shepherd-requirement config)
         (lambda (requirement)
           (and (list? requirement) (every symbol? requirement)))
         "a list of symbols")
  (check 'git-config (gascity-supervisor-configuration-git-config config)
         (maybe (lambda (git-config)
                  (or (file-like? git-config) (string? git-config))))
         "a file-like object or a file name")

  (let ((group (gascity-supervisor-group config)))
    (when (and (member group %gascity-privileged-groups)
               (not (string=? "root" (gascity-supervisor-user config))))
      (raise (formatted-message
              (G_ "gascity: ~a runs its agents in the privileged group ~s; \
give it a group of its own")
              name group))))

  (gascity-validate-path-packages config)

  (for-each (lambda (city)
              (gascity-validate-city
               config city #:runtime-file-names? runtime-file-names?)
              (gascity-validate-city-providers city))
            (gascity-supervisor-configuration-cities config)))

(define (gascity-validate-path-packages config)
  "Raise a `formatted-message' when the `packages' of the supervisor instance
CONFIG list another build of a tool its `package' already puts on PATH: such
a package would be shadowed and never run.  Packages are compared by home
page, since variants of a project share it but not their names."
  (let* ((name (gascity-supervisor-shepherd-service-name config))
         (package (gascity-supervisor-configuration-package config))
         (own (if (package? package)
                  (cons package
                        (filter-map gascity-input-package
                                    (package-transitive-propagated-inputs
                                     package)))
                  '())))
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
       (if (and (list? providers) (every pair? providers))
           (map car providers)
           '()))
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
formed.  Its `directory' may be a runtime file name only when
RUNTIME-FILE-NAMES? is true."
  (define supervisor (gascity-supervisor-shepherd-service-name config))
  (define name (gascity-city-configuration-name city))
  (define (check field value valid? expectation)
    (unless (valid? value)
      (raise (formatted-message
              (G_ "gascity: ~a: city ~s: '~a' must be ~a, got ~a")
              supervisor name field expectation
              (gascity-describe-value value)))))
  (define (maybe valid?)
    (lambda (value) (or (toml-unset? value) (valid? value))))

  (check 'name name gascity-city-name? "a non-empty name without '/'")
  (check 'directory (gascity-city-configuration-directory city)
         (maybe (lambda (directory)
                  (or (gascity-absolute-file-name? directory)
                      (and runtime-file-names?
                           (gascity-runtime-file-name? directory)))))
         (if runtime-file-names?
             "an absolute file name or a runtime file name"
             "an absolute file name"))
  (for-each (lambda (field accessor)
              (check field (accessor city) boolean? "a boolean"))
            '(enabled? genesis? install-packs? register? soft-reload?)
            (list gascity-city-configuration-enabled?
                  gascity-city-configuration-genesis?
                  gascity-city-configuration-install-packs?
                  gascity-city-configuration-register?
                  gascity-city-configuration-soft-reload?))
  (check 'pack (gascity-city-configuration-pack city)
         (maybe gascity-pack-configuration?)
         "a <gascity-pack-configuration>")
  (check 'rigs (gascity-city-configuration-rigs city)
         (maybe (lambda (rigs)
                  (and (list? rigs) (every gascity-rig-configuration? rigs))))
         "a list of <gascity-rig-configuration> records")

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
  (when (list? (gascity-city-configuration-files city))
    (gascity-validate-files city "files" (gascity-city-files city)))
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
instance CONFIG owns: its `settings' field, with the listener `bind' and
`port' of CONFIG layered over it (those fields are the authoritative ones)."
  (let* ((settings (gascity-supervisor-configuration-settings config))
         (settings (if (toml-unset? settings)
                       (gascity-supervisor-settings-configuration)
                       settings))
         (port (gascity-supervisor-port config))
         (bind (gascity-supervisor-configuration-bind config)))
    (gascity-supervisor-settings-configuration
     (inherit settings)
     (port (if (toml-unset? port)
               (gascity-supervisor-settings-configuration-port settings)
               port))
     (bind (if (toml-unset? bind)
               (gascity-supervisor-settings-configuration-bind settings)
               bind)))))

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

(define (gascity-supervisor-tmp-directory config)
  "Return the private TMPDIR of the supervisor instance CONFIG,
`<state-directory>/tmp', mode 0700."
  (gascity-file-name-append (gascity-supervisor-state-directory config)
                            "/tmp"))

(define %gascity-resolved-environment
  ;; A gexp lowering to the (NAME . VALUE) pairs resolved when a process
  ;; starts: the CA bundle variables (git, gh, curl and Go each read a
  ;; different one) and GUIX_LOCPATH.
  #~(let* ((bundle "/etc/ssl/certs/ca-certificates.crt")
           (file (or (getenv "SSL_CERT_FILE")
                     (and (file-exists? bundle) bundle)))
           (directory (or (getenv "SSL_CERT_DIR")
                          (and (file-exists? "/etc/ssl/certs")
                               "/etc/ssl/certs")))
           (locale "/run/current-system/locale"))
      (append
       (if file
           (list (cons "SSL_CERT_FILE" file)
                 (cons "GIT_SSL_CAINFO" file))
           '())
       (if directory
           (list (cons "SSL_CERT_DIR" directory))
           '())
       (if (and (not (getenv "GUIX_LOCPATH")) (file-exists? locale))
           (list (cons "GUIX_LOCPATH" locale))
           '()))))

(define %gascity-git-config-defaults
  ;; gc's bd script runs `git config --global beads.role maintainer' unless
  ;; it is set, which fails when GIT_CONFIG_GLOBAL is read-only.
  "[beads]\n\trole = maintainer\n")

(define (gascity-git-config-text git-config)
  "Return the list of strings and file-likes whose concatenation is the
global git configuration of a supervisor whose `git-config' is GIT-CONFIG:
`%gascity-git-config-defaults' followed by an include of GIT-CONFIG, so a
value GIT-CONFIG sets wins."
  (list %gascity-git-config-defaults
        "[include]\n\tpath = " git-config "\n"))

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
        (state (gascity-file-name->gexp
                (gascity-supervisor-state-directory config)))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (packages (gascity-supervisor-path-packages config))
        (directories (gascity-supervisor-configuration-path-directories config))
        (tmp (gascity-file-name->gexp
              (gascity-supervisor-tmp-directory config)))
        (git-config (gascity-supervisor-configuration-git-config config)))
    `(("HOME" . ,home)
      ;; Shepherd passes no other environment; git and agents read these.
      ("USER" . ,user)
      ("LOGNAME" . ,user)
      ;; Keeps Dolt's global configuration in the state directory even when
      ;; HOME is the user's own.
      ("DOLT_ROOT_PATH" . ,state)
      ("GC_HOME" . ,gc-home)
      ;; So the supervisor never touches the host's runtime sockets.
      ("XDG_RUNTIME_DIR" . ,gc-home)
      ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL" . "1")
      ("PATH" . ,#~(string-join
                    (list #$@(map (lambda (package)
                                    (file-append package "/bin"))
                                  packages)
                          #$@directories)
                    ":"))
      ("TMPDIR" . ,tmp)
      ;; A git that wants a password fails instead of hanging an agent.
      ("GIT_TERMINAL_PROMPT" . "0")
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

(define (gascity-supervisor-environment config)
  "Return a gexp lowering to the Shepherd environment-variables list of the
supervisor instance CONFIG: `gascity-supervisor-static-environment', the
entries resolved at startup, and the operator's `environment-variables',
which replace the service's entries of the same name."
  (let ((extra (gascity-supervisor-configuration-environment-variables config))
        (overridden (gascity-supervisor-extra-environment-names config)))
    #~(append
       (list #$@(map gascity-supervisor-environment-entry
                     (gascity-supervisor-own-environment config)))
       ;; Guile core only: this runs in the Shepherd process.
       (map (lambda (entry)
              (string-append (car entry) "=" (cdr entry)))
            (filter (lambda (entry)
                      (not (member (car entry) '#$overridden)))
                    #$%gascity-resolved-environment))
       (list #$@extra))))

(define (gascity-supervisor-program-environment config)
  "Return a gexp that sets up, in the program running it, the same
environment `gascity-supervisor-environment' hands the supervisor: the
entries of `gascity-supervisor-static-environment', the entries resolved at
startup (`%gascity-resolved-environment'), the operator's
`environment-variables' over both, and a private TMPDIR created 0700."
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
                    config))
      (let ((tmp #$(gascity-file-name->gexp
                    (gascity-supervisor-tmp-directory config))))
        (mkdir-p tmp)
        (chmod tmp #o700))))


;;;
;;; Programs.
;;;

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
and writes everything as the user."
  (let ((user (gascity-supervisor-user-name config))
        (group (gascity-supervisor-group config))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config)))
        (log-directory (gascity-file-name->gexp
                        (gascity-supervisor-log-directory config)))
        (provision-log-file (gascity-file-name->gexp
                             (gascity-supervisor-provision-log-file config)))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (tmp-directory (gascity-file-name->gexp
                        (gascity-supervisor-tmp-directory config)))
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
     (with-imported-modules '((guix build utils)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (guix build utils)
                        (ice-9 binary-ports)
                        (ice-9 ftw)
                        (ice-9 match)
                        (ice-9 textual-ports)
                        (r0man guix services gascity script)
                        (srfi srfi-1))

           (define user #$user)
           (define group #$group)

           (define gc #$(file-append (gascity-supervisor-configuration-package
                                      config)
                                     "/bin/gc"))

           (define (fatal fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity[" user "]: " fmt "~%")
                    args)
             (exit 1))

           ;;
           ;; The service user's part: everything below the state directory.
           ;;

           (define (ensure-directory directory)
             (mkdir-p directory)
             (chmod directory #o700))

           (define changed?
             ;; Whether a file of the current city changed; reset per city.
             #f)

           (define (install-file file content mode)
             (let ((same? (and (file-exists? file)
                               (let ((old (call-with-input-file file
                                            get-string-all)))
                                 (string=? old content)))))
               (if same?
                   (chmod file mode)
                   (begin
                     (gascity-write-file-atomically file content mode)
                     (set! changed? #t)))))

           ;;
           ;; `files' and `rig-files': converge each root to its entries.
           ;;

           (define (warn fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity[" user "]: " fmt "~%")
                    args))

           (define (file-type file)
             (let ((st (false-if-exception (lstat file))))
               (and st (stat:type st))))

           (define (directory? file)
             ;; Follows symbolic links, unlike `file-type'.
             (let ((st (stat file #f)))
               (and st (eq? 'directory (stat:type st)))))

           (define (file-bytes file)
             (call-with-input-file file get-bytevector-all #:binary #t))

           (define (converge-file file source)
             ;; Make FILE a copy of SOURCE, mode 0755 or 0644 after whether
             ;; SOURCE is executable, unless it already matches.
             (let ((mode (if (zero? (logand (stat:perms (stat source)) #o111))
                             #o644
                             #o755)))
               (case (file-type file)
                 ((directory)
                  (warn "~a is a directory; not replacing it" file))
                 ((regular)
                  (if (equal? (file-bytes file) (file-bytes source))
                      (unless (= mode (stat:perms (stat file)))
                        (chmod file mode)
                        (set! changed? #t))
                      (replace-file file source mode)))
                 (else
                  (replace-file file source mode)))))

           (define (replace-file file source mode)
             (let ((temporary (string-append file ".gascity-new")))
               (mkdir-p (dirname file))
               (when (file-type temporary)
                 (delete-file temporary))
               (copy-file source temporary)
               (chmod temporary mode)
               (rename-file temporary file)
               (set! changed? #t)))

           (define (converge-symlink file target)
             (unless (and (eq? 'symlink (file-type file))
                          (string=? (readlink file) target))
               (set! changed? #t))
             (case (file-type file)
               ((symlink)
                (unless (string=? (readlink file) target)
                  (delete-file file)
                  (symlink target file)))
               ((directory)
                (warn "~a is a directory; not replacing it" file))
               ((#f)
                (mkdir-p (dirname file))
                (symlink target file))
               (else
                (delete-file file)
                (symlink target file))))

           (define (expand-entries entries)
             ;; Replace every directory source in ENTRIES by one entry per
             ;; file below it.
             (append-map
              (match-lambda
                ((destination 'symlink target)
                 (list (list destination 'symlink target)))
                ((destination 'file source)
                 (if (directory? source)
                     (map (lambda (file)
                            (let ((relative (string-drop
                                             file
                                             (+ 1 (string-length source)))))
                              (list (if (string=? destination ".")
                                        relative
                                        (string-append destination "/"
                                                       relative))
                                    'file file)))
                          (find-files source #:stat stat))
                     (list (list destination 'file source)))))
              entries))

           (define (reserved? entry)
             ;; A file of a directory source must not replace what the
             ;; service writes itself.
             (and (member (car entry) '#$%gascity-reserved-destinations)
                  (begin
                    (warn "not installing ~a over a file the service writes"
                          (car entry))
                    #t)))

           (define (read-manifest file)
             ;; The manifest lives where the agents can write, so keep only
             ;; entries that cannot name a file outside the root.
             (if (file-exists? file)
                 (filter (lambda (entry)
                           (and (not (string-null? entry))
                                (not (string-prefix? "/" entry))
                                (every (lambda (component)
                                         (not (member component
                                                      '("" "." ".."))))
                                       (string-split entry #\/))))
                         (string-split (call-with-input-file file
                                         get-string-all)
                                       #\newline))
                 '()))

           (define (prune-directories directory root)
             (let loop ((directory directory))
               (when (and (string-prefix? (string-append root "/") directory)
                          (false-if-exception (rmdir directory)))
                 (loop (dirname directory)))))

           (define (converge-root root entries)
             ;; Return the absolute file names of the removed entries.
             (let* ((expanded (remove reserved? (expand-entries entries)))
                    (manifest (string-append root "/" #$%gascity-files-manifest))
                    (previous (read-manifest manifest))
                    (current (sort (delete-duplicates (map car expanded))
                                   string<?)))
               (for-each
                (match-lambda
                  ((destination 'file source)
                   (converge-file (string-append root "/" destination) source))
                  ((destination 'symlink target)
                   (converge-symlink (string-append root "/" destination)
                                     target)))
                expanded)
               (let ((removed
                      (filter-map
                       (lambda (destination)
                         (let ((file (string-append root "/" destination)))
                           (and (not (member destination current))
                                (memq (file-type file) '(regular symlink))
                                (begin
                                  (delete-file file)
                                  (set! changed? #t)
                                  (warn "removed ~a (no longer declared)" file)
                                  (prune-directories (dirname file) root)
                                  file))))
                       previous)))
                 (cond
                  ((pair? current)
                   (mkdir-p (dirname manifest))
                   (install-file manifest
                                 (string-append (string-join current "\n")
                                                "\n")
                                 #o600))
                  ((file-exists? manifest)
                   (delete-file manifest)))
                 removed)))

           (define (remove-dangling-formula-links roots removed)
             ;; gc links `.beads/formulas/' entries to formula files; drop
             ;; the links to files this activation removed.
             (for-each
              (lambda (root)
                (let ((directory (string-append root "/.beads/formulas")))
                  (when (directory? directory)
                    (for-each
                     (lambda (link)
                       (when (and (eq? 'symlink (file-type link))
                                  (not (file-exists? link))
                                  (member (readlink link) removed))
                         (delete-file link)
                         (warn "removed dangling formula link ~a" link)))
                     (find-files directory
                                 (lambda (file stat)
                                   (eq? 'symlink (stat:type stat))))))))
              roots))

           (define environment-ready? #f)

           (define (update-running-city directory install-packs? soft-reload?)
             ;; A soft reload keeps open sessions instead of draining them
             ;; (the session driving this reconfigure may be one of them).
             ;; A city that was never provisioned is left to provisioning.
             (when (and changed?
                        (file-exists? (string-append directory "/.gc/runtime"))
                        (or install-packs? soft-reload?))
               (unless environment-ready?
                 #$(gascity-supervisor-program-environment config)
                 (set! environment-ready? #t))
               (when install-packs?
                 (gascity-sync-packs gc directory warn))
               (when soft-reload?
                 (gascity-soft-reload gc directory warn))))

           (define (prune-tmp-directory directory)
             ;; Remove entries older than a week, ignoring failures.
             (define cutoff (- (current-time) (* 7 24 60 60)))
             (when (directory? directory)
               (for-each
                (lambda (name)
                  (let* ((file (string-append directory "/" name))
                         (st (false-if-exception (lstat file))))
                    (when (and st (< (stat:mtime st) cutoff))
                      (false-if-exception
                       (if (eq? 'directory (stat:type st))
                           (delete-file-recursively file)
                           (delete-file file))))))
                (scandir directory
                         (lambda (name)
                           (not (member name '("." ".."))))))))

           (define (materialize)
             (ensure-directory #$gc-home)
             (ensure-directory #$tmp-directory)
             (prune-tmp-directory #$tmp-directory)

             (install-file (string-append #$gc-home "/supervisor.toml")
                           #$supervisor-toml #o600)

             ;; Merge the declared keys into Dolt's global configuration,
             ;; which Dolt also writes to itself.
             (let ((dolt-config-file #$dolt-config-file))
               (ensure-directory (dirname dolt-config-file))
               (gascity-install-json-object
                dolt-config-file '#$dolt-settings warn
                #:keep-existing '#$dolt-defaults
                #:mode #o600))

             #$@(append-map
                 (lambda (city)
                   (let* ((directory (gascity-file-name->gexp
                                      (gascity-city-directory config city)))
                          (city-toml (gascity-city->toml-string city))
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
                     (append
                      (list
                       #~(begin
                           (set! changed? #f)
                           (ensure-directory #$directory)
                           ;; site.toml first: the reload a new city.toml
                           ;; triggers must already see the rig paths, and gc
                           ;; does not reload for a site.toml change.
                           (ensure-directory (string-append #$directory "/.gc"))
                           (install-file (string-append #$directory
                                                        "/.gc/site.toml")
                                         #$(gascity-city-site->toml-string city)
                                         #o600)
                           (install-file (string-append #$directory "/city.toml")
                                         #$city-toml #o600)
                           #$@(if (toml-unset? pack)
                                  '()
                                  (list
                                   #~(install-file
                                      (string-append #$directory "/pack.toml")
                                      #$(gascity-pack->toml-string
                                         pack
                                         #:inline-agents?
                                         (not (gascity-pack-agent-files?
                                               pack)))
                                      #o600)))))
                      (list
                       #~(let ((removed
                                (append
                                 (converge-root
                                  #$directory
                                  (list #$@(map gascity-files-entry->gexp
                                                files)))
                                 #$@(map (lambda (rig-directory)
                                           #~(converge-root
                                              #$rig-directory
                                              (list #$@(map gascity-files-entry->gexp
                                                            rig-files))))
                                         rig-directories))))
                           (remove-dangling-formula-links
                            (list #$directory #$@rig-directories)
                            removed)))
                      (list
                       #~(update-running-city
                          #$directory
                          #$(gascity-city-configuration-install-packs? city)
                          #$(gascity-city-configuration-soft-reload? city))))))
                 cities))

           #$(if chown?
                 #~(begin
                     ;; Root only touches root-owned paths here.
                     (define account
                       (or (getpwnam user)
                           (fatal "no such user; not activating")))

                     (define uid (passwd:uid account))

                     (define gid
                       (let ((entry (getgrnam group)))
                         (if entry
                             (group:gid entry)
                             (fatal "no such group ~a; not activating" group))))

                     (define (ensure-root-parents file)
                       ;; Ensure every ancestor of FILE is a real root-owned
                       ;; directory nobody else can write, creating missing
                       ;; ones.
                       (let loop ((components
                                   (string-tokenize (dirname file)
                                                    (char-set-complement
                                                     (char-set #\/))))
                                  (directory ""))
                         (unless (null? components)
                           (let ((directory (string-append
                                             directory "/" (car components))))
                             (match (false-if-exception (lstat directory))
                               (#f (mkdir directory #o755))
                               (st
                                (unless (and (eq? 'directory (stat:type st))
                                             (zero? (stat:uid st))
                                             (zero? (logand (stat:perms st)
                                                            #o022)))
                                  (fatal "~a is not a root-owned, non-writable \
directory; refusing to manage ~a as root" directory file))))
                             (loop (cdr components) directory)))))

                     (define (secure-directory directory owner group mode)
                       ;; Create DIRECTORY and set its owner and mode without
                       ;; following a symbolic link.
                       (ensure-root-parents directory)
                       (match (false-if-exception (lstat directory))
                         (#f (mkdir directory mode))
                         ((= stat:type 'directory) #t)
                         (st (fatal "~a is a ~a, not a directory; refusing \
to touch it" directory (stat:type st))))
                       (let ((fd (open-fdes directory
                                            (logior O_RDONLY O_DIRECTORY
                                                    O_NOFOLLOW O_CLOEXEC))))
                         (chown fd owner group)
                         (chmod fd mode)
                         (close-fdes fd)))

                     (define (as-service-user thunk)
                       ;; Run THUNK in a child process as the service user,
                       ;; without supplementary groups.
                       (match (primitive-fork)
                         (0
                          (catch #t
                            (lambda ()
                              (setgroups #())
                              (setgid gid)
                              (setuid uid)
                              (umask #o077)
                              (setenv "HOME"
                                      #$(gascity-file-name->gexp
                                         (gascity-supervisor-home-directory
                                          config)))
                              (thunk)
                              (primitive-exit 0))
                            (lambda args
                              (format (current-error-port)
                                      "gascity[~a]: activation failed: ~s~%"
                                      user args)
                              (force-output (current-error-port))
                              (primitive-exit 1))))
                         (pid
                          (match (waitpid pid)
                            ((_ . status)
                             (unless (zero? status)
                               (fatal "activation as the service user \
failed (status ~a)" status)))))))

                     (secure-directory #$state-directory uid gid #o700)
                     ;; Shepherd opens the supervisor log as root, following
                     ;; symbolic links, so the service user must not own this.
                     (secure-directory #$log-directory 0 gid #o750)
                     ;; Provisioning runs as the service user and appends
                     ;; to this log.
                     (let ((fd (open-fdes #$provision-log-file
                                          (logior O_WRONLY O_CREAT O_APPEND
                                                  O_NOFOLLOW O_CLOEXEC)
                                          #o640)))
                       (chown fd uid gid)
                       (chmod fd #o640)
                       (close-fdes fd))
                     (as-service-user materialize))
                 #~(begin
                     (ensure-directory #$state-directory)
                     (ensure-directory #$log-directory)
                     (materialize))))))))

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
of `gc init' counts as success."
  (let ((user (gascity-supervisor-user-name config))
        (gc-home (gascity-file-name->gexp (gascity-supervisor-gc-home config)))
        (gc (file-append (gascity-supervisor-configuration-package config)
                         "/bin/gc"))
        (cities (gascity-supervisor-cities config)))
    (program-file
     "gascity-provision"
     (with-imported-modules '((guix build utils)
                              (guix build syscalls)
                              (r0man guix services gascity script))
       #~(begin
           (use-modules (guix build utils)
                        (guix build syscalls)
                        (ice-9 textual-ports)
                        (r0man guix services gascity script)
                        (srfi srfi-1)
                        (srfi srfi-13))

           (define gc #$gc)

           ;; Shepherd's `spawn-command' has no `#:log-file', so redirect
           ;; diagnostics to the provision log ourselves.
           (catch #t
             (lambda ()
               (let ((log-file #$(gascity-file-name->gexp
                                  (gascity-supervisor-provision-log-file
                                   config))))
                 (mkdir-p (dirname log-file))
                 (let ((port (open-file log-file "a")))
                   (setvbuf port 'line)
                   (set-current-error-port port)
                   (set-current-output-port port))))
             (lambda args #t))

           (define user #$user)

           (define (log fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity[" user "]: " fmt "~%")
                    args))

           (define (fail fmt . args)
             (apply log fmt args)
             (exit 1))

           (define (install-file file content mode)
             (let ((same? (and (file-exists? file)
                               (let ((old (call-with-input-file file
                                            get-string-all)))
                                 (string=? old content)))))
               (if same?
                   (chmod file mode)
                   (gascity-write-file-atomically file content mode))))

           #$(gascity-supervisor-program-environment config)

           (define city-entries
             (list #$@(map (lambda (city)
                             #~(list #$(gascity-file-name->gexp
                                        (gascity-city-directory config city))
                                     #$(gascity-city-site->toml-string city)
                                     #$(gascity-city-configuration-genesis? city)
                                     #$(gascity-city-configuration-install-packs? city)
                                     #$(gascity-city-configuration-register? city)
                                     #$(gascity-city-configuration-name city)))
                           cities)))

           (define registry (string-append #$gc-home "/cities.toml"))

           (define registry-entries
             (filter-map (lambda (entry)
                           (and (list-ref entry 4)
                                (cons (list-ref entry 0) (list-ref entry 5))))
                         city-entries))

           (define stamp-file
             #$(gascity-file-name->gexp
                (gascity-supervisor-provision-stamp-file config)))

           (define (read-file file)
             (if (file-exists? file)
                 (call-with-input-file file get-string-all)
                 ""))

           (define (city-manifest entry)
             (let* ((directory (list-ref entry 0))
                    (site (list-ref entry 1))
                    (genesis? (list-ref entry 2))
                    (install-packs? (list-ref entry 3))
                    (register? (list-ref entry 4))
                    (name (list-ref entry 5)))
               (string-append
                "city " name "\n"
                "directory " directory "\n"
                "genesis " (if genesis? "yes" "no") "\n"
                "install-packs " (if install-packs? "yes" "no") "\n"
                "register " (if register? "yes" "no") "\n"
                ;; The activation has already written city.toml and
                ;; pack.toml; site.toml is written below, so use its text.
                "city.toml\n"
                (read-file (string-append directory "/city.toml")) "\n"
                "pack.toml\n"
                (read-file (string-append directory "/pack.toml")) "\n"
                "site.toml\n" site "\n")))

           (define (provision-manifest)
             (string-append "gc " gc "\n"
                            (apply string-append
                                   (map city-manifest city-entries))))

           (define (city-provisioned? entry)
             ;; So that a wiped `.gc' is provisioned again despite the stamp.
             (let ((directory (list-ref entry 0)))
               (and (file-exists?
                     (string-append directory "/.gc/site.toml"))
                    (or (not (list-ref entry 2))
                        (and (file-exists?
                              (string-append directory "/.gc/runtime"))
                             (file-exists?
                              (string-append directory
                                             "/.gc/events.jsonl")))))))

           (define (registry-provisioned?)
             ;; So that a deleted or truncated registry is restored.
             (if (null? registry-entries)
                 #t
                 (and (file-exists? registry)
                      (string=? (read-file registry)
                                (gascity-cities-toml-merge
                                 (read-file registry) registry-entries)))))

           (define (provision-complete? manifest)
             (and (file-exists? stamp-file)
                  (string=? (read-file stamp-file) manifest)
                  (every city-provisioned? city-entries)
                  (registry-provisioned?)))

           (define (already-initialized? status)
             (let ((code (status:exit-val status)))
               (and (integer? code) (= code 2))))

           (define (adopt-store? directory)
             ;; gc refuses to initialize over an existing `.gc/store' unless
             ;; told to adopt it.  The store belongs to the city declared
             ;; here, so adopt it when the `gc' supports the flag.
             (and (file-exists? (string-append directory "/.gc/store"))
                  (not (file-exists?
                        (string-append directory "/.gc/runtime")))
                  (gascity-gc-init-supports? gc "--adopt-store")))

           (define manifest (provision-manifest))

           (if (provision-complete? manifest)
               (log "provisioning already complete for the current inputs; \
skipping")
               (begin
                 (for-each
                  (lambda (entry)
                    (let ((directory (list-ref entry 0))
                          (site (list-ref entry 1))
                          (genesis? (list-ref entry 2))
                          (name (list-ref entry 5)))
                      (log "provisioning city ~a in ~a" name directory)
                      (mkdir-p (string-append directory "/.gc"))
                      (chmod (string-append directory "/.gc") #o700)
                      (install-file (string-append directory "/.gc/site.toml")
                                    site #o600)
                      (when genesis?
                        (let ((status
                               (apply
                                system* gc "init"
                                "--file"
                                (string-append directory "/city.toml")
                                "--preserve-existing"
                                "--no-start"
                                "--skip-provider-readiness"
                                (append
                                 (if (adopt-store? directory)
                                     (begin
                                       (log "~a holds a store (.gc/store) \
but no runtime scaffold; initializing over it with --adopt-store" directory)
                                       '("--adopt-store"))
                                     '())
                                 (list directory)))))
                          (unless (or (zero? status)
                                      (already-initialized? status))
                            (fail "gc init failed for city ~a (exit ~a)"
                                  name (status:exit-val status))))
                        ;; `gc init' renames the city after its directory in
                        ;; site.toml; restore the declared identity.
                        (install-file (string-append directory "/.gc/site.toml")
                                      site #o600))))
                  city-entries)

                 (let* ((original (if (file-exists? registry)
                                      (call-with-input-file registry
                                        get-string-all)
                                      ""))
                        (desired (gascity-cities-toml-merge original
                                                            registry-entries)))
                   (unless (string=? original desired)
                     (let ((lock-port
                            (open-file (string-append registry ".lock") "a")))
                       (chmod (string-append registry ".lock") #o600)
                       (flock (fileno lock-port) LOCK_EX)
                       (let* ((current (if (file-exists? registry)
                                           (call-with-input-file registry
                                             get-string-all)
                                           ""))
                              (merged (gascity-cities-toml-merge
                                       current registry-entries)))
                         (unless (string=? current merged)
                           (gascity-write-file-atomically registry merged
                                                          #o600)))
                       (flock (fileno lock-port) LOCK_UN)
                       (close-port lock-port))
                     ;; Best effort; only a running supervisor reloads.
                     ;; gc puts its socket under $XDG_RUNTIME_DIR/gc when
                     ;; GC_HOME is ~/.gc, and directly under GC_HOME when
                     ;; GC_HOME is anywhere else.
                     (when (any file-exists?
                                (list (string-append #$gc-home
                                                     "/gc/supervisor.sock")
                                      (string-append #$gc-home
                                                     "/supervisor.sock")))
                       (false-if-exception
                        (system* gc "supervisor" "reload")))))

                 (install-file stamp-file manifest #o600)
                 (log "provisioning complete")))

           ;; On every run, so imports match before the supervisor loads the
           ;; city.  Not fatal: a failure only leaves that city down.
           (for-each (lambda (entry)
                       (let ((directory (list-ref entry 0)))
                         (when (and (list-ref entry 3)
                                    (file-exists?
                                     (string-append directory "/city.toml")))
                           (gascity-sync-packs gc directory log))))
                     city-entries))))))

(define (gascity-supervisor-program config)
  "Return a Guile program, as a file-like object, that loads the dotenv
`secrets-file' of the supervisor instance CONFIG into its environment (mode
0600, owned by the service user, or a decrypted path such as a sops-guix
output) and then execs `gc supervisor run', so no secret enters the store.
It takes the secrets file and the default secrets file as arguments, since
they may be runtime file names that Shepherd resolves."
  (let ((package (gascity-supervisor-configuration-package config)))
    (program-file
     "gascity-supervisor"
     (with-imported-modules '((guix build utils))
       #~(begin
           (use-modules (guix build utils)
                        (ice-9 textual-ports)
                        (srfi srfi-1)
                        (srfi srfi-13))

           (define (log fmt . args)
             (apply format (current-error-port)
                    (string-append "gascity-supervisor: " fmt "~%")
                    args))

           (define secrets-file (cadr (command-line)))
           (define default-secrets-file (caddr (command-line)))

           (define (env-identifier? key)
             (and (not (string-null? key))
                  (let ((first (string-ref key 0)))
                    (and (or (char-alphabetic? first) (char=? first #\_))
                         (string-every
                          (lambda (character)
                            (or (char-alphabetic? character)
                                (char-numeric? character)
                                (char=? character #\_)))
                          key)))))

           (define (unquote-value value)
             (if (and (>= (string-length value) 2)
                      (or (and (char=? (string-ref value 0) #\")
                               (char=? (string-ref value
                                                   (- (string-length value) 1))
                                       #\"))
                          (and (char=? (string-ref value 0) #\')
                               (char=? (string-ref value
                                                   (- (string-length value) 1))
                                       #\'))))
                 (substring value 1 (- (string-length value) 1))
                 value))

           (define (parse-line line)
             ;; The subset of gc's env file format: KEY=VALUE, `#' comments,
             ;; an optional "export" and one layer of matching quotes.
             (let ((line (string-trim-both line)))
               (cond
                ((or (string-null? line) (char=? (string-ref line 0) #\#)) #f)
                (else
                 (let* ((line (if (string-prefix? "export " line)
                                  (substring line 7)
                                  line))
                        (index (string-index line #\=)))
                   (and index
                        (let ((key (string-trim-both (substring line 0 index)))
                              (value (string-trim-both
                                      (substring line (1+ index)))))
                          (and (env-identifier? key)
                               (cons key (unquote-value value))))))))))

           (define (load-secrets file)
             (let loop ((lines (string-split
                                (call-with-input-file file get-string-all)
                                #\newline)))
               (unless (null? lines)
                 (let ((parsed (parse-line (car lines))))
                   (when parsed
                     (setenv (car parsed) (cdr parsed))))
                 (loop (cdr lines)))))

           (cond
            ((file-exists? secrets-file)
             (log "loading secrets from ~a" secrets-file)
             (load-secrets secrets-file))
            ((string=? secrets-file default-secrets-file)
             ;; An empty default file lets $VAR references resolve to empty
             ;; values; a non-default file is left to its provider.
             (log "creating empty secrets file ~a" default-secrets-file)
             (mkdir-p (dirname default-secrets-file))
             (call-with-output-file default-secrets-file (lambda (port) #t))
             (chmod default-secrets-file #o600))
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
instance CONFIG with: `gascity-supervisor-program', its secrets file and its
default secrets file, the latter two resolved where Shepherd evaluates
them."
  #~(list #$(gascity-supervisor-program config)
          #$(gascity-file-name->gexp (gascity-supervisor-secrets-file config))
          #$(gascity-file-name->gexp
             (gascity-file-name-append (gascity-supervisor-gc-home config)
                                       "/secrets.env"))))

(define (gascity-supervisor-provision-log-file config)
  "Return the log file of the provision one-shot of the supervisor instance
CONFIG."
  (gascity-file-name-append (gascity-supervisor-log-directory config)
                            "/supervisor"
                            (gascity-supervisor-id-suffix config)
                            "-provision.log"))

(define (gascity-supervisor-provision-stamp-file config)
  "Return the file where the provision one-shot of the supervisor instance
CONFIG records the generated inputs of its last successful run."
  (gascity-file-name-append (gascity-supervisor-gc-home config)
                            "/.gascity-provision-stamp"))

(define (gascity-supervisor-provision-shepherd-service config)
  "Return the one-shot Shepherd service of the supervisor instance CONFIG:
it runs the provision program as the service user and waits for it to exit,
so the supervisor does not start before genesis has finished."
  (let ((user (gascity-supervisor-user config))
        (group (gascity-supervisor-group config)))
    (shepherd-service
     (documentation
      "Provision a Gas City city: genesis, site binding, packs and registry.")
     (provision (list (gascity-supervisor-provision config)))
     (requirement
      (append '(user-processes networking)
              (gascity-supervisor-configuration-shepherd-requirement config)))
     (one-shot? #t)
     (start #~(lambda args
                (zero? (spawn-command
                        (list #$(gascity-supervisor-provision-program config))
                        #:user #$user
                        #:group #$group))))
     (stop #~(const #f)))))

(define (gascity-supervisor-shepherd-service config)
  "Return the long-running Shepherd service of the supervisor instance
CONFIG: the secrets-loading wrapper that execs `gc supervisor run'."
  (let ((user (gascity-supervisor-user config))
        (group (gascity-supervisor-group config))
        (home (gascity-file-name->gexp
               (gascity-supervisor-state-directory config))))
    (shepherd-service
     (documentation
      "Run a Gas City machine-wide supervisor (gc supervisor run).")
     (provision (list (gascity-supervisor-shepherd-service-name config)))
     (requirement
      (append `(user-processes networking
                ,(gascity-supervisor-provision config))
              (gascity-supervisor-configuration-shepherd-requirement config)))
     (start #~(make-forkexec-constructor
               #$(gascity-supervisor-command config)
               #:user #$user
               #:group #$group
               #:directory #$home
               #:log-file #$(gascity-file-name->gexp
                             (gascity-supervisor-log-file config))
               #:environment-variables #$(gascity-supervisor-environment config)))
     (stop #~(make-kill-destructor))
     (respawn? #t))))

(define (gascity-supervisor-shepherd-services value)
  "Return the Shepherd services of the supervisor instances of VALUE: for
each instance, the provision one-shot followed by the supervisor, which
requires it."
  (append-map (lambda (config)
                (list (gascity-supervisor-provision-shepherd-service config)
                      (gascity-supervisor-shepherd-service config)))
              (gascity-supervisor-configurations value)))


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

(define (gascity-supervisor-activation value)
  "Return the activation gexp of VALUE: run each instance's activation
program as root.  A failing instance is reported and skipped, so it cannot
abort the activation of the rest of the system."
  (define configs
    (gascity-supervisor-configurations value))
  #~(begin
      #$@(map (lambda (config)
                #~(unless (zero? (system*
                                  #$(gascity-supervisor-activation-program
                                     config)))
                    (format (current-error-port)
                            "gascity: activation of ~a failed; see the \
messages above~%"
                            '#$(gascity-supervisor-shepherd-service-name
                                config))))
              configs)))

(define (gascity-supervisor-profile value)
  "Return the packages of the supervisor instances of VALUE."
  (delete-duplicates
   (map gascity-supervisor-configuration-package
        (gascity-supervisor-configurations value))))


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

