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
;;; The Gas City service: the root records
;;; (`<gascity-supervisor-configuration>', `<gascity-city-configuration>',
;;; `<gascity-pack-configuration>'), the `city.toml'/`pack.toml' document
;;; builders, and the system service type with its activation and provision
;;; programs.
;;;
;;; The records for the tables below the document roots live in
;;; `(r0man guix services gascity records)' and its two submodules,
;;; `(r0man guix services gascity records operations)' and
;;; `(r0man guix services gascity records services)', and the field
;;; conventions, serializer helpers and validators in
;;; `(r0man guix services gascity fields)'.  This module re-exports the public
;;; bindings of all of them, so importing it alone provides the whole surface:
;;; every key of `city.toml' and `pack.toml' has a record field.
;;;
;;; The escape hatches are:
;;;
;;;   - `extra-config', a list of TOML IR nodes layered over the generated
;;;     document by `gascity-merge-extra-config' before emission: a field at
;;;     the same full TOML key replaces the generated field, a table merges
;;;     recursively, and a key declared twice in `extra-config' is an error.
;;;     The emitter itself always rejects duplicate keys and knows nothing
;;;     about escape hatches;
;;;   - `extra-toml', a raw string or a file-like appended verbatim after the
;;;     generated document.  A verbatim append can only add whole new tables;
;;;     it cannot add a root scalar after a table header or extend a table the
;;;     generator already emitted (that would be a duplicate-table error);
;;;   - `files' and `rig-files', `(destination . file-like)' pairs that the
;;;     activation copies into the city and rig roots.  They are data only
;;;     here; they are never emitted to TOML.
;;;
;;; No literal secret may appear in a record, the generated TOML, `files', or
;;; the shepherd `environment-variables': the document builders call
;;; `gascity-sanitize-and-validate', which rejects obviously literal secrets
;;; (`sk-ant-...', `ghp_...', long high-entropy tokens, ...) and accepts
;;; `$VAR' references and ordinary paths.  The actual values reach the
;;; supervisor process from the `secrets-file' at runtime.
;;;
;;; Code:

(define-module (r0man guix services gascity)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages version-control)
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

            gascity-supervisor-configuration->toml
            gascity-supervisor-settings-configuration->toml
            gascity-city-configuration->toml
            gascity-pack-configuration->toml

            gascity-supervisor-settings->toml-document
            gascity-city->toml-document
            gascity-pack->toml-document
            gascity-supervisor-settings->toml-string
            gascity-city->toml-string
            gascity-pack->toml-string

            ;; System service type and lifecycle.
            gascity-service-config
            gascity-service-type
            gascity-supervisor-configurations
            gascity-supervisor-provision
            gascity-supervisor-shepherd-service-name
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
            gascity-supervisor-dolt-identity-explicit?
            gascity-supervisor-dolt-config-file
            gascity-supervisor-dolt-settings
            gascity-supervisor-dolt-defaults
            gascity-dolt-config-global-json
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
  ;; The helpers the activation and provision programs import from
  ;; (r0man guix services gascity script); re-exported so a caller of this
  ;; module (and its unit tests) sees them where they always were.
  #:re-export (gascity-cities-toml-merge
               gascity-json-string
               gascity-json-object-merge
               gascity-install-json-object
               gascity-gc-init-supports?
               gascity-soft-reload
               gascity-sync-packs))

;; Re-export the public bindings of the field and record modules, so that
;; importing this module alone provides every Gas City record.  A new module
;; of records is listed here and imported above.  The names are re-exported
;; one by one, not by making the interface of this module use theirs, because
;; `(r0man guix home services gascity)' derives its own re-exports from the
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

;; Dolt's global configuration file, `config_global.json': a flat JSON object
;; of string keys and string values that Dolt reads from `$DOLT_ROOT_PATH/.dolt'
;; (the service pins it to the state directory).  Dolt writes to the file
;; itself (`sqlserver.global.server_uuid', what `dolt config --global' sets),
;; so the service never owns it as a whole: it sets the keys declared here and
;; preserves every other one.  This is service configuration, not a TOML
;; record; the `[dolt]' table of a city is <gascity-dolt-configuration>.
(define-record-type* <gascity-supervisor-dolt-configuration>
  gascity-supervisor-dolt-configuration
  make-gascity-supervisor-dolt-configuration
  gascity-supervisor-dolt-configuration?
  ;; String: the commit author name, `user.name'.  A declared name always
  ;; wins over the file.  Unset: "Gas City", but only when the file has none,
  ;; so an identity already there is kept.
  (user-name      gascity-supervisor-dolt-configuration-user-name
                  (default 'unset))
  ;; String: the commit author email, `user.email'; as `user-name'.  Unset:
  ;; "gascity@localhost" when the file has none.
  (user-email     gascity-supervisor-dolt-configuration-user-email
                  (default 'unset))
  ;; Alist of key to value, both strings: other keys of the file to set, such
  ;; as (("metrics.disabled" . "true")).  A declared key is set to its value
  ;; whatever the file holds; a key that is not declared is left alone, and
  ;; nothing is ever removed.  `user.name' and `user.email' have their own
  ;; fields and may not be given here.
  (extra-settings gascity-supervisor-dolt-configuration-extra-settings
                  (default '())))


(define-record-type* <gascity-supervisor-configuration>
  gascity-supervisor-configuration
  make-gascity-supervisor-configuration
  gascity-supervisor-configuration?
  (id                  gascity-supervisor-configuration-id
                       (default 'unset))            ;string or 'unset
  (package             gascity-supervisor-configuration-package
                       (default gascity-next))       ;package or file-like
  ;; The Home service replaces `user' by `current' after validation: "the
  ;; user this process already runs as", looked up where the supervisor
  ;; starts (see `gascity-supervisor-user-name').  A configuration cannot
  ;; say `current' itself.
  (user                gascity-supervisor-configuration-user
                       (default 'unset))            ;string or 'unset
  (group               gascity-supervisor-configuration-group
                       (default 'unset))            ;string or 'unset
  ;; Whether the service declares the instance's system account and the
  ;; groups only it references.  Set it to #f when the operating system
  ;; already declares them (a distribution-wide `user-account' record, for
  ;; example): the service then leaves the user and those groups alone, so
  ;; it does not duplicate a name or allocate a second uid.
  (create-account?     gascity-supervisor-configuration-create-account?
                       (default #t))                ;boolean
  (gc-home             gascity-supervisor-configuration-gc-home
                       (default 'unset))            ;string or 'unset
  (state-directory     gascity-supervisor-configuration-state-directory
                       (default 'unset))            ;string or 'unset
  ;; The supervisor's HOME, i.e. the home directory its `gc' and its agents
  ;; see.  It defaults to the state directory (the account's home, an
  ;; isolated identity); the Home service defaults it to the real $HOME, so
  ;; a user-level supervisor sees that user's own tools and credentials.
  (home-directory      gascity-supervisor-configuration-home-directory
                       (default 'unset))            ;string or 'unset
  (log-directory       gascity-supervisor-configuration-log-directory
                       (default 'unset))            ;string or 'unset
  (bind                gascity-supervisor-configuration-bind
                       (default "127.0.0.1"))        ;string
  (port                gascity-supervisor-configuration-port
                       (default 'unset))            ;integer or 'unset
  (settings            gascity-supervisor-configuration-settings
                       (default 'unset))            ;settings record or 'unset
  (packages            gascity-supervisor-configuration-packages
                       (default '()))               ;list of file-likes
  ;; Directories appended to PATH after the bin directories of the packages
  ;; above, for tools that are not a package of this configuration: the
  ;; system profile (`/run/current-system/profile/bin'), the privileged
  ;; programs (`/run/privileged/bin'), a Home profile.  They come last, so a
  ;; package always wins over them.
  (path-directories    gascity-supervisor-configuration-path-directories
                       (default '()))               ;list of absolute file names
  (environment-variables
   gascity-supervisor-configuration-environment-variables
   (default '()))                                   ;list of "KEY=value" strings
  (secrets-file        gascity-supervisor-configuration-secrets-file
                       (default 'unset))            ;string, gexp or 'unset
  ;; A <gascity-supervisor-dolt-configuration>: what the service keeps in Dolt's
  ;; global configuration file, `<state-directory>/.dolt/config_global.json'.
  ;; Not to be confused with the `dolt' field of a city, which is the `[dolt]'
  ;; table of its `city.toml'.
  (dolt         gascity-supervisor-configuration-dolt
                       (default (gascity-supervisor-dolt-configuration)))
  (cities              gascity-supervisor-configuration-cities
                       (default '()))               ;list of city records
  ;; Extra Shepherd services the provision one-shot and the supervisor
  ;; require, for example the sops-guix service that decrypts the secrets
  ;; file or a GitHub token minter.
  (shepherd-requirement
   gascity-supervisor-configuration-shepherd-requirement
   (default '()))                                   ;list of symbols
  ;; A read-only git configuration, exported as GIT_CONFIG_GLOBAL, so the
  ;; agents cannot replace the identity and credential helper they commit
  ;; and push with.  When unset, git reads `~/.config/git/config'.
  (git-config          gascity-supervisor-configuration-git-config
                       (default 'unset)))           ;file-like or 'unset

;; The `[supervisor]' fields and the settings record as a whole are service
;; configuration: only the settings record owns a TOML document.

(define-record-type* <gascity-supervisor-settings-configuration>
  gascity-supervisor-settings-configuration
  make-gascity-supervisor-settings-configuration
  gascity-supervisor-settings-configuration?
  (port                       gascity-supervisor-settings-configuration-port
                              (default 'unset))
  (bind                       gascity-supervisor-settings-configuration-bind
                              (default 'unset))
  (patrol-interval
   gascity-supervisor-settings-configuration-patrol-interval
   (default 'unset))
  (allow-mutations?
   gascity-supervisor-settings-configuration-allow-mutations?
   (default 'unset))
  (allowed-origins            gascity-supervisor-settings-configuration-allowed-origins
                              (default 'unset))
  (allowed-hosts              gascity-supervisor-settings-configuration-allowed-hosts
                              (default 'unset))
  (write-auth-verify-key
   gascity-supervisor-settings-configuration-write-auth-verify-key
   (default 'unset))
  (write-auth-required?
   gascity-supervisor-settings-configuration-write-auth-required?
   (default 'unset))
  (write-auth-allow-unverified?
   gascity-supervisor-settings-configuration-write-auth-allow-unverified?
   (default 'unset))
  (read-auth-verify-key
   gascity-supervisor-settings-configuration-read-auth-verify-key
   (default 'unset))
  (read-auth-required?
   gascity-supervisor-settings-configuration-read-auth-required?
   (default 'unset))
  (publication-provider
   gascity-supervisor-settings-configuration-publication-provider
   (default 'unset))
  (publication-tenant-slug
   gascity-supervisor-settings-configuration-publication-tenant-slug
   (default 'unset))
  (publication-public-base-domain
   gascity-supervisor-settings-configuration-publication-public-base-domain
   (default 'unset))
  (publication-tenant-base-domain
   gascity-supervisor-settings-configuration-publication-tenant-base-domain
   (default 'unset))
  (publication-tenant-auth-policy-ref
   gascity-supervisor-settings-configuration-publication-tenant-auth-policy-ref
   (default 'unset))
  (events-export-endpoint
   gascity-supervisor-settings-configuration-events-export-endpoint
   (default 'unset))
  (events-export-cities
   gascity-supervisor-settings-configuration-events-export-cities
   (default 'unset))
  (events-export-token
   gascity-supervisor-settings-configuration-events-export-token
   (default 'unset))
  (events-export-token-file
   gascity-supervisor-settings-configuration-events-export-token-file
   (default 'unset))
  (events-export-actor-salt
   gascity-supervisor-settings-configuration-events-export-actor-salt
   (default 'unset))
  (events-export-batch-max-events
   gascity-supervisor-settings-configuration-events-export-batch-max-events
   (default 'unset))
  (events-export-batch-interval
   gascity-supervisor-settings-configuration-events-export-batch-interval
   (default 'unset))
  (events-export-export-ref
   gascity-supervisor-settings-configuration-events-export-export-ref
   (default 'unset)))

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
        (gascity-serialize-tri-state "export_ref" events-export-export-ref))
       identity)
      identity))))

;; The supervisor record has no TOML document of its own; its `environment-
;; variables' are checked for literal secrets by the service.  This
;; `->toml' exists so every record has the same shape and returns the settings
;; body when a settings record is set.
(define (gascity-supervisor-configuration->toml config)
  "Return the TOML nodes for the settings of CONFIG, a
<gascity-supervisor-configuration>, or nothing when it has no settings."
  (let ((settings (gascity-supervisor-configuration-settings config)))
    (if (eq? settings 'unset)
        '()
        (gascity-supervisor-settings-configuration->toml settings))))


;;;
;;; City record.
;;;

;; The identity fields (`name', `directory', `enabled?', `genesis?',
;; `install-packs?', `register?', `soft-reload?', `files', `rig-files') are
;; service configuration and are not emitted to `city.toml'; the rest are the
;; City schema fields, in schema order.  There is deliberately no per-city
;; `package' or `user': one instance runs its `gc' and its agents as one
;; account (see `gascity-supervisor-configuration'), so a field that looked
;; like it could change them would be a lie.

(define-record-type* <gascity-city-configuration>
  gascity-city-configuration
  make-gascity-city-configuration
  gascity-city-configuration?
  (name              gascity-city-configuration-name)     ;string, required
  (directory         gascity-city-configuration-directory
                     (default 'unset))
  (enabled?          gascity-city-configuration-enabled?
                     (default #t))
  (genesis?          gascity-city-configuration-genesis?
                     (default #t))
  (install-packs?    gascity-city-configuration-install-packs?
                     (default #f))
  (register?         gascity-city-configuration-register?
                     (default #t))
  (soft-reload?      gascity-city-configuration-soft-reload?
                     (default #t))
  (pack              gascity-city-configuration-pack
                     (default 'unset))
  (include           gascity-city-configuration-include
                     (default 'unset))
  (workspace         gascity-city-configuration-workspace
                     (default 'unset))
  (providers         gascity-city-configuration-providers
                     (default 'unset))
  (upstreams         gascity-city-configuration-upstreams
                     (default 'unset))
  (imports           gascity-city-configuration-imports
                     (default 'unset))
  ;; PackV1 only: `[[agent]]' tables in `city.toml'.  gc does not load a
  ;; schema-2 city that has them and `gascity-validate-city' refuses them;
  ;; declare agents in the `agents' of the city's `pack' record.
  (agents            gascity-city-configuration-agents
                     (default 'unset))
  (named-sessions    gascity-city-configuration-named-sessions
                     (default 'unset))
  (rigs              gascity-city-configuration-rigs
                     (default 'unset))
  (patches           gascity-city-configuration-patches
                     (default 'unset))
  (daemon            gascity-city-configuration-daemon
                     (default 'unset))
  (dolt              gascity-city-configuration-dolt
                     (default 'unset))
  (storage           gascity-city-configuration-storage
                     (default 'unset))
  (beads             gascity-city-configuration-beads
                     (default 'unset))
  ;; A <gascity-ops-configuration>, the `[ops]' table; unset uses gc's
  ;; operation-journal defaults.
  (ops               gascity-city-configuration-ops
                     (default 'unset))
  (session           gascity-city-configuration-session
                     (default 'unset))
  ;; A <gascity-mail-configuration>, the `[mail]' table; unset stores mail
  ;; as beads.
  (mail              gascity-city-configuration-mail
                     (default 'unset))
  ;; A <gascity-events-configuration>, the `[events]' table; unset uses the
  ;; file-backed event log.
  (events            gascity-city-configuration-events
                     (default 'unset))
  ;; A <gascity-usage-configuration>, the `[usage]' table; unset writes usage
  ;; facts to .gc/usage.jsonl.
  (usage             gascity-city-configuration-usage
                     (default 'unset))
  ;; A <gascity-formulas-configuration>, the legacy `[formulas]' table, which
  ;; has no supported key and emits nothing.
  (formulas          gascity-city-configuration-formulas
                     (default 'unset))
  ;; A <gascity-orders-configuration>, the `[orders]' table; unset changes
  ;; no scanned order.
  (orders            gascity-city-configuration-orders
                     (default 'unset))
  ;; A <gascity-api-configuration>, the `[api]' table; unset serves the API
  ;; on 127.0.0.1:9443.
  (api               gascity-city-configuration-api
                     (default 'unset))
  ;; A <gascity-chat-sessions-configuration>, the `[chat_sessions]' table;
  ;; unset never suspends an idle chat session.
  (chat-sessions     gascity-city-configuration-chat-sessions
                     (default 'unset))
  (session-sleep     gascity-city-configuration-session-sleep
                     (default 'unset))
  ;; A <gascity-convergence-configuration>, the `[convergence]' table; unset
  ;; uses gc's limits.
  (convergence       gascity-city-configuration-convergence
                     (default 'unset))
  ;; A <gascity-doctor-configuration>, the `[doctor]' table; unset uses gc's
  ;; thresholds and no city-local check.
  (doctor            gascity-city-configuration-doctor
                     (default 'unset))
  ;; A <gascity-maintenance-configuration>, the `[maintenance]' table; unset
  ;; runs no maintenance loop.
  (maintenance       gascity-city-configuration-maintenance
                     (default 'unset))
  ;; List of <gascity-service-configuration>, the `[[service]]' tables, with
  ;; distinct names and state roots; unset declares no workspace service.
  (services          gascity-city-configuration-services
                     (default 'unset))
  ;; List of <gascity-webhook-configuration>, the `[[webhook]]' tables, with
  ;; distinct names; unset declares no inbound webhook.
  (webhooks          gascity-city-configuration-webhooks
                     (default 'unset))
  ;; A <gascity-webhook-policy-configuration>, the `[webhooks]' table (the
  ;; operator's webhook governance); unset grants nothing.
  (webhook-policy    gascity-city-configuration-webhook-policy
                     (default 'unset))
  ;; A <gascity-github-configuration>, the `[github]' table; unset monitors
  ;; no repository.
  (github            gascity-city-configuration-github
                     (default 'unset))
  ;; A <gascity-extmsg-configuration>, the `[extmsg]' table; unset routes no
  ;; external conversation by default.
  (extmsg            gascity-city-configuration-extmsg
                     (default 'unset))
  (defaults          gascity-city-configuration-defaults
                     (default 'unset))
  (agent-defaults    gascity-city-configuration-agent-defaults
                     (default 'unset))
  (pricing           gascity-city-configuration-pricing
                     (default 'unset))
  (files             gascity-city-configuration-files
                     (default '()))             ;list of (destination . file-like)
  (rig-files         gascity-city-configuration-rig-files
                     (default '()))             ;list of (destination . file-like)
  (extra-config      gascity-city-configuration-extra-config
                     (default '()))             ;list of TOML nodes
  (extra-toml        gascity-city-configuration-extra-toml
                     (default #f)))             ;string, file-like or #f

(define (gascity-validate-distinct record key values value-name)
  "Raise unless the strings VALUES, taken from the elements of the list under
KEY of RECORD, are distinct.  VALUE-NAME says what they are, for the message."
  (let loop ((values values))
    (unless (null? values)
      (when (member (car values) (cdr values))
        (raise (formatted-message
                (G_ "gascity: ~a: field ~a has the ~a ~s more than once")
                record (gascity-key-description key) value-name
                (car values))))
      (loop (cdr values)))))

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
  (unless (eq? services 'unset)
    (gascity-validate-distinct record "service"
                               (map gascity-service-configuration-name services)
                               "name")))

(define (gascity-validate-webhooks record webhooks)
  "Raise unless WEBHOOKS, the `[[webhook]]' list of RECORD (or `unset'), has
distinct names, which gc requires of every webhook of a city."
  (unless (eq? webhooks 'unset)
    (gascity-validate-distinct record "webhook"
                               (map gascity-webhook-configuration-name webhooks)
                               "name")))

(define (gascity-city-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-city-configuration>.  The identity fields are service configuration
and are not emitted.  Raise when two services or two webhooks have the same
name, or two services of `city.toml' the same state root (gc lets only the
services of one pack share one)."
  (match-record config <gascity-city-configuration>
    (include workspace providers upstreams imports agents named-sessions rigs
             patches daemon dolt storage beads ops session mail events usage
             formulas orders api chat-sessions session-sleep convergence
             doctor maintenance services webhooks webhook-policy github extmsg
             defaults agent-defaults pricing)
    (gascity-validate-agents "gascity-city-configuration" agents)
    (gascity-validate-named-sessions "gascity-city-configuration"
                                     named-sessions)
    (gascity-validate-services "gascity-city-configuration" services)
    (gascity-validate-webhooks "gascity-city-configuration" webhooks)
    (unless (eq? services 'unset)
      (gascity-validate-distinct
       "gascity-city-configuration" "service"
       (filter string?
               (map gascity-service-configuration-state-root services))
       "state_root"))
    (append
     (gascity-serialize-list-of-strings "include" include)
     (gascity-serialize-subtable "workspace" workspace
                                 gascity-workspace-configuration->toml)
     (gascity-serialize-alist-subtables "providers" providers
                                        gascity-provider-configuration->toml)
     (gascity-serialize-alist-subtables "upstreams" upstreams
                                        gascity-upstream-configuration->toml)
     (gascity-serialize-alist-subtables "imports" imports
                                        gascity-import-configuration->toml)
     (gascity-serialize-subtables "agent" agents
                                  gascity-agent-configuration->toml)
     (gascity-serialize-subtables "named_session" named-sessions
                                  gascity-named-session-configuration->toml)
     (gascity-serialize-subtables "rigs" rigs
                                  gascity-rig-configuration->city-toml)
     (gascity-serialize-subtable "patches" patches
                                 gascity-patches-configuration->toml)
     (gascity-serialize-subtable "daemon" daemon
                                 gascity-daemon-configuration->toml)
     (gascity-serialize-subtable "dolt" dolt
                                 gascity-dolt-configuration->toml)
     (gascity-serialize-subtable "storage" storage
                                 gascity-storage-configuration->toml)
     (gascity-serialize-subtable "beads" beads
                                 gascity-beads-configuration->toml)
     (gascity-serialize-subtable "ops" ops gascity-ops-configuration->toml)
     (gascity-serialize-subtable "session" session
                                 gascity-session-configuration->toml)
     (gascity-serialize-subtable "mail" mail gascity-mail-configuration->toml)
     (gascity-serialize-subtable "events" events
                                 gascity-events-configuration->toml)
     (gascity-serialize-subtable "usage" usage
                                 gascity-usage-configuration->toml)
     ;; `[formulas]' has no supported key, so a formulas record is the empty
     ;; table; `gascity-serialize-subtable' would drop it.
     (if (eq? formulas 'unset)
         '()
         (list (apply toml-table "formulas"
                      (gascity-formulas-configuration->toml formulas))))
     (gascity-serialize-subtable "orders" orders
                                 gascity-orders-configuration->toml)
     (gascity-serialize-subtable "api" api gascity-api-configuration->toml)
     (gascity-serialize-subtable "chat_sessions" chat-sessions
                                 gascity-chat-sessions-configuration->toml)
     (gascity-serialize-subtable "session_sleep" session-sleep
                                 gascity-session-sleep-configuration->toml)
     (gascity-serialize-subtable "convergence" convergence
                                 gascity-convergence-configuration->toml)
     (gascity-serialize-subtable "doctor" doctor
                                 gascity-doctor-configuration->toml)
     (gascity-serialize-subtable "maintenance" maintenance
                                 gascity-maintenance-configuration->toml)
     (gascity-serialize-subtables "service" services
                                  gascity-service-configuration->toml)
     (gascity-serialize-subtables "webhook" webhooks
                                  gascity-webhook-configuration->toml)
     (gascity-serialize-subtable "webhooks" webhook-policy
                                 gascity-webhook-policy-configuration->toml)
     (gascity-serialize-subtable "github" github
                                 gascity-github-configuration->toml)
     (gascity-serialize-subtable "extmsg" extmsg
                                 gascity-extmsg-configuration->toml)
     (gascity-serialize-subtable "defaults" defaults
                                 gascity-pack-defaults-configuration->toml)
     (gascity-serialize-subtable "agent_defaults" agent-defaults
                                 gascity-agent-defaults-configuration->toml)
     (gascity-serialize-subtables "pricing" pricing
                                  gascity-model-pricing-configuration->toml))))


;;;
;;; Pack record.
;;;

;; The Gas City root `pack.toml'.  The PackMeta fields (`name', `schema',
;; `version', `requires_gc', `description', `includes', `requires') form the
;; `[pack]' table; the rest are root-level tables and arrays, in schema order.

(define-record-type* <gascity-pack-configuration>
  gascity-pack-configuration
  make-gascity-pack-configuration
  gascity-pack-configuration?
  (name            gascity-pack-configuration-name
                   (default 'unset))
  (schema          gascity-pack-configuration-schema
                   (default 'unset))
  (version         gascity-pack-configuration-version
                   (default 'unset))
  (requires-gc     gascity-pack-configuration-requires-gc
                   (default 'unset))
  (description     gascity-pack-configuration-description
                   (default 'unset))
  (includes        gascity-pack-configuration-includes
                   (default 'unset))
  (requires        gascity-pack-configuration-requires
                   (default 'unset))
  (imports         gascity-pack-configuration-imports
                   (default 'unset))
  (agent-defaults  gascity-pack-configuration-agent-defaults
                   (default 'unset))
  (agents          gascity-pack-configuration-agents
                   (default 'unset))
  (named-sessions  gascity-pack-configuration-named-sessions
                   (default 'unset))
  ;; List of <gascity-service-configuration>, the `[[service]]' tables, with
  ;; distinct names; unset declares no workspace service.
  (services        gascity-pack-configuration-services
                   (default 'unset))
  ;; List of <gascity-webhook-configuration>, the `[[webhook]]' tables, with
  ;; distinct names; unset declares no inbound webhook.
  (webhooks        gascity-pack-configuration-webhooks
                   (default 'unset))
  (providers       gascity-pack-configuration-providers
                   (default 'unset))
  (upstreams       gascity-pack-configuration-upstreams
                   (default 'unset))
  (runtimes        gascity-pack-configuration-runtimes
                   (default 'unset))
  (patches         gascity-pack-configuration-patches
                   (default 'unset))
  (doctor          gascity-pack-configuration-doctor
                   (default 'unset))
  (commands        gascity-pack-configuration-commands
                   (default 'unset))
  (global          gascity-pack-configuration-global
                   (default 'unset))
  (pricing         gascity-pack-configuration-pricing
                   (default 'unset)))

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
by EXTRA-TOML.  A verbatim append can only add whole new tables (see the
escape hatch notes above)."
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
  ;; The `[workspace]' keys that are the machine-local identity of a city.
  ;; Since schema 2 they live in `.gc/site.toml' (`workspace_name',
  ;; `workspace_prefix'), where `gascity-city-site->toml-string' writes them
  ;; and where they win over `city.toml' for every schema.
  '("name" "prefix"))

(define (gascity-strip-workspace-identity nodes)
  "Return NODES, the generated nodes of a `city.toml', without the workspace
identity: the `name' and `prefix' fields of its `[workspace]' table, and the
table itself when nothing else is left in it.

`gc' warns on every configuration load of a schema-2 city whose `city.toml'
still carries them (\"workspace identity fields are deprecated in v2; move
them to .gc/site.toml\"), reads `.gc/site.toml' first in any case, and ignores
`[workspace].name' in the file `gc init --file' is given (it names the city
after its directory).  This is what `gc doctor --fix' does to a `city.toml',
and what `gascity-rig-configuration->city-toml' does to a rig `path'."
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
                 ;; An error raised below names the city first, then the
                 ;; path the table serializers add (see
                 ;; `gascity-call-with-context').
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

(define (gascity-pack->toml-document config)
  "Return the `pack.toml' <toml-document> of CONFIG, a
<gascity-pack-configuration>."
  (let ((nodes (gascity-call-with-context
                (let ((name (gascity-pack-configuration-name config)))
                  (if (string? name)
                      (format #f "pack '~a'" name)
                      "pack"))
                (lambda ()
                  ;; gc does not load a `pack.toml' whose `[pack]' table
                  ;; lacks a name or a schema, or has a schema it does not
                  ;; know (`validatePackMeta').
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
    (apply toml-document nodes)))

(define (gascity-pack->toml-string config)
  "Return a gexp lowering to the `pack.toml' text of CONFIG."
  (gascity-document->string (gascity-pack->toml-document config) #f))


;;;
;;; System service type and lifecycle.
;;;
;;; The value of `gascity-service-type' is a LIST of
;;; <gascity-supervisor-configuration> records, one per machine-wide
;;; supervisor process.  Gas City isolates supervisors by `GC_HOME' (the
;;; registry, settings, control socket and instance lock all live under it),
;;; so the service rejects two instances that would share a `gc-home', and
;;; two that would bind the same `(bind, port)'.
;;;
;;; Each instance contributes a long-running Shepherd service (the
;;; secrets-loading wrapper that execs `gc supervisor run') and a paired
;;; provision one-shot it requires.  The provision one-shot runs genesis,
;;; pack fetching and the registry merge as the service user, because Guix
;;; activation scripts run as root and cannot switch user (§16.1).  Because
;;; Shepherd re-runs a one-shot on every start of a dependent service and
;;; `gc init' refuses an already-initialized city (exit 2), the provision
;;; program is explicitly re-runnable: a stamp under `GC_HOME' records the
;;; generated inputs of its last successful run and short-circuits a rerun
;;; whose inputs are unchanged (see `gascity-supervisor-provision-program').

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
  ;; Dolt requires a commit author identity, and `gc init' of a managed bd
  ;; store fails at genesis without one.  This is the identity a pristine
  ;; service falls back to when the `dolt' record sets neither
  ;; `user-name' nor `user-email' and the file holds no identity yet.
  "Gas City")

(define %gascity-default-dolt-user-email
  "gascity@localhost")


;;;
;;; File names resolved where the service runs.
;;;
;;; A Home environment can be built by another account than the one it runs
;;; for (root running `guix system reconfigure' with `guix-home-service-type',
;;; `guix deploy', a build machine), so the Home service must not read $HOME
;;; or $XDG_STATE_HOME when it is built.  Its path defaults are runtime file
;;; names instead: a base (the home directory of the account the process runs
;;; as, or its XDG state directory) and a suffix.  The service computes with
;;; them like with strings (`gascity-file-name-append') and lowers them to a
;;; gexp that resolves the base in the process that uses the path
;;; (`gascity-file-name->gexp').
;;;
;;; The home directory comes from the account's passwd entry rather than
;;; $HOME, because the programs the service generates set HOME themselves (to
;;; `home-directory') before they are done with the paths.  The state
;;; directory is $XDG_STATE_HOME when it is an absolute file name, as the XDG
;;; Base Directory specification requires, and `~/.local/state' otherwise;
;;; the Home service reserves XDG_STATE_HOME in `environment-variables' when
;;; a path depends on it, so no generated program changes it under its own
;;; feet.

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
    (if (eq? user 'unset) %gascity-user user)))

(define (gascity-supervisor-user-name config)
  "Return the name of the user the supervisor instance CONFIG runs as, for
the programs and the environment the service generates: a string, or, for a
`user' of `current', a gexp that looks the name of the running process's uid
up where it runs.  The Home service uses `current': its supervisor runs as
whoever owns the Home environment, which is not known when it is built (a
home built by root or on another machine for that user)."
  (let ((user (gascity-supervisor-user config)))
    (if (eq? user 'current)
        #~(passwd:name (getpwuid (getuid)))
        user)))

(define (gascity-supervisor-group config)
  "Return the group name the supervisor instance CONFIG runs as."
  (let ((group (gascity-supervisor-configuration-group config)))
    (if (eq? group 'unset) %gascity-group group)))

(define (gascity-supervisor-state-directory config)
  "Return the state directory of the supervisor instance CONFIG, the home of
its account and the parent of its derived city directories."
  (let ((directory (gascity-supervisor-configuration-state-directory config)))
    (if (eq? directory 'unset) %gascity-state-directory directory)))

(define (gascity-supervisor-home-directory config)
  "Return the HOME of the supervisor instance CONFIG: its `home-directory'
field, the state directory (the account's home) otherwise."
  (let ((directory (gascity-supervisor-configuration-home-directory config)))
    (if (eq? directory 'unset)
        (gascity-supervisor-state-directory config)
        directory)))

(define (gascity-supervisor-log-directory config)
  "Return the log directory of the supervisor instance CONFIG."
  (let ((directory (gascity-supervisor-configuration-log-directory config)))
    (if (eq? directory 'unset) %gascity-log-directory directory)))

(define (gascity-supervisor-gc-home config)
  "Return the GC_HOME of the supervisor instance CONFIG: its `gc-home' field,
`<state-directory>/.gc' otherwise.  The registry, settings, control socket
and instance lock all live under it."
  (let ((home (gascity-supervisor-configuration-gc-home config)))
    (if (eq? home 'unset)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/.gc")
        home)))

(define (gascity-supervisor-port config)
  "Return the API port the supervisor instance CONFIG binds (an integer), or
`unset': its `port' field, falling back to the port of its settings record."
  (let ((port (gascity-supervisor-configuration-port config)))
    (if (eq? port 'unset)
        (let ((settings (gascity-supervisor-configuration-settings config)))
          (if (eq? settings 'unset)
              'unset
              (gascity-supervisor-settings-configuration-port settings)))
        port)))

(define (gascity-supervisor-secrets-file config)
  "Return the dotenv file the supervisor instance CONFIG loads into its
environment, `<gc-home>/secrets.env' by default.  The file holds the values
of the `$VAR' references of the generated TOML; it is never part of the
service gexp (§16.17)."
  (let ((file (gascity-supervisor-configuration-secrets-file config)))
    (if (eq? file 'unset)
        (gascity-file-name-append (gascity-supervisor-gc-home config)
                                  "/secrets.env")
        file)))

(define (gascity-supervisor-dolt-user-name config)
  "Return the effective Dolt `user.name' of the supervisor instance CONFIG:
the `user-name' of its `dolt' record, or the default identity when
unset."
  (let ((name (gascity-supervisor-dolt-configuration-user-name
               (gascity-supervisor-configuration-dolt config))))
    (if (eq? name 'unset) %gascity-default-dolt-user-name name)))

(define (gascity-supervisor-dolt-user-email config)
  "Return the effective Dolt `user.email' of the supervisor instance CONFIG:
the `user-email' of its `dolt' record, or the default identity when
unset."
  (let ((email (gascity-supervisor-dolt-configuration-user-email
                (gascity-supervisor-configuration-dolt config))))
    (if (eq? email 'unset) %gascity-default-dolt-user-email email)))

(define (gascity-supervisor-dolt-identity-explicit? config)
  "Return #t when the operator set the `user-name' or the `user-email' of the
`dolt' record of the supervisor instance CONFIG, i.e. declared a Dolt
author identity explicitly."
  (let ((dolt (gascity-supervisor-configuration-dolt config)))
    (or (not (eq? (gascity-supervisor-dolt-configuration-user-name dolt)
                  'unset))
        (not (eq? (gascity-supervisor-dolt-configuration-user-email dolt)
                  'unset)))))

(define (gascity-dolt-config-global-json name email)
  "Return the text of a Dolt global configuration file (`config_global.json')
that declares the commit author identity NAME and EMAIL.  Dolt reads it from
`$DOLT_ROOT_PATH/.dolt' (or `$HOME/.dolt'), which the service pins to the
supervisor's state directory."
  (string-append "{\n"
                 "  \"user.name\": " (gascity-json-string name) ",\n"
                 "  \"user.email\": " (gascity-json-string email) "\n"
                 "}\n"))

(define (gascity-supervisor-dolt-config-file config)
  "Return the path of the Dolt global configuration file of the supervisor
instance CONFIG: `<state-directory>/.dolt/config_global.json'.  Dolt reads it
through `$DOLT_ROOT_PATH'/`$HOME', both pinned to the state directory."
  (gascity-file-name-append (gascity-supervisor-state-directory config)
                            "/.dolt/config_global.json"))

(define (gascity-supervisor-dolt-settings config)
  "Return what the activation merges into the Dolt global configuration file
of the supervisor instance CONFIG, as an alist of `config_global.json' keys
and values: `user.name' and `user.email' (the default identity standing in
for a field that is unset), then the `extra-settings' of the `dolt'
record of CONFIG."
  `(("user.name" . ,(gascity-supervisor-dolt-user-name config))
    ("user.email" . ,(gascity-supervisor-dolt-user-email config))
    ,@(gascity-supervisor-dolt-configuration-extra-settings
       (gascity-supervisor-configuration-dolt config))))

(define (gascity-supervisor-dolt-defaults config)
  "Return the keys of `gascity-supervisor-dolt-settings' that are only
defaults for the supervisor instance CONFIG, i.e. the identity fields the
operator left unset: the activation sets such a key when `config_global.json'
has no value for it (genesis needs an identity) and leaves an existing value
alone.  A key that is not listed was declared, and is set whatever the file
says; that includes every key of `extra-settings'."
  (let ((dolt (gascity-supervisor-configuration-dolt config)))
    (append
     (if (eq? (gascity-supervisor-dolt-configuration-user-name dolt)
              'unset)
         '("user.name")
         '())
     (if (eq? (gascity-supervisor-dolt-configuration-user-email dolt)
              'unset)
         '("user.email")
         '()))))

(define (gascity-supervisor-log-file config)
  "Return the log file of the supervisor instance CONFIG, named after its id."
  (let ((id (gascity-supervisor-configuration-id config)))
    (gascity-file-name-append (gascity-supervisor-log-directory config)
                              "/supervisor"
                              (if (and (string? id) (not (string-null? id)))
                                  (string-append "-" id)
                                  "")
                              ".log")))

(define (gascity-city-directory config city)
  "Return the directory of CITY under the supervisor instance CONFIG: its
`directory' field, `<state-directory>/<name>' otherwise."
  (let ((directory (gascity-city-configuration-directory city)))
    (if (eq? directory 'unset)
        (gascity-file-name-append (gascity-supervisor-state-directory config)
                                  "/" (gascity-city-configuration-name city))
        directory)))

(define (gascity-supervisor-provision config)
  "Return the Shepherd service name of the provision one-shot of the
supervisor instance CONFIG: `gascity-provision', suffixed with its id."
  (let ((id (gascity-supervisor-configuration-id config)))
    (if (and (string? id) (not (string-null? id)))
        (string->symbol (string-append "gascity-provision-" id))
        'gascity-provision)))

(define (gascity-supervisor-shepherd-service-name config)
  "Return the Shepherd service name of the supervisor instance CONFIG:
`gascity-supervisor', suffixed with its id."
  (let ((id (gascity-supervisor-configuration-id config)))
    (if (and (string? id) (not (string-null? id)))
        (string->symbol (string-append "gascity-supervisor-" id))
        'gascity-supervisor)))

(define (gascity-supervisor-cities config)
  "Return the enabled cities of the supervisor instance CONFIG."
  (filter gascity-city-configuration-enabled?
          (gascity-supervisor-configuration-cities config)))


;;;
;;; `files' and `rig-files' entries.
;;;
;;; Each entry is `(DESTINATION . SOURCE)'.  SOURCE is a file-like object or
;;; an absolute file name, naming a file or a directory (whose files are
;;; installed below DESTINATION), or a `gascity-symlink' (DESTINATION becomes
;;; a symbolic link to its target).  The activation records what it installed
;;; in a manifest per root and removes what a later generation no longer
;;; declares.

(define-record-type <gascity-symlink>
  (gascity-symlink target)
  gascity-symlink?
  ;; A string, or a file-like object or `file-append' lowering to a file name.
  (target gascity-symlink-target))

(define %gascity-files-manifest
  ;; Where, relative to a city or rig root, the activation records the
  ;; `files'/`rig-files' paths it manages.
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
a `gc-home' or a `(bind, port)' (each would fight over the same socket, lock
or listening address).  A lone instance defaults to port 8372; with two or
more instances, every instance must set `port' explicitly (§4.1, §13.2)."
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
             (unless (or (eq? id 'unset) (eq? id #f) (gascity-valid-id? id))
               (raise (formatted-message
                       (G_ "gascity: invalid supervisor id ~s (expected a \
non-empty string of letters, digits, '.', '_', and '-')")
                       id)))
             (gascity-supervisor-configuration
              (inherit config)
              (id (if (or (eq? id 'unset) (eq? id #f)) 'unset id)))))
         value))

  (define normalized
    (if (= (length configs) 1)
        (let ((config (car configs)))
          (if (eq? (gascity-supervisor-port config) 'unset)
              (list (gascity-supervisor-configuration
                     (inherit config) (port %gascity-default-port)))
              configs))
        (begin
          (for-each
           (lambda (config)
             (when (eq? (gascity-supervisor-port config) 'unset)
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
  ;; The variables of `gascity-supervisor-static-environment' that a field of
  ;; the supervisor configuration decides, with the field to set instead.
  ;; The others (USER, LOGNAME, GIT_TERMINAL_PROMPT,
  ;; GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL, the CA bundle variables and
  ;; GUIX_LOCPATH) have no field, so `environment-variables' may replace
  ;; them.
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
  "Raise a `formatted-message' unless DOLT-GLOBAL, the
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
    (unless (or (eq? user-name 'unset)
                (and (string? user-name) (not (gascity-blank? user-name))))
      (fail-field 'user-name user-name))
    (unless (or (eq? user-email 'unset)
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
    (let loop ((keys (map car settings)))
      (unless (null? keys)
        (when (member (car keys) (cdr keys))
          (raise (formatted-message
                  (G_ "gascity: ~a: dolt: field 'extra-settings' has \
the key ~s more than once")
                  supervisor (car keys))))
        (loop (cdr keys))))))

(define* (gascity-validate-supervisor config #:key (runtime-file-names? #f))
  "Raise a `formatted-message' unless the service-level fields of the
supervisor instance CONFIG have the type and shape the rest of the service
assumes, and unless the cities of CONFIG are well formed.  The path fields
may be runtime file names only when RUNTIME-FILE-NAMES? is true.

Only the fields the service itself interprets are checked here: a
`city.toml'/`pack.toml' field is validated by the TOML emitter, which rejects
a value it cannot serialize.  Checking the fields the service consumes is
what turns a typo (a string `port', a relative `state-directory', a literal
secret in the environment) into an error at configuration time instead of a
broken supervisor or an unparseable `supervisor.toml' at boot."
  (define name (gascity-supervisor-shepherd-service-name config))
  (define (check field value valid? expectation)
    (unless (valid? value)
      (raise (formatted-message
              (G_ "gascity: ~a: '~a' must be ~a, got ~a")
              name field expectation (gascity-describe-value value)))))
  (define (maybe valid?)
    (lambda (value) (or (eq? value 'unset) (valid? value))))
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
    ;; An entry replaces the service's own variable of the same name, in the
    ;; supervisor and in the programs that provision it.  That is fine for a
    ;; variable only the environment carries (USER, a CA bundle), and wrong
    ;; for one a field also decides: the activation would go on using the
    ;; field (it writes `supervisor.toml' below `gc-home', say) while the
    ;; supervisor followed the variable.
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
    ;; A path resolved from XDG_STATE_HOME where it is used would move if the
    ;; generated programs, which apply these entries, changed the variable
    ;; half-way through.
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
  ;; A literal secret must not reach the Shepherd environment (it would be
  ;; part of the system generation and the store); the `$VAR' references the
  ;; environment is meant to hold are not secrets, and the value itself
  ;; belongs in the `secrets-file'.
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
CONFIG list another build of a tool its `package' already puts on PATH.

PATH starts with the `bin' directory of `package' and of everything it
propagates (see `gascity-supervisor-path-packages'), so those always win: a
stable `beads' or `dolt' listed next to `(package gascity-next)', which runs
with a newer `bd' and `dolt', is shadowed and never runs.  That is the right
outcome and a misleading configuration, so it is refused rather than left to
be found out.

\"Another build of the same tool\" is a package that is not one of those
(`eq?') but has the home page of one.  Names would not do (`beads' against
`beads-for-gascity-next', `dolt' against `dolt-next'), and what a package
installs in `bin' is not known before it is built; variants of one project
inherit its home page."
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
names a provider that nothing can declare.

`gc' refuses a city whose `workspace.provider' (or the `provider' of an agent
without a `start-command') is missing from the composed provider catalog
(\"provider catalog is missing referenced providers\"): `gc init' then exits
1, and the supervisor never starts.  A builtin name is no exception; it needs
`[providers.NAME] base = \"builtin:NAME\"' too.  The catalog is composed from
`city.toml', the city pack, its imports and the included fragments, so the
check is certain only when CITY has none of those other sources: no `pack'
(the one genesis then writes imports `core' and `bd', which declare no
provider), no `imports', no `include' and no `extra-toml'.  Any other city is
left to `gc'."
  (define name (gascity-city-configuration-name city))

  (define (unset-or-empty? value)
    (or (eq? value 'unset) (null? value)))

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

  (when (and (eq? (gascity-city-configuration-pack city) 'unset)
             (unset-or-empty? (gascity-city-configuration-imports city))
             (unset-or-empty? (gascity-city-configuration-include city))
             (not (gascity-city-configuration-extra-toml city)))
    ;; Only the workspace can name a provider in such a city: its agents
    ;; live in a pack (`gascity-validate-city' refuses `agents' in a city
    ;; without a schema-1 pack).
    (let ((workspace (gascity-city-configuration-workspace city)))
      (when (gascity-workspace-configuration? workspace)
        (check "'workspace'"
               (gascity-workspace-configuration-provider workspace))))))

(define (gascity-builtin-system-pack-include? include)
  "Return #t if INCLUDE, an entry of the workspace `includes', names a builtin
system pack, `.gc/system/packs/NAME': the one kind of entry gc still loads
from a schema-2 city (`IsBuiltinSystemPackInclude')."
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
    (lambda (value) (or (eq? value 'unset) (valid? value))))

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
    (unless (eq? rigs 'unset)
      (for-each
       (lambda (rig)
         (let ((rig-name (gascity-rig-configuration-name rig)))
           (unless (and (string? rig-name) (not (string-null? rig-name)))
             (raise (formatted-message
                     (G_ "gascity: ~a: city ~s: a rig 'name' must be a \
non-empty string, got ~s")
                     supervisor name rig-name)))
           (let ((path (gascity-rig-configuration-path rig)))
             ;; gc refuses to start a city with a rig that has no path
             ;; (`ValidateRigs': "rig NAME: path is required").
             (when (eq? path 'unset)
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
      (let loop ((names (map gascity-rig-configuration-name rigs)))
        (unless (null? names)
          (when (member (car names) (cdr names))
            (raise (formatted-message
                    (G_ "gascity: ~a: city ~s: the rig ~s is declared more \
than once")
                    supervisor name (car names))))
          (loop (cdr names))))
      ;; gc compares the bead prefixes of the rigs without regard to case and
      ;; refuses a collision.  Only explicit prefixes are compared here: gc
      ;; derives the prefix of a rig that sets none from its name.
      (let loop ((prefixes (filter-map
                            (lambda (rig)
                              (let ((prefix
                                     (gascity-rig-configuration-prefix rig)))
                                (and (string? prefix)
                                     (not (string-null? prefix))
                                     (string-downcase prefix))))
                            rigs)))
        (unless (null? prefixes)
          (when (member (car prefixes) (cdr prefixes))
            (raise (formatted-message
                    (G_ "gascity: ~a: city ~s: two rigs have the prefix ~s; \
gc requires distinct prefixes")
                    supervisor name (car prefixes))))
          (loop (cdr prefixes))))))

  ;; The PackV1 surfaces of `city.toml'.  gc refuses to load a city that uses
  ;; one of them next to a `pack.toml' of schema 2 or later
  ;; (`LegacyV1SurfaceError': "PackV1 config surfaces are no longer
  ;; supported"), and a city has such a `pack.toml' unless it declares a pack
  ;; of schema 1: `gc init' writes one of schema 2.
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
  (gascity-validate-files city "rig-files"
                          (gascity-city-configuration-rig-files city))

  ;; `extra-toml' is appended verbatim, so it never goes through the document
  ;; builders' secret guard.  A file-like source cannot be inspected here; a
  ;; literal string can.
  (let ((extra-toml (gascity-city-configuration-extra-toml city)))
    (when (string? extra-toml)
      (gascity-sanitize-and-validate extra-toml))))

(define-syntax-rule (gascity-service-config field ...)
  "Return a service value holding a single
<gascity-supervisor-configuration>, so the common one-instance case is not a
one-element list."
  (list (gascity-supervisor-configuration field ...)))


;;;
;;; `cities.toml' read-merge-write.
;;;
;;; The registry holds `[[cities]]', `[[rigs]]' and `[[pending_city_requests]]'
;;; in one file, and `gc' rewrites it under an flock.  Guix owns exactly the
;;; `[[cities]]' set (the declared and enabled cities); everything else is
;;; preserved verbatim, so a reconfigure never clobbers a rig registration or
;;; an in-flight request (§16.3).
;;;
;;; The transform and the `gc import check'/`gc reload' helpers live in
;;; `(r0man guix services gascity script)' because the activation and
;;; provision programs run them too and cannot import this module (it pulls
;;; in the whole Guix package graph); this module imports and re-exports them.

;;;
;;; `.gc/site.toml'.
;;;
;;; Site bindings moved out of `city.toml' in schema 2: the machine-local
;;; workspace identity and rig paths live in `.gc/site.toml'.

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
           (if (eq? workspace 'unset)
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
         (settings (if (eq? settings 'unset)
                       (gascity-supervisor-settings-configuration)
                       settings))
         (port (gascity-supervisor-port config))
         (bind (gascity-supervisor-configuration-bind config)))
    (gascity-supervisor-settings-configuration
     (inherit settings)
     (port (if (eq? port 'unset)
               (gascity-supervisor-settings-configuration-port settings)
               port))
     (bind (if (eq? bind 'unset)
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
coreutils, git and the helpers the bundled beads/dolt lifecycle script
(`gc-beads-bd.sh') invokes by name.  The provision program *replaces* PATH
with this list, so without those helpers the system's own `sed', `awk', etc.
would be invisible and genesis would fail (§2.5)."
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
`<state-directory>/tmp', mode 0700: the activation creates it and prunes
what is older than a week, and the programs that set the environment up
create it too should it be missing."
  (gascity-file-name-append (gascity-supervisor-state-directory config)
                            "/tmp"))

(define %gascity-resolved-environment
  ;; A gexp lowering to the ordered alist of (NAME . VALUE) pairs that cannot
  ;; be known before a process starts and must therefore be resolved there:
  ;; the CA bundle variables (Shepherd's own value wins, otherwise the system
  ;; bundle; git, gh, curl and Go each read a different one) and GUIX_LOCPATH
  ;; (the system locale, when present).  The Shepherd environment list below
  ;; and the `setenv' calls of the activation and provision programs both
  ;; consume this one definition, so the supervisor and the programs that
  ;; provision it cannot drift apart.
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
  ;; Settings `gc' writes to the global git configuration when they are
  ;; unset.  Its bundled bd lifecycle script runs `git config --global
  ;; beads.role maintainer' at init and fails the init when that write fails,
  ;; which it does when GIT_CONFIG_GLOBAL is a read-only store file.
  ;; Declaring the value up front makes the write unnecessary.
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
(NAME . VALUE) pairs, VALUE a string, a gexp or a file-like object.
`gascity-supervisor-environment' (the Shepherd environment) and
`gascity-supervisor-program-environment' (the `setenv' calls of the activation
and provision programs) both render this alist and
`%gascity-resolved-environment', so the supervisor and the programs that
provision it always agree."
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
      ;; Shepherd starts the supervisor with this environment and nothing
      ;; else, so the account's name has to be put back: git falls back to it
      ;; for an identity, and Claude Code and other tools read it.
      ("USER" . ,user)
      ("LOGNAME" . ,user)
      ;; Dolt reads its global configuration (the commit author identity the
      ;; activation materializes) from `$DOLT_ROOT_PATH/.dolt', so the
      ;; variable stays pinned to the state directory even when the
      ;; supervisor's HOME is that of the user it runs for.
      ("DOLT_ROOT_PATH" . ,state)
      ("GC_HOME" . ,gc-home)
      ;; Pin XDG_RUNTIME_DIR to `gc-home' so an isolated supervisor never
      ;; touches the host socket (§16.2).
      ("XDG_RUNTIME_DIR" . ,gc-home)
      ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL" . "1")
      ;; The package bin directories, then `path-directories': a package
      ;; always wins over a directory whose contents the service does not
      ;; know.
      ("PATH" . ,#~(string-join
                    (list #$@(map (lambda (package)
                                    (file-append package "/bin"))
                                  packages)
                          #$@directories)
                    ":"))
      ("TMPDIR" . ,tmp)
      ;; A git that wants a password fails instead of hanging an agent.
      ("GIT_TERMINAL_PROMPT" . "0")
      ,@(if (eq? git-config 'unset)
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
instance CONFIG set.  Such an entry replaces the service's own entry of the
same name: an environment that held both would leave the winner to whichever
duplicate each program happens to read first."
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
supervisor instance CONFIG: the entries of
`gascity-supervisor-static-environment' (HOME, USER, LOGNAME, DOLT_ROOT_PATH,
GC_HOME, XDG_RUNTIME_DIR, GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL, PATH, a
private TMPDIR, GIT_TERMINAL_PROMPT=0 and GIT_CONFIG_GLOBAL when `git-config'
is set), the entries resolved at startup (`%gascity-resolved-environment': the
CA bundle variables and GUIX_LOCPATH), and the operator's non-secret
`environment-variables'.  An `environment-variables' entry replaces the
service's entry of the same name, so every name appears once."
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
      ;; Last, so that they win, as they do in the supervisor's environment.
      (for-each (lambda (entry)
                  (let ((equals (string-index entry #\=)))
                    (setenv (substring entry 0 equals)
                            (substring entry (+ equals 1)))))
                '#$(gascity-supervisor-configuration-environment-variables
                    config))
      ;; A private TMPDIR, so the agents' temporary files never land in the
      ;; shared /tmp.  The supervisor's environment points at it.
      (let ((tmp #$(gascity-file-name->gexp
                    (gascity-supervisor-tmp-directory config))))
        (mkdir-p tmp)
        (chmod tmp #o700))))
;;;
;;; Programs.
;;;

(define* (gascity-supervisor-activation-program config #:key (chown? #t))
  "Return a Guile program, as a file-like object, that materializes the
files of the supervisor instance CONFIG: it creates the state, log and
gc-home directories and materializes each enabled city's `.gc/site.toml'
(first, so a reload the new `city.toml' triggers sees the rig paths), its
generated `city.toml' and `pack.toml', and its `files'/`rig-files' (removing
what a previous generation installed and this one no longer declares), and
each instance's `supervisor.toml'.  Unchanged files are left alone, so a
reconfigure that changes nothing does not perturb a running controller.  For a
running city whose files it did change, it re-syncs the imports
(`install-packs?') and asks the controller for a soft reload
(`soft-reload?'), neither of which can fail the activation.  It never runs `gc
init' (that is the provision one-shot's job).

When CHOWN? is true (the default) the program runs as root, which is what
system activation does (§16.1).  Everything below the state directory is
owned by the service user, and the agents that run as that user can plant
symbolic links there, so root never writes below it: root only creates the
state and log directories (refusing a symbolic link and a parent that is not
root's), pre-creates the provision log, and then forks and drops privileges
to the service user before it writes anything else.  The log directory stays
root's, because Shepherd opens the supervisor's `#:log-file' as root and
follows symbolic links.

The Home activation passes CHOWN? #f: it runs as the user that owns the Home
environment, so it writes everything in-process."
  (let ((user (gascity-supervisor-user-name config))
        (group (gascity-supervisor-group config))
        (state-directory (gascity-file-name->gexp
                          (gascity-supervisor-state-directory config)))
        (log-directory (gascity-file-name->gexp
                        (gascity-supervisor-log-directory config)))
        (log-file (gascity-file-name->gexp
                   (gascity-supervisor-log-file config)))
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

           ;; The `gc' executable, bound once.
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
             ;; Whether this activation changed a file of the city it is
             ;; materializing; reset per city.
             #f)

           (define (install-file file content mode)
             ;; Write CONTENT to FILE unless it already holds it, and record
             ;; whether it did.
             (let ((same? (and (file-exists? file)
                               (let ((old (call-with-input-file file
                                            get-string-all)))
                                 (string=? old content)))))
               (unless same?
                 (call-with-output-file file
                   (lambda (port) (display content port)))
                 (set! changed? #t))
               (chmod file mode)))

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
             ;; Whether FILE is a directory, following symbolic links (a
             ;; store directory source is reached through one).
             (let ((st (stat file #f)))
               (and st (eq? 'directory (stat:type st)))))

           (define (file-bytes file)
             (call-with-input-file file get-bytevector-all #:binary #t))

           (define (converge-file file source)
             ;; Make FILE a copy of SOURCE, mode 0755 when SOURCE is
             ;; executable and 0644 otherwise.  A store file is read-only, so
             ;; the copy is written to a temporary file and renamed into
             ;; place; a file that already matches is left alone.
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
             ;; Return ENTRIES with every directory source replaced by one
             ;; entry per file below it, as (DESTINATION KIND SOURCE) lists,
             ;; KIND being `file' or `symlink'.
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
             ;; Remove DIRECTORY and its parents up to, not including, ROOT
             ;; while they are empty.
             (let loop ((directory directory))
               (when (and (string-prefix? (string-append root "/") directory)
                          (false-if-exception (rmdir directory)))
                 (loop (dirname directory)))))

           (define (converge-root root entries)
             ;; Install ENTRIES below ROOT, then remove what the previous
             ;; generation installed there and ENTRIES no longer declares.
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
             ;; `gc' stages `.beads/formulas/' as links to the winning file
             ;; of each formula; a link to a file this activation removed
             ;; would dangle until gc rebuilds the directory.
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
             ;; Bring the city in DIRECTORY up to date with the files this
             ;; activation changed: re-sync its imports, then ask its
             ;; controller for a soft reload, which accepts the config drift
             ;; of open sessions instead of draining them (the session that
             ;; drives this reconfigure may be one of them).  A city that was
             ;; never provisioned is left to the provision one-shot.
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
             ;; Remove what the agents left in the private TMPDIR more than
             ;; a week ago, so it does not grow without bound on a machine
             ;; that never reboots /tmp.  A younger file is never touched,
             ;; and a failure to remove one is not fatal.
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
             ;; The private TMPDIR and its aging, as the service user (the
             ;; provision one-shot creates it too, but the activation owns
             ;; the state directory and must not depend on genesis).
             (ensure-directory #$tmp-directory)
             (prune-tmp-directory #$tmp-directory)

             (install-file (string-append #$gc-home "/supervisor.toml")
                           #$supervisor-toml #o600)

             ;; Dolt requires a commit author identity, and `gc init' of a
             ;; managed bd store fails at genesis without one.  It reads
             ;; `$DOLT_ROOT_PATH/.dolt/config_global.json' (pinned to the
             ;; state directory).  Dolt keeps other settings in that file,
             ;; its SQL server identity (`sqlserver.global.server_uuid')
             ;; among them, so what the `dolt' record declares is
             ;; merged into the file and never replaces it: a declared field
             ;; or extra setting always wins, and an identity field left
             ;; unset is only a default for a file that has no value for it.
             ;; A file that already holds what it should (an operator- or
             ;; sops-provided identity, when nothing is declared) is not
             ;; touched, and one that is a symbolic link is never written.
             (let ((dolt-config-file #$dolt-config-file))
               ;; The service user owns the `.dolt' directory: Dolt writes
               ;; its event/telemetry data to `<state>/.dolt/eventsData'.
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
                          (files (gascity-city-configuration-files city))
                          (rig-files (gascity-city-configuration-rig-files city))
                          (rigs (gascity-city-configuration-rigs city))
                          (rig-directories
                           (filter-map
                            (lambda (rig)
                              (let ((path (gascity-rig-configuration-path rig)))
                                (and (not (eq? path 'unset)) path)))
                            (if (eq? rigs 'unset) '() rigs))))
                     (append
                      (list
                       #~(begin
                           (set! changed? #f)
                           (ensure-directory #$directory)
                           ;; The site binding first: a controller reload that
                           ;; the new city.toml triggers must already see the
                           ;; paths of the rigs it declares, or it skips them
                           ;; (and gc does not reload for a site.toml change).
                           (ensure-directory (string-append #$directory "/.gc"))
                           (install-file (string-append #$directory
                                                        "/.gc/site.toml")
                                         #$(gascity-city-site->toml-string city)
                                         #o600)
                           (install-file (string-append #$directory "/city.toml")
                                         #$city-toml #o600)
                           #$@(if (eq? pack 'unset)
                                  '()
                                  (list
                                   #~(install-file
                                      (string-append #$directory "/pack.toml")
                                      #$(gascity-pack->toml-string pack)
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
                     ;;
                     ;; Root's part: only root-owned paths.
                     ;;

                     (define account
                       ;; The account exists by the time activation runs.
                       ;; Without it, refuse rather than write as root.
                       (or (getpwnam user)
                           (fatal "no such user; not activating")))

                     (define uid (passwd:uid account))

                     (define gid
                       (let ((entry (getgrnam group)))
                         (if entry
                             (group:gid entry)
                             (fatal "no such group ~a; not activating" group))))

                     (define (ensure-root-parents file)
                       ;; Make sure only root may replace any entry on the
                       ;; way to FILE: every existing ancestor is a real
                       ;; (non-symlink) root-owned directory that is neither
                       ;; group- nor world-writable, and root creates the
                       ;; missing ones.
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
                       ;; Create DIRECTORY and give it to OWNER:GROUP with MODE
                       ;; without ever following a symbolic link: the chown and
                       ;; chmod go through a descriptor opened O_NOFOLLOW.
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

                     (define (remove-unsafe-file file)
                       ;; FILE lives in the root-owned log directory, so only
                       ;; root can create it now; drop anything a previous
                       ;; generation (whose log directory the service user
                       ;; owned) may have left there in its place.
                       (match (false-if-exception (lstat file))
                         (#f #t)
                         (st (unless (and (eq? 'regular (stat:type st))
                                          (= 1 (stat:nlink st)))
                               (delete-file file)))))

                     (define (as-service-user thunk)
                       ;; Run THUNK in a child process that has dropped every
                       ;; privilege: no supplementary groups, then the
                       ;; service user's group and user.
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
                     ;; symbolic links, so the service user must not own the
                     ;; directory it lives in.
                     (secure-directory #$log-directory 0 gid #o750)
                     (remove-unsafe-file #$log-file)
                     (remove-unsafe-file #$provision-log-file)
                     ;; The provision one-shot runs as the service user and
                     ;; appends to its own log, which root creates for it.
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
writes `.gc/site.toml', runs `gc init --file ... --preserve-existing
--no-start --skip-provider-readiness', and then flock-guarded
read-merge-writes `<gc-home>/cities.toml', reloading a running supervisor when
the registry changed.  On every run it then re-syncs the imports of each
`install-packs?' city (`gascity-sync-packs'), without failing for it.  It
performs no network access unless a city opts into `install-packs?'.

The run is idempotent.  `gc init' is *not* idempotent: a second run refuses
with `gc init: already initialized' (exit code 2).  Because Shepherd forgets
that a one-shot service already ran once it exits, every supervisor restart
re-runs this program; the program therefore keeps a stamp of the exact
generated inputs of the last successful run (`city.toml', `pack.toml', the
`.gc/site.toml' it writes, the genesis / install-packs? / register?
settings, and the `gc' package) under `<gc-home>/.gascity-provision-stamp'.
A rerun whose inputs still match short-circuits; a reconfigure that changes
any of them recomputes a different stamp and provisions again.  Exit code 2
from `gc init' is also treated as success, so a system provisioned by an
earlier generation (with no stamp yet) upgrades without a spurious failure."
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
                        ;; The registry merge and the import/reload helpers,
                        ;; shared with the top level.  This program cannot
                        ;; import (r0man guix services gascity), which pulls
                        ;; in the whole Guix package graph.
                        (r0man guix services gascity script)
                        (srfi srfi-1)
                        (srfi srfi-13))

           ;; The `gc' executable, bound once.
           (define gc #$gc)

           ;; The one-shot redirects its own diagnostics to the provision log
           ;; (the log directory is owned by the service user): shepherd
           ;; 0.10.x's `spawn-command', which the paired one-shot service uses
           ;; so the supervisor only starts after genesis, has no `#:log-file'
           ;; keyword.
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
               (unless same?
                 (call-with-output-file file
                   (lambda (port) (display content port))))
               (chmod file mode)))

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

           ;; Idempotency: Shepherd forgets that a one-shot service already
           ;; ran as soon as it exits, so every `herd start gascity-supervisor'
           ;; re-runs this program, and `gc init' refuses a second run with
           ;; exit code 2 ("gc init: already initialized").  Persist a stamp of
           ;; the exact generated inputs of a successful run; a rerun whose
           ;; inputs still match short-circuits.  A reconfigure changes the
           ;; generated city.toml / pack.toml / site.toml or the genesis /
           ;; install-packs? / register? settings, so its stamp differs and
           ;; provisioning runs again.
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
                ;; The generated city.toml/pack.toml are materialized by the
                ;; activation *before* this program runs, so reading them here
                ;; keys the stamp on the desired inputs.  The site.toml is
                ;; written by this program, so use the generated text rather
                ;; than the previous on-disk copy.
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
             ;; The site binding is written for every city; genesis adds the
             ;; runtime scaffold.  Check both, so a wiped `.gc' re-provisions
             ;; even though the stamp still matches.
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
             ;; The registry must exist and already contain the declared set;
             ;; otherwise the merge below must run to restore a manually
             ;; truncated or deleted file.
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
             ;; `gc init' exits 2 when the runtime scaffold already exists
             ;; (`initExitAlreadyInitialized'): the idempotent rerun case.
             (let ((code (status:exit-val status)))
               (and (integer? code) (= code 2))))

           (define (adopt-store? directory)
             ;; A split-storage city keeps its sessions, mail and workflows
             ;; in `.gc/store', and a `gc' that knows such stores refuses to
             ;; initialize a directory that holds one, lest a new city serve
             ;; an old one's state.  It only gets that far when the runtime
             ;; scaffold is gone (otherwise it answers "already
             ;; initialized"), and then the city declared for this directory
             ;; is the one the store belongs to, so genesis adopts it.  An
             ;; older `gc' (the stable package) has neither the refusal nor
             ;; the flag, and fails on a flag it does not know: ask it.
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
                        ;; `gc init' rewrites the workspace identity of the
                        ;; site binding: it names the city after its
                        ;; directory, whatever the binding said.  Put the
                        ;; declared one back.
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
                           (let ((temporary (string-append registry ".tmp")))
                             (call-with-output-file temporary
                               (lambda (port) (display merged port)))
                             (chmod temporary #o600)
                             (rename-file temporary registry))))
                       (flock (fileno lock-port) LOCK_UN)
                       (close-port lock-port))
                     ;; Best-effort, non-fatal: only a running supervisor
                     ;; reloads.
                     (when (any file-exists?
                                (list (string-append #$gc-home
                                                     "/gc/supervisor.sock")
                                      (string-append #$gc-home
                                                     "/supervisor.sock")))
                       (false-if-exception
                        (system* gc "supervisor" "reload")))))

                 (install-file stamp-file manifest #o600)
                 (log "provisioning complete")))

           ;; Every run, stamp or not: the imports of an `install-packs?' city
           ;; must match its declaration before the supervisor loads it, and
           ;; `gc import check' tells without the network.  A failure leaves
           ;; that city down and the others running, so it is not fatal.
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
output) and then execs `gc supervisor run'.  No secret is embedded in the
service gexp: only the file's keys reach the process environment (§16.17).

The program takes the secrets file and the default secrets file as its two
arguments (see `gascity-supervisor-command'): they may be runtime file
names, which Shepherd resolves in the environment of the account, while this
program runs in the reduced environment of the supervisor."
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
             ;; A single-line subset of Gas City's processenv.ParseEnvFile:
             ;; KEY=VALUE per line, '#' comments, an optional leading "export",
             ;; and one layer of matching surrounding quotes.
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
             ;; Materialize the default secrets file 0600, owned by the user
             ;; (this program runs as the service user).  A $VAR reference
             ;; then resolves to an empty value instead of failing.  An
             ;; override, such as a decrypted sops file, is left to its
             ;; provider.
             (log "creating empty secrets file ~a" default-secrets-file)
             (mkdir-p (dirname default-secrets-file))
             (call-with-output-file default-secrets-file (lambda (port) #t))
             (chmod default-secrets-file #o600))
            (else
             (log "secrets file ~a does not exist; continuing" secrets-file)))

           ;; GC_SUPERVISOR_ENV is inherited from the service environment and
           ;; left untouched: it is the allowlist `gc' consults when it
           ;; forwards non-GC_ variables to spawned agent sessions, so a
           ;; secret reaches agents only when named there (§16.17).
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
  (let ((id (gascity-supervisor-configuration-id config)))
    (gascity-file-name-append (gascity-supervisor-log-directory config)
                              "/supervisor"
                              (if (and (string? id) (not (string-null? id)))
                                  (string-append "-" id)
                                  "")
                              "-provision.log")))

(define (gascity-supervisor-provision-stamp-file config)
  "Return the file where the provision one-shot of the supervisor instance
CONFIG records the generated inputs of its last successful run."
  (gascity-file-name-append (gascity-supervisor-gc-home config)
                            "/.gascity-provision-stamp"))

(define (gascity-supervisor-provision-shepherd-service config)
  "Return the one-shot Shepherd service of the supervisor instance CONFIG:
it runs the provision program as the service user and waits for it.

`spawn-command' with `#:user'/`#:group' waits for the process to exit and
runs it as the service user, unlike `make-forkexec-constructor', which would
return before genesis finished and let the supervisor start too early
(following `postgresql-role-shepherd-service')."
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
and one system group per distinct group such an account references.  An
instance whose `create-account?' is #f expects the operator to have declared
its user and groups; when instances share a user, one instance asking for
the account is enough.  Instances may share a user: the account's primary
group is that of its first instance and its supplementary groups are the
union of the groups of all its instances (so a user serving an instance with
a distinct `group' still reaches that group).  Root is left to the operator."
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

  ;; Declare only the groups an account the service creates references: a
  ;; group the operator has already declared (the `users' of a #f instance,
  ;; say) must not be duplicated either.
  (define created-groups
    (delete "root"
            (delete-duplicates
             (append-map (lambda (user)
                           (map gascity-supervisor-group
                                (instances-of user)))
                         created-users))))

  ;; Instances that share a user share every credential that user can read
  ;; (token files, the secrets file, Claude Code's login): give each city
  ;; that should have its own identity a user of its own.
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
   (filter-map
    (lambda (user)
      (and (member user created-users)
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
              ;; A real shell, not `nologin': gascity runs every agent in a tmux
              ;; session, and tmux's `default-shell' falls back to the account's
              ;; login shell.  With `nologin' each pane command dies with "This
              ;; account is currently not available." (exit 1), so no agent
              ;; ever starts.  The account still has no password and cannot be
              ;; logged into interactively.
              (shell (file-append bash "/bin/bash"))))))
    users)))

(define (gascity-supervisor-activation value)
  "Return the activation gexp of VALUE: run each instance's activation
program as root (the activation service runs as root).  An instance whose
activation fails or refuses an unsafe path is reported and skipped, so it
cannot abort the activation of the rest of the system at boot."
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

