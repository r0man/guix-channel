;;; root.scm --- Gas City supervisor, city and pack records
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
;;; The root records of the Gas City service and the documents made from
;;; them: the supervisor and its `supervisor.toml' settings, the pack
;;; (`pack.toml') and the city (`city.toml').  The supervisor record is
;;; service configuration and is not serialized.  The city record is
;;; serialized field by field; the settings and the pack group their fields
;;; into tables with a field placement (see
;;; `gascity-serialize-record-tables').
;;;
;;; The document builders layer `extra-config' over the generated nodes,
;;; refuse literal secrets, and return gexps that lower to the text of each
;;; file.  The agents of a schema-2 pack become `agents/NAME/agent.toml'
;;; files (see `gascity-pack-agent-documents').
;;;
;;; Code:

(define-module (r0man guix services gascity records root)
  #:use-module (gnu services configuration)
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
  #:use-module ((r0man guix services gascity script)
                #:select (gascity-environment-variable-name?))
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-34)
  #:export (<gascity-runtime-file-name>
            make-gascity-runtime-file-name
            gascity-runtime-file-name?
            gascity-runtime-file-name-base
            gascity-runtime-file-name-suffix
            gascity-absolute-file-name?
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
            gascity-supervisor-configuration-provision-shepherd-requirement
            gascity-supervisor-configuration-supervisor-shepherd-requirement
            gascity-supervisor-configuration-git-config
            gascity-supervisor-configuration-preserve-sessions-on-stop?
            gascity-supervisor-configuration-stop-timeout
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
            gascity-pack-configuration->toml
            gascity-supervisor-settings->toml-document
            gascity-city->toml-document
            gascity-pack->toml-document
            gascity-supervisor-settings->toml-string
            gascity-city->toml-string
            gascity-pack->toml-string
            gascity-pack-agent-files?
            gascity-pack-agent-documents
            gascity-city-files
            gascity-document->string))

;;;
;;; Supervisor records.
;;;

(define (anything? value)
  "Return #t: the type of a field the service validates itself, with a
message that says what to write instead (see `gascity-supervisor-configurations')."
  #t)

;; A file name resolved where the service runs (see `gascity-home-file-name'
;; in `(r0man guix services gascity)'); only the Home service accepts one.
(define-record-type <gascity-runtime-file-name>
  (make-gascity-runtime-file-name base suffix)
  gascity-runtime-file-name?
  (base   gascity-runtime-file-name-base)       ;'home or 'state-home
  (suffix gascity-runtime-file-name-suffix))    ;"" or a string starting with /

(define (gascity-absolute-file-name? value)
  "Return #t when VALUE is an absolute file name other than `/' without
control characters.  The activation and provision programs create and write
these paths, so a relative one would be resolved against the activation's
current directory, and a newline or other control character could break the
generated file it is written to."
  (and (string? value)
       (string-prefix? "/" value)
       (not (string=? value "/"))
       (not (string-any char-set:iso-control value))))

;; The types of the service fields.  `define-configuration' checks a field
;; of type TYPE with `TYPE?' when the record is built.

(define (non-empty-string? value)
  (and (string? value) (not (string-null? value))))

(define (maybe-non-empty-string? value)
  (or (toml-unset? value) (non-empty-string? value)))

(define (maybe-non-blank-string? value)
  (or (toml-unset? value) (and (string? value) (not (gascity-blank? value)))))

(define (maybe-supervisor-id? value)
  ;; The characters an id may hold are checked with the other instances.
  (or (toml-unset? value) (string? value)))

(define (maybe-supervisor-user? value)
  ;; `current' is what the Home service sets: the user who runs it.
  (or (eq? value 'current) (maybe-non-empty-string? value)))

(define (service-file-name? value)
  "Return #t when VALUE is an absolute file name or a runtime file name.
Only the Home service accepts the latter (see
`gascity-supervisor-configurations')."
  (or (gascity-absolute-file-name? value) (gascity-runtime-file-name? value)))

(define (maybe-service-file-name? value)
  (or (toml-unset? value) (service-file-name? value)))

(define (maybe-network-port? value)
  (or (toml-unset? value)
      (and (exact-integer? value) (< 0 value) (<= value 65535))))

(define list-of-file-likes? (list-of file-like?))

(define list-of-path-directories?
  ;; PATH has no way to quote its separator.
  (list-of (lambda (directory)
             (and (gascity-absolute-file-name? directory)
                  (not (string-index directory #\:))))))

(define list-of-environment-variables?
  ;; "NAME=value" strings.
  (list-of (lambda (value)
             (and (string? value)
                  (let ((equals (string-index value #\=)))
                    (and equals
                         (gascity-environment-variable-name?
                          (substring value 0 equals))))))))

(define (maybe-secrets-file? value)
  ;; The service rejects a file-like, with a message that says why.
  (or (maybe-service-file-name? value) (file-like? value) (gexp? value)))

(define (maybe-git-config? value)
  ;; A string is included from the generated global git configuration by its
  ;; absolute file name: a relative one would resolve against that file's
  ;; store directory, and a newline could inject another setting.
  (or (toml-unset? value)
      (file-like? value)
      (gascity-absolute-file-name? value)))

(define (positive-integer? value)
  (and (exact-integer? value) (positive? value)))

;; The settings and city records are defined below: the field list of a
;; configuration refers to its predicates when it is built.
(define (maybe-supervisor-settings? value)
  (maybe-gascity-supervisor-settings-configuration? value))

(define (list-of-cities? value)
  (list-of-gascity-city-configuration? value))

(define dolt-settings?
  ;; An alist of non-empty strings to strings.
  (list-of (lambda (entry)
             (and (pair? entry)
                  (non-empty-string? (car entry))
                  (string? (cdr entry))))))

;; Keys the service maintains in Dolt's `config_global.json' under the state
;; directory.  Dolt writes to that file itself, so the service only sets the
;; keys declared here and preserves every other one.  (A city's `[dolt]' table
;; is <gascity-dolt-configuration>.)
(define-configuration/no-serialization gascity-supervisor-dolt-configuration
  (user-name
   maybe-non-blank-string
   "The `user.name' of Dolt's commit author.  Unset: \"Gas City\", unless the
file has one.")
  (user-email
   maybe-non-blank-string
   "The `user.email' of Dolt's commit author.  Unset: \"gascity@localhost\",
unless the file has one.")
  (extra-settings
   (dolt-settings '())
   "An alist of other keys of Dolt's global configuration to their values,
both strings, such as ((\"metrics.disabled\" . \"true\")).  It may not
contain `user.name' or `user.email'."))


(define-configuration/no-serialization gascity-supervisor-configuration
  (id
   maybe-supervisor-id
   "A string that is unique among the supervisors of the service; it suffixes
the Shepherd service, the log file and the socket.  Unset: none, for a lone
supervisor.")
  (package
   (package gascity)
   "The `gc' package, a package record rather than an arbitrary file-like
object.  It and everything it propagates come first on the supervisor's
PATH.")
  (user
   maybe-supervisor-user
   "The account the supervisor runs as (system service only).  Unset:
\"gascity\".")
  (group
   maybe-non-empty-string
   "The group the supervisor runs as (system service only).  Unset:
\"gascity\".")
  (create-account?
   (boolean #t)
   "Whether the service declares the account and its groups.  Set it to #f
when the operating system already declares them.")
  (gc-home
   maybe-service-file-name
   "GC_HOME of the supervisor, which holds its registry, settings, control
socket and lock.  Unset: `.gc' below the state directory.")
  (state-directory
   maybe-service-file-name
   "The home of the account and the parent of the city directories that are
not given one.  Unset: \"/var/lib/gascity\".")
  (log-directory
   maybe-service-file-name
   "Where the supervisor and provision logs go.  Unset:
\"/var/log/gascity\".")
  (bind
   maybe-non-blank-string
   "The non-blank address the API listens on, overriding a non-blank
`settings.bind' when set.  Unset: a non-blank `settings.bind', otherwise
\"127.0.0.1\".")
  (port
   maybe-network-port
   "The port the API listens on.  Unset: 8372 for a lone supervisor; every
supervisor of several must set one.")
  (settings
   maybe-supervisor-settings
   "A <gascity-supervisor-settings-configuration>, the `supervisor.toml' of
the supervisor.  Unset: only `port' and `bind' are written.")
  (packages
   (list-of-file-likes '())
   "Extra packages on the supervisor's PATH, after `package'.  Do not list
gc, bd or dolt: `package' provides them.")
  (path-directories
   (list-of-path-directories '())
   "Absolute directories appended to PATH after the packages, such as
\"/run/current-system/profile/bin\" or \"/run/privileged/bin\".")
  (environment-variables
   (list-of-environment-variables '())
   "Non-secret \"NAME=value\" strings added to the environment of the
supervisor, each name once.")
  (secrets-file
   maybe-secrets-file
   "The absolute file name of a dotenv file, or a gexp that evaluates to one,
that the supervisor's wrapper loads before it starts gc.  Not a file-like
object, whose content would end up in the world-readable store.  Unset:
`secrets.env' below `gc-home'.")
  (dolt
   (gascity-supervisor-dolt-configuration
    (gascity-supervisor-dolt-configuration))
   "A <gascity-supervisor-dolt-configuration>: what the service keeps in
Dolt's global configuration file (not a city's `[dolt]' table).")
  (cities
   (list-of-cities '())
   "The list of <gascity-city-configuration> records the supervisor runs.")
  (shepherd-requirement
   (list-of-symbols '())
   "Extra Shepherd services both the provisioning and the supervisor require,
such as the one that decrypts the secrets file.")
  (provision-shepherd-requirement
   (list-of-symbols '())
   "Extra Shepherd services only the provisioning one-shot requires, in
addition to `shepherd-requirement'.")
  (supervisor-shepherd-requirement
   (list-of-symbols '())
   "Extra Shepherd services only the supervisor requires, in addition to
`shepherd-requirement'.")
  (git-config
   maybe-git-config
   "A read-only git configuration, a file-like object or an absolute file name,
exported as GIT_CONFIG_GLOBAL, so that agents cannot change the identity and
the credential helper they push with.  An absolute file name is quoted in the
generated include directive and may not contain control characters.  Unset:
none.")
  (preserve-sessions-on-stop?
   (boolean #f)
   "Whether `herd stop' leaves the agents' tmux sessions running for the next
supervisor to adopt.  #f: `herd stop' runs `gc supervisor stop --wait', which
stops every city, its agents and their sessions.  #t: `herd stop' sends
SIGTERM with GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL=1.  `herd stop-all'
stops the sessions in either case.")
  (stop-timeout
   (positive-integer 120)
   "How many seconds `herd stop' waits for the supervisor to shut down before
it sends SIGKILL, a positive integer.  gc stops the cities one after the
other, so it should be at least the sum over the cities of six times
`[daemon].shutdown_timeout' plus `[daemon].dolt_stop_timeout' (60 seconds a
city at gc's defaults)."))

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

;;;
;;; Field tables.
;;;

;; The supervisor settings and the pack group their fields into tables.
;; Their `->toml' procedures derive the tables from the fields of the record
;; and a placement procedure, so that a field added to either record cannot
;; be left out of the TOML.

(define (gascity-record-field-nodes config field key)
  "Return the TOML nodes of FIELD of CONFIG, serialized as KEY, or the empty
list when FIELD owns no TOML key."
  (let ((serializer (configuration-field-serializer field)))
    (if (or (not serializer) (eq? serializer empty-serializer))
        '()
        (serializer key ((configuration-field-getter field) config)))))

(define (gascity-add-node-group groups path nodes)
  "Return GROUPS, an ordered alist of table path to TOML nodes, with NODES
appended to the group of PATH: a new group is added at the end when PATH has
none."
  (let ((entry (assoc path groups)))
    (if entry
        (map (lambda (group)
               (if (eq? group entry)
                   (cons path (append (cdr group) nodes))
                   group))
             groups)
        (append groups (list (cons path nodes))))))

(define (gascity-table-buckets entries)
  "Return ENTRIES, an ordered list of (PATH . NODES), as an ordered alist of
the first key of PATH to the entries with that key dropped, or to the entries
whose PATH is empty under #f.  Keys are in order of first appearance."
  (let loop ((entries entries) (buckets '()) (order '()))
    (if (null? entries)
        (map (lambda (key)
               (cons key (reverse (cdr (assoc key buckets)))))
             (reverse order))
        (let* ((entry (car entries))
               (path (car entry))
               (key (and (pair? path) (car path)))
               (subentry (cons (if key (cdr path) '()) (cdr entry)))
               (bucket (assoc key buckets)))
          (if bucket
              (loop (cdr entries)
                    (cons (cons key (cons subentry (cdr bucket)))
                          (remove (lambda (candidate)
                                    (equal? (car candidate) key))
                                  buckets))
                    order)
              (loop (cdr entries)
                    (cons (cons key (list subentry)) buckets)
                    (cons key order)))))))

(define (gascity-table-nodes entries)
  "Return the TOML nodes of ENTRIES, an ordered list of (PATH . NODES), nested
into tables along PATH: the empty PATH holds the nodes of the current table,
and a table is left out when it has no nodes.  Nodes and tables keep the
order in which they first appear."
  (append-map
   (lambda (bucket)
     (let ((key (car bucket))
           (subentries (cdr bucket)))
       (if key
           (let ((nodes (gascity-table-nodes subentries)))
             (if (null? nodes)
                 '()
                 (list (apply toml-table key nodes))))
           (append-map cdr subentries))))
   (gascity-table-buckets entries)))

(define (gascity-serialize-record-tables config fields placement)
  "Return the TOML nodes of CONFIG, whose fields are FIELDS, grouped into
tables.  PLACEMENT is called with the name of each field, a symbol, and
returns (PATH . KEY): PATH is the list of table keys from the root, empty for
nodes of the root table, and KEY is the name or TOML key the serializer of the
field is called with."
  (gascity-table-nodes
   (fold (lambda (field groups)
           (let* ((name (configuration-field-name field))
                  (placement (placement name))
                  (path (car placement))
                  (nodes (gascity-record-field-nodes
                          config field (cdr placement))))
             (if (null? nodes)
                 groups
                 (gascity-add-node-group groups path nodes))))
         '()
         fields)))

(define %gascity-supervisor-settings-sections
  ;; The table path of each group of settings fields and the prefix of their
  ;; names, longest prefix first.  The rest of a field name is its TOML key,
  ;; so a field named `events-export-token-file' is `token_file' in
  ;; `[events.export]'.
  '(("publication-tenant-auth-" "publication" "tenant_auth")
    ("publication-" "publication")
    ("events-export-" "events" "export")
    ("" "supervisor")))

(define (gascity-supervisor-settings-field-placement field)
  "Return the (TABLE-PATH . KEY) placement of FIELD, a field name of the
supervisor settings."
  (let* ((name (symbol->string field))
         (section (find (lambda (entry)
                          (string-prefix? (car entry) name))
                        %gascity-supervisor-settings-sections))
         (key (substring name (string-length (car section)))))
    (cons (cdr section) (string->symbol key))))

(define (gascity-supervisor-settings-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-supervisor-settings-configuration>: the `[supervisor]',
`[publication]', `[publication.tenant_auth]' and `[events.export]' tables."
  (gascity-serialize-record-tables
   config
   gascity-supervisor-settings-configuration-fields
   gascity-supervisor-settings-field-placement))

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

(define %gascity-pack-meta-fields
  ;; The fields of the pack record that form the `[pack]' table of
  ;; `pack.toml'; the rest are root-level tables, in schema order.
  '(name schema version requires-gc description includes requires))

(define (gascity-pack-configuration-field-placement field)
  "Return the (TABLE-PATH . KEY) placement of FIELD, a field name of the pack
record: the fields of `[pack]' go there, the rest are root-level tables."
  (cons (if (memq field %gascity-pack-meta-fields) '("pack") '())
        field))

(define (gascity-pack-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-pack-configuration>.  Raise when two services or two webhooks have
the same name."
  (gascity-validate-agents "gascity-pack-configuration"
                           (gascity-pack-configuration-agents config))
  (gascity-validate-named-sessions
   "gascity-pack-configuration"
   (gascity-pack-configuration-named-sessions config))
  (gascity-validate-services "gascity-pack-configuration"
                             (gascity-pack-configuration-services config))
  (gascity-validate-webhooks "gascity-pack-configuration"
                             (gascity-pack-configuration-webhooks config))
  (gascity-serialize-record-tables
   config
   gascity-pack-configuration-fields
   gascity-pack-configuration-field-placement))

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
   "The name of the city in the supervisor's registry and the default name of
its tmux socket; must match `^[a-zA-Z0-9][a-zA-Z0-9._-]*$' and be unique
among the cities of a supervisor.  Required."
   (serializer gascity-empty-serializer))
  (directory
   maybe-service-file-name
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
   (alist '())
   "A list of (DESTINATION . SOURCE) pairs installed below the city root:
prompts, formulas, orders, scripts.  SOURCE is a file-like object or an
absolute file name, of a file or a directory, or a `gascity-symlink'."
   (serializer gascity-empty-serializer))
  (rig-files
   (alist '())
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

;;; root.scm ends here
