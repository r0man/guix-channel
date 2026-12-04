;;; Tests for the Gas City records against the JSON schemas under
;;; docs/reference/schema/: every key of every schema type must be emitted by
;;; its record's `->toml', and only by the matching field.  Also golden TOML,
;;; validation, and an end-to-end check of a maximal city with the real gc.

(define-module (tests r0man guix services gascity records)
  #:use-module ((gnu services configuration)
                #:select (configuration-field-name
                          configuration-field-type
                          configuration-field-default-value-thunk))
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (ice-9 rdelim)
  #:use-module ((r0man guix packages task-management) #:select (gascity-next))
  #:use-module ((guix packages) #:select (package-version))
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 popen)
  #:use-module ((guix build utils) #:select (mkdir-p delete-file-recursively))
  #:use-module (ice-9 match)
  #:use-module (json)
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records operations)
  #:use-module (r0man guix services gascity records services)
  #:use-module (r0man guix toml)
  #:use-module ((tests r0man guix services gascity test-support)
                #:hide (error-message))
  #:use-module ((tests r0man guix services gascity test-support)
                #:select ((error-message . call-with-error-message)))
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(test-begin "gascity-records")


;;;
;;; The worklist.
;;;

;; Schema coverage the records lack, as (SCHEMA-TYPE . all) for a type
;; without a record or (SCHEMA-TYPE KEY ...) for missing keys.  The test fails
;; while an implemented type or key is still listed.
(define %pending
  '())


;;;
;;; The records.
;;;

;; One entry per schema type that has a record:
;;
;;   (SCHEMA-TYPE RECORD-TYPE ->TOML [PATH])
;;
;; PATH, a list of table keys, is where ->TOML puts the keys of SCHEMA-TYPE;
;; it is empty unless a record inlines the table of another type, as the pack
;; record does with `[pack]' (a PackMeta).
(define %records
  `(("City" ,<gascity-city-configuration>
     ,gascity-city-configuration->toml)
    ("PackConfig" ,<gascity-pack-configuration>
     ,gascity-pack-configuration->toml)
    ("PackMeta" ,<gascity-pack-configuration>
     ,gascity-pack-configuration->toml ("pack"))
    ("Workspace" ,<gascity-workspace-configuration>
     ,gascity-workspace-configuration->toml)
    ("ProviderSpec" ,<gascity-provider-configuration>
     ,gascity-provider-configuration->toml)
    ("ProviderPatch" ,<gascity-provider-patch-configuration>
     ,gascity-provider-patch-configuration->toml)
    ("Import" ,<gascity-import-configuration>
     ,gascity-import-configuration->toml)
    ("Agent" ,<gascity-agent-configuration>
     ,gascity-agent-configuration->toml)
    ("AgentDefaults" ,<gascity-agent-defaults-configuration>
     ,gascity-agent-defaults-configuration->toml)
    ("AgentOverride" ,<gascity-agent-override-configuration>
     ,gascity-agent-override-configuration->toml)
    ("AgentPatch" ,<gascity-agent-patch-configuration>
     ,gascity-agent-patch-configuration->toml)
    ("NamedSession" ,<gascity-named-session-configuration>
     ,gascity-named-session-configuration->toml)
    ("Rig" ,<gascity-rig-configuration>
     ,gascity-rig-configuration->toml)
    ("RigPatch" ,<gascity-rig-patch-configuration>
     ,gascity-rig-patch-configuration->toml)
    ("Patches" ,<gascity-patches-configuration>
     ,gascity-patches-configuration->toml)
    ("PackDefaults" ,<gascity-pack-defaults-configuration>
     ,gascity-pack-defaults-configuration->toml)
    ("PackRigDefaults" ,<gascity-pack-rig-defaults-configuration>
     ,gascity-pack-rig-defaults-configuration->toml)
    ("DaemonConfig" ,<gascity-daemon-configuration>
     ,gascity-daemon-configuration->toml)
    ("DoltConfig" ,<gascity-dolt-configuration>
     ,gascity-dolt-configuration->toml)
    ("StorageConfig" ,<gascity-storage-configuration>
     ,gascity-storage-configuration->toml)
    ("StorageClasses" ,<gascity-storage-classes-configuration>
     ,gascity-storage-classes-configuration->toml)
    ("BeadsConfig" ,<gascity-beads-configuration>
     ,gascity-beads-configuration->toml)
    ("SessionConfig" ,<gascity-session-configuration>
     ,gascity-session-configuration->toml)
    ("SessionSleepConfig" ,<gascity-session-sleep-configuration>
     ,gascity-session-sleep-configuration->toml)
    ("UpstreamSpec" ,<gascity-upstream-configuration>
     ,gascity-upstream-configuration->toml)
    ("ModelPricing" ,<gascity-model-pricing-configuration>
     ,gascity-model-pricing-configuration->toml)
    ("Tier" ,<gascity-pricing-tier-configuration>
     ,gascity-pricing-tier-configuration->toml)
    ("PackRequirement" ,<gascity-pack-requirement-configuration>
     ,gascity-pack-requirement-configuration->toml)
    ("PackPatches" ,<gascity-pack-patches-configuration>
     ,gascity-pack-patches-configuration->toml)
    ("PackGlobal" ,<gascity-pack-global-configuration>
     ,gascity-pack-global-configuration->toml)
    ("PackRuntimeEntry" ,<gascity-pack-runtime-entry-configuration>
     ,gascity-pack-runtime-entry-configuration->toml)
    ("PackDoctorEntry" ,<gascity-pack-doctor-entry-configuration>
     ,gascity-pack-doctor-entry-configuration->toml)
    ("ProviderOption" ,<gascity-provider-option-configuration>
     ,gascity-provider-option-configuration->toml)
    ("OptionChoice" ,<gascity-option-choice-configuration>
     ,gascity-option-choice-configuration->toml)
    ("UpstreamEnvBinding" ,<gascity-upstream-env-binding-configuration>
     ,gascity-upstream-env-binding-configuration->toml)
    ("ProgramStatusBinding" ,<gascity-program-status-binding-configuration>
     ,gascity-program-status-binding-configuration->toml)
    ("ContextAdvisory" ,<gascity-context-advisory-configuration>
     ,gascity-context-advisory-configuration->toml)
    ("ContextAdvisoryTier" ,<gascity-context-advisory-tier-configuration>
     ,gascity-context-advisory-tier-configuration->toml)
    ("PoolOverride" ,<gascity-pool-override-configuration>
     ,gascity-pool-override-configuration->toml)
    ("NamedSessionPatch" ,<gascity-named-session-patch-configuration>
     ,gascity-named-session-patch-configuration->toml)
    ("StorageBindingConfig" ,<gascity-storage-binding-configuration>
     ,gascity-storage-binding-configuration->toml)
    ("BeadPolicyConfig" ,<gascity-bead-policy-configuration>
     ,gascity-bead-policy-configuration->toml)
    ("K8sConfig" ,<gascity-k8s-configuration>
     ,gascity-k8s-configuration->toml)
    ("ACPSessionConfig" ,<gascity-acp-session-configuration>
     ,gascity-acp-session-configuration->toml)
    ("PackCommandEntry" ,<gascity-pack-command-entry-configuration>
     ,gascity-pack-command-entry-configuration->toml)
    ("ConvergenceConfig" ,<gascity-convergence-configuration>
     ,gascity-convergence-configuration->toml)
    ("DoctorConfig" ,<gascity-doctor-configuration>
     ,gascity-doctor-configuration->toml)
    ("LocalDoctorCheck" ,<gascity-local-doctor-check-configuration>
     ,gascity-local-doctor-check-configuration->toml)
    ("EventsConfig" ,<gascity-events-configuration>
     ,gascity-events-configuration->toml)
    ("EventsRotationConfig" ,<gascity-events-rotation-configuration>
     ,gascity-events-rotation-configuration->toml)
    ("EventsMirrorConfig" ,<gascity-events-mirror-configuration>
     ,gascity-events-mirror-configuration->toml)
    ("FormulasConfig" ,<gascity-formulas-configuration>
     ,gascity-formulas-configuration->toml)
    ("MaintenanceConfig" ,<gascity-maintenance-configuration>
     ,gascity-maintenance-configuration->toml)
    ("DoltMaintenance" ,<gascity-dolt-maintenance-configuration>
     ,gascity-dolt-maintenance-configuration->toml)
    ("OrdersConfig" ,<gascity-orders-configuration>
     ,gascity-orders-configuration->toml)
    ("OrderOverride" ,<gascity-order-override-configuration>
     ,gascity-order-override-configuration->toml)
    ("OpsConfig" ,<gascity-ops-configuration>
     ,gascity-ops-configuration->toml)
    ("GitHubConfig" ,<gascity-github-configuration>
     ,gascity-github-configuration->toml)
    ("GitHubPRMonitor" ,<gascity-github-pr-monitor-configuration>
     ,gascity-github-pr-monitor-configuration->toml)
    ("GitHubPRMonitorPatch" ,<gascity-github-pr-monitor-patch-configuration>
     ,gascity-github-pr-monitor-patch-configuration->toml)
    ("Service" ,<gascity-service-configuration>
     ,gascity-service-configuration->toml)
    ("ServicePublicationConfig" ,<gascity-service-publication-configuration>
     ,gascity-service-publication-configuration->toml)
    ("ServiceWorkflowConfig" ,<gascity-service-workflow-configuration>
     ,gascity-service-workflow-configuration->toml)
    ("ServiceProcessConfig" ,<gascity-service-process-configuration>
     ,gascity-service-process-configuration->toml)
    ("APIConfig" ,<gascity-api-configuration>
     ,gascity-api-configuration->toml)
    ("ChatSessionsConfig" ,<gascity-chat-sessions-configuration>
     ,gascity-chat-sessions-configuration->toml)
    ("ExtMsgConfig" ,<gascity-extmsg-configuration>
     ,gascity-extmsg-configuration->toml)
    ("ExtMsgDefaultRoute" ,<gascity-extmsg-default-route-configuration>
     ,gascity-extmsg-default-route-configuration->toml)
    ("MailConfig" ,<gascity-mail-configuration>
     ,gascity-mail-configuration->toml)
    ("UsageConfig" ,<gascity-usage-configuration>
     ,gascity-usage-configuration->toml)
    ("Webhook" ,<gascity-webhook-configuration>
     ,gascity-webhook-configuration->toml)
    ("WebhookVerify" ,<gascity-webhook-verify-configuration>
     ,gascity-webhook-verify-configuration->toml)
    ("WebhookRule" ,<gascity-webhook-rule-configuration>
     ,gascity-webhook-rule-configuration->toml)
    ("WebhookPolicyConfig" ,<gascity-webhook-policy-configuration>
     ,gascity-webhook-policy-configuration->toml)
    ("WebhookAllowPublic" ,<gascity-webhook-allow-public-configuration>
     ,gascity-webhook-allow-public-configuration->toml)
    ("WebhookJWTPolicy" ,<gascity-webhook-jwt-policy-configuration>
     ,gascity-webhook-jwt-policy-configuration->toml)
    ("WebhookRateLimitConfig" ,<gascity-webhook-rate-limit-configuration>
     ,gascity-webhook-rate-limit-configuration->toml)
    ("WebhookRateLimitOverride" ,<gascity-webhook-rate-limit-override-configuration>
     ,gascity-webhook-rate-limit-override-configuration->toml)))

;; Record fields that configure the service and own no TOML key, by schema
;; type.  Every other field of a record must be a key of its schema type.
(define %service-only-fields
  '(("City" name directory enabled? genesis? install-packs? register?
     soft-reload? pack files rig-files extra-config extra-toml)))

;; Fields whose TOML key does not follow from their name (see
;; `field-key-candidates'), as (SCHEMA-TYPE (FIELD . KEY) ...).
(define %field-keys
  '(;; The city has both the `[[webhook]]' array and the `[webhooks]' policy
    ;; table.
    ("City" (webhooks . "webhook") (webhook-policy . "webhooks"))
    ("WebhookPolicyConfig" (jwt-policies . "jwt_policy"))))

;; Probe values the schema cannot supply, as (SCHEMA-TYPE (KEY . VALUE) ...):
;; keys whose record validates the value against a rule that is not an `enum'
;; or a `default' of the schema, or against the value of another key.
(define %probe-values
  '(("Rig" ("default_merge_strategy" . "direct"))
    ("RigPatch" ("default_merge_strategy" . "direct"))
    ("StorageBindingConfig" ("auth" . "gasworks")
     ("provider" . "beads-workspace")
     ("url" . "https://beads.example.org"))
    ("ServiceWorkflowConfig" ("contract" . "gc.healthz.v1"))
    ;; Closed sets the schema does not enumerate for these types.
    ("AgentOverride" ("session" . "acp"))
    ("AgentPatch" ("session" . "acp"))
    ("ProviderPatch" ("options_schema_merge" . "replace"))
    ("Service" ("state_root" . ".gc/services/probe"))
    ;; The probe sets `rig', which gc forbids with the scope "city".
    ("Webhook" ("scope" . "rig"))
    ("WebhookVerify" ("scheme" . "github-hmac-sha256")
     ("secret_env" . "GC_WEBHOOK_PROBE")
     ("bearer_env" . "GC_WEBHOOK_PROBE"))))

;; Keys whose record accepts values outside the `enum' of the schema because
;; gc does, as (SCHEMA-TYPE KEY ...).
(define %open-enums
  '(("Agent" "session")))

;; What a field needs in the other fields of its record when it is probed
;; alone, as (SCHEMA-TYPE (FIELD (OTHER . VALUE) ...) ...): a storage binding
;; takes `path' from one provider and everything else from another.
(define %probe-contexts
  '(("StorageBindingConfig"
     (path (provider . "sqlite-beads"))
     (provider (config-ref . "probe"))
     (config-ref (provider . "beads-workspace"))
     (url (provider . "beads-workspace") (config-ref . "probe"))
     (auth (provider . "beads-workspace") (config-ref . "probe")
           (url . "https://beads.example.org")))))

(define (field-context rtd field)
  "Return the alist of other fields and their values that FIELD of the record
type RTD needs when it is probed alone (see `%probe-contexts')."
  (or (assq-ref (type-table %probe-contexts rtd) field) '()))

;; Fields a record refuses next to another of its fields, as (SCHEMA-TYPE
;; FIELD ...).  They stay unset in the full probe record of the type and are
;; probed alone only.
(define %probe-exclusions
  '(("StorageBindingConfig" path)
    ;; A patch targets by `dir' or by `rig'.
    ("AgentPatch" rig)))

;; Fields a record requires next to a field, as (SCHEMA-TYPE (FIELD COMPANION
;; ...) ...); they are set as well when FIELD is probed alone.  The FIELD `*'
;; stands for every field of the type.
(define %probe-companions
  '(("NamedSessionPatch" (* template))
    ("ContextAdvisoryTier" (* message))
    ("GitHubPRMonitor" (* base-branches))
    ("Service" (* name workflow))
    ("ExtMsgDefaultRoute" (* provider agent))
    ("Webhook" (* name verify rules) (rig scope) (scope rig))
    ("WebhookVerify" (scheme secret-env))
    ("WebhookRule" (* event order))
    ("WebhookAllowPublic" (* name source))
    ("WebhookJWTPolicy" (* name issuer audience jwks-url))
    ("WebhookRateLimitOverride" (* name))))

(define (entry-rtd entry) (second entry))
(define (entry-serializer entry) (third entry))
(define (entry-path entry) (if (> (length entry) 3) (fourth entry) '()))


;;;
;;; The schemas.
;;;

(define %schema-directory
  (string-append (or (getenv "abs_top_srcdir") (getcwd))
                 "/docs/reference/schema/"))

(define (schema-definitions file)
  "Return the `$defs' of the JSON schema FILE, an alist of type name to
definition."
  (assoc-ref (call-with-input-file (string-append %schema-directory file)
               json->scm)
             "$defs"))

;; The types of both schemas.  A type that both define (`Agent', `Import',
;; ...) must be the same in both; that is asserted below.
(define %city-definitions (schema-definitions "city-schema.json"))
(define %pack-definitions (schema-definitions "pack-schema.json"))

(define %definitions
  (sort (append %city-definitions
                (remove (lambda (definition)
                          (assoc (car definition) %city-definitions))
                        %pack-definitions))
        (lambda (a b) (string<? (car a) (car b)))))

(define (type-properties type)
  "Return the properties of the schema type TYPE, an alist of TOML key to
property schema."
  (or (assoc-ref (or (assoc-ref %definitions type) '()) "properties") '()))

(define (type-keys type)
  (map car (type-properties type)))

(define (reference-type schema)
  "Return the name of the type the property SCHEMA refers to, or #f."
  (and=> (assoc-ref schema "$ref")
         (lambda (reference)
           (substring reference (+ 1 (string-rindex reference #\/))))))


;;;
;;; Fields and keys.
;;;

(define (record-fields rtd)
  "Return the fields of the record type RTD the user sets: all but the
`%location' that `define-configuration' adds."
  (delq '%location (record-type-fields rtd)))

(define (field-key-candidates field)
  "Return the TOML keys the record field FIELD, a symbol, may stand for, most
likely first: the name with a trailing `?' dropped and `-' turned into `_';
its singular, for the array tables Gas City spells in the singular (`agents'
is `[[agent]]'); and the name with a leading `_' (`replace?' is `_replace')."
  (let* ((name (symbol->string field))
         (name (if (string-suffix? "?" name) (string-drop-right name 1) name))
         (key (string-map (lambda (c) (if (char=? c #\-) #\_ c)) name)))
    (append (list key)
            (if (string-suffix? "s" key) (list (string-drop-right key 1)) '())
            (list (string-append "_" key)))))

(define (field-key type field)
  "Return the key of the schema type TYPE that the record field FIELD stands
for, or #f."
  (let ((keys (type-keys type)))
    (or (assq-ref (or (assoc-ref %field-keys type) '()) field)
        (find (lambda (candidate) (member candidate keys))
              (field-key-candidates field)))))

(define (key-field type key)
  "Return the field of the record of the schema type TYPE that stands for KEY,
or #f."
  (find (lambda (field) (equal? (field-key type field) key))
        (record-fields (entry-rtd (assoc type %records)))))

(define (pending-keys type)
  (match (assoc-ref %pending type)
    ((? list? keys) keys)
    (_ '())))


;;;
;;; The serialization probe.
;;;

;; Fields are probed one at a time, set to a value built from the schema of
;; their key, so that two fields emitted under each other's key are caught.

(define (probe-value schema depth)
  "Return a value for a record field whose key has the property SCHEMA, or
#f when there is none: for a string the first value of its `enum', else its
`default', else \"probe\"; for an array one value of its items.  DEPTH bounds
the nesting of probe records."
  (match (assoc-ref schema "type")
    ("string"
     (match (assoc-ref schema "enum")
       ((? vector? choices) (vector-ref choices 0))
       (_ (match (assoc-ref schema "default")
            ((? string? default) default)
            (_ "probe")))))
    ("boolean" #t)
    ("integer" 7)
    ("number" 1.5)
    ("array"
     (and=> (probe-value (assoc-ref schema "items") depth) list))
    ("object"
     (match (assoc-ref schema "additionalProperties")
       ((? pair? value)
        (and=> (probe-value value depth)
               (lambda (value) (list (cons "probe" value)))))
       (_ (list (cons "probe" "probe")))))
    (_
     (and=> (reference-type schema)
            (lambda (type) (probe-record type depth))))))

(define (record-types rtd)
  "Return the schema types mapped to the record type RTD."
  (filter-map (lambda (entry) (and (eq? (entry-rtd entry) rtd) (car entry)))
              %records))

(define (type-table table rtd)
  "Return the entries that TABLE, an alist keyed by schema type, has for the
schema types of the record type RTD."
  (append-map (lambda (type) (or (assoc-ref table type) '()))
              (record-types rtd)))

(define (field-probe-value rtd field depth)
  "Return the probe value of FIELD, a field of the record type RTD, or `unset'
when FIELD stands for no key.  A record mapped to several schema types (the
pack record) takes the value from the type that has the key."
  (or (any (lambda (type)
             (and=> (field-key type field)
                    (lambda (key)
                      (or (assoc-ref (or (assoc-ref %probe-values type) '())
                                     key)
                          (match (probe-value
                                  (assoc-ref (type-properties type) key)
                                  (- depth 1))
                            ("probe" (probe-string rtd field))
                            (value value))))))
           (record-types rtd))
      'unset))

;; The strings tried, in order, for a string key that has neither an `enum'
;; nor a `default' in the schema: a word, and a duration for the keys gc
;; parses as one.
(define %probe-strings
  '("probe" "5m" "2026-01-01"))

(define %probe-string-cache (make-hash-table))

(define (probe-string rtd field)
  "Return the first of `%probe-strings' that the serializer of the record
type RTD accepts for FIELD when FIELD is set alone (with the fields it
requires), or \"probe\" when it accepts none."
  (let ((key (cons rtd field)))
    (or (hash-ref %probe-string-cache key)
        (let* ((_ ;; Two fields may require each other: answer the inner
                  ;; lookup with the plain word instead of recursing.
                (hash-set! %probe-string-cache key "probe"))
               (entry (find (lambda (entry) (eq? (entry-rtd entry) rtd))
                            %records))
               (companions (field-companions rtd field))
               (accepted?
                (lambda (candidate)
                  (guard (condition (#t #f))
                    ((entry-serializer entry)
                     (apply (record-constructor rtd)
                            (map (lambda (other)
                                   (cond ((eq? other field) candidate)
                                         ((assq other
                                                (field-context rtd field))
                                          => cdr)
                                         ((memq other companions)
                                          (field-probe-value rtd other 2))
                                         (else 'unset)))
                                 (record-type-fields rtd))))
                    #t)))
               (string (or (find accepted? %probe-strings) "probe")))
          (hash-set! %probe-string-cache key string)
          string))))

(define* (probe-record-with rtd fields depth #:optional (values '()))
  "Return a record of type RTD with FIELDS set to their probe values and every
other field `unset'.  VALUES, an alist of field to value, takes precedence
over the probe values."
  (apply (record-constructor rtd)
         (map (lambda (field)
                (cond ((assq field values) => cdr)
                      ((memq field fields)
                       (field-probe-value rtd field depth))
                      (else 'unset)))
              (record-type-fields rtd))))

(define (probe-record type depth)
  "Return the full probe record of the schema type TYPE, with every field set
that the record does not refuse next to another (see `%probe-exclusions'), or
#f when TYPE has no record or DEPTH is exhausted."
  (let ((entry (assoc type %records)))
    (and entry
         (> depth 0)
         (let ((rtd (entry-rtd entry)))
           (probe-record-with rtd
                              (lset-difference
                               eq? (record-fields rtd)
                               (type-table %probe-exclusions rtd))
                              depth)))))

(define (node-key node)
  (cond ((toml-field? node) (toml-field-key node))
        ((toml-table? node) (toml-table-key node))
        ((toml-array-of-tables? node) (toml-array-of-tables-key node))
        (else #f)))

(define (nodes-at nodes path)
  "Return the nodes of the table at PATH, a list of table keys, below NODES."
  (if (null? path)
      nodes
      (let ((table (find (lambda (node)
                           (and (toml-table? node)
                                (equal? (toml-table-key node) (car path))))
                         nodes)))
        (if table
            (nodes-at (toml-table-nodes table) (cdr path))
            '()))))

(define (emitted-keys entry record)
  "Return the keys that the serializer of ENTRY, an entry of `%records', emits
for RECORD in the table of the schema type of ENTRY.  A required field left
`unset' is not a key."
  (filter-map (lambda (node)
                (and (not (and (toml-field? node)
                               (toml-unset? (toml-field-value node))))
                     (node-key node)))
              (nodes-at ((entry-serializer entry) record)
                        (entry-path entry))))

(define %required-fields-cache (make-hash-table))

(define (configuration-fields rtd)
  "Return the `…-fields' list of the record type RTD when it is defined with
`define-configuration', or #f."
  (let* ((name (symbol->string (record-type-name rtd)))
         (variable (module-variable
                    (current-module)
                    (string->symbol
                     (string-append
                      (substring name 1 (- (string-length name) 1))
                      "-fields")))))
    (and variable (variable-ref variable))))

(define (required-fields rtd)
  "Return the fields of the record type RTD that have no default: for a
record of `define-configuration', the fields without a default whose type is
not a `maybe-' type; for one of `define-record-type*', what the constructor
of RTD says is missing when it is given no field."
  (or (hashq-ref %required-fields-cache rtd)
      (let* ((name (symbol->string (record-type-name rtd)))
             (constructor (string->symbol
                           (substring name 1 (- (string-length name) 1))))
             (fields
              (or
               (and=> (configuration-fields rtd)
                      (lambda (fields)
                        (filter-map
                         (lambda (field)
                           (and (not (string-prefix?
                                      "maybe-"
                                      (symbol->string
                                       (configuration-field-type field))))
                                (guard (condition (#t #t))
                                  ((configuration-field-default-value-thunk
                                    field))
                                  #f)
                                (configuration-field-name field)))
                         fields)))
              (catch 'syntax-error
                (lambda ()
                  (eval (list constructor) (current-module))
                  '())
                (lambda (key who message . rest)
                  (let ((start (string-index message #\()))
                    (if (and start
                             (string-prefix? "missing field initializers"
                                             message))
                        (call-with-input-string (substring message start)
                          read)
                        '())))))))
        (hashq-set! %required-fields-cache rtd fields)
        fields)))

(define (field-companions rtd field)
  "Return the fields that the record type RTD requires next to FIELD: those
without a default, and those of `%probe-companions'."
  (let ((table (type-table %probe-companions rtd)))
    (delq field
          (delete-duplicates
           (append (required-fields rtd)
                   (or (assq-ref table '*) '())
                   (or (assq-ref table field) '()))))))

(define (field-emitted-keys type field)
  "Return the keys of the schema type TYPE that its record emits because
FIELD is set: those of a record with only FIELD (and the fields it requires)
set, less those of the same record without FIELD.  A serializer that raises
yields the pseudo key `error'."
  (let* ((entry (assoc type %records))
         (rtd (entry-rtd entry))
         (companions (field-companions rtd field)))
    (guard (condition (#t '(error)))
      (lset-difference
       equal?
       (emitted-keys entry (probe-record-with rtd (cons field companions) 6
                                              (field-context rtd field)))
       ;; Where the fields require each other the record without FIELD does
       ;; not serialize; the keys of the other fields stand in for it.
       (guard (condition (#t (filter-map
                              (lambda (companion)
                                (any (lambda (type)
                                       (field-key type companion))
                                     (record-types rtd)))
                              (append companions
                                      (map car (field-context rtd field))))))
         (emitted-keys entry (probe-record-with rtd companions 6
                                                (field-context rtd field))))))))

;; What an enum value needs in the other fields of its record to be valid,
;; as (SCHEMA-TYPE (KEY VALUE (FIELD . FIELD-VALUE) ...) ...).  FIELD-VALUE
;; is a value, `unset', or `probe' for the probe value of FIELD.
(define %enum-value-contexts
  '(("Rig" ("namespace" "exclusive" (federation . "rig")))
    ("Agent" ("prompt_mode" "flag" (prompt-flag . "--prompt")))
    ("Service" ("kind" "proxy_process" (process . probe)))
    ("Webhook" ("scope" "city" (rig . unset)))))

(define (field-accepts? type field value)
  "Return #t if the serializer of the record of the schema type TYPE accepts
VALUE for FIELD, set alone with the fields it requires (see
`%probe-companions' and `%enum-value-contexts')."
  (let* ((entry (assoc type %records))
         (rtd (entry-rtd entry))
         (context (or (any (match-lambda
                             ((key choice . context)
                              (and (equal? key (field-key type field))
                                   (equal? choice value)
                                   context)))
                           (or (assoc-ref %enum-value-contexts type) '()))
                      '())))
    (guard (condition (#t #f))
      ((entry-serializer entry)
       (probe-record-with
        rtd (field-companions rtd field) 6
        (cons (cons field value)
              (append
               (field-context rtd field)
               (map (match-lambda
                      ((other . 'probe)
                       (cons other (field-probe-value rtd other 6)))
                      (pair pair))
                    context)))))
      #t)))

(define (key-enum type key)
  "Return the `enum' of KEY of the schema type TYPE as a list of strings, the
symbol `list' consed onto the `enum' of its items when KEY is an array of
enumerated strings, or #f."
  (let ((schema (assoc-ref (type-properties type) key)))
    (match (assoc-ref schema "enum")
      ((? vector? choices) (vector->list choices))
      (_ (match (assoc-ref (or (assoc-ref schema "items") '()) "enum")
           ((? vector? choices) (cons 'list (vector->list choices)))
           (_ #f))))))

(define (type-fields type)
  "Return the fields of the record of the schema type TYPE that stand for a
key of TYPE."
  (filter (lambda (field) (field-key type field))
          (record-fields (entry-rtd (assoc type %records)))))

(define (serialized-keys type)
  "Return the keys of the schema type TYPE that the serializer of its record
emits when the field of the key is set.  A key that no field stands for (the
`[pack]' table, whose keys are fields of the pack record) is serialized when
the full probe record emits it."
  (let* ((entry (assoc type %records))
         (inlined (guard (condition (#t '()))
                    (emitted-keys entry (probe-record type 6)))))
    (append
     (filter-map (lambda (field)
                   (let ((key (field-key type field)))
                     (and (member key (field-emitted-keys type field))
                          key)))
                 (type-fields type))
     (filter (lambda (key)
               (and (not (key-field type key))
                    (member key inlined)))
             (type-keys type)))))


;;;
;;; Schema coverage.
;;;

(test-group "schemas"
  (test-assert "both schemas define types"
    (and (pair? %city-definitions) (pair? %pack-definitions)))

  (test-equal "a type both schemas define is the same in both"
    '()
    (filter-map (lambda (definition)
                  (match (assoc (car definition) %city-definitions)
                    (#f #f)
                    (other (and (not (equal? other definition))
                                (car definition)))))
                %pack-definitions)))

(test-group "the worklist and the record table are consistent"
  (test-equal "every record is mapped to a schema type"
    '()
    (remove (lambda (type) (assoc type %definitions))
            (map car %records)))

  (test-equal "every pending type is a schema type"
    '()
    (remove (lambda (type) (assoc type %definitions))
            (map car %pending)))

  (test-equal "every pending key is a key of its schema type"
    '()
    (append-map (lambda (type)
                  (map (lambda (key) (string-append type "." key))
                       (remove (lambda (key) (member key (type-keys type)))
                               (pending-keys type))))
                (map car %pending)))

  (test-equal "a type pending as a whole has no record"
    '()
    (filter (lambda (type)
              (and (eq? 'all (assoc-ref %pending type))
                   (assoc type %records)))
            (map car %pending)))

  (test-equal "every schema type has a record or is pending as a whole"
    '()
    (remove (lambda (type)
              (or (assoc type %records)
                  (eq? 'all (assoc-ref %pending type))))
            (map car %definitions))))

(test-group "schema coverage"
  (for-each
   (lambda (type)
     (let ((keys (type-keys type))
           (serialized (serialized-keys type))
           (pending (pending-keys type)))
       (test-equal (string-append type ": every key is serialized or pending")
         '()
         (remove (lambda (key)
                   (or (member key serialized) (member key pending)))
                 keys))

       (test-equal (string-append type ": no pending key is serialized")
         '()
         (filter (lambda (key)
                   (or (member key serialized) (key-field type key)))
                 pending))

       (test-equal (string-append type ": the field of a key serializes it")
         '()
         (filter (lambda (key)
                   (and (key-field type key)
                        (not (member key serialized))))
                 keys))

       ;; The value sets are the schema's: this fails when gc gains or drops
       ;; an enum value and a record still validates against the old set.
       (test-equal (string-append type ": every enum value is accepted")
         '()
         (append-map
          (lambda (field)
            (match (key-enum type (field-key type field))
              (#f '())
              (('list . choices)
               (filter-map (lambda (choice)
                             (and (not (field-accepts? type field
                                                       (list choice)))
                                  (cons field choice)))
                           choices))
              (choices
               (filter-map (lambda (choice)
                             (and (not (field-accepts? type field choice))
                                  (cons field choice)))
                           choices))))
          (type-fields type)))

       (test-equal (string-append type
                                  ": a value outside an enum is rejected")
         '()
         (filter (lambda (field)
                   (match (key-enum type (field-key type field))
                     (#f #f)
                     (('list . _)
                      (field-accepts? type field '("no-such-value")))
                     (_
                      (and (not (member (field-key type field)
                                        (or (assoc-ref %open-enums type)
                                            '())))
                           (field-accepts? type field "no-such-value")))))
                 (type-fields type)))

       (test-equal (string-append type
                                  ": a field set alone emits its key only")
         '()
         (filter-map (lambda (field)
                       (let ((emitted (field-emitted-keys type field)))
                         (and (not (equal? emitted
                                           (list (field-key type field))))
                              (cons field emitted))))
                     (type-fields type)))))
   (map car %records))

  ;; A record mapped to several schema types (the pack record) takes its
  ;; fields from any of them.
  (for-each
   (lambda (rtd)
     (let ((types (record-types rtd)))
       (test-equal (string-append (string-join types "/")
                                  ": no field outside the schema")
         '()
         (remove (lambda (field)
                   (any (lambda (type)
                          (or (field-key type field)
                              (memq field
                                    (or (assoc-ref %service-only-fields type)
                                        '()))))
                        types))
                 (record-fields rtd)))))
   (delete-duplicates (map entry-rtd %records) eq?)))


;;;
;;; Field conventions on the records.
;;;

(test-group "tri-state fields"
  (test-equal "a record with every field unset emits nothing"
    ""
    (render-nodes
     (gascity-daemon-configuration->toml (gascity-daemon-configuration))))

  (test-equal "a tri-state field set to #t emits true"
    "formula_v2 = true\n"
    (render-nodes
     (gascity-daemon-configuration->toml
      (gascity-daemon-configuration (formula-v2 #t)))))

  (test-equal "a tri-state field set to #f emits false, not nothing"
    "formula_v2 = false\n"
    (render-nodes
     (gascity-daemon-configuration->toml
      (gascity-daemon-configuration (formula-v2 #f)))))

  (test-equal "an explicit auto_restart_on_drift=false emits false"
    "auto_restart_on_drift = false\n"
    (render-nodes
     (gascity-daemon-configuration->toml
      (gascity-daemon-configuration (auto-restart-on-drift? #f)))))

  (test-equal "an explicit event_hooks=false emits false"
    "event_hooks = false\n"
    (render-nodes
     (gascity-beads-configuration->toml
      (gascity-beads-configuration (event-hooks? #f)))))

  (test-equal "an explicit attach=true emits true"
    "name = \"mayor\"\nattach = true\n"
    (render-nodes
     (gascity-agent-configuration->toml
      (gascity-agent-configuration (name "mayor") (attach? #t))))))

(test-group "secrets"
  (test-equal "an api_key is emitted verbatim as a `$VAR' reference"
    "api_key = \"$AWS_BEDROCK_KEY\"\n"
    (render-nodes
     (gascity-upstream-configuration->toml
      (gascity-upstream-configuration (api-key "$AWS_BEDROCK_KEY")))))

  (test-assert "the nodes of a record with a `$VAR' reference pass the guard"
    (gascity-sanitize-and-validate
     (gascity-upstream-configuration->toml
      (gascity-upstream-configuration (api-key "$AWS_BEDROCK_KEY")))))

  (test-assert "the nodes of a record with a literal credential are rejected"
    (raises? (gascity-sanitize-and-validate
              (gascity-upstream-configuration->toml
               (gascity-upstream-configuration
                (api-key "sk-ant-api03-0123456789abcdefghij"))))))

  (test-assert "an env-var-name field is a plain string, not a secret"
    (gascity-sanitize-and-validate
     (gascity-upstream-configuration->toml
      (gascity-upstream-configuration (api-key-env "AWS_BEDROCK_KEY"))))))

(test-group "gexp-valued strings"
  (test-equal "a gexp command is spliced between the quotes"
    "start_command = \"spliced\"\n"
    (render-nodes
     (gascity-workspace-configuration->toml
      (gascity-workspace-configuration
       (start-command #~(string-append "spl" "iced"))))))

  (test-equal "a plain string command is emitted as written"
    "start_command = \"claude\"\n"
    (render-nodes
     (gascity-workspace-configuration->toml
      (gascity-workspace-configuration (start-command "claude")))))

  (test-equal "gexp script and fix paths are spliced between the quotes"
    (string-append "name = \"check\"\n"
                   "script = \"/gnu/store/abc-check\"\n"
                   "fix = \"/gnu/store/abc-fix\"\n")
    (render-nodes
     (gascity-pack-doctor-entry-configuration->toml
      (gascity-pack-doctor-entry-configuration
       (name "check")
       (script #~(string-append "/gnu/store/" "abc-check"))
       (fix #~(string-append "/gnu/store/" "abc-fix")))))))

;;;
;;; The nested records: golden TOML and validation.
;;;

(define (lines . lines)
  "Return LINES joined into a text, each terminated by a newline."
  (string-concatenate (map (lambda (line) (string-append line "\n")) lines)))

(define-syntax-rule (error-message expression)
  "Return the message EXPRESSION raises as a `formatted-message', the symbol
`other-error' when it raises anything else, and #f when it raises nothing."
  (call-with-error-message (lambda () expression)
                           #:other-error 'other-error))

(define (message-names? message . parts)
  "Return #t if MESSAGE is a string that contains every string of PARTS."
  (and (string? message)
       (every (lambda (part) (string-contains message part)) parts)))

(define-syntax-rule (missing-field? expression)
  "Return #t if EXPRESSION, a quoted record construction, is refused for
lack of a required field."
  (raises? (eval expression (current-module))))

(test-group "records with every field unset emit nothing"
  (for-each
   (lambda (entry)
     (test-equal (car entry) '() (cdr entry)))
   `(("context advisory"
      . ,(gascity-context-advisory-configuration->toml
          (gascity-context-advisory-configuration)))
     ("pool override"
      . ,(gascity-pool-override-configuration->toml
          (gascity-pool-override-configuration)))
     ("upstream env binding"
      . ,(gascity-upstream-env-binding-configuration->toml
          (gascity-upstream-env-binding-configuration)))
     ("program status binding"
      . ,(gascity-program-status-binding-configuration->toml
          (gascity-program-status-binding-configuration)))
     ("bead policy"
      . ,(gascity-bead-policy-configuration->toml
          (gascity-bead-policy-configuration)))
     ("k8s"
      . ,(gascity-k8s-configuration->toml (gascity-k8s-configuration)))
     ("acp session"
      . ,(gascity-acp-session-configuration->toml
          (gascity-acp-session-configuration)))
     ;; A nested record that emits nothing emits no table header either.
     ("session with empty k8s and acp tables"
      . ,(gascity-session-configuration->toml
          (gascity-session-configuration
           (k8s (gascity-k8s-configuration))
           (acp (gascity-acp-session-configuration)))))
     ("storage, beads, patches"
      . ,(append
          (gascity-storage-configuration->toml
           (gascity-storage-configuration))
          (gascity-beads-configuration->toml (gascity-beads-configuration))
          (gascity-patches-configuration->toml
           (gascity-patches-configuration)))))))

(test-group "context advisory"
  (test-equal "a fully populated advisory"
    (lines "enabled = true"
           "window_tokens = 200000"
           ""
           "[[tiers]]"
           "threshold = 70"
           "message = \"Context is {{.Pct}}% full.\""
           ""
           "[[tiers]]"
           "threshold = 90"
           "message = \"Hand off now.\""
           "enabled = false")
    (render-nodes
     (gascity-context-advisory-configuration->toml
      (gascity-context-advisory-configuration
       (enabled? #t)
       (window-tokens 200000)
       (tiers (list (gascity-context-advisory-tier-configuration
                     (threshold 70)
                     (message "Context is {{.Pct}}% full."))
                    (gascity-context-advisory-tier-configuration
                     (threshold 90)
                     (message "Hand off now.")
                     (enabled? #f))))))))

  (test-equal "enabled #f is emitted and an empty tier list clears the tiers"
    (lines "enabled = false"
           "tiers = []")
    (render-nodes
     (gascity-context-advisory-configuration->toml
      (gascity-context-advisory-configuration (enabled? #f) (tiers '())))))

  (test-equal "it is a table of an agent, after the fields of the agent"
    (lines "name = \"mayor\""
           "provider = \"claude\""
           "upstream = \"bedrock\""
           ""
           "[context_advisory]"
           "window_tokens = 1000000")
    (render-nodes
     (gascity-agent-configuration->toml
      (gascity-agent-configuration
       (name "mayor")
       (provider "claude")
       (context-advisory
        (gascity-context-advisory-configuration (window-tokens 1000000)))
       (upstream "bedrock")))))

  (test-equal "it is a table of the agent defaults"
    (lines "provider = \"claude\""
           ""
           "[context_advisory]"
           "enabled = true")
    (render-nodes
     (gascity-agent-defaults-configuration->toml
      (gascity-agent-defaults-configuration
       (context-advisory
        (gascity-context-advisory-configuration (enabled? #t)))
       (provider "claude")))))

  (test-assert "a tier requires a threshold"
    (missing-field? '(gascity-context-advisory-tier-configuration
                      (message "m"))))

  (test-assert "a tier requires a message"
    (missing-field? '(gascity-context-advisory-tier-configuration
                      (threshold 50))))

  (test-assert "a threshold above 100 is rejected"
    (message-names?
     (error-message
      (gascity-context-advisory-tier-configuration->toml
       (gascity-context-advisory-tier-configuration
        (threshold 101) (message "m"))))
     "gascity-context-advisory-tier-configuration" "threshold" "0 to 100"))

  (test-assert "a blank message is rejected"
    (message-names?
     (error-message
      (gascity-context-advisory-tier-configuration->toml
       (gascity-context-advisory-tier-configuration
        (threshold 50) (message "  "))))
     "gascity-context-advisory-tier-configuration" "message"))

  (test-assert "a negative window is rejected"
    (message-names?
     (error-message
      (gascity-context-advisory-configuration->toml
       (gascity-context-advisory-configuration (window-tokens -1))))
     "gascity-context-advisory-configuration" "window_tokens"))

  (test-assert "thresholds that do not ascend are rejected"
    (message-names?
     (error-message
      (gascity-context-advisory-configuration->toml
       (gascity-context-advisory-configuration
        (tiers (list (gascity-context-advisory-tier-configuration
                      (threshold 90) (message "a"))
                     (gascity-context-advisory-tier-configuration
                      (threshold 90) (message "b")))))))
     "gascity-context-advisory-configuration" "tiers" "ascend")))

(test-group "pool override"
  (test-equal "a fully populated pool override, with a gexp command"
    (lines "min = 1"
           "max = 4"
           "check = \"/gnu/store/abc-check\""
           "drain_timeout = \"5m\""
           "on_death = \"echo dead\""
           "on_boot = \"echo boot\"")
    (render-nodes
     (gascity-pool-override-configuration->toml
      (gascity-pool-override-configuration
       (min 1)
       (max 4)
       (check #~(string-append "/gnu/store/" "abc-check"))
       (drain-timeout "5m")
       (on-death "echo dead")
       (on-boot "echo boot")))))

  (test-equal "it is a table of an agent override, with its context advisory"
    (lines "agent = \"polecat\""
           "suspended = false"
           "env = { A = \"b\" }"
           "provider = \"codex\""
           "upstream = \"x\""
           ""
           "[pool]"
           "min = 0"
           "max = -1"
           ""
           "[context_advisory]"
           "enabled = false")
    (render-nodes
     (gascity-agent-override-configuration->toml
      (gascity-agent-override-configuration
       (agent "polecat")
       (suspended? #f)
       (pool (gascity-pool-override-configuration (min 0) (max -1)))
       (env '(("A" . "b")))
       (provider "codex")
       (context-advisory
        (gascity-context-advisory-configuration (enabled? #f)))
       (upstream "x")))))

  (test-assert "a negative minimum is rejected"
    (message-names?
     (error-message
      (gascity-pool-override-configuration->toml
       (gascity-pool-override-configuration (min -1))))
     "gascity-pool-override-configuration" "min" "at least 0")))

(test-group "provider options, upstream binding and program status"
  (test-equal "a provider with every nested table"
    (lines "command = \"claude\""
           "permission_modes = { plan = \"--permission-mode plan\" }"
           "option_defaults = { model = \"opus\" }"
           "title_model = \"haiku\""
           ""
           "[upstream_env]"
           "base_url = \"ANTHROPIC_BASE_URL\""
           "api_key = \"ANTHROPIC_API_KEY\""
           "auth_token = \"ANTHROPIC_AUTH_TOKEN\""
           ""
           "[program_status]"
           "protocol = \"osc7501\""
           "app = \"pi\""
           "relay = true"
           "hold_mid_turn = false"
           "decide_startup = true"
           "decide_settle = false"
           "env = { PI_PROGRAM_STATUS = \"1\" }"
           ""
           "[[options_schema]]"
           "key = \"model\""
           "label = \"Model\""
           "type = \"select\""
           "default = \"opus\""
           "flag_template = [\"--model\", \"{{value}}\"]"
           ""
           "[[options_schema.choices]]"
           "value = \"opus\""
           "label = \"Opus\""
           "flag_args = [\"--model\", \"opus\"]"
           "flag_aliases = [[\"-m\", \"opus\"], [\"--model=opus\"]]"
           ""
           "[[options_schema.choices]]"
           "value = \"sonnet\""
           ""
           "[[options_schema]]"
           "key = \"effort\""
           "omit = true")
    (render-nodes
     (gascity-provider-configuration->toml
      (gascity-provider-configuration
       (command "claude")
       (permission-modes '(("plan" . "--permission-mode plan")))
       (option-defaults '(("model" . "opus")))
       (options-schema
        (list (gascity-provider-option-configuration
               (key "model")
               (label "Model")
               (type "select")
               (default "opus")
               (choices
                (list (gascity-option-choice-configuration
                       (value "opus")
                       (label "Opus")
                       (flag-args '("--model" "opus"))
                       (flag-aliases '(("-m" "opus") ("--model=opus"))))
                      (gascity-option-choice-configuration
                       (value "sonnet"))))
               (flag-template '("--model" "{{value}}")))
              (gascity-provider-option-configuration
               (key "effort")
               (omit? #t))))
       (upstream-env
        (gascity-upstream-env-binding-configuration
         (base-url "ANTHROPIC_BASE_URL")
         (api-key "ANTHROPIC_API_KEY")
         (auth-token "ANTHROPIC_AUTH_TOKEN")))
       (program-status
        (gascity-program-status-binding-configuration
         (protocol "osc7501")
         (app "pi")
         (relay? #t)
         (hold-mid-turn? #f)
         (decide-startup? #t)
         (decide-settle? #f)
         (env '(("PI_PROGRAM_STATUS" . "1")))))
       (title-model "haiku")))))

  (test-assert "an option requires a key"
    (missing-field? '(gascity-provider-option-configuration (label "Model"))))

  (test-assert "a choice requires a value"
    (missing-field? '(gascity-option-choice-configuration (label "Opus"))))

  (test-assert "the env var names of an upstream binding pass the secret guard"
    (gascity-sanitize-and-validate
     (gascity-upstream-env-binding-configuration->toml
      (gascity-upstream-env-binding-configuration
       (api-key "ANTHROPIC_API_KEY")))))

  (test-assert "an unknown protocol is rejected"
    (message-names?
     (error-message
      (gascity-program-status-binding-configuration->toml
       (gascity-program-status-binding-configuration (protocol "osc7500"))))
     "gascity-program-status-binding-configuration" "protocol"
     "\"osc7501\", \"none\""))

  (test-assert "an env key gc reserves is rejected"
    (message-names?
     (error-message
      (gascity-program-status-binding-configuration->toml
       (gascity-program-status-binding-configuration
        (env '(("GC_HOME" . "/tmp"))))))
     "gascity-program-status-binding-configuration" "env" "GC_HOME"))

  (test-assert "an env key that is not a variable name is rejected"
    (message-names?
     (error-message
      (gascity-program-status-binding-configuration->toml
       (gascity-program-status-binding-configuration
        (env '(("1ST-VAR" . "x"))))))
     "gascity-program-status-binding-configuration" "env" "1ST-VAR"))

  (test-assert "an unknown options_schema_merge is rejected"
    (message-names?
     (error-message
      (gascity-provider-configuration->toml
       (gascity-provider-configuration (options-schema-merge "bykey"))))
     "gascity-provider-configuration" "options_schema_merge"
     "\"replace\", \"by_key\""))

  (test-assert "a negative ready_delay_ms is rejected"
    (message-names?
     (error-message
      (gascity-provider-configuration->toml
       (gascity-provider-configuration (ready-delay-ms -5))))
     "gascity-provider-configuration" "ready_delay_ms")))

(test-group "patches"
  (test-equal "agent, named-session and rig patches, in that order"
    (lines "[[agent]]"
           "name = \"polecat\""
           ""
           "[agent.pool]"
           "max = 0"
           ""
           "[agent.context_advisory]"
           "enabled = false"
           "tiers = []"
           ""
           "[[named_session]]"
           "dir = \"rig-a\""
           "name = \"mayor\""
           "template = \"mayor\""
           "mode = \"always\""
           ""
           "[[named_session]]"
           "template = \"witness\""
           "mode = \"on_demand\""
           ""
           "[[rigs]]"
           "name = \"app\""
           "default_merge_strategy = \"\""
           "beads_proxied_idle_timeout = \"2h\"")
    (render-nodes
     (gascity-patches-configuration->toml
      (gascity-patches-configuration
       (agents
        (list (gascity-agent-patch-configuration
               (name "polecat")
               (pool (gascity-pool-override-configuration (max 0)))
               (context-advisory
                (gascity-context-advisory-configuration
                 (enabled? #f)
                 (tiers '()))))))
       (named-sessions
        (list (gascity-named-session-patch-configuration
               (dir "rig-a")
               (name "mayor")
               (template "mayor")
               (mode "always"))
              (gascity-named-session-patch-configuration
               (template "witness")
               (mode "on_demand"))))
       (rigs
        (list (gascity-rig-patch-configuration
               (name "app")
               (default-merge-strategy "")
               (beads-proxied-idle-timeout "2h"))))))))

  (test-assert "a named-session patch needs a name or a template"
    (message-names?
     (error-message
      (gascity-named-session-patch-configuration->toml
       (gascity-named-session-patch-configuration (dir "rig-a"))))
     "gascity-named-session-patch-configuration" "name" "template"))

  (test-assert "an unknown named-session mode is rejected"
    (message-names?
     (error-message
      (gascity-named-session-patch-configuration->toml
       (gascity-named-session-patch-configuration
        (name "mayor") (mode "sometimes"))))
     "gascity-named-session-patch-configuration" "mode"
     "\"on_demand\", \"always\""))

  (test-assert "an unknown merge strategy of a rig patch is rejected"
    (message-names?
     (error-message
      (gascity-rig-patch-configuration->toml
       (gascity-rig-patch-configuration
        (name "app") (default-merge-strategy "squash"))))
     "gascity-rig-patch-configuration" "default_merge_strategy"
     "\"direct\", \"mr\", \"local\"")))

(test-group "rig"
  (test-equal "the merge strategy, federation and proxy timeout of a rig"
    (lines "name = \"app\""
           "default_branch = \"main\""
           "default_merge_strategy = \"mr\""
           "suspended = false"
           "federation = \"rig\""
           "namespace = \"exclusive\""
           "dolt_port = \"3307\""
           "beads_proxied_idle_timeout = \"0\"")
    (render-nodes
     (gascity-rig-configuration->toml
      (gascity-rig-configuration
       (name "app")
       (default-branch "main")
       (default-merge-strategy "mr")
       (suspended? #f)
       (federation "rig")
       (namespace "exclusive")
       (dolt-port "3307")
       (beads-proxied-idle-timeout "0")))))

  (test-assert "an unknown federation is rejected"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml
       (gascity-rig-configuration (name "app") (federation "town"))))
     "gascity-rig-configuration" "federation" "\"city\", \"rig\""))

  (test-assert "an unknown namespace is rejected"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml
       (gascity-rig-configuration
        (name "app") (federation "rig") (namespace "private"))))
     "gascity-rig-configuration" "namespace" "\"shared\", \"exclusive\""))

  (test-assert "an exclusive namespace requires rig federation"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml
       (gascity-rig-configuration (name "app") (namespace "exclusive"))))
     "gascity-rig-configuration" "namespace" "federation"))

  (test-assert "an unknown merge strategy is rejected"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml
       (gascity-rig-configuration
        (name "app") (default-merge-strategy "squash"))))
     "gascity-rig-configuration" "default_merge_strategy")))

(test-group "daemon"
  (test-equal "the reconciler, work ladder and drift escalation keys"
    (lines "drift_drain_timeout = \"2m\""
           "drift_deferral_escalate_after = \"1h\""
           "observe_paths = [\"/srv\"]"
           "nudge_dispatcher = \"supervisor\""
           "session_reconciler = \"v2\""
           "work_ladder = \"off\""
           "auto_restart_on_drift = true")
    (render-nodes
     (gascity-daemon-configuration->toml
      (gascity-daemon-configuration
       (drift-drain-timeout "2m")
       (drift-deferral-escalate-after "1h")
       (observe-paths '("/srv"))
       (nudge-dispatcher "supervisor")
       (session-reconciler "v2")
       (work-ladder "off")
       (auto-restart-on-drift? #t)))))

  (for-each
   (lambda (entry)
     (test-assert (string-append "an unknown " (car entry) " is rejected")
       (message-names? (error-message
                        (gascity-daemon-configuration->toml (cdr entry)))
                       "gascity-daemon-configuration" (car entry))))
   `(("session_reconciler"
      . ,(gascity-daemon-configuration (session-reconciler "v3")))
     ("work_ladder" . ,(gascity-daemon-configuration (work-ladder "false")))
     ("nudge_dispatcher"
      . ,(gascity-daemon-configuration (nudge-dispatcher "daemon"))))))

(test-group "storage bindings"
  (test-equal "classes and named bindings"
    (lines "[classes]"
           "work = \"work\""
           "graph = \"work\""
           "sessions = \"local\""
           "messaging = \"local\""
           "orders = \"remote\""
           "nudges = \"local\""
           ""
           "[bindings]"
           ""
           "[bindings.local]"
           "provider = \"sqlite-beads\""
           "path = \".gc/store\""
           ""
           "[bindings.remote]"
           "provider = \"beads-workspace\""
           "config_ref = \"team\""
           "url = \"https://beads.example.org/ws\""
           "auth = \"env:BEADS_TOKEN\"")
    (render-nodes
     (gascity-storage-configuration->toml
      (gascity-storage-configuration
       (classes (gascity-storage-classes-configuration
                 (work "work")
                 (graph "work")
                 (sessions "local")
                 (messaging "local")
                 (orders "remote")
                 (nudges "local")))
       (bindings
        `(("local" . ,(gascity-storage-binding-configuration
                       (provider "sqlite-beads")
                       (path ".gc/store")))
          ("remote" . ,(gascity-storage-binding-configuration
                        (provider "beads-workspace")
                        (config-ref "team")
                        (url "https://beads.example.org/ws")
                        (auth "env:BEADS_TOKEN")))))))))

  (test-assert "a binding requires a provider"
    (missing-field? '(gascity-storage-binding-configuration
                      (path ".gc/store"))))

  (for-each
   (lambda (entry)
     (test-assert (car entry)
       (message-names?
        (error-message
         (gascity-storage-binding-configuration->toml (cadr entry)))
        "gascity-storage-binding-configuration" (caddr entry))))
   `(("path and config-ref exclude each other"
      ,(gascity-storage-binding-configuration
        (provider "p") (path "a") (config-ref "b"))
      "mutually exclusive")
     ("url requires config-ref"
      ,(gascity-storage-binding-configuration
        (provider "p") (url "https://example.org"))
      "'url' requires")
     ("auth requires url"
      ,(gascity-storage-binding-configuration
        (provider "p") (config-ref "b") (auth "gasworks"))
      "'auth' requires")
     ("auth is a reference, not a credential"
      ,(gascity-storage-binding-configuration
        (provider "p") (config-ref "b") (url "https://example.org")
        (auth "hunter2"))
      "env:NAME")))

  (test-assert "a rejected auth value is not echoed"
    (not (string-contains
          (error-message
           (gascity-storage-binding-configuration->toml
            (gascity-storage-binding-configuration
             (provider "p") (config-ref "b") (url "https://example.org")
             (auth "hunter2"))))
          "hunter2"))))

(test-group "beads"
  (test-equal "the migration, proxy, transport and feed keys and the policies"
    (lines "provider = \"bd\""
           "allow_schema_behind_migrate = false"
           "proxied_idle_timeout = \"1h\""
           "native_transport = \"off\""
           "ledger_feed = \"auto\""
           ""
           "[policies]"
           ""
           "[policies.order_tracking]"
           "storage = \"no_history\""
           "delete_after_close = \"7d\"")
    (render-nodes
     (gascity-beads-configuration->toml
      (gascity-beads-configuration
       (provider "bd")
       (allow-schema-behind-migrate? #f)
       (proxied-idle-timeout "1h")
       (native-transport "off")
       (ledger-feed "auto")
       (policies
        `(("order_tracking" . ,(gascity-bead-policy-configuration
                                (storage "no_history")
                                (delete-after-close "7d")))))))))

  (for-each
   (lambda (entry)
     (test-assert (string-append "an unknown " (car entry) " is rejected")
       (message-names? (error-message
                        (gascity-beads-configuration->toml (cdr entry)))
                       "gascity-beads-configuration" (car entry))))
   `(("native_transport"
      . ,(gascity-beads-configuration (native-transport "require")))
     ("ledger_feed" . ,(gascity-beads-configuration (ledger-feed "on")))
     ("conditional_writes"
      . ,(gascity-beads-configuration (conditional-writes "requre")))
     ("guarded_release"
      . ,(gascity-beads-configuration (guarded-release "always")))
     ("bd_compatibility"
      . ,(gascity-beads-configuration (bd-compatibility "bd-2.0")))))

  (test-assert "an unknown policy storage tier is rejected"
    (message-names?
     (error-message
      (gascity-bead-policy-configuration->toml
       (gascity-bead-policy-configuration (storage "forever"))))
     "gascity-bead-policy-configuration" "storage"
     "\"history\", \"no_history\", \"ephemeral\"")))

(test-group "session providers"
  (test-equal "the k8s and acp tables and the program status switch"
    (lines "provider = \"k8s\""
           "setup_timeout = \"10s\""
           "program_status = \"shadow\""
           ""
           "[k8s]"
           "namespace = \"gc\""
           "image = \"example.org/gc:1\""
           "context = \"prod\""
           "cpu_request = \"500m\""
           "mem_request = \"1Gi\""
           "cpu_limit = \"2\""
           "mem_limit = \"4Gi\""
           "prebaked = true"
           ""
           "[acp]"
           "handshake_timeout = \"30s\""
           "nudge_busy_timeout = \"60s\""
           "output_buffer_lines = 1000"
           "stop_grace = \"5s\""
           "cancel_timeout = \"10s\"")
    (render-nodes
     (gascity-session-configuration->toml
      (gascity-session-configuration
       (provider "k8s")
       (k8s (gascity-k8s-configuration
             (namespace "gc")
             (image "example.org/gc:1")
             (context "prod")
             (cpu-request "500m")
             (mem-request "1Gi")
             (cpu-limit "2")
             (mem-limit "4Gi")
             (prebaked? #t)))
       (acp (gascity-acp-session-configuration
             (handshake-timeout "30s")
             (nudge-busy-timeout "60s")
             (output-buffer-lines 1000)
             (stop-grace "5s")
             (cancel-timeout "10s")))
       (setup-timeout "10s")
       (program-status "shadow")))))

  (test-assert "an unknown program status switch is rejected"
    (message-names?
     (error-message
      (gascity-session-configuration->toml
       (gascity-session-configuration (program-status "shadwo"))))
     "gascity-session-configuration" "program_status"
     "\"off\", \"shadow\", \"on\"")))

(test-group "enums of the agent, named-session and pack records"
  (for-each
   (lambda (entry)
     (test-assert (string-append (car entry) " rejects an unknown value")
       (message-names? (error-message ((cadr entry))) (car entry)))
     (test-equal (string-append (car entry) " accepts the empty string")
       #f
       (error-message ((caddr entry)))))
   (let-syntax ((agent
                 (syntax-rules ()
                   ((_ key field bad)
                    (list key
                          (lambda ()
                            (gascity-agent-configuration->toml
                             (gascity-agent-configuration
                              (name "a") (field bad))))
                          (lambda ()
                            (gascity-agent-configuration->toml
                             (gascity-agent-configuration
                              (name "a") (field ""))))))))
                (other
                 (syntax-rules ()
                   ((_ key ->toml constructor (required ...) field bad)
                    (list key
                          (lambda ()
                            (->toml (constructor required ... (field bad))))
                          (lambda ()
                            (->toml (constructor required ... (field ""))))))))
                )
     (list (agent "scope" scope "town")
           (agent "session" session "ssh")
           (agent "lifecycle" lifecycle "forever")
           (agent "prompt_mode" prompt-mode "stdin")
           (agent "wake_mode" wake-mode "warm")
           (agent "mouse_mode" mouse-mode "auto")
           (other "wake_mode" gascity-agent-defaults-configuration->toml
                  gascity-agent-defaults-configuration () wake-mode "warm")
           (other "mouse_mode" gascity-agent-override-configuration->toml
                  gascity-agent-override-configuration ((agent "a"))
                  mouse-mode "auto")
           (other "lifecycle" gascity-agent-patch-configuration->toml
                  gascity-agent-patch-configuration ((name "a"))
                  lifecycle "forever")
           (other "prompt_mode" gascity-provider-patch-configuration->toml
                  gascity-provider-patch-configuration ((name "p"))
                  prompt-mode "stdin")
           (other "mode" gascity-named-session-configuration->toml
                  gascity-named-session-configuration ((template "t"))
                  mode "sometimes")
           (other "scope" gascity-named-session-configuration->toml
                  gascity-named-session-configuration ((template "t"))
                  scope "town")
           (other "prompt_delivery"
                  gascity-pack-runtime-entry-configuration->toml
                  gascity-pack-runtime-entry-configuration ((command "c"))
                  prompt-delivery "stdin"))))

  (test-equal "gexp-valued agent commands are spliced between the quotes"
    (lines "name = \"a\""
           "scale_check = \"/gnu/store/abc-scale\""
           "on_boot = \"/gnu/store/abc-boot\"")
    (render-nodes
     (gascity-agent-configuration->toml
      (gascity-agent-configuration
       (name "a")
       (scale-check #~(string-append "/gnu/store/" "abc-scale"))
       (on-boot #~(string-append "/gnu/store/" "abc-boot")))))))

;;;
;;; Go durations and the shared validators.
;;;

(test-group "duration parsing"
  ;; What Go's `time.ParseDuration' accepts, in nanoseconds.
  (for-each
   (lambda (entry)
     (test-equal (string-append "time.ParseDuration " (object->string
                                                       (car entry)))
       (cdr entry)
       (gascity-parse-duration (car entry))))
   `(("0" . 0)
     ("30m" . ,(* 30 60 1000000000))
     ("1h30m" . ,(* 90 60 1000000000))
     ("1.5h" . ,(* 90 60 1000000000))
     (".5s" . 500000000)
     ("100ms" . 100000000)
     ("-5m" . ,(* -5 60 1000000000))
     ("" . #f)
     ("5" . #f)
     ("5mins" . #f)
     ("1h 30m" . #f)
     (" 5m" . #f)
     ("2d" . #f)))

  ;; What gc's `parseConfigDurationWithDays' accepts on top of it.
  (for-each
   (lambda (entry)
     (test-equal (string-append "with days " (object->string (car entry)))
       (cdr entry)
       (gascity-parse-duration-with-days (car entry))))
   `(("2d" . ,(* 2 24 3600 1000000000))
     ("1d12h" . ,(* 36 3600 1000000000))
     (" 7d " . ,(* 7 24 3600 1000000000))
     ("30m" . ,(* 30 60 1000000000))
     ("0d" . #f)
     ("d" . #f)
     ("1.5d" . #f)
     ("2d5" . #f))))

(test-group "duration fields"
  (test-equal "a Go duration is emitted as written"
    (lines "name = \"a\""
           "idle_timeout = \"30m\"")
    (render-nodes
     (gascity-agent-configuration->toml
      (gascity-agent-configuration (name "a") (idle-timeout "30m")))))

  (test-assert "a Go duration field has no day unit"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration (name "a") (idle-timeout "2d"))))
     "gascity-agent-configuration" "idle_timeout" "Go duration" "\"2d\""))

  (test-assert "a misspelt unit is rejected"
    (message-names?
     (error-message
      (gascity-session-configuration->toml
       (gascity-session-configuration (startup-timeout "5mins"))))
     "gascity-session-configuration" "startup_timeout"))

  (test-equal "delete_after_close takes whole days"
    (lines "delete_after_close = \"2d\"")
    (render-nodes
     (gascity-bead-policy-configuration->toml
      (gascity-bead-policy-configuration (delete-after-close "2d")))))

  (test-assert "delete_after_close must be positive"
    (message-names?
     (error-message
      (gascity-bead-policy-configuration->toml
       (gascity-bead-policy-configuration (delete-after-close "0"))))
     "gascity-bead-policy-configuration" "delete_after_close" "positive"))

  (test-equal "the session sleep fields take a duration or \"off\""
    (lines "interactive_resume = \"off\""
           "noninteractive = \"5m\"")
    (render-nodes
     (gascity-session-sleep-configuration->toml
      (gascity-session-sleep-configuration
       (interactive-resume "off")
       (noninteractive "5m")))))

  (test-assert "the session sleep fields take nothing else"
    (message-names?
     (error-message
      (gascity-session-sleep-configuration->toml
       (gascity-session-sleep-configuration (noninteractive "never"))))
     "gascity-session-sleep-configuration" "noninteractive" "\"off\""))

  (test-equal "sleep_after_idle of an agent takes \"off\" too"
    #f
    (error-message
     (gascity-agent-configuration->toml
      (gascity-agent-configuration (name "a") (sleep-after-idle "off")))))

  (test-assert "a negative dolt_stop_timeout is rejected, as gc does"
    (message-names?
     (error-message
      (gascity-daemon-configuration->toml
       (gascity-daemon-configuration (dolt-stop-timeout "-1s"))))
     "gascity-daemon-configuration" "dolt_stop_timeout" "negative"))

  (test-equal "the proxied idle timeout takes \"0\" and a minute or more"
    #f
    (or (error-message
         (gascity-beads-configuration->toml
          (gascity-beads-configuration (proxied-idle-timeout "0"))))
        (error-message
         (gascity-rig-configuration->toml
          (gascity-rig-configuration
           (name "app") (beads-proxied-idle-timeout "1m"))))))

  (test-assert "a proxied idle timeout below a minute is rejected"
    (message-names?
     (error-message
      (gascity-beads-configuration->toml
       (gascity-beads-configuration (proxied-idle-timeout "30s"))))
     "gascity-beads-configuration" "proxied_idle_timeout" "\"1m\""))

  (test-equal "the empty string, which gc reads as unset, is a duration"
    #f
    (error-message
     (gascity-session-configuration->toml
      (gascity-session-configuration (startup-timeout "")))))

  (test-assert "the durations of the other record modules are checked too"
    (and (message-names?
          (error-message
           (gascity-mail-configuration->toml
            (gascity-mail-configuration (retention-ttl "2d"))))
          "gascity-mail-configuration" "retention_ttl")
         (message-names?
          (error-message
           (gascity-orders-configuration->toml
            (gascity-orders-configuration (max-timeout "60"))))
          "gascity-orders-configuration" "max_timeout"))))

(test-group "open value sets"
  (test-equal "an agent session may be the tmux transport gc also knows"
    (lines "name = \"a\""
           "session = \"tmux\"")
    (render-nodes
     (gascity-agent-configuration->toml
      (gascity-agent-configuration (name "a") (session "tmux")))))

  (test-equal "the type of a provider option is not restricted"
    (lines "key = \"model\""
           "type = \"text\"")
    (render-nodes
     (gascity-provider-option-configuration->toml
      (gascity-provider-option-configuration (key "model") (type "text"))))))

(test-group "validators"
  (test-equal "a validator returns the value it accepts"
    '("a" unset "" 3 "GC_TOKEN")
    (list (gascity-validate-enum "r" "k" "a" '("a" "b"))
          (gascity-validate-enum "r" "k" 'unset '("a" "b"))
          (gascity-validate-enum "r" "k" "" '("a" "b"))
          (gascity-validate-integer "r" "k" 3 #:minimum 0 #:maximum 5)
          (gascity-validate-environment-variable-name "r" "k" "GC_TOKEN")))

  (test-assert "an enum list rejects an unknown value and a duplicate"
    (and (message-names?
          (error-message
           (gascity-validate-enum-list "r" "k" '("a" "c") '("a" "b")))
          "r" "'k'" "\"a\", \"b\"")
         (message-names?
          (error-message
           (gascity-validate-enum-list "r" "k" '("a" "a") '("a" "b")))
          "twice")))

  (test-assert "an environment variable name is not a value"
    (message-names?
     (error-message
      (gascity-validate-environment-variable-name "r" "k" "not a name"))
     "r" "'k'" "environment"))

  (test-assert "a required string may not be blank or unset"
    (and (message-names?
          (error-message (gascity-validate-required-string "r" "k" " "))
          "r" "'k'" "required")
         (message-names?
          (error-message (gascity-validate-required-string "r" "k" 'unset))
          "required"))))

;;;
;;; End to end: a maximal city against the real gc.
;;;

;; A city and pack that set every top-level table and as many nested records
;; as are valid together.  When the modelled gc is found ($GASCITY_GC or
;; PATH), `gc config show --validate' must accept them without warnings.

(define %maximal-pack
  (gascity-pack-configuration
   (name "maximal")
   (schema 2)
   (version "1.0.0")
   (description "Every table of pack.toml.")
   (requires (list (gascity-pack-requirement-configuration
                    (scope "city") (agent "mayor"))))
   (agent-defaults
    (gascity-agent-defaults-configuration
     (context-advisory
      (gascity-context-advisory-configuration
       (enabled? #t)
       (window-tokens 200000)
       (tiers (list (gascity-context-advisory-tier-configuration
                     (threshold 70) (message "Context is filling up."))
                    (gascity-context-advisory-tier-configuration
                     (threshold 90) (message "Hand off now.")
                     (enabled? #f))))))
     (provider "claude")
     (wake-mode "resume")))
   (agents
    (list (gascity-agent-configuration
           (name "mayor")
           (description "Coordinates the city.")
           (scope "city")
           (provider "claude")
           (prompt-mode "arg")
           (idle-timeout "30m")
           (scale-check "echo 1")
           (scale-check-authoritative? #t)
           (max-active-sessions 1)
           (min-active-sessions 0)
           (wake-mode "fresh")
           (mouse-mode "off"))
          (gascity-agent-configuration
           (name "polecat")
           (scope "rig")
           (provider "claude")
           (drain-timeout "5m")
           (sleep-after-idle "off")
           (max-session-age "12h")
           (max-session-age-jitter "30m")
           (context-advisory
            (gascity-context-advisory-configuration (enabled? #f))))))
   (named-sessions
    (list (gascity-named-session-configuration
           (template "mayor") (scope "city") (mode "always"))))
   (services
    (list (gascity-service-configuration
           (name "status")
           (kind "proxy_process")
           (publish-mode "private")
           (state-root ".gc/services/status")
           (publication (gascity-service-publication-configuration
                         (visibility "tenant")
                         (hostname "status")
                         (allow-websockets? #t)))
           (process (gascity-service-process-configuration
                     (command '("/bin/sh" "-c" "sleep infinity"))
                     (health-path "/healthz"))))))
   (webhooks
    (list (gascity-webhook-configuration
           (name "github")
           (scope "city")
           (publication (gascity-service-publication-configuration
                         (visibility "private")))
           (verify (gascity-webhook-verify-configuration
                    (scheme "github-hmac-sha256")
                    (secret-env "GC_WEBHOOK_GITHUB_SECRET")
                    (secret-key "github-2026")
                    (allowed-cidrs '("192.0.2.0/24"))))
           (rules (list (gascity-webhook-rule-configuration
                         (event "pull_request")
                         (match '(("action" . "opened")))
                         (order "triage")
                         (target "order")
                         (args '(("number" . "{{pull_request.number}}"))))))
           (max-per-minute 60))))
   (providers
    `(("claude" . ,(gascity-provider-configuration
                    (base "builtin:claude")
                    (options-schema-merge "by_key")
                    (not-ready-markers '("still loading"))
                    (permission-modes '(("plan" . "--permission-mode plan")))
                    (options-schema
                     (list (gascity-provider-option-configuration
                            (key "effort")
                            (label "Effort")
                            (type "select")
                            (default "high")
                            (choices
                             (list (gascity-option-choice-configuration
                                    (value "high")
                                    (label "High")
                                    (flag-args '("--effort" "high"))
                                    (flag-aliases '(("-e" "high"))))))
                            (flag-template '("--effort" "{{value}}")))))
                    (upstream-env
                     (gascity-upstream-env-binding-configuration
                      (base-url "ANTHROPIC_BASE_URL")
                      (api-key "ANTHROPIC_API_KEY")
                      (auth-token "ANTHROPIC_AUTH_TOKEN")))
                    (program-status
                     (gascity-program-status-binding-configuration
                      (protocol "osc7501")
                      (app "claude")
                      (relay? #f)
                      (hold-mid-turn? #t)
                      (decide-startup? #f)
                      (decide-settle? #f)
                      (env '(("PROGRAM_STATUS" . "1")))))))))
   (upstreams
    `(("bedrock" . ,(gascity-upstream-configuration
                     (description "Bedrock gateway")
                     (base-url "https://bedrock.example.org")
                     (api-key-env "AWS_BEDROCK_KEY")))))
   (patches
    (gascity-pack-patches-configuration
     (agents (list (gascity-agent-patch-configuration
                    (name "polecat")
                    (pool (gascity-pool-override-configuration
                           (min 0) (max 3) (drain-timeout "2m"))))))))
   (doctor
    (list (gascity-pack-doctor-entry-configuration
           (name "tools") (script "doctor/tools.sh")
           (description "Checks the tools.") (warmup? #f))))
   (commands
    (list (gascity-pack-command-entry-configuration
           (name "hello") (description "Says hello.")
           (long-description "Says hello to the city.")
           (script "commands/hello.sh"))))
   (global (gascity-pack-global-configuration
            (session-live '("echo live"))))
   (pricing
    (list (gascity-model-pricing-configuration
           (provider "claude")
           (model "opus")
           (tier (gascity-pricing-tier-configuration
                  (prompt-usd-per-1m 15.0)
                  (completion-usd-per-1m 75.0)
                  (cache-read-usd-per-1m 1.5)
                  (cache-creation-usd-per-1m 18.75)))
           (last-verified "2026-11-01"))))))

(define (maximal-city rig-path)
  "Return the maximal city, with its rig checked out at RIG-PATH."
  (gascity-city-configuration
   (name "maximal")
   (workspace (gascity-workspace-configuration
               (name "maximal")
               (prefix "mx")
               (provider "claude")
               (timezone "UTC")
               (max-active-sessions 8)))
   (rigs
    (list (gascity-rig-configuration
           (name "app")
           (path rig-path)
           (prefix "ap")
           (default-branch "main")
           (default-merge-strategy "mr")
           (federation "city")
           (namespace "shared")
           (session-sleep (gascity-session-sleep-configuration
                           (noninteractive "5m")))
           (beads-proxied-idle-timeout "1h")
           (overrides
            (list (gascity-agent-override-configuration
                   (agent "polecat")
                   (idle-timeout "45m")
                   (scale-check-authoritative? #f)
                   (pool (gascity-pool-override-configuration (max 2)))))))))
   (patches
    (gascity-patches-configuration
     (agents (list (gascity-agent-patch-configuration
                    (name "mayor") (idle-timeout "1h"))))
     (named-sessions
      (list (gascity-named-session-patch-configuration
             (template "mayor") (mode "on_demand"))))
     (rigs (list (gascity-rig-patch-configuration
                  (name "app") (default-merge-strategy "direct"))))
     (providers (list (gascity-provider-patch-configuration
                       (name "claude") (ready-delay-ms 500))))
     (github-pr-monitors
      (list (gascity-github-pr-monitor-patch-configuration
             (name "app-prs") (poll-interval "10m")
             (merge-queue "observe"))))))
   (daemon (gascity-daemon-configuration
            (patrol-interval "30s")
            (max-restarts 5)
            (restart-window "1h")
            (shutdown-timeout "10s")
            (wisp-gc-interval "5m")
            (wisp-ttl "24h")
            (drift-drain-timeout "2m")
            (drift-deferral-escalate-after "1h")
            (nudge-dispatcher "legacy")
            (session-reconciler "v2")
            (work-ladder "on")
            (auto-restart-on-drift? #t)
            (tick-debounce "500ms")))
   (dolt (gascity-dolt-configuration
          (port 3307) (host "127.0.0.1")
          (dolt-lock-release-timeout "30s")))
   (beads (gascity-beads-configuration
           (provider "bd")
           (event-hooks? #t)
           (bd-compatibility "bd-1.0.5")
           (conditional-writes "auto")
           (guarded-release "off")
           (allow-schema-behind-migrate? #f)
           (migrate-command "bd migrate --db {{.Database}}")
           (proxied-idle-timeout "30m")
           (native-transport "auto")
           (ledger-feed "off")
           (policies
            `(("order_tracking" . ,(gascity-bead-policy-configuration
                                    (storage "no_history")
                                    (delete-after-close "2d")))))))
   (ops (gascity-ops-configuration
         (content "auto") (control "auto") (lifecycle "off")
         (authoritative '("message"))))
   (session (gascity-session-configuration
             (acp (gascity-acp-session-configuration
                   (handshake-timeout "30s")
                   (nudge-busy-timeout "60s")
                   (output-buffer-lines 2000)
                   (stop-grace "5s")
                   (cancel-timeout "10s")))
             (k8s (gascity-k8s-configuration
                   (namespace "gc") (image "example.org/gc:1")
                   (prebaked? #f)))
             (setup-timeout "10s")
             (startup-timeout "2m")
             (nudge-ready-timeout "10s")
             (debounce-ms 200)
             (program-status "off")))
   (mail (gascity-mail-configuration
          (retention-ttl "168h") (unread-retention-ttl "720h")))
   (events (gascity-events-configuration
            (rotation (gascity-events-rotation-configuration
                       (enabled? #t)
                       (max-size-bytes 268435456)
                       (check-interval-records 1024)
                       (check-interval-seconds 60)
                       (archive-retain-age "720h")))
            (mirror (gascity-events-mirror-configuration
                     (path "/var/log/gascity/events.jsonl")
                     (mode "0640")
                     (max-size-bytes 104857600)))))
   (usage (gascity-usage-configuration (provider "local")))
   (formulas (gascity-formulas-configuration))
   (orders (gascity-orders-configuration
            (skip '("nightly-report"))
            (max-timeout "10m")
            (max-dispatches-per-tick 4)
            (overrides
             (list (gascity-order-override-configuration
                    (name "triage")
                    (enabled? #t)
                    (trigger "cooldown")
                    (interval "15m")
                    (timeout "5m")
                    (check-timeout "10s")
                    (idempotent? #t)
                    (env '(("TRIAGE_MODE" . "fast"))))))))
   (api (gascity-api-configuration
         (port 9443) (bind "127.0.0.1") (allow-mutations? #f)))
   (chat-sessions (gascity-chat-sessions-configuration
                   (idle-timeout "30m") (grace-period "10m")))
   (session-sleep (gascity-session-sleep-configuration
                   (interactive-resume "off")
                   (interactive-fresh "30m")
                   (noninteractive "5m")))
   (convergence (gascity-convergence-configuration
                 (max-per-agent 2) (max-total 10)))
   (doctor (gascity-doctor-configuration
            (worktree-rig-warn-size "10GB")
            (worktree-rig-error-size "50GB")
            (nested-worktree-prune? #f)
            (checks (list (gascity-local-doctor-check-configuration
                           (name "disk") (script "doctor/disk.sh")
                           (description "Checks the disk."))))))
   (maintenance (gascity-maintenance-configuration
                 (dolt (gascity-dolt-maintenance-configuration
                        (enabled? #f) (interval "168h")
                        (gc-timeout "10m")))))
   (services
    (list (gascity-service-configuration
           (name "healthz")
           (kind "workflow")
           (workflow (gascity-service-workflow-configuration
                      (contract "gc.healthz.v1"))))))
   (webhooks
    (list (gascity-webhook-configuration
           (name "plane")
           (scope "rig")
           (rig "app")
           (verify (gascity-webhook-verify-configuration
                    (scheme "hmac-sha256")
                    (secret-env "GC_WEBHOOK_PLANE_SECRET")
                    (signature-header "X-Plane-Signature")
                    (event-header "X-Plane-Event")
                    (timestamp-header "X-Plane-Timestamp")
                    (replay-window "5m")))
           (rules (list (gascity-webhook-rule-configuration
                         (event "issue") (order "triage") (rig "app")))))))
   (webhook-policy
    (gascity-webhook-policy-configuration
     (allow-public (list (gascity-webhook-allow-public-configuration
                          (name "github") (source "packs/maximal")
                          (digest "sha256:0000"))))
     (jwt-policies (list (gascity-webhook-jwt-policy-configuration
                          (name "oidc")
                          (issuer "https://issuer.example.org")
                          (audience "gascity")
                          (jwks-url "https://issuer.example.org/jwks"))))
     (rate-limit (gascity-webhook-rate-limit-configuration
                  (per-minute 300) (burst 60)
                  (overrides
                   (list (gascity-webhook-rate-limit-override-configuration
                          (name "plane") (per-minute 30) (burst 10))))))))
   (github (gascity-github-configuration
            (pr-monitors
             (list (gascity-github-pr-monitor-configuration
                    (name "app-prs")
                    (owner "example")
                    (repo "app")
                    (base-branches '("main"))
                    (rig "app")
                    (authors '("octocat"))
                    (notify '("mayor"))
                    (repair-route "app/polecat")
                    (webhook-secret-env "GC_WEBHOOK_GITHUB_SECRET")
                    (poll-interval "5m")
                    (merge-queue "observe"))))))
   (extmsg (gascity-extmsg-configuration
            (default-routes
              (list (gascity-extmsg-default-route-configuration
                     (provider "telegram") (agent "mayor"))))))
   (pack %maximal-pack)))

(define %site->toml-string
  (@@ (r0man guix services gascity) gascity-city-site->toml-string))

(define (maximal-documents rig-path)
  "Return the texts of the maximal city as an alist of file name, relative to
the city directory, to contents."
  (let ((city (maximal-city rig-path)))
    `(("city.toml" . ,(eval-gexp (gascity-city->toml-string city)))
      ("pack.toml" . ,(eval-gexp (gascity-pack->toml-string %maximal-pack)))
      (".gc/site.toml" . ,(eval-gexp (%site->toml-string city))))))

(define %city-tables
  ;; Every top-level key of the City schema that the city, not its pack, sets.
  '("[[rigs]]" "[patches]" "[daemon]" "[dolt]" "[beads]" "[ops]" "[session]"
    "[mail]" "[events]" "[usage]" "[formulas]" "[orders]" "[api]"
    "[chat_sessions]" "[session_sleep]" "[convergence]" "[doctor]"
    "[maintenance]" "[[service]]" "[[webhook]]" "[webhooks]" "[github]"
    "[extmsg]" "[[patches.github_pr_monitor]]" "[beads.policies.order_tracking]"
    "[[github.pr_monitor]]" "[[orders.overrides]]" "[[extmsg.default_route]]"))

(define %expected-gc-version
  ;; The schemas are copied from this package's source.
  (package-version gascity-next))

(define (gc-version gc)
  "Return the first line `GC version' prints, or #f."
  (false-if-exception
   (let* ((port (open-input-pipe (string-append gc " version 2>/dev/null")))
          (line (read-line port)))
     (close-pipe port)
     (and (string? line) (string-trim-both line)))))

(define (find-gc)
  "Return the `gc' program to validate with, or #f: $GASCITY_GC, or `gc' from
PATH, but only when it is the version the records model.  Another gc knows
other keys, so its verdict says nothing about the records; say on the error
port why the test is skipped then."
  (let* ((gc (or (getenv "GASCITY_GC")
                 (search-path (parse-path (or (getenv "PATH") "")) "gc")))
         (version (and gc (gc-version gc))))
    (cond
     ((not gc)
      (format (current-error-port)
              "gascity-records: no gc found (set GASCITY_GC or run `make \
check-gascity-gc'); skipping the gc validation of the maximal city~%")
      #f)
     ((equal? version %expected-gc-version) gc)
     (else
      (format (current-error-port)
              "gascity-records: ~a is gc ~a, but the records model gc ~a \
(run `make check-gascity-gc'); skipping the gc validation of the maximal \
city~%"
              gc (or version "of an unknown version") %expected-gc-version)
      #f))))

(define (run-gc-validate gc directory)
  "Run `GC config show --validate' in DIRECTORY, with HOME inside it, and
return its exit status and its combined output."
  (let* ((port (open-input-pipe
                (string-append "cd " directory " && HOME=" directory "/home "
                               "GC_HOME=" directory "/home/.gc "
                               gc " config show --validate 2>&1")))
         (output (get-string-all port)))
    (values (status:exit-val (close-pipe port)) output)))

(test-group "the maximal city"
  (let ((documents (maximal-documents "/var/lib/gascity/maximal/rigs/app")))
    (test-equal "city.toml has every top-level table"
      '()
      (remove (lambda (table)
                (string-contains (assoc-ref documents "city.toml")
                                 (string-append table "\n")))
              %city-tables))

    (test-assert "pack.toml has services and webhooks"
      (let ((pack (assoc-ref documents "pack.toml")))
        (and (string-contains pack "[[service]]")
             (string-contains pack "[[webhook]]")
             (string-contains pack "[[providers.claude.options_schema]]"))))

    (test-equal "the workspace identity and the rig path go to .gc/site.toml"
      (lines "workspace_name = \"maximal\""
             "workspace_prefix = \"mx\""
             ""
             "[[rig]]"
             "name = \"app\""
             "path = \"/var/lib/gascity/maximal/rigs/app\"")
      (assoc-ref documents ".gc/site.toml")))

  ;; GASCITY_GC_REQUIRED (set by `make check-gascity-gc') turns the skip into
  ;; a failure.
  (let ((gc (find-gc)))
    (unless (or gc (getenv "GASCITY_GC_REQUIRED"))
      (test-skip 3))
    (let* ((directory (and gc
                           (mkdtemp
                            (string-append (or (getenv "TMPDIR") "/tmp")
                                           "/gascity-maximal-XXXXXX"))))
           (result (if gc
                       (begin
                         (for-each
                          (lambda (sub)
                            (mkdir-p (string-append directory sub)))
                          '("/.gc" "/rigs/app" "/home"))
                         (for-each
                          (lambda (document)
                            (call-with-output-file
                                (string-append directory "/" (car document))
                              (lambda (port)
                                (display (cdr document) port))))
                          (maximal-documents
                           (string-append directory "/rigs/app")))
                         (call-with-values
                             (lambda () (run-gc-validate gc directory))
                           cons))
                       (cons #f "")))
           (status (car result))
           (output (cdr result)))
      (when gc
        (format (current-error-port)
                "gc config show --validate (~a):~%~a~%" gc output)
        (delete-file-recursively directory))

      (test-equal "gc loads the maximal city" 0 status)

      (test-assert "gc reports the configuration valid"
        (string-contains output "Config valid."))

      (test-equal "gc warns about no unknown or deprecated key"
        '()
        (filter (lambda (line)
                  (let ((line (string-downcase line)))
                    (or (string-contains line "unknown")
                        (string-contains line "deprecated")
                        (string-contains line "not supported")
                        (string-contains line "is not a valid"))))
                (string-split output #\newline))))))

;;;
;;; Where an error happened, and what was expected there.
;;;

(test-group "error context"
  (test-assert "an error names the city, the rig, the override and the key"
    (message-names?
     (error-message
      (gascity-city->toml-string
       (gascity-city-configuration
        (name "burningswell")
        (rigs
         (list (gascity-rig-configuration
                (name "burningswell-cl")
                (overrides
                 (list (gascity-agent-override-configuration
                        (agent "mayor"))
                       (gascity-agent-override-configuration
                        (agent "gap-analyst")
                        (wake-mode "warm"))))))))))
     "gascity: city 'burningswell': rigs[0] 'burningswell-cl': "
     "overrides[1] 'gap-analyst': "
     "field 'wake_mode' must be one of \"resume\", \"fresh\", got \"warm\""))

  (test-assert "a named table is a step of the path"
    (message-names?
     (error-message
      (gascity-city->toml-string
       (gascity-city-configuration
        (name "c")
        (providers
         `(("claude" . ,(gascity-provider-configuration
                         (prompt-mode "stdin"))))))))
     "gascity: city 'c': providers.claude: " "prompt_mode"))

  (test-assert "an element without a name is known by its index"
    (message-names?
     (error-message
      (gascity-context-advisory-configuration->toml
       (gascity-context-advisory-configuration
        (tiers (list (gascity-context-advisory-tier-configuration
                      (threshold 70) (message "a"))
                     (gascity-context-advisory-tier-configuration
                      (threshold 170) (message "b")))))))
     "gascity: tiers[1]: " "threshold"))

  (test-assert "a pack names itself"
    (message-names?
     (error-message
      (gascity-pack->toml-string
       (gascity-pack-configuration
        (name "swarm")
        (schema 2)
        (agents (list (gascity-agent-configuration
                       (name "mayor") (scope "town")))))))
     "gascity: pack 'swarm': agent[0] 'mayor': " "scope")))

;; A value of the wrong type is refused by `define-configuration' when the
;; record is built, with the name of the record field.
(test-group "values of the wrong kind"
  (test-assert "a non-record where a record is expected names the type"
    (message-names?
     (error-message
      (gascity-webhook-configuration->toml
       (gascity-webhook-configuration
        (name "hook")
        (verify (gascity-webhook-verify-configuration
                 (scheme "jwt-jwks")))
        (rules (list "pull_request")))))
     "invalid value (\"pull_request\") for field 'rules'"))

  (test-assert "a record of another type is refused the same way"
    (message-names?
     (error-message
      (gascity-session-configuration->toml
       (gascity-session-configuration
        (k8s (gascity-acp-session-configuration)))))
     "invalid value" "for field 'k8s'"))

  (test-assert "a single record where a list is expected is refused"
    (message-names?
     (error-message
      (gascity-patches-configuration->toml
       (gascity-patches-configuration
        (agents (gascity-agent-patch-configuration (name "a"))))))
     "invalid value" "for field 'agents'"))

  (test-assert "a required string may not be empty"
    (and (message-names?
          (error-message
           (gascity-agent-configuration->toml
            (gascity-agent-configuration (name ""))))
          "field 'name' is required")
         (message-names?
          (error-message
           (gascity-github-pr-monitor-configuration->toml
            (gascity-github-pr-monitor-configuration
             (name "prs") (owner " ") (repo "app") (base-branches '("main"))
             (rig "app") (repair-route "app/polecat"))))
          "field 'owner' is required")))

  (test-assert "a required string may not be a symbol"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml (gascity-rig-configuration (name 'app))))
     "invalid value app for field 'name'"))

  (test-assert "a required script may not be empty"
    (message-names?
     (error-message
      (gascity-pack-doctor-entry-configuration->toml
       (gascity-pack-doctor-entry-configuration (name "check") (script ""))))
     "field 'script' is required")))

(test-group "agent session bounds"
  (test-assert "max_active_sessions below -1 is rejected"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration (name "a") (max-active-sessions -2))))
     "gascity-agent-configuration" "max_active_sessions" "at least -1"))

  (test-assert "a negative min_active_sessions is rejected"
    (message-names?
     (error-message
      (gascity-agent-patch-configuration->toml
       (gascity-agent-patch-configuration
        (name "a") (min-active-sessions -1))))
     "gascity-agent-patch-configuration" "min_active_sessions"))

  (test-assert "min_active_sessions may not exceed max_active_sessions"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration
        (name "a") (min-active-sessions 3) (max-active-sessions 2))))
     "gascity-agent-configuration" "min_active_sessions" "(3)" "(2)"))

  (test-equal "an unlimited maximum allows any minimum"
    #f
    (error-message
     (gascity-agent-configuration->toml
      (gascity-agent-configuration
       (name "a") (min-active-sessions 3) (max-active-sessions -1))))))

(test-group "duration overflow"
  (test-equal "the largest hours a time.Duration holds"
    (* 2562047 3600 1000000000)
    (gascity-parse-duration "2562047h"))

  (test-equal "one hour more overflows int64, as in Go"
    #f
    (gascity-parse-duration "2562048h"))

  (test-equal "so do too many days"
    #f
    (gascity-parse-duration-with-days "106752d")))

;;;
;;; What gc refuses at load, refused at build.
;;;

(define %validate-city
  (@@ (r0man guix services gascity) gascity-validate-city))

(define (validate-city city)
  "Validate CITY as a city of a default supervisor instance."
  (%validate-city (gascity-supervisor-configuration) city))

(define %schema-2-pack
  (gascity-pack-configuration (name "p") (schema 2)))

(define %packv1-cities
  ;; Cities that use a PackV1 surface of city.toml, by what they use.
  `(("agents"
     . ,(gascity-city-configuration
         (name "c")
         (agents (list (gascity-agent-configuration (name "mayor"))))))
    ("includes"
     . ,(gascity-city-configuration
         (name "c")
         (workspace (gascity-workspace-configuration
                     (includes '("packs/legacy"))))))
    ("default-rig-includes"
     . ,(gascity-city-configuration
         (name "c")
         (workspace (gascity-workspace-configuration
                     (default-rig-includes '("packs/legacy"))))))))

(test-group "PackV1 surfaces of city.toml"
  (for-each
   (lambda (entry)
     (test-assert (string-append "a schema-2 city may not use " (car entry))
       (message-names? (error-message (validate-city (cdr entry)))
                       "city \"c\"" (car entry) "PackV1"))
     (test-equal (string-append "a declared schema-1 pack may use "
                                (car entry))
       #f
       (error-message
        (validate-city
         (gascity-city-configuration
          (inherit (cdr entry))
          (pack (gascity-pack-configuration (name "p") (schema 1))))))))
   %packv1-cities)

  (test-equal "the include of a builtin system pack is still loaded"
    #f
    (error-message
     (validate-city
      (gascity-city-configuration
       (name "c")
       (workspace (gascity-workspace-configuration
                   (includes '(".gc/system/packs/core"))))))))

  (test-equal "agents belong in the pack of the city"
    #f
    (error-message
     (validate-city
      (gascity-city-configuration
       (name "c")
       (pack (gascity-pack-configuration
              (name "p") (schema 2)
              (agents (list (gascity-agent-configuration
                             (name "mayor"))))))))))

  ;; The same shapes in the real gc, to keep the rule honest: gc must refuse
  ;; what the service refuses.
  (let ((gc (find-gc)))
    (unless (or gc (getenv "GASCITY_GC_REQUIRED"))
      (test-skip (length %packv1-cities)))
    (for-each
     (lambda (entry)
       (test-assert (string-append "gc refuses " (car entry)
                                   " next to a schema-2 pack.toml")
         (and gc
              (let ((directory (mkdtemp
                                (string-append (or (getenv "TMPDIR") "/tmp")
                                               "/gascity-packv1-XXXXXX"))))
                (mkdir-p (string-append directory "/home"))
                (call-with-output-file (string-append directory "/city.toml")
                  (lambda (port)
                    (display (eval-gexp (gascity-city->toml-string
                                         (cdr entry)))
                             port)))
                (call-with-output-file (string-append directory "/pack.toml")
                  (lambda (port)
                    (display (eval-gexp (gascity-pack->toml-string
                                         %schema-2-pack))
                             port)))
                (call-with-values (lambda () (run-gc-validate gc directory))
                  (lambda (status output)
                    (delete-file-recursively directory)
                    (and (not (eqv? 0 status))
                         (string-contains output "PackV1"))))))))
     %packv1-cities)))

(test-group "rigs of a city"
  (test-assert "a rig needs a path"
    (message-names?
     (error-message
      (validate-city
       (gascity-city-configuration
        (name "c")
        (rigs (list (gascity-rig-configuration (name "app")))))))
     "rig \"app\"" "'path' is required"))

  (test-assert "two rigs may not share a name"
    (message-names?
     (error-message
      (validate-city
       (gascity-city-configuration
        (name "c")
        (rigs (list (gascity-rig-configuration (name "app") (path "/srv/a"))
                    (gascity-rig-configuration (name "app")
                                               (path "/srv/b")))))))
     "\"app\"" "more than once"))

  (test-assert "the name \"*\" is reserved"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml (gascity-rig-configuration (name "*"))))
     "gascity-rig-configuration" "'name'" "wildcard"))

  (test-assert "a default branch with shell characters is refused"
    (message-names?
     (error-message
      (gascity-rig-configuration->toml
       (gascity-rig-configuration (name "app") (default-branch "main; rm"))))
     "gascity-rig-configuration" "default_branch"))

  (test-assert "an empty beads_proxied_idle_timeout is not unset"
    (and (message-names?
          (error-message
           (gascity-rig-configuration->toml
            (gascity-rig-configuration
             (name "app") (beads-proxied-idle-timeout ""))))
          "gascity-rig-configuration" "beads_proxied_idle_timeout"
          "empty string")
         (message-names?
          (error-message
           (gascity-rig-patch-configuration->toml
            (gascity-rig-patch-configuration
             (name "app") (beads-proxied-idle-timeout ""))))
          "gascity-rig-patch-configuration"))))

(test-group "agents and named sessions"
  (test-assert "an agent name has no dots, slashes or spaces"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration (name "team.mayor"))))
     "gascity-agent-configuration" "'name'" "team.mayor"))

  (test-assert "prompt_mode \"flag\" needs a prompt_flag"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration (name "a") (prompt-mode "flag"))))
     "gascity-agent-configuration" "prompt_flag"))

  (test-assert "an override and a patch check session like an agent"
    (and (message-names?
          (error-message
           (gascity-agent-override-configuration->toml
            (gascity-agent-override-configuration
             (agent "a") (session "ssh"))))
          "gascity-agent-override-configuration" "session")
         (message-names?
          (error-message
           (gascity-agent-patch-configuration->toml
            (gascity-agent-patch-configuration (name "a") (session "ssh"))))
          "gascity-agent-patch-configuration" "session")))

  (test-assert "an agent patch targets by dir or by rig, not both"
    (message-names?
     (error-message
      (gascity-agent-patch-configuration->toml
       (gascity-agent-patch-configuration
        (name "a") (dir "app") (rig "app"))))
     "gascity-agent-patch-configuration" "'dir'" "'rig'"))

  (test-assert "a patch may not set a minimum above its maximum"
    (message-names?
     (error-message
      (gascity-agent-patch-configuration->toml
       (gascity-agent-patch-configuration
        (name "a") (min-active-sessions 4) (max-active-sessions 2))))
     "min_active_sessions"))

  (test-equal "a named-session template may name an imported agent"
    (lines "template = \"gastown.mayor\"")
    (render-nodes
     (gascity-named-session-configuration->toml
      (gascity-named-session-configuration (template "gastown.mayor")))))

  (test-assert "a named-session template is an agent name"
    (message-names?
     (error-message
      (gascity-named-session-configuration->toml
       (gascity-named-session-configuration (template "a/b"))))
     "gascity-named-session-configuration" "template"))

  (test-assert "a named-session name is a name"
    (message-names?
     (error-message
      (gascity-named-session-configuration->toml
       (gascity-named-session-configuration (template "mayor")
                                            (name "the mayor"))))
     "gascity-named-session-configuration" "'name'")))

(test-group "packs"
  (test-assert "a pack.toml needs a name"
    (message-names?
     (error-message
      (gascity-pack->toml-string (gascity-pack-configuration (schema 2))))
     "gascity-pack-configuration" "'name' is required"))

  (test-assert "a pack.toml needs a schema gc knows"
    (and (message-names?
          (error-message
           (gascity-pack->toml-string (gascity-pack-configuration (name "p"))))
          "gascity-pack-configuration" "'schema'")
         (message-names?
          (error-message
           (gascity-pack->toml-string
            (gascity-pack-configuration (name "p") (schema 3))))
          "'schema'" "1 or 2")))

  (test-assert "the scope of a requirement may not be empty"
    (message-names?
     (error-message
      (gascity-pack-requirement-configuration->toml
       (gascity-pack-requirement-configuration (scope "") (agent "a"))))
     "gascity-pack-requirement-configuration" "scope")))

(test-group "storage bindings and providers"
  (test-assert "the binding \"work\" is reserved"
    (message-names?
     (error-message
      (gascity-storage-configuration->toml
       (gascity-storage-configuration
        (bindings `(("work" . ,(gascity-storage-binding-configuration
                                (provider "sqlite-beads"))))))))
     "gascity-storage-configuration" "\"work\""))

  (for-each
   (lambda (entry)
     (test-assert (car entry)
       (message-names?
        (error-message
         (gascity-storage-binding-configuration->toml (cadr entry)))
        "gascity-storage-binding-configuration" (caddr entry))))
   `(("sqlite-beads takes no config_ref"
      ,(gascity-storage-binding-configuration
        (provider "sqlite-beads") (config-ref "team"))
      "does not")
     ("another provider takes no path"
      ,(gascity-storage-binding-configuration
        (provider "beads-workspace") (path ".gc/store"))
      "'path' is only supported")
     ("another provider needs a config_ref"
      ,(gascity-storage-binding-configuration (provider "beads-workspace"))
      "'config_ref' is required")
     ("only beads-workspace takes a url"
      ,(gascity-storage-binding-configuration
        (provider "other") (config-ref "team")
        (url "https://beads.example.org"))
      "'url' is only supported"))))

(test-group "pricing"
  (test-equal "exact rates are written as floats; unset ones are left out"
    (lines "provider = \"claude\""
           "model = \"opus\""
           ""
           "[tier]"
           "prompt_usd_per_1m = 15.0"
           "cache_read_usd_per_1m = 0.3")
    (render-nodes
     (gascity-model-pricing-configuration->toml
      (gascity-model-pricing-configuration
       (provider "claude")
       (model "opus")
       (tier (gascity-pricing-tier-configuration
              (prompt-usd-per-1m 15)
              (cache-read-usd-per-1m 3/10)))))))

  (test-assert "a negative rate is refused"
    (message-names?
     (error-message
      (gascity-pricing-tier-configuration->toml
       (gascity-pricing-tier-configuration (prompt-usd-per-1m -1.0))))
     "gascity-pricing-tier-configuration" "prompt_usd_per_1m"))

  (test-assert "a rate is a number"
    (message-names?
     (error-message
      (gascity-pricing-tier-configuration->toml
       (gascity-pricing-tier-configuration (prompt-usd-per-1m "15"))))
     "invalid value \"15\" for field 'prompt-usd-per-1m'"))

  (test-assert "last_verified is a date"
    (message-names?
     (error-message
      (gascity-model-pricing-configuration->toml
       (gascity-model-pricing-configuration
        (provider "claude") (model "opus") (last-verified "November 2026"))))
     "gascity-model-pricing-configuration" "last_verified" "YYYY-MM-DD")))

(test-group "other load-time rules"
  (test-assert "a webhook argument may not be a controller-owned key"
    (message-names?
     (error-message
      (gascity-webhook-rule-configuration->toml
       (gascity-webhook-rule-configuration
        (event "push") (order "triage")
        (args '(("GC_CITY" . "{{repository.name}}"))))))
     "gascity-webhook-rule-configuration" "args" "GC_CITY"))

  (test-assert "the app of a program status binding has a shape"
    (message-names?
     (error-message
      (gascity-program-status-binding-configuration->toml
       (gascity-program-status-binding-configuration (app "my app"))))
     "gascity-program-status-binding-configuration" "'app'"))

  (test-assert "a workflow contract is one gc registers"
    (message-names?
     (error-message
      (gascity-service-configuration->toml
       (gascity-service-configuration
        (name "svc")
        (workflow (gascity-service-workflow-configuration
                   (contract "review"))))))
     "contract" "\"gc.healthz.v1\""))

  (test-equal "an empty state root is the default one"
    #f
    (error-message
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "svc")
       (state-root "")
       (workflow (gascity-service-workflow-configuration
                  (contract "gc.healthz.v1")))))))

  (test-assert "a provider patch checks options_schema_merge"
    (message-names?
     (error-message
      (gascity-provider-patch-configuration->toml
       (gascity-provider-patch-configuration
        (name "claude") (options-schema-merge "bykey"))))
     "gascity-provider-patch-configuration" "options_schema_merge"))

  (test-equal "a duration is truncated to whole nanoseconds, as in Go"
    '(0 1)
    (list (gascity-parse-duration "0.000000000001ns")
          (gascity-parse-duration "1.9ns")))

  (test-assert "so a positive duration below a nanosecond is not positive"
    (message-names?
     (error-message
      (gascity-bead-policy-configuration->toml
       (gascity-bead-policy-configuration
        (delete-after-close "0.000000000001ns"))))
     "delete_after_close" "positive"))

  (test-equal "the day count of a duration is bounded, as in Go"
    (list (* 106751 24 3600 1000000000) #f)
    (list (gascity-parse-duration-with-days "106751d")
          (gascity-parse-duration-with-days "106752d"))))

(test-group "the secret guard"
  ;; Long or unlucky values that are not secrets.
  (for-each
   (lambda (value)
     (test-assert (string-append "not a secret: " value)
       (gascity-sanitize-and-validate
        (list (toml-field "name" value)
              (toml-field "formula_vars"
                          (toml-inline-table (cons "value" value)))))))
   '("feature-branch-2026-very-long-descriptive-name-for-release"
     "mol-polecat-work-with-review-and-merge-queue-v2"
     "us-anthropic-claude-sonnet-4-5-20250929-v1-0-extended"
     "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08"
     "task-ant-colony"
     "packs/weighs_in"
     "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24"
     "https://user:$TOKEN@git.example.org/repo.git"))

  ;; A token of each credential family the guard knows, wherever it is.
  (for-each
   (lambda (value)
     (test-assert (string-append "a secret: "
                                 (substring value 0 (min 8 (string-length
                                                            value))))
       (and (not (false-if-exception
                  (gascity-sanitize-and-validate
                   (list (toml-field "description" value)))))
            (not (false-if-exception
                  (gascity-sanitize-and-validate
                   (list (string-append "NOTE=see " value))))))))
   '("sk-ant-api03-0123456789abcdefghij"
     "ghp_0123456789abcdefghijklmnopqrstuvwxyz"
     "gho_0123456789abcdefghijklmnopqrstuvwxyz"
     "ghu_0123456789abcdefghijklmnopqrstuvwxyz"
     "ghs_0123456789abcdefghijklmnopqrstuvwxyz"
     "ghr_0123456789abcdefghijklmnopqrstuvwxyz"
     "github_pat_11ABCDEFG0123456789_abcdefghij"
     "xoxb-123456789012-abcdefghijkl"
     "xoxp-123456789012-abcdefghijkl"
     "glpat-0123456789abcdefghij"
     "AIzaSyA0123456789abcdefghijklmnopqrstuvw"
     "AKIAIOSFODNN7EXAMPLE"
     "https://deploy:hunter2@git.example.org/repo.git"
     "-----BEGIN OPENSSH PRIVATE KEY-----"))

  (test-assert "an opaque token is a secret where a credential belongs"
    (and (not (false-if-exception
               (gascity-sanitize-and-validate
                (list (toml-field "api_key" "Xy7Qm2Lp9Rt4Vb6Nc8Zk1")))))
         (not (false-if-exception
               (gascity-sanitize-and-validate
                (list (toml-field "env"
                                  (toml-inline-table
                                   (cons "DB_PASSWORD"
                                         "Xy7Qm2Lp9Rt4Vb6Nc8Zk1")))))))
         (not (false-if-exception
               (gascity-sanitize-and-validate
                '("SERVICE_TOKEN=Xy7Qm2Lp9Rt4Vb6Nc8Zk1"))))
         (not (false-if-exception
               (gascity-sanitize-and-validate
                "auth_token = \"Xy7Qm2Lp9Rt4Vb6Nc8Zk1\"\nname = \"x\"")))))

  (test-assert "and only there"
    (gascity-sanitize-and-validate
     (list (toml-field "model" "Xy7Qm2Lp9Rt4Vb6Nc8Zk1")
           (toml-field "env" (toml-inline-table
                              (cons "MODEL" "Xy7Qm2Lp9Rt4Vb6Nc8Zk1")
                              (cons "API_KEY_FILE"
                                    "/run/secrets/Xy7Qm2Lp9Rt4Vb6Nc8Zk1")))
           "CACHE_KEY=us-anthropic-claude-sonnet-4-5-20250929-v1-0")))

  (test-assert "a reference is never a secret"
    (gascity-sanitize-and-validate
     (list (toml-field "api_key" "$AWS_BEDROCK_KEY")
           "ANTHROPIC_API_KEY=${ANTHROPIC_API_KEY}"))))

;;;
;;; Uniqueness, and the wording of errors.
;;;

(define %duplicate-packs
  ;; Packs gc refuses for a duplicate, by what is duplicated.
  `(("agent"
     . ,(gascity-pack-configuration
         (name "p") (schema 2)
         (agents (list (gascity-agent-configuration (name "mayor"))
                       (gascity-agent-configuration (name "mayor"))))))
    ("named_session"
     . ,(gascity-pack-configuration
         (name "p") (schema 2)
         (agents (list (gascity-agent-configuration (name "mayor"))))
         (named-sessions
          (list (gascity-named-session-configuration (template "mayor"))
                (gascity-named-session-configuration (template "mayor"))))))))

(test-group "uniqueness"
  (for-each
   (lambda (entry)
     (test-assert (string-append "a pack may not declare one " (car entry)
                                 " twice")
       (message-names?
        (error-message (gascity-pack->toml-string (cdr entry)))
        "gascity: pack 'p': gascity-pack-configuration"
        (string-append "'" (car entry) "'") "\"mayor\"" "more than once")))
   %duplicate-packs)

  (test-equal "the same agent name in two directories is two agents"
    #f
    (error-message
     (gascity-pack->toml-string
      (gascity-pack-configuration
       (name "p") (schema 2)
       (agents (list (gascity-agent-configuration (name "polecat") (dir "a"))
                     (gascity-agent-configuration (name "polecat")
                                                  (dir "b"))))))))

  (test-equal "named sessions of one template are told apart by name"
    #f
    (error-message
     (gascity-pack->toml-string
      (gascity-pack-configuration
       (name "p") (schema 2)
       (named-sessions
        (list (gascity-named-session-configuration (template "mayor")
                                                   (name "day"))
              (gascity-named-session-configuration (template "mayor")
                                                   (name "night"))))))))

  (test-assert "a named table may not be declared twice"
    (message-names?
     (error-message
      (gascity-city->toml-string
       (gascity-city-configuration
        (name "c")
        (providers
         `(("claude" . ,(gascity-provider-configuration))
           ("claude" . ,(gascity-provider-configuration)))))))
     "field 'providers'" "\"claude\"" "more than once"))

  (test-assert "two rigs may not share a prefix, whatever its case"
    (message-names?
     (error-message
      (validate-city
       (gascity-city-configuration
        (name "c")
        (rigs (list (gascity-rig-configuration (name "a") (path "/srv/a")
                                               (prefix "ap"))
                    (gascity-rig-configuration (name "b") (path "/srv/b")
                                               (prefix "AP")))))))
     "prefix" "\"ap\""))

  ;; gc agrees on the duplicates.
  (let ((gc (find-gc)))
    (unless (or gc (getenv "GASCITY_GC_REQUIRED"))
      (test-skip (length %duplicate-packs)))
    (for-each
     (lambda (entry)
       (test-assert (string-append "gc refuses a duplicate " (car entry))
         (and gc
              (let ((directory (mkdtemp
                                (string-append (or (getenv "TMPDIR") "/tmp")
                                               "/gascity-duplicate-XXXXXX")))
                    ;; Render without the service's own check.
                    (pack (eval-gexp
                           (toml-document->string
                            (apply toml-document
                                   (gascity-pack-configuration->toml
                                    (gascity-pack-configuration
                                     (inherit (cdr entry))
                                     (agents 'unset)
                                     (named-sessions 'unset)))))))
                    (duplicates
                     (eval-gexp
                      (toml-document->string
                       (apply toml-document
                              (append
                               (gascity-serialize-subtables
                                "agent"
                                (gascity-pack-configuration-agents (cdr entry))
                                gascity-agent-configuration->toml)
                               (gascity-serialize-subtables
                                "named_session"
                                (gascity-pack-configuration-named-sessions
                                 (cdr entry))
                                gascity-named-session-configuration->toml)))))))
                (mkdir-p (string-append directory "/home"))
                (call-with-output-file (string-append directory "/city.toml")
                  (lambda (port)
                    ;; An empty city: all that matters is in pack.toml.
                    (display "" port)))
                (call-with-output-file (string-append directory "/pack.toml")
                  (lambda (port)
                    (display pack port)
                    (newline port)
                    (display duplicates port)))
                (call-with-values (lambda () (run-gc-validate gc directory))
                  (lambda (status output)
                    (delete-file-recursively directory)
                    (format (current-error-port) "gc on a duplicate ~a: ~a~%"
                            (car entry) output)
                    (and (not (eqv? 0 status))
                         (string-contains output "duplicate"))))))))
     %duplicate-packs)))

(test-group "the wording of errors"
  (test-assert "a key whose field is spelled differently names the field too"
    (message-names?
     (error-message
      (gascity-webhook-configuration->toml
       (gascity-webhook-configuration
        (name "hook")
        (verify (gascity-webhook-verify-configuration (scheme "jwt-jwks")))
        (rules (gascity-webhook-rule-configuration
                (event "push") (order "triage"))))))
     "invalid value" "for field 'rules'"))

  (test-equal "the field of a key"
    '("'rule' (record field 'rules')"
      "'pr_monitor' (record field 'pr-monitors')"
      "'_replace' (record field 'replace?')"
      "'wake_mode'")
    (map gascity-key-description
         '("rule" "pr_monitor" "_replace" "wake_mode")))

  (test-assert "a string map takes strings, not symbols"
    (message-names?
     (error-message
      (gascity-agent-configuration->toml
       (gascity-agent-configuration
        (name "a") (option-defaults '(("model" . opus))))))
     "invalid value" "for field 'option-defaults'")))

(test-rendered-documents)

(test-end "gascity-records")
