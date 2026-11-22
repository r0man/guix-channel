;;; Unit tests for the Gas City records of
;;; (r0man guix services gascity records services): workspace services, the
;;; HTTP API, chat sessions, external messaging, mail, the usage sink,
;;; webhooks and the operator's webhook policy.
;;;
;;; Each record is rendered through the TOML emitter and compared with the
;;; exact text `gc' is to read: an all-unset record emits nothing, a fully
;;; populated record emits every key in the order of the Go struct, an
;;; explicit #f is emitted, and what `gc' rejects when it loads the
;;; configuration is rejected here.

(define-module (test-r0man-guix-services-gascity-records-services)
  #:use-module (guix gexp)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records services)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(define (eval-gexp x)
  "Get the serialized config as a string."
  (eval (gexp->approximate-sexp x)
        (current-module)))

(define (render-nodes nodes)
  "Return the TOML text that NODES, a list of TOML nodes, lowers to."
  (eval-gexp (toml-document->string (apply toml-document nodes))))

(define-syntax-rule (raises? body ...)
  "Return #t when evaluating BODY raises, #f otherwise."
  (guard (condition (#t #t))
    body ...
    #f))

(define-syntax-rule (missing-field? form)
  "Return #t when FORM, a record construction, is refused.  A missing
required field is an error of the record macro's expansion, hence `eval'."
  (raises? (eval 'form (current-module))))

(define %verify
  (gascity-webhook-verify-configuration
   (scheme "github-hmac-sha256")
   (secret-env "GC_WEBHOOK_GITHUB_SECRET")))

(define %rule
  (gascity-webhook-rule-configuration
   (event "pull_request")
   (order "review")))

(test-begin "gascity-records-services")


;;;
;;; Workspace services.
;;;

(test-group "service publication"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-service-publication-configuration->toml
      (gascity-service-publication-configuration))))

  (test-equal "a fully populated record emits every key in order"
    (string-append "visibility = \"tenant\"\n"
                   "hostname = \"review\"\n"
                   "allow_websockets = true\n")
    (render-nodes
     (gascity-service-publication-configuration->toml
      (gascity-service-publication-configuration
       (visibility "tenant")
       (hostname "review")
       (allow-websockets? #t)))))

  (test-equal "an explicit allow_websockets=false is emitted"
    "allow_websockets = false\n"
    (render-nodes
     (gascity-service-publication-configuration->toml
      (gascity-service-publication-configuration (allow-websockets? #f)))))

  (test-assert "an unknown visibility is rejected"
    (raises?
     (gascity-service-publication-configuration->toml
      (gascity-service-publication-configuration (visibility "world")))))

  (test-assert "a hostname that is not a single DNS label is rejected"
    (raises?
     (gascity-service-publication-configuration->toml
      (gascity-service-publication-configuration
       (hostname "review.example.org"))))))

(test-group "service workflow and process"
  (test-equal "an all-unset workflow emits nothing"
    ""
    (render-nodes
     (gascity-service-workflow-configuration->toml
      (gascity-service-workflow-configuration))))

  (test-equal "a workflow emits its contract"
    "contract = \"gc.healthz.v1\"\n"
    (render-nodes
     (gascity-service-workflow-configuration->toml
      (gascity-service-workflow-configuration
       (contract "gc.healthz.v1")))))

  (test-equal "an all-unset process emits nothing"
    ""
    (render-nodes
     (gascity-service-process-configuration->toml
      (gascity-service-process-configuration))))

  (test-equal "a process emits its argv as an array, then the health path"
    (string-append "command = [\"scripts/bridge\", \"--port\", \"8080\"]\n"
                   "health_path = \"/healthz\"\n")
    (render-nodes
     (gascity-service-process-configuration->toml
      (gascity-service-process-configuration
       (command '("scripts/bridge" "--port" "8080"))
       (health-path "/healthz")))))

  (test-equal "a gexp argv element is spliced between the quotes"
    "command = [\"/gnu/store/abc-bridge/bin/bridge\", \"--verbose\"]\n"
    (render-nodes
     (gascity-service-process-configuration->toml
      (gascity-service-process-configuration
       (command (list #~(string-append "/gnu/store/abc-bridge" "/bin/bridge")
                      "--verbose"))))))

  (test-assert "a command that is a string, not an argv list, is rejected"
    (raises?
     (gascity-service-process-configuration->toml
      (gascity-service-process-configuration
       (command "scripts/bridge --port 8080"))))))

(test-group "service"
  (test-equal "a minimal workflow service"
    (string-append "name = \"intake\"\n"
                   "\n"
                   "[workflow]\n"
                   "contract = \"gc.healthz.v1\"\n")
    (render-nodes
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (workflow (gascity-service-workflow-configuration
                  (contract "gc.healthz.v1")))))))

  (test-equal "a fully populated service emits every key in order"
    (string-append "name = \"bridge\"\n"
                   "kind = \"proxy_process\"\n"
                   "publish_mode = \"direct\"\n"
                   "state_root = \".gc/services/bridge-state\"\n"
                   "\n"
                   "[publication]\n"
                   "visibility = \"public\"\n"
                   "hostname = \"bridge\"\n"
                   "allow_websockets = true\n"
                   "\n"
                   "[workflow]\n"
                   "contract = \"unused\"\n"
                   "\n"
                   "[process]\n"
                   "command = [\"scripts/bridge\"]\n"
                   "health_path = \"/healthz\"\n")
    (render-nodes
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "bridge")
       (kind "proxy_process")
       (publish-mode "direct")
       (state-root ".gc/services/bridge-state")
       (publication (gascity-service-publication-configuration
                     (visibility "public")
                     (hostname "bridge")
                     (allow-websockets? #t)))
       (workflow (gascity-service-workflow-configuration
                  (contract "unused")))
       (process (gascity-service-process-configuration
                 (command '("scripts/bridge"))
                 (health-path "/healthz")))))))

  (test-equal "a list of services is an array of tables"
    (string-append "[[service]]\n"
                   "name = \"bridge\"\n"
                   "kind = \"proxy_process\"\n"
                   "\n"
                   "[service.process]\n"
                   "command = [\"scripts/bridge\"]\n")
    (render-nodes
     (gascity-serialize-subtables
      "service"
      (list (gascity-service-configuration
             (name "bridge")
             (kind "proxy_process")
             (process (gascity-service-process-configuration
                       (command '("scripts/bridge"))))))
      gascity-service-configuration->toml)))

  (test-assert "name is required"
    (missing-field? (gascity-service-configuration (kind "workflow"))))

  (test-assert "a name that cannot be a mount segment is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "my service")
       (workflow (gascity-service-workflow-configuration (contract "c")))))))

  (test-assert "an unknown kind is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (kind "daemon")
       (workflow (gascity-service-workflow-configuration (contract "c")))))))

  (test-assert "an unknown publish-mode is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (publish-mode "public")
       (workflow (gascity-service-workflow-configuration (contract "c")))))))

  (test-assert "a workflow service without a contract is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration (name "intake")))))

  (test-assert "a proxy service without a command is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "bridge")
       (kind "proxy_process")
       (process (gascity-service-process-configuration
                 (health-path "/healthz")))))))

  (test-assert "publish-mode direct with a non-public publication is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (publish-mode "direct")
       (publication (gascity-service-publication-configuration
                     (visibility "tenant")))
       (workflow (gascity-service-workflow-configuration (contract "c")))))))

  (test-assert "a state-root outside .gc/services/ is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (state-root ".gc/services/../secrets")
       (workflow (gascity-service-workflow-configuration (contract "c")))))))

  (test-assert "an absolute state-root is rejected"
    (raises?
     (gascity-service-configuration->toml
      (gascity-service-configuration
       (name "intake")
       (state-root "/var/lib/intake")
       (workflow (gascity-service-workflow-configuration (contract "c"))))))))


;;;
;;; API and chat sessions.
;;;

(test-group "api"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes (gascity-api-configuration->toml (gascity-api-configuration))))

  (test-equal "a fully populated record emits every key in order"
    (string-append
     "port = 9443\n"
     "bind = \"0.0.0.0\"\n"
     "allow_mutations = true\n"
     "write_auth_verify_key = \"ops:MCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=\"\n"
     "write_auth_required = true\n"
     "write_auth_allow_unverified = true\n"
     "read_auth_verify_key = \"ops:MCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=\"\n"
     "read_auth_required = true\n")
    (render-nodes
     (gascity-api-configuration->toml
      (gascity-api-configuration
       (port 9443)
       (bind "0.0.0.0")
       (allow-mutations? #t)
       (write-auth-verify-key
        "ops:MCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=")
       (write-auth-required? #t)
       (write-auth-allow-unverified? #t)
       (read-auth-verify-key
        "ops:MCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=")
       (read-auth-required? #t)))))

  (test-equal "port 0, which disables the API, and explicit #f are emitted"
    (string-append "port = 0\n"
                   "allow_mutations = false\n"
                   "write_auth_required = false\n"
                   "write_auth_allow_unverified = false\n"
                   "read_auth_required = false\n")
    (render-nodes
     (gascity-api-configuration->toml
      (gascity-api-configuration
       (port 0)
       (allow-mutations? #f)
       (write-auth-required? #f)
       (write-auth-allow-unverified? #f)
       (read-auth-required? #f)))))

  (test-assert "a public verification key passes the literal-secret guard"
    (gascity-sanitize-and-validate
     (gascity-api-configuration->toml
      (gascity-api-configuration
       (write-auth-verify-key
        "ops:MCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE="))))))

(test-group "chat sessions"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-chat-sessions-configuration->toml
      (gascity-chat-sessions-configuration))))

  (test-equal "a fully populated record emits every key in order"
    (string-append "idle_timeout = \"30m\"\n"
                   "grace_period = \"0\"\n")
    (render-nodes
     (gascity-chat-sessions-configuration->toml
      (gascity-chat-sessions-configuration
       (idle-timeout "30m")
       (grace-period "0"))))))


;;;
;;; Messaging.
;;;

(test-group "extmsg"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-extmsg-configuration->toml (gascity-extmsg-configuration))))

  (test-equal "default routes are an array of tables below [extmsg]"
    (string-append "[extmsg]\n"
                   "\n"
                   "[[extmsg.default_route]]\n"
                   "provider = \"telegram\"\n"
                   "account_id = \"ops-bot\"\n"
                   "agent = \"mayor\"\n"
                   "\n"
                   "[[extmsg.default_route]]\n"
                   "provider = \"discord\"\n"
                   "agent = \"concierge\"\n")
    (render-nodes
     (gascity-serialize-subtable
      "extmsg"
      (gascity-extmsg-configuration
       (default-routes
         (list (gascity-extmsg-default-route-configuration
                (provider "telegram")
                (account-id "ops-bot")
                (agent "mayor"))
               (gascity-extmsg-default-route-configuration
                (provider "discord")
                (agent "concierge")))))
      gascity-extmsg-configuration->toml)))

  (test-assert "provider is required"
    (missing-field? (gascity-extmsg-default-route-configuration (agent "mayor"))))

  (test-assert "agent is required"
    (missing-field? (gascity-extmsg-default-route-configuration
              (provider "telegram"))))

  (test-assert "an empty provider is rejected"
    (raises?
     (gascity-extmsg-default-route-configuration->toml
      (gascity-extmsg-default-route-configuration
       (provider "")
       (agent "mayor"))))))

(test-group "mail"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-mail-configuration->toml (gascity-mail-configuration))))

  (test-equal "a fully populated record emits every key in order"
    (string-append "provider = \"exec:scripts/mail\"\n"
                   "retention_ttl = \"168h\"\n"
                   "unread_retention_ttl = \"720h\"\n")
    (render-nodes
     (gascity-mail-configuration->toml
      (gascity-mail-configuration
       (provider "exec:scripts/mail")
       (retention-ttl "168h")
       (unread-retention-ttl "720h")))))

  (test-equal "a gexp provider is spliced between the quotes"
    "provider = \"exec:/gnu/store/abc-mail/bin/mail\"\n"
    (render-nodes
     (gascity-mail-configuration->toml
      (gascity-mail-configuration
       (provider #~(string-append "exec:" "/gnu/store/abc-mail/bin/mail")))))))

(test-group "usage"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-usage-configuration->toml (gascity-usage-configuration))))

  (test-equal "a provider is emitted"
    "provider = \"discard\"\n"
    (render-nodes
     (gascity-usage-configuration->toml
      (gascity-usage-configuration (provider "discard")))))

  (test-equal "a gexp provider is spliced between the quotes"
    "provider = \"exec:/gnu/store/abc-usage/bin/sink\"\n"
    (render-nodes
     (gascity-usage-configuration->toml
      (gascity-usage-configuration
       (provider #~(string-append "exec:" "/gnu/store/abc-usage/bin/sink")))))))


;;;
;;; Webhooks.
;;;

(test-group "webhook verify"
  (test-equal "an all-unset record emits nothing"
    ""
    (render-nodes
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration))))

  (test-equal "a fully populated record emits every key in order"
    (string-append "scheme = \"hmac-sha256\"\n"
                   "secret_env = \"GC_WEBHOOK_PLANE_SECRET\"\n"
                   "secret_key = \"plane-2026\"\n"
                   "signature_header = \"X-Plane-Signature\"\n"
                   "event_header = \"X-Plane-Event\"\n"
                   "dedup_header = \"X-Plane-Delivery\"\n"
                   "timestamp_header = \"X-Plane-Timestamp\"\n"
                   "replay_window = \"5m\"\n"
                   "issuer = \"https://issuer.example.org\"\n"
                   "jwks_url = \"https://issuer.example.org/jwks.json\"\n"
                   "audience = \"gascity\"\n"
                   "bearer_env = \"GC_WEBHOOK_PLANE_BEARER\"\n"
                   "allowed_cidrs = [\"192.30.252.0/22\", \"203.0.113.7\"]\n")
    (render-nodes
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "hmac-sha256")
       (secret-env "GC_WEBHOOK_PLANE_SECRET")
       (secret-key "plane-2026")
       (signature-header "X-Plane-Signature")
       (event-header "X-Plane-Event")
       (dedup-header "X-Plane-Delivery")
       (timestamp-header "X-Plane-Timestamp")
       (replay-window "5m")
       (issuer "https://issuer.example.org")
       (jwks-url "https://issuer.example.org/jwks.json")
       (audience "gascity")
       (bearer-env "GC_WEBHOOK_PLANE_BEARER")
       (allowed-cidrs '("192.30.252.0/22" "203.0.113.7"))))))

  (test-equal "jwt-jwks needs no secret-env"
    "scheme = \"jwt-jwks\"\n"
    (render-nodes
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration (scheme "jwt-jwks")))))

  (test-assert "the environment variable names pass the literal-secret guard"
    (gascity-sanitize-and-validate
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "github-hmac-sha256")
       (secret-env "GC_WEBHOOK_GITHUB_SECRET")
       (bearer-env "GC_WEBHOOK_GITHUB_BEARER")))))

  (test-assert "an unknown scheme is rejected"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "hmac-sha1")
       (secret-env "GC_WEBHOOK_SECRET")))))

  (test-assert "a scheme that needs a secret requires secret-env"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration (scheme "slack-v0")))))

  (test-assert "hmac-sha256 requires signature-header"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "hmac-sha256")
       (secret-env "GC_WEBHOOK_PLANE_SECRET")))))

  (test-assert "a secret-env outside the GC_WEBHOOK_ namespace is rejected"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "github-hmac-sha256")
       (secret-env "GITHUB_WEBHOOK_SECRET")))))

  (test-assert "a literal secret in secret-env is rejected"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "github-hmac-sha256")
       (secret-env "GC_WEBHOOK_ s3cr3t/value")))))

  (test-assert "a bearer-env outside the GC_WEBHOOK_ namespace is rejected"
    (raises?
     (gascity-webhook-verify-configuration->toml
      (gascity-webhook-verify-configuration
       (scheme "jwt-jwks")
       (bearer-env "HOME"))))))

(test-group "webhook rule"
  (test-equal "a minimal order rule"
    (string-append "event = \"pull_request\"\n"
                   "order = \"review\"\n")
    (render-nodes (gascity-webhook-rule-configuration->toml %rule)))

  (test-equal "a fully populated rule emits every key in order"
    (string-append "event = \"pull_request\"\n"
                   "match = { action = \"opened\", \"repository.name\" = \"gascity\" }\n"
                   "order = \"review\"\n"
                   "rig = \"gascity\"\n"
                   "target = \"order\"\n"
                   "args = { pr = \"{{pull_request.number}}\" }\n")
    (render-nodes
     (gascity-webhook-rule-configuration->toml
      (gascity-webhook-rule-configuration
       (event "pull_request")
       (match '(("action" . "opened") ("repository.name" . "gascity")))
       (order "review")
       (rig "gascity")
       (target "order")
       (args '(("pr" . "{{pull_request.number}}")))))))

  (test-equal "a conversation rule needs no order"
    (string-append "event = \"message\"\n"
                   "target = \"conversation\"\n")
    (render-nodes
     (gascity-webhook-rule-configuration->toml
      (gascity-webhook-rule-configuration
       (event "message")
       (target "conversation")))))

  (test-assert "event is required"
    (missing-field? (gascity-webhook-rule-configuration (order "review"))))

  (test-assert "an unknown target is rejected"
    (raises?
     (gascity-webhook-rule-configuration->toml
      (gascity-webhook-rule-configuration
       (event "pull_request")
       (order "review")
       (target "session")))))

  (test-assert "an order rule without an order is rejected"
    (raises?
     (gascity-webhook-rule-configuration->toml
      (gascity-webhook-rule-configuration (event "pull_request")))))

  (test-assert "an args key that is not an identifier is rejected"
    (raises?
     (gascity-webhook-rule-configuration->toml
      (gascity-webhook-rule-configuration
       (event "pull_request")
       (order "review")
       (args '(("pr-number" . "{{pull_request.number}}"))))))))

(test-group "webhook"
  (test-equal "a minimal webhook"
    (string-append "name = \"github\"\n"
                   "\n"
                   "[verify]\n"
                   "scheme = \"github-hmac-sha256\"\n"
                   "secret_env = \"GC_WEBHOOK_GITHUB_SECRET\"\n"
                   "\n"
                   "[[rule]]\n"
                   "event = \"pull_request\"\n"
                   "order = \"review\"\n")
    (render-nodes
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (verify %verify)
       (rules (list %rule))))))

  (test-equal "a fully populated webhook, as an array of tables"
    (string-append "[[webhook]]\n"
                   "name = \"github\"\n"
                   "scope = \"rig\"\n"
                   "rig = \"gascity\"\n"
                   "max_per_minute = 120\n"
                   "\n"
                   "[webhook.publication]\n"
                   "visibility = \"public\"\n"
                   "hostname = \"hooks\"\n"
                   "allow_websockets = false\n"
                   "\n"
                   "[webhook.verify]\n"
                   "scheme = \"github-hmac-sha256\"\n"
                   "secret_env = \"GC_WEBHOOK_GITHUB_SECRET\"\n"
                   "\n"
                   "[[webhook.rule]]\n"
                   "event = \"pull_request\"\n"
                   "order = \"review\"\n"
                   "\n"
                   "[[webhook.rule]]\n"
                   "event = \"issue_comment\"\n"
                   "target = \"conversation\"\n")
    (render-nodes
     (gascity-serialize-subtables
      "webhook"
      (list (gascity-webhook-configuration
             (name "github")
             (scope "rig")
             (rig "gascity")
             (publication (gascity-service-publication-configuration
                           (visibility "public")
                           (hostname "hooks")
                           (allow-websockets? #f)))
             (verify %verify)
             (rules (list %rule
                          (gascity-webhook-rule-configuration
                           (event "issue_comment")
                           (target "conversation"))))
             (max-per-minute 120)))
      gascity-webhook-configuration->toml)))

  (test-assert "name is required"
    (missing-field? (gascity-webhook-configuration
              (verify %verify)
              (rules (list %rule)))))

  (test-assert "a name that cannot be a mount segment is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "git/hub")
       (verify %verify)
       (rules (list %rule))))))

  (test-assert "an unknown scope is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (scope "global")
       (verify %verify)
       (rules (list %rule))))))

  (test-assert "scope rig without a rig is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (scope "rig")
       (verify %verify)
       (rules (list %rule))))))

  (test-assert "a rig on a city-scoped webhook is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (rig "gascity")
       (verify %verify)
       (rules (list %rule))))))

  (test-assert "a webhook without verify is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (rules (list %rule))))))

  (test-assert "a webhook whose verify has no scheme is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (verify (gascity-webhook-verify-configuration))
       (rules (list %rule))))))

  (test-assert "a webhook without rules is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (verify %verify)
       (rules '())))))

  (test-assert "a negative max-per-minute is rejected"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (verify %verify)
       (rules (list %rule))
       (max-per-minute -1)))))

  (test-assert "an invalid publication is rejected through the webhook"
    (raises?
     (gascity-webhook-configuration->toml
      (gascity-webhook-configuration
       (name "github")
       (publication (gascity-service-publication-configuration
                     (visibility "world")))
       (verify %verify)
       (rules (list %rule)))))))


;;;
;;; Webhook policy.
;;;

(test-group "webhook policy"
  (test-equal "an all-unset policy emits nothing"
    ""
    (render-nodes
     (gascity-webhook-policy-configuration->toml
      (gascity-webhook-policy-configuration))))

  (test-equal "an all-unset rate limit emits nothing"
    ""
    (render-nodes
     (gascity-webhook-rate-limit-configuration->toml
      (gascity-webhook-rate-limit-configuration))))

  (test-equal "a policy whose rate limit is all unset emits no table"
    ""
    (render-nodes
     (gascity-serialize-subtable
      "webhooks"
      (gascity-webhook-policy-configuration
       (rate-limit (gascity-webhook-rate-limit-configuration)))
      gascity-webhook-policy-configuration->toml)))

  (test-equal "a fully populated policy, below [webhooks]"
    ;; The emitter writes the tables of a table before its arrays of tables.
    (string-append "[webhooks]\n"
                   "\n"
                   "[webhooks.rate_limit]\n"
                   "per_minute = 600\n"
                   "burst = 120\n"
                   "\n"
                   "[[webhooks.rate_limit.override]]\n"
                   "name = \"github\"\n"
                   "per_minute = 1200\n"
                   "burst = 240\n"
                   "\n"
                   "[[webhooks.rate_limit.override]]\n"
                   "name = \"idp\"\n"
                   "\n"
                   "[[webhooks.allow_public]]\n"
                   "name = \"github\"\n"
                   "source = \"packs/review\"\n"
                   "digest = \"sha256:0f3a\"\n"
                   "\n"
                   "[[webhooks.jwt_policy]]\n"
                   "name = \"idp\"\n"
                   "issuer = \"https://issuer.example.org\"\n"
                   "audience = \"gascity\"\n"
                   "jwks_url = \"https://issuer.example.org/jwks.json\"\n")
    (render-nodes
     (gascity-serialize-subtable
      "webhooks"
      (gascity-webhook-policy-configuration
       (allow-public
        (list (gascity-webhook-allow-public-configuration
               (name "github")
               (source "packs/review")
               (digest "sha256:0f3a"))))
       (jwt-policies
        (list (gascity-webhook-jwt-policy-configuration
               (name "idp")
               (issuer "https://issuer.example.org")
               (audience "gascity")
               (jwks-url "https://issuer.example.org/jwks.json"))))
       (rate-limit
        (gascity-webhook-rate-limit-configuration
         (per-minute 600)
         (burst 120)
         (overrides
          (list (gascity-webhook-rate-limit-override-configuration
                 (name "github")
                 (per-minute 1200)
                 (burst 240))
                (gascity-webhook-rate-limit-override-configuration
                 (name "idp")))))))
      gascity-webhook-policy-configuration->toml)))

  (test-equal "a grant without a digest emits name and source only"
    (string-append "name = \"github\"\n"
                   "source = \"packs/review\"\n")
    (render-nodes
     (gascity-webhook-allow-public-configuration->toml
      (gascity-webhook-allow-public-configuration
       (name "github")
       (source "packs/review")))))

  (test-assert "a grant requires name"
    (missing-field? (gascity-webhook-allow-public-configuration
              (source "packs/review"))))

  (test-assert "a grant requires source"
    (missing-field? (gascity-webhook-allow-public-configuration (name "github"))))

  (test-assert "a JWT policy requires name"
    (missing-field? (gascity-webhook-jwt-policy-configuration
              (issuer "https://issuer.example.org")
              (audience "gascity")
              (jwks-url "https://issuer.example.org/jwks.json"))))

  (test-assert "a JWT policy requires issuer"
    (missing-field? (gascity-webhook-jwt-policy-configuration
              (name "idp")
              (audience "gascity")
              (jwks-url "https://issuer.example.org/jwks.json"))))

  (test-assert "a JWT policy requires audience"
    (missing-field? (gascity-webhook-jwt-policy-configuration
              (name "idp")
              (issuer "https://issuer.example.org")
              (jwks-url "https://issuer.example.org/jwks.json"))))

  (test-assert "a JWT policy requires jwks-url"
    (missing-field? (gascity-webhook-jwt-policy-configuration
              (name "idp")
              (issuer "https://issuer.example.org")
              (audience "gascity"))))

  (test-assert "a rate-limit override requires name"
    (missing-field? (gascity-webhook-rate-limit-override-configuration
              (per-minute 10)))))

(test-end "gascity-records-services")
