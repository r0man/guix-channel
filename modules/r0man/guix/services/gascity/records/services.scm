;;; services.scm --- Gas City service, API, messaging and webhook records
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
;;; Records for the HTTP-facing tables of `city.toml' and `pack.toml':
;;; `[[service]]', `[api]', `[chat_sessions]', `[extmsg]', `[mail]',
;;; `[usage]', `[[webhook]]' and `[webhooks]'.  The conventions are described
;;; in `(r0man guix services gascity fields)'.
;;;
;;; No field here holds a secret: webhook keys and bearer tokens are named by
;;; environment variables (`secret-env', `bearer-env'), and the verification
;;; keys of `[api]' and the JWT trust anchors of `[webhooks]' are public.
;;;
;;; Code:

(define-module (r0man guix services gascity records services)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (;; Record types, for `match-record' and introspection.
            <gascity-service-configuration>
            <gascity-service-publication-configuration>
            <gascity-service-workflow-configuration>
            <gascity-service-process-configuration>
            <gascity-api-configuration>
            <gascity-chat-sessions-configuration>
            <gascity-extmsg-configuration>
            <gascity-extmsg-default-route-configuration>
            <gascity-mail-configuration>
            <gascity-usage-configuration>
            <gascity-webhook-configuration>
            <gascity-webhook-verify-configuration>
            <gascity-webhook-rule-configuration>
            <gascity-webhook-policy-configuration>
            <gascity-webhook-allow-public-configuration>
            <gascity-webhook-jwt-policy-configuration>
            <gascity-webhook-rate-limit-configuration>
            <gascity-webhook-rate-limit-override-configuration>

            gascity-service-configuration
            make-gascity-service-configuration
            gascity-service-configuration?
            gascity-service-configuration->toml
            gascity-service-configuration-name
            gascity-service-configuration-kind
            gascity-service-configuration-publish-mode
            gascity-service-configuration-state-root
            gascity-service-configuration-publication
            gascity-service-configuration-workflow
            gascity-service-configuration-process

            gascity-service-publication-configuration
            make-gascity-service-publication-configuration
            gascity-service-publication-configuration?
            gascity-service-publication-configuration->toml
            gascity-service-publication-configuration-visibility
            gascity-service-publication-configuration-hostname
            gascity-service-publication-configuration-allow-websockets?

            gascity-service-workflow-configuration
            make-gascity-service-workflow-configuration
            gascity-service-workflow-configuration?
            gascity-service-workflow-configuration->toml
            gascity-service-workflow-configuration-contract

            gascity-service-process-configuration
            make-gascity-service-process-configuration
            gascity-service-process-configuration?
            gascity-service-process-configuration->toml
            gascity-service-process-configuration-command
            gascity-service-process-configuration-health-path

            gascity-api-configuration
            make-gascity-api-configuration
            gascity-api-configuration?
            gascity-api-configuration->toml
            gascity-api-configuration-port
            gascity-api-configuration-bind
            gascity-api-configuration-allow-mutations?
            gascity-api-configuration-write-auth-verify-key
            gascity-api-configuration-write-auth-required?
            gascity-api-configuration-write-auth-allow-unverified?
            gascity-api-configuration-read-auth-verify-key
            gascity-api-configuration-read-auth-required?

            gascity-chat-sessions-configuration
            make-gascity-chat-sessions-configuration
            gascity-chat-sessions-configuration?
            gascity-chat-sessions-configuration->toml
            gascity-chat-sessions-configuration-idle-timeout
            gascity-chat-sessions-configuration-grace-period

            gascity-extmsg-configuration
            make-gascity-extmsg-configuration
            gascity-extmsg-configuration?
            gascity-extmsg-configuration->toml
            gascity-extmsg-configuration-default-routes

            gascity-extmsg-default-route-configuration
            make-gascity-extmsg-default-route-configuration
            gascity-extmsg-default-route-configuration?
            gascity-extmsg-default-route-configuration->toml
            gascity-extmsg-default-route-configuration-provider
            gascity-extmsg-default-route-configuration-account-id
            gascity-extmsg-default-route-configuration-agent

            gascity-mail-configuration
            make-gascity-mail-configuration
            gascity-mail-configuration?
            gascity-mail-configuration->toml
            gascity-mail-configuration-provider
            gascity-mail-configuration-retention-ttl
            gascity-mail-configuration-unread-retention-ttl

            gascity-usage-configuration
            make-gascity-usage-configuration
            gascity-usage-configuration?
            gascity-usage-configuration->toml
            gascity-usage-configuration-provider

            gascity-webhook-configuration
            make-gascity-webhook-configuration
            gascity-webhook-configuration?
            gascity-webhook-configuration->toml
            gascity-webhook-configuration-name
            gascity-webhook-configuration-scope
            gascity-webhook-configuration-rig
            gascity-webhook-configuration-publication
            gascity-webhook-configuration-verify
            gascity-webhook-configuration-rules
            gascity-webhook-configuration-max-per-minute

            gascity-webhook-verify-configuration
            make-gascity-webhook-verify-configuration
            gascity-webhook-verify-configuration?
            gascity-webhook-verify-configuration->toml
            gascity-webhook-verify-configuration-scheme
            gascity-webhook-verify-configuration-secret-env
            gascity-webhook-verify-configuration-secret-key
            gascity-webhook-verify-configuration-signature-header
            gascity-webhook-verify-configuration-event-header
            gascity-webhook-verify-configuration-dedup-header
            gascity-webhook-verify-configuration-timestamp-header
            gascity-webhook-verify-configuration-replay-window
            gascity-webhook-verify-configuration-issuer
            gascity-webhook-verify-configuration-jwks-url
            gascity-webhook-verify-configuration-audience
            gascity-webhook-verify-configuration-bearer-env
            gascity-webhook-verify-configuration-allowed-cidrs

            gascity-webhook-rule-configuration
            make-gascity-webhook-rule-configuration
            gascity-webhook-rule-configuration?
            gascity-webhook-rule-configuration->toml
            gascity-webhook-rule-configuration-event
            gascity-webhook-rule-configuration-match
            gascity-webhook-rule-configuration-order
            gascity-webhook-rule-configuration-rig
            gascity-webhook-rule-configuration-target
            gascity-webhook-rule-configuration-args

            gascity-webhook-policy-configuration
            make-gascity-webhook-policy-configuration
            gascity-webhook-policy-configuration?
            gascity-webhook-policy-configuration->toml
            gascity-webhook-policy-configuration-allow-public
            gascity-webhook-policy-configuration-jwt-policies
            gascity-webhook-policy-configuration-rate-limit

            gascity-webhook-allow-public-configuration
            make-gascity-webhook-allow-public-configuration
            gascity-webhook-allow-public-configuration?
            gascity-webhook-allow-public-configuration->toml
            gascity-webhook-allow-public-configuration-name
            gascity-webhook-allow-public-configuration-source
            gascity-webhook-allow-public-configuration-digest

            gascity-webhook-jwt-policy-configuration
            make-gascity-webhook-jwt-policy-configuration
            gascity-webhook-jwt-policy-configuration?
            gascity-webhook-jwt-policy-configuration->toml
            gascity-webhook-jwt-policy-configuration-name
            gascity-webhook-jwt-policy-configuration-issuer
            gascity-webhook-jwt-policy-configuration-audience
            gascity-webhook-jwt-policy-configuration-jwks-url

            gascity-webhook-rate-limit-configuration
            make-gascity-webhook-rate-limit-configuration
            gascity-webhook-rate-limit-configuration?
            gascity-webhook-rate-limit-configuration->toml
            gascity-webhook-rate-limit-configuration-per-minute
            gascity-webhook-rate-limit-configuration-burst
            gascity-webhook-rate-limit-configuration-overrides

            gascity-webhook-rate-limit-override-configuration
            make-gascity-webhook-rate-limit-override-configuration
            gascity-webhook-rate-limit-override-configuration?
            gascity-webhook-rate-limit-override-configuration->toml
            gascity-webhook-rate-limit-override-configuration-name
            gascity-webhook-rate-limit-override-configuration-per-minute
            gascity-webhook-rate-limit-override-configuration-burst))


;;;
;;; Validation helpers.
;;;

(define (gascity-validate-mount-name record value)
  "Raise unless VALUE, the `name' of RECORD, is a valid mount name."
  (gascity-validate-required-string record "name" value)
  (unless (gascity-name? value)
    (raise (formatted-message
            (G_ "gascity: ~a: field 'name' must match \
[a-zA-Z0-9][a-zA-Z0-9_-]*, \
got ~s")
            record value))))


;;;
;;; Workspace service records.
;;;

;; `[service.publication]' and `[webhook.publication]': how the platform edge
;; may expose a service or a webhook.
(define-configuration gascity-service-publication-configuration
  (visibility
   maybe-string
   "\"private\", \"public\" or \"tenant\" (gated by tenant auth at the
platform edge).  Unset: private, or public for a service with publish-mode
\"direct\".")
  (hostname
   maybe-string
   "A single DNS label for the published URL.  Unset: derived from the name.")
  (allow-websockets?
   maybe-boolean
   "Permit websocket upgrades on the published route.")
  (prefix gascity-))

(define (validate-service-publication config)
  "Raise, for CONFIG, a <gascity-service-publication-configuration>, when
`visibility' is not one gc knows or `hostname' is not a single DNS label."
  (define record "gascity-service-publication-configuration")
  (match-record config <gascity-service-publication-configuration>
    (visibility hostname allow-websockets?)
    (gascity-validate-enum record "visibility" visibility
                        %gascity-publication-visibilities)
    (unless (or (gascity-blank? hostname) (gascity-dns-label? hostname))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'hostname' must be a single DNS label, \
got ~s")
              record hostname)))))

(define-gascity-record gascity-service-publication-configuration
  (validate validate-service-publication))

(define %gascity-publication-visibilities
  '("private" "public" "tenant"))


;; `[service.workflow]': a service implemented by the controller itself.
(define-configuration gascity-service-workflow-configuration
  (contract
   maybe-string
   "The built-in workflow handler; required for a service of kind
\"workflow\".")
  (prefix gascity-))

(define-gascity-record gascity-service-workflow-configuration)


;; `[service.process]': a local process the controller supervises and
;; reverse-proxies under /svc/NAME.
(define-configuration gascity-service-process-configuration
  (command
   maybe-list-of-strings-or-gexps
   "The argv of the process (not a shell command line), whose elements may be
gexps; required for a service of kind \"proxy_process\".")
  (health-path
   maybe-string
   "A URL path probed before the service is marked ready.")
  (prefix gascity-))

(define (validate-service-process config)
  "Raise, for CONFIG, a <gascity-service-process-configuration>, when
`command' is not a list of strings and gexps."
  (match-record config <gascity-service-process-configuration>
    (command health-path)
    (unless (or (toml-unset? command)
                (and (list? command)
                     (every (lambda (argument)
                              (or (string? argument) (gexp? argument)))
                            command)))
      (raise (formatted-message
              (G_ "gascity: gascity-service-process-configuration: field \
'command' must be an argv list of strings and gexps or 'unset, got ~s")
              command)))))

(define-gascity-record gascity-service-process-configuration
  (validate validate-service-process))


;; `[[service]]' of `city.toml' and `pack.toml': a workspace-owned HTTP
;; service mounted under /svc/NAME.
(define-configuration gascity-service-configuration
  (name
   string
   "The unique service name and mount segment, `[a-zA-Z0-9][a-zA-Z0-9_-]*'.")
  (kind
   maybe-string
   "\"workflow\" (needs `workflow') or \"proxy_process\" (needs `process').
Unset: \"workflow\".")
  (publish-mode
   maybe-string
   "\"private\" or \"direct\" (reuse the API listener; the legacy way to ask
for a public service).  Unset: \"private\".")
  (state-root
   maybe-string
   "The state directory, relative to the city and below .gc/services/. Unset:
.gc/services/NAME.")
  (publication
   maybe-gascity-service-publication-configuration
   "The `[publication]' table.")
  (workflow
   maybe-gascity-service-workflow-configuration
   "For kind \"workflow\".")
  (process
   maybe-gascity-service-process-configuration
   "For kind \"proxy_process\".")
  (prefix gascity-))

(define (validate-service config)
  "Raise, for CONFIG, a <gascity-service-configuration>, on what gc's
`ValidateServices' rejects for a single service: a bad `name', `kind' or
`publish-mode', a `state-root' outside `.gc/services/', a workflow service
without `workflow.contract', a proxy service without `process.command', and
publish-mode \"direct\" combined with a non-public `publication'."
  (define record "gascity-service-configuration")
  (match-record config <gascity-service-configuration>
    (name kind publish-mode state-root publication workflow process)
    (gascity-validate-mount-name record name)
    (gascity-validate-enum record "kind" kind '("workflow" "proxy_process"))
    (gascity-validate-enum
     record "publish_mode" publish-mode '("private" "direct"))
    ;; gc reads an empty state root as the default one.
    (unless (or (toml-unset? state-root)
                (equal? state-root "")
                (and (string? state-root)
                     (gascity-service-state-root? state-root)))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'state_root' must be a relative file \
name below .gc/services/, got ~s")
              record name state-root)))
    (if (equal? kind "proxy_process")
        (let ((command (if (toml-unset? process)
                           'unset
                           (gascity-service-process-configuration-command
                            process))))
          (when (or (toml-unset? command)
                    (null? command)
                    (gascity-blank? (car command)))
            (raise (formatted-message
                    (G_ "gascity: ~a ~s: kind \"proxy_process\" requires a \
'process' with a non-empty 'command'")
                    record name))))
        (when (or (toml-unset? workflow)
                  (gascity-blank?
                   (gascity-service-workflow-configuration-contract workflow)))
          (raise (formatted-message
                  (G_ "gascity: ~a ~s: kind \"workflow\" (the default) \
requires a 'workflow' with a 'contract'")
                  record name))))
    (when (and (equal? publish-mode "direct")
               (gascity-set? publication)
               (not (member
                     (gascity-service-publication-configuration-visibility
                      publication)
                     (list %unset-value 'unset "" "public"))))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: publish-mode \"direct\" requires the \
visibility of 'publication' to be 'unset or \"public\"")
              record name)))
    (when (and (not (equal? kind "proxy_process"))
               (gascity-set? workflow))
      (gascity-validate-enum
       "gascity-service-workflow-configuration" "contract"
       (gascity-service-workflow-configuration-contract workflow)
       %gascity-workflow-contracts))))

(define-gascity-record gascity-service-configuration
  (validate validate-service))

(define (gascity-clean-relative-file-name file-name)
  "Return the components of FILE-NAME, a relative file name, with empty and
`.' components dropped and `..' resolved, as Go's `filepath.Clean' does; or #f
when FILE-NAME is absolute or climbs above its starting directory."
  (and (not (string-prefix? "/" file-name))
       (let loop ((components (string-split file-name #\/))
                  (result '()))
         (cond
          ((null? components) (reverse result))
          ((member (car components) '("" "."))
           (loop (cdr components) result))
          ((string=? (car components) "..")
           (and (pair? result) (loop (cdr components) (cdr result))))
          (else
           (loop (cdr components) (cons (car components) result)))))))

(define (gascity-service-state-root? state-root)
  "Return #t if STATE-ROOT, a string, names a directory strictly below
`.gc/services/', which is where gc requires a service's state to live."
  (let ((components (gascity-clean-relative-file-name state-root)))
    (and components
         (> (length components) 2)
         (equal? (take components 2) '(".gc" "services")))))

(define %gascity-workflow-contracts
  ;; The workflow contracts gc registers; it refuses any other.
  '("gc.healthz.v1"))



;;;
;;; API and chat-session records.
;;;

;; `[api]': the HTTP API server of the controller.
(define-configuration gascity-api-configuration
  (port
   maybe-integer
   "Unset: 9443; 0 disables the API server.")
  (bind
   maybe-string
   "Unset: \"127.0.0.1\".")
  (allow-mutations?
   maybe-boolean
   "Allow mutations although `bind' is not a loopback address, where the API
is otherwise read-only.")
  (write-auth-verify-key
   maybe-string
   "Public keys that verify signed write grants, as comma-separated
\"KID:BASE64-ED25519-PUBLIC-KEY\" entries.  When set, every mutation of a
registered city needs a grant.  GC_CITY_WRITE_PUBKEY overrides it.")
  (write-auth-required?
   maybe-boolean
   "Make a missing `write-auth-verify-key' a startup error instead of an open
write plane.")
  (write-auth-allow-unverified?
   maybe-boolean
   "Acknowledge a non-loopback `bind' with `allow-mutations?' and no write
verification key, which gc otherwise refuses to start with.")
  (read-auth-verify-key
   maybe-string
   "Public keys that verify signed read grants of /v0/city/NAME, in the
format of `write-auth-verify-key'.  GC_CITY_READ_PUBKEY overrides it.")
  (read-auth-required?
   maybe-boolean
   "Make a missing `read-auth-verify-key' a startup error.")
  (prefix gascity-))

(define-gascity-record gascity-api-configuration)


;; `[chat_sessions]': idle handling of chat sessions.
(define-configuration gascity-chat-sessions-configuration
  (idle-timeout
   maybe-duration
   "How long a detached chat session may idle before it is suspended. Unset
or \"0\": never.")
  (grace-period
   maybe-duration
   "How long a new manual session is protected from idle sleep.  Unset:
\"10m\"; \"0\" disables the protection.")
  (prefix gascity-))

(define-gascity-record gascity-chat-sessions-configuration)



;;;
;;; Messaging records.
;;;

;; `[[extmsg.default_route]]': where conversations of one external messaging
;; provider go when nothing else claims them.
(define-configuration gascity-extmsg-default-route-configuration
  (provider
   string
   "The provider name its adapter registers, such as \"telegram\"; matched
case-insensitively.")
  (account-id
   maybe-string
   "Narrow the route to one adapter account.  Unset: every account without a
route of its own.")
  (agent
   string
   "The agent to route to; it must resolve to a configured named session.")
  (prefix gascity-))

(define (validate-extmsg-default-route config)
  "Raise, for CONFIG, a <gascity-extmsg-default-route-configuration>, when
CONFIG breaks a rule gc enforces."
  (define record "gascity-extmsg-default-route-configuration")
  (match-record config <gascity-extmsg-default-route-configuration>
    (provider account-id agent)
    (gascity-validate-required-string record "provider" provider)
    (gascity-validate-required-string record "agent" agent)))

(define-gascity-record gascity-extmsg-default-route-configuration
  (validate validate-extmsg-default-route))


;; `[extmsg]': the external-messaging fabric.
(define-configuration gascity-extmsg-configuration
  (default-routes
   maybe-list-of-gascity-extmsg-default-route-configuration
   "Emitted as `[[extmsg.default_route]]'.  Unset: a conversation with no
binding and no group route reaches no agent.")
  (prefix gascity-))

(define-gascity-record gascity-extmsg-configuration)


;; `[mail]': the mail backend and its retention.
(define-configuration gascity-mail-configuration
  (provider
   maybe-string-or-gexp
   "\"fake\", \"fail\" or \"exec:SCRIPT\".  Unset: mail stored as beads.")
  (retention-ttl
   maybe-duration
   "How long a read message is kept before it is purged and its bead closed.
Unset: nothing is purged and read mail beads close after 60 minutes; \"0\":
neither happens.")
  (unread-retention-ttl
   maybe-duration
   "How long a never-read mail bead stays open.  Unset or \"0\": forever.")
  (prefix gascity-))

(define-gascity-record gascity-mail-configuration)


;; `[usage]': where usage facts go.
(define-configuration gascity-usage-configuration
  (provider
   maybe-string-or-gexp
   "\"local\", \"discard\", \"fake\" or \"exec:SCRIPT\" (one JSON fact per
line on its standard input).  Unset: \"local\", the file .gc/usage.jsonl.")
  (prefix gascity-))

(define-gascity-record gascity-usage-configuration)



;;;
;;; Webhook records.
;;;

;; `[webhook.verify]': how an inbound delivery is authenticated.
(define-configuration gascity-webhook-verify-configuration
  (scheme
   maybe-string
   "\"github-hmac-sha256\", \"hmac-sha256\", \"slack-v0\",
\"discord-ed25519\" or \"jwt-jwks\".  Required.")
  (secret-env
   maybe-string
   "The name of the environment variable holding the HMAC key (or the
discord-ed25519 public key), starting with \"GC_WEBHOOK_\".  Required for
every scheme but jwt-jwks.")
  (secret-key
   maybe-string
   "A label for the secret's rotation slot.  Unset: `secret-env'.")
  (signature-header
   maybe-string
   "The header carrying the signature; required for the generic hmac-sha256
scheme.  Unset: the scheme's own header.")
  (event-header
   maybe-string
   "The header carrying the event type.  Unset: the scheme's own header.")
  (dedup-header
   maybe-string
   "The header reported as the delivery id on webhook.received events (it
does not key deduplication).")
  (timestamp-header
   maybe-string
   "A header carrying a signed timestamp, for replay defense.")
  (replay-window
   maybe-duration
   "The accepted timestamp skew, at most 15 minutes.  Unset: the scheme's
default.")
  (issuer
   maybe-string
   "Ignored by gc: a jwt-jwks trust anchor comes from `jwt-policies' of
<gascity-webhook-policy-configuration>, which a pack cannot write.")
  (jwks-url
   maybe-string
   "The `jwks_url' key.")
  (audience
   maybe-string
   "The `audience' key.")
  (bearer-env
   maybe-string
   "The name of an environment variable, starting with \"GC_WEBHOOK_\", that
holds a bearer token checked in addition to the signature.")
  (allowed-cidrs
   maybe-list-of-strings
   "Source addresses or CIDRs deliveries are accepted from.  Unset: any.")
  (prefix gascity-))

(define (validate-webhook-verify config)
  "Raise, for CONFIG, a <gascity-webhook-verify-configuration>, when `scheme'
is not one gc knows, when a scheme that needs a secret has no `secret-env',
when the generic HMAC scheme has no `signature-header', and when `secret-env'
or `bearer-env' is not an environment variable name in the `GC_WEBHOOK_'
namespace."
  (define record "gascity-webhook-verify-configuration")
  (match-record config <gascity-webhook-verify-configuration>
    (scheme secret-env secret-key signature-header event-header dedup-header
            timestamp-header replay-window issuer jwks-url audience bearer-env
            allowed-cidrs)
    (gascity-validate-enum record "scheme" scheme %gascity-webhook-schemes)
    (when (and (gascity-set? scheme)
               (not (string=? scheme "jwt-jwks"))
               (gascity-blank? secret-env))
      (raise (formatted-message
              (G_ "gascity: ~a: scheme ~s requires 'secret-env', the name of \
the environment variable holding the secret")
              record scheme)))
    (when (and (equal? scheme "hmac-sha256")
               (gascity-blank? signature-header))
      (raise (formatted-message
              (G_ "gascity: ~a: scheme \"hmac-sha256\" requires \
'signature-header', the request header carrying the signature")
              record)))
    (gascity-validate-webhook-env "secret_env" secret-env)
    (gascity-validate-webhook-env "bearer_env" bearer-env)))

(define-gascity-record gascity-webhook-verify-configuration
  (validate validate-webhook-verify))

(define %gascity-webhook-schemes
  '("github-hmac-sha256" "hmac-sha256" "slack-v0" "discord-ed25519"
    "jwt-jwks"))

;; gc confines webhook secrets to this namespace because packs can write
;; `[webhook.verify]' and must not name arbitrary variables.
(define %gascity-webhook-secret-env-prefix "GC_WEBHOOK_")

(define (gascity-validate-webhook-env field value)
  "Raise unless VALUE, the FIELD (`secret-env' or `bearer-env') of a
<gascity-webhook-verify-configuration>, is blank or the name of an
environment variable in the `GC_WEBHOOK_' namespace."
  (unless (gascity-blank? value)
    (let ((name (and (string? value) (string-trim-both value))))
      (unless (and name
                   (gascity-identifier? name)
                   (string-prefix? %gascity-webhook-secret-env-prefix name))
        (raise (formatted-message
                (G_ "gascity: gascity-webhook-verify-configuration: field \
'~a' must be the name of an environment variable starting with ~s (the \
variable holds the secret; the field never does), got ~s")
                field %gascity-webhook-secret-env-prefix value))))))


;; `[[webhook.rule]]': one verified provider event mapped to a dispatch
;; target.
(define-configuration gascity-webhook-rule-configuration
  (event
   string
   "The provider event type, such as \"pull_request\".")
  (match
   maybe-string-map
   "Alist of dotted payload paths to the exact values they must have.")
  (order
   maybe-string
   "The order to dispatch; required unless `target' is \"conversation\".")
  (rig
   maybe-string
   "The rig the order runs in.  Unset: the webhook's scope.")
  (target
   maybe-string
   "\"order\" (the default) or \"conversation\" (route into external
messaging).")
  (args
   maybe-string-map
   "Alist of order parameter names to the \"{{payload.path}}\" projections
that fill them.")
  (prefix gascity-))

(define (validate-webhook-rule config)
  "Raise, for CONFIG, a <gascity-webhook-rule-configuration>, when `target'
is not one gc knows, when an order rule names no `order', and when a key of
`args' is not an identifier."
  (define record "gascity-webhook-rule-configuration")
  (match-record config <gascity-webhook-rule-configuration>
    (event match order rig target args)
    (gascity-validate-required-string record "event" event)
    (gascity-validate-enum record "target" target '("order" "conversation"))
    (when (and (not (equal? target "conversation"))
               (gascity-blank? order))
      (raise (formatted-message
              (G_ "gascity: ~a: the rule for event ~s needs an 'order' unless \
its 'target' is \"conversation\"")
              record event)))
    (when (gascity-set? args)
      (for-each (lambda (entry)
                  (unless (and (pair? entry) (gascity-identifier? (car entry)))
                    (raise (formatted-message
                            (G_ "gascity: ~a: field 'args' must be an alist \
whose keys match [a-zA-Z_][a-zA-Z0-9_]*, got the entry ~s")
                            record entry)))
                  (when (member (car entry) %gascity-reserved-exec-env-keys)
                    (raise (formatted-message
                            (G_ "gascity: ~a: field 'args' has the key ~s, an \
environment key the controller owns and a webhook payload may not set")
                            record (car entry)))))
                args))))

(define-gascity-record gascity-webhook-rule-configuration
  (validate validate-webhook-rule))

(define %gascity-reserved-exec-env-keys
  ;; Exec environment keys the controller owns (gc's `IsReservedExecEnvKey').
  '("BD_BACKUP_ENABLED" "BD_EXPORT_AUTO" "BEADS_ACTOR" "BEADS_BACKUP_ENABLED"
    "BEADS_CREDENTIALS_FILE" "BEADS_DIR" "BEADS_DOLT_AUTO_START"
    "BEADS_DOLT_PASSWORD" "BEADS_DOLT_SERVER_HOST" "BEADS_DOLT_SERVER_PORT"
    "BEADS_DOLT_SERVER_SOCKET" "BEADS_DOLT_SERVER_TLS"
    "BEADS_DOLT_SERVER_USER" "BEADS_DOLT_SYNC_CLI_REMOTES"
    "BEADS_ROUTING_MODE" "BD_DOLT_SYNC_CLI_REMOTES" "BD_ROUTING_MODE"
    "GC_BEADS" "GC_BEADS_PREFIX" "GC_BEADS_SCOPE_ROOT" "GC_CITY"
    "GC_CITY_PATH" "GC_CITY_ROOT" "GC_CITY_RUNTIME_DIR"
    "GC_CONTROL_DISPATCHER_TRACE_DEFAULT" "GC_DOLT" "GC_DOLT_CONFIG_FILE"
    "GC_DOLT_DATA_DIR" "GC_DOLT_HOST" "GC_DOLT_LOCK_FILE" "GC_DOLT_LOG_FILE"
    "GC_DOLT_MANAGED_LOCAL" "GC_DOLT_PASSWORD" "GC_DOLT_PID_FILE"
    "GC_DOLT_PORT" "GC_DOLT_STATE_FILE" "GC_DOLT_USER" "GC_PACK_DIR"
    "GC_PACK_NAME" "GC_PACK_STATE_DIR" "GC_RIG" "GC_RIG_ROOT" "GC_STORE_ROOT"
    "GC_STORE_SCOPE" "ORDER_DIR" "PACK_DIR"))


;; `[[webhook]]' of `city.toml' and `pack.toml': an inbound HTTP receiver
;; mounted under /v0/city/CITY/hook/NAME.
(define-configuration gascity-webhook-configuration
  (name
   string
   "The unique webhook name and mount segment, `[a-zA-Z0-9][a-zA-Z0-9_-]*'.")
  (scope
   maybe-string
   "\"city\" (the default) or \"rig\".")
  (rig
   maybe-string
   "Required with scope \"rig\", refused otherwise.")
  (publication
   maybe-gascity-service-publication-configuration
   "Unset: private.  A public webhook from a pack is capped to \"tenant\"
unless the city grants it in `allow-public' of `[webhooks]'.")
  (verify
   maybe-gascity-webhook-verify-configuration
   "Required with a `scheme': the schema allows it to be absent, but gc
refuses a webhook without one.")
  (rules
   maybe-list-of-gascity-webhook-rule-configuration
   "Emitted as `[[webhook.rule]]'; at least one is required.")
  (max-per-minute
   maybe-integer
   "A per-minute request ceiling that can only lower the operator's
`rate-limit'.  Unset or 0: the operator's limit.")
  (prefix gascity-))

(define (validate-webhook config)
  "Raise, for CONFIG, a <gascity-webhook-configuration>, on what gc's
`ValidateWebhooks' rejects for a single webhook: a bad `name' or `scope', a
`rig' that does not go with the scope, a negative `max-per-minute', a missing
`verify' scheme and an empty list of `rules'."
  (define record "gascity-webhook-configuration")
  (match-record config <gascity-webhook-configuration>
    (name scope rig publication verify rules max-per-minute)
    (gascity-validate-mount-name record name)
    (gascity-validate-enum record "scope" scope '("city" "rig"))
    (if (equal? scope "rig")
        (when (gascity-blank? rig)
          (raise (formatted-message
                  (G_ "gascity: ~a ~s: scope \"rig\" requires the field 'rig'")
                  record name)))
        (unless (gascity-blank? rig)
          (raise (formatted-message
                  (G_ "gascity: ~a ~s: field 'rig' is only valid with scope \
\"rig\", got ~s")
                  record name rig))))
    (gascity-validate-integer record "max_per_minute" max-per-minute
                              #:minimum 0)
    (when (or (toml-unset? verify)
              (gascity-blank?
               (gascity-webhook-verify-configuration-scheme verify)))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'verify' is required and must set a \
'scheme'")
              record name)))
    (when (or (toml-unset? rules) (null? rules))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'rules' needs at least one \
<gascity-webhook-rule-configuration>")
              record name)))))

(define-gascity-record gascity-webhook-configuration
  (validate validate-webhook))



;;;
;;; Webhook policy records.
;;;

;; `[[webhooks.allow_public]]': the operator's consent to one public webhook
;; that a pack or fragment contributes.
(define-configuration gascity-webhook-allow-public-configuration
  (name
   string
   "The `name' key.")
  (source
   string
   "The pack or fragment directory the webhook comes from; the grant covers
no other source.")
  (digest
   maybe-string
   "The digest gc prints when it caps the webhook.  Unset: the grant has no
effect.")
  (prefix gascity-))

(define (validate-webhook-allow-public config)
  "Raise, for CONFIG, a <gascity-webhook-allow-public-configuration>, when
CONFIG breaks a rule gc enforces."
  (define record "gascity-webhook-allow-public-configuration")
  (match-record config <gascity-webhook-allow-public-configuration>
    (name source digest)
    (gascity-validate-required-string record "name" name)
    (gascity-validate-required-string record "source" source)))

(define-gascity-record gascity-webhook-allow-public-configuration
  (validate validate-webhook-allow-public))


;; `[[webhooks.jwt_policy]]': the trust anchor of one jwt-jwks webhook.  All
;; of it is public material.
(define-configuration gascity-webhook-jwt-policy-configuration
  (name
   string
   "The `name' key.")
  (issuer
   string
   "The exact \"iss\" claim a token must carry.")
  (audience
   string
   "The \"aud\" claim a token must carry.")
  (jwks-url
   string
   "The https URL publishing the issuer's signing keys.")
  (prefix gascity-))

(define (validate-webhook-jwt-policy config)
  "Raise, for CONFIG, a <gascity-webhook-jwt-policy-configuration>, when
CONFIG breaks a rule gc enforces."
  (define record "gascity-webhook-jwt-policy-configuration")
  (match-record config <gascity-webhook-jwt-policy-configuration>
    (name issuer audience jwks-url)
    (gascity-validate-required-string record "name" name)
    (gascity-validate-required-string record "issuer" issuer)
    (gascity-validate-required-string record "audience" audience)
    (gascity-validate-required-string record "jwks_url" jwks-url)))

(define-gascity-record gascity-webhook-jwt-policy-configuration
  (validate validate-webhook-jwt-policy))


;; `[[webhooks.rate_limit.override]]': the operator's limit for one webhook.
(define-configuration gascity-webhook-rate-limit-override-configuration
  (name
   string
   "The `name' key.")
  (per-minute
   maybe-integer
   "Sustained requests per minute; may raise or lower the default.")
  (burst
   maybe-integer
   "The `burst' key.")
  (prefix gascity-))

(define (validate-webhook-rate-limit-override config)
  "Raise, for CONFIG, a <gascity-webhook-rate-limit-override-configuration>,
when CONFIG breaks a rule gc enforces."
  (define record "gascity-webhook-rate-limit-override-configuration")
  (match-record config <gascity-webhook-rate-limit-override-configuration>
    (name per-minute burst)
    (gascity-validate-required-string record "name" name)))

(define-gascity-record gascity-webhook-rate-limit-override-configuration
  (validate validate-webhook-rate-limit-override))


;; `[webhooks.rate_limit]': the operator's flood defense for every webhook.
(define-configuration gascity-webhook-rate-limit-configuration
  (per-minute
   maybe-integer
   "Sustained requests per minute of a webhook.  Unset or 0: 300.")
  (burst
   maybe-integer
   "Token-bucket burst allowance.  Unset or 0: 60.")
  (overrides
   maybe-list-of-gascity-webhook-rate-limit-override-configuration
   "Emitted as `[[webhooks.rate_limit.override]]'.")
  (prefix gascity-))

(define-gascity-record gascity-webhook-rate-limit-configuration)


;; `[webhooks]' of `city.toml': the operator's webhook governance.  gc reads
;; it from the root `city.toml' only, never from a pack or a fragment, so a
;; pack cannot grant itself public exposure, a trust anchor or a higher rate
;; limit.
(define-configuration gascity-webhook-policy-configuration
  (allow-public
   maybe-list-of-gascity-webhook-allow-public-configuration
   "Unset: every public webhook of a pack or fragment is capped to
\"tenant\".")
  (jwt-policies
   maybe-list-of-gascity-webhook-jwt-policy-configuration
   "Emitted as `[[webhooks.jwt_policy]]'.  Unset: no jwt-jwks webhook can
verify a delivery.")
  (rate-limit
   maybe-gascity-webhook-rate-limit-configuration
   "The `[rate_limit]' table.")
  (prefix gascity-))

(define-gascity-record gascity-webhook-policy-configuration)


;;; services.scm ends here
