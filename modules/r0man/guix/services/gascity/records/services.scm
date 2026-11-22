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
;;; The hand-written records for the HTTP-facing tables of `city.toml' and
;;; `pack.toml': workspace services (`[[service]]'), the HTTP API (`[api]'),
;;; chat sessions (`[chat_sessions]'), external messaging (`[extmsg]'), mail
;;; (`[mail]'), the usage sink (`[usage]'), inbound webhooks (`[[webhook]]')
;;; and the operator's webhook policy (`[webhooks]').
;;;
;;; The conventions and the serializer helpers are documented in
;;; `(r0man guix services gascity fields)'.  On top of them, the `->toml'
;;; procedures here check what `gc' itself rejects when it loads the
;;; configuration (`ValidateServices' and `ValidateWebhooks' in gc's
;;; internal/config), so that a typo fails when the system is built and not
;;; when the supervisor starts.
;;;
;;; No field of this module holds a secret.  A webhook's HMAC key, Discord
;;; public key or bearer token is named by an environment variable
;;; (`secret-env', `bearer-env') that the supervisor resolves; the grant
;;; verification keys of `[api]' and the JWT trust anchors of `[webhooks]' are
;;; public material.
;;;
;;; Code:

(define-module (r0man guix services gascity records services)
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

;; The shared validators live in `(r0man guix services gascity fields)'.
;; What is left here is specific to the names gc mounts as URL path segments.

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
(define-record-type* <gascity-service-publication-configuration>
  gascity-service-publication-configuration
  make-gascity-service-publication-configuration
  gascity-service-publication-configuration?
  ;; "private", "public" or "tenant" (gated by tenant auth at the platform
  ;; edge).  Unset: private, or public for a service with publish-mode
  ;; "direct".
  (visibility        gascity-service-publication-configuration-visibility
                     (default 'unset))
  ;; String: a single DNS label for the published URL.  Unset: derived from
  ;; the name of the service or webhook.
  (hostname          gascity-service-publication-configuration-hostname
                     (default 'unset))
  ;; Boolean: permit websocket upgrades on the published route.  Unset:
  ;; false.
  (allow-websockets? gascity-service-publication-configuration-allow-websockets?
                     (default 'unset)))

(define %gascity-publication-visibilities
  '("private" "public" "tenant"))

(define (gascity-service-publication-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-service-publication-configuration>.  Raise when `visibility' is not
one gc knows or `hostname' is not a single DNS label."
  (define record "gascity-service-publication-configuration")
  (match-record config <gascity-service-publication-configuration>
    (visibility hostname allow-websockets?)
    (gascity-validate-enum record "visibility" visibility
                        %gascity-publication-visibilities)
    (unless (or (gascity-blank? hostname) (gascity-dns-label? hostname))
      (raise (formatted-message
              (G_ "gascity: ~a: field 'hostname' must be a single DNS label, \
got ~s")
              record hostname)))
    (append
     (gascity-serialize-maybe-string "visibility" visibility)
     (gascity-serialize-maybe-string "hostname" hostname)
     (gascity-serialize-maybe-boolean "allow_websockets" allow-websockets?))))

;; `[service.workflow]': a service implemented by the controller itself.
(define-record-type* <gascity-service-workflow-configuration>
  gascity-service-workflow-configuration
  make-gascity-service-workflow-configuration
  gascity-service-workflow-configuration?
  ;; String: the built-in workflow handler.  Required by gc for a service of
  ;; kind "workflow"; there is no default.
  (contract gascity-service-workflow-configuration-contract
            (default 'unset)))

(define (gascity-service-workflow-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-service-workflow-configuration>."
  (match-record config <gascity-service-workflow-configuration>
    (contract)
    (gascity-serialize-maybe-string "contract" contract)))

;; `[service.process]': a local process the controller supervises and
;; reverse-proxies under /svc/NAME.
(define-record-type* <gascity-service-process-configuration>
  gascity-service-process-configuration
  make-gascity-service-process-configuration
  gascity-service-process-configuration?
  ;; List of strings or gexps: the argv of the process, not a shell command
  ;; line; an element may be a gexp such as (file-append package "/bin/x").
  ;; Required by gc for a service of kind "proxy_process".
  (command     gascity-service-process-configuration-command
               (default 'unset))
  ;; String: a URL path probed on the local listener before the service is
  ;; marked ready.  Unset: no health probe.
  (health-path gascity-service-process-configuration-health-path
               (default 'unset)))

(define (gascity-service-process-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-service-process-configuration>.  Raise when `command' is not a list
of strings and gexps."
  (match-record config <gascity-service-process-configuration>
    (command health-path)
    (unless (or (eq? command 'unset)
                (and (list? command)
                     (every (lambda (argument)
                              (or (string? argument) (gexp? argument)))
                            command)))
      (raise (formatted-message
              (G_ "gascity: gascity-service-process-configuration: field \
'command' must be an argv list of strings and gexps or 'unset, got ~s")
              command)))
    (append
     (gascity-serialize-list-of-strings "command" command)
     (gascity-serialize-maybe-string "health_path" health-path))))

;; `[[service]]' of `city.toml' and `pack.toml': a workspace-owned HTTP
;; service mounted under /svc/NAME.
(define-record-type* <gascity-service-configuration>
  gascity-service-configuration
  make-gascity-service-configuration
  gascity-service-configuration?
  ;; String, required: the unique service name and mount segment,
  ;; `[a-zA-Z0-9][a-zA-Z0-9_-]*'.
  (name         gascity-service-configuration-name)
  ;; "workflow" (needs `workflow') or "proxy_process" (needs `process').
  ;; Unset: "workflow".
  (kind         gascity-service-configuration-kind
                (default 'unset))
  ;; "private" or "direct" (reuse the API listener; the legacy way to ask for
  ;; a public service).  Unset: "private".
  (publish-mode gascity-service-configuration-publish-mode
                (default 'unset))
  ;; String: the service's state directory, relative to the city and below
  ;; .gc/services/.  Unset: .gc/services/NAME.
  (state-root   gascity-service-configuration-state-root
                (default 'unset))
  ;; A <gascity-service-publication-configuration>.  Unset: not published
  ;; beyond what `publish-mode' implies.
  (publication  gascity-service-configuration-publication
                (default 'unset))
  ;; A <gascity-service-workflow-configuration>, for kind "workflow".
  (workflow     gascity-service-configuration-workflow
                (default 'unset))
  ;; A <gascity-service-process-configuration>, for kind "proxy_process".
  (process      gascity-service-configuration-process
                (default 'unset)))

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
  ;; The workflow contracts this gc registers
  ;; (internal/workspacesvc/workflow_*.go); it refuses any other.
  '("gc.healthz.v1"))

(define (gascity-service-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-service-configuration>.  Raise on what gc's `ValidateServices'
rejects for a single service: a bad `name', `kind' or `publish-mode', a
`state-root' outside `.gc/services/', a workflow service without
`workflow.contract', a proxy service without `process.command', and
publish-mode \"direct\" combined with a non-public `publication'."
  (define record "gascity-service-configuration")
  (match-record config <gascity-service-configuration>
    (name kind publish-mode state-root publication workflow process)
    (gascity-validate-mount-name record name)
    (gascity-validate-enum record "kind" kind '("workflow" "proxy_process"))
    (gascity-validate-enum
     record "publish_mode" publish-mode '("private" "direct"))
    ;; gc reads an empty state root as the default one.
    (unless (or (eq? state-root 'unset)
                (equal? state-root "")
                (and (string? state-root)
                     (gascity-service-state-root? state-root)))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'state_root' must be a relative file \
name below .gc/services/, got ~s")
              record name state-root)))
    (if (equal? kind "proxy_process")
        (let ((command (if (eq? process 'unset)
                           'unset
                           (gascity-service-process-configuration-command
                            process))))
          (when (or (eq? command 'unset)
                    (null? command)
                    (gascity-blank? (car command)))
            (raise (formatted-message
                    (G_ "gascity: ~a ~s: kind \"proxy_process\" requires a \
'process' with a non-empty 'command'")
                    record name))))
        (when (or (eq? workflow 'unset)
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
                     '(unset "" "public"))))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: publish-mode \"direct\" requires the \
visibility of 'publication' to be 'unset or \"public\"")
              record name)))
    (when (and (not (equal? kind "proxy_process"))
               (gascity-set? workflow))
      (gascity-validate-enum
       "gascity-service-workflow-configuration" "contract"
       (gascity-service-workflow-configuration-contract workflow)
       %gascity-workflow-contracts))
    (append
     (gascity-serialize-string "name" name)
     (gascity-serialize-maybe-string "kind" kind)
     (gascity-serialize-maybe-string "publish_mode" publish-mode)
     (gascity-serialize-maybe-string "state_root" state-root)
     (gascity-serialize-subtable
      "publication" publication
      gascity-service-publication-configuration->toml)
     (gascity-serialize-subtable
      "workflow" workflow gascity-service-workflow-configuration->toml)
     (gascity-serialize-subtable
      "process" process gascity-service-process-configuration->toml))))


;;;
;;; API and chat-session records.
;;;

;; `[api]': the HTTP API server of the controller.
(define-record-type* <gascity-api-configuration>
  gascity-api-configuration
  make-gascity-api-configuration
  gascity-api-configuration?
  ;; Integer: the TCP port.  Unset: 9443; 0 disables the API server.
  (port                        gascity-api-configuration-port
                               (default 'unset))
  ;; String: the address to listen on.  Unset: "127.0.0.1".
  (bind                        gascity-api-configuration-bind
                               (default 'unset))
  ;; Boolean: allow mutations although `bind' is not a loopback address,
  ;; where the API is otherwise read-only.  Unset: false.
  (allow-mutations?            gascity-api-configuration-allow-mutations?
                               (default 'unset))
  ;; String: the public keys that verify signed write grants, one or more
  ;; comma-separated "KID:BASE64-ED25519-PUBLIC-KEY" entries.  These are
  ;; public keys, not secrets, and are written literally.  When set, every
  ;; mutation of a registered city needs a grant.  The environment variable
  ;; GC_CITY_WRITE_PUBKEY overrides it.  Unset: writes are not gated.
  (write-auth-verify-key       gascity-api-configuration-write-auth-verify-key
                               (default 'unset))
  ;; Boolean: make a missing `write-auth-verify-key' a startup error instead
  ;; of an open write plane.  Unset: false.
  (write-auth-required?        gascity-api-configuration-write-auth-required?
                               (default 'unset))
  ;; Boolean: acknowledge a non-loopback `bind' with `allow-mutations?' and
  ;; no write verification key, which gc otherwise refuses to start with.
  ;; Unset: false.
  (write-auth-allow-unverified?
   gascity-api-configuration-write-auth-allow-unverified?
   (default 'unset))
  ;; String: the public keys that verify signed read grants, in the format
  ;; of `write-auth-verify-key'; public keys, written literally.  The
  ;; environment variable GC_CITY_READ_PUBKEY overrides it.  Unset: reads of
  ;; /v0/city/NAME are not gated.
  (read-auth-verify-key        gascity-api-configuration-read-auth-verify-key
                               (default 'unset))
  ;; Boolean: make a missing `read-auth-verify-key' a startup error.  Unset:
  ;; false.
  (read-auth-required?         gascity-api-configuration-read-auth-required?
                               (default 'unset)))

(define (gascity-api-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-api-configuration>."
  (match-record config <gascity-api-configuration>
    (port bind allow-mutations? write-auth-verify-key write-auth-required?
          write-auth-allow-unverified? read-auth-verify-key read-auth-required?)
    (append
     (gascity-serialize-maybe-integer "port" port)
     (gascity-serialize-maybe-string "bind" bind)
     (gascity-serialize-maybe-boolean "allow_mutations" allow-mutations?)
     (gascity-serialize-maybe-string "write_auth_verify_key"
                                     write-auth-verify-key)
     (gascity-serialize-maybe-boolean "write_auth_required"
                                      write-auth-required?)
     (gascity-serialize-maybe-boolean "write_auth_allow_unverified"
                                      write-auth-allow-unverified?)
     (gascity-serialize-maybe-string "read_auth_verify_key"
                                     read-auth-verify-key)
     (gascity-serialize-maybe-boolean "read_auth_required"
                                      read-auth-required?))))

;; `[chat_sessions]': idle handling of chat sessions.
(define-record-type* <gascity-chat-sessions-configuration>
  gascity-chat-sessions-configuration
  make-gascity-chat-sessions-configuration
  gascity-chat-sessions-configuration?
  ;; Go duration string ("30m", "1h"): how long a detached chat session may
  ;; idle before it is suspended.  Unset or "0": never.
  (idle-timeout gascity-chat-sessions-configuration-idle-timeout
                (default 'unset))
  ;; Go duration string: how long a newly created manual session is protected
  ;; from idle sleep.  Unset: "10m"; "0" disables the protection.
  (grace-period gascity-chat-sessions-configuration-grace-period
                (default 'unset)))

(define (gascity-chat-sessions-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-chat-sessions-configuration>."
  (define record "gascity-chat-sessions-configuration")
  (match-record config <gascity-chat-sessions-configuration>
    (idle-timeout grace-period)
    (append
     (gascity-serialize-duration record "idle_timeout" idle-timeout)
     (gascity-serialize-duration record "grace_period" grace-period))))


;;;
;;; Messaging records.
;;;

;; `[[extmsg.default_route]]': where conversations of one external messaging
;; provider go when nothing else claims them.
(define-record-type* <gascity-extmsg-default-route-configuration>
  gascity-extmsg-default-route-configuration
  make-gascity-extmsg-default-route-configuration
  gascity-extmsg-default-route-configuration?
  ;; String, required: the provider name its adapter registers, for example
  ;; "telegram"; matched case-insensitively.
  (provider   gascity-extmsg-default-route-configuration-provider)
  ;; String: one adapter account to narrow the route to.  Unset: every
  ;; account of the provider without a route of its own.
  (account-id gascity-extmsg-default-route-configuration-account-id
              (default 'unset))
  ;; String, required: the agent to route to; it must resolve to a
  ;; configured named session.
  (agent      gascity-extmsg-default-route-configuration-agent))

(define (gascity-extmsg-default-route-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-extmsg-default-route-configuration>."
  (define record "gascity-extmsg-default-route-configuration")
  (match-record config <gascity-extmsg-default-route-configuration>
    (provider account-id agent)
    (gascity-validate-required-string record "provider" provider)
    (gascity-validate-required-string record "agent" agent)
    (append
     (gascity-serialize-string "provider" provider)
     (gascity-serialize-maybe-string "account_id" account-id)
     (gascity-serialize-string "agent" agent))))

;; `[extmsg]': the external-messaging fabric.
(define-record-type* <gascity-extmsg-configuration>
  gascity-extmsg-configuration
  make-gascity-extmsg-configuration
  gascity-extmsg-configuration?
  ;; List of <gascity-extmsg-default-route-configuration>, the
  ;; `[[extmsg.default_route]]' tables.  Unset: an inbound conversation with
  ;; no binding and no group route reaches no agent.
  (default-routes gascity-extmsg-configuration-default-routes
                  (default 'unset)))

(define (gascity-extmsg-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-extmsg-configuration>."
  (match-record config <gascity-extmsg-configuration>
    (default-routes)
    (gascity-serialize-subtables
     "default_route" default-routes
     gascity-extmsg-default-route-configuration->toml)))

;; `[mail]': the mail backend and its retention.
(define-record-type* <gascity-mail-configuration>
  gascity-mail-configuration
  make-gascity-mail-configuration
  gascity-mail-configuration?
  ;; String or gexp: "fake", "fail" or "exec:SCRIPT"; a gexp lets SCRIPT be a
  ;; store item.  Unset: beadmail, mail stored as beads.
  (provider             gascity-mail-configuration-provider
                        (default 'unset))
  ;; Go duration string: how long a read message is kept before it is purged
  ;; and its bead closed.  Unset: nothing is purged and read mail beads close
  ;; after 60 minutes; "0": neither happens.
  (retention-ttl        gascity-mail-configuration-retention-ttl
                        (default 'unset))
  ;; Go duration string: how long a never-read mail bead stays open.  Unset
  ;; or "0": unread mail is never closed.
  (unread-retention-ttl gascity-mail-configuration-unread-retention-ttl
                        (default 'unset)))

(define (gascity-mail-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-mail-configuration>."
  (define record "gascity-mail-configuration")
  (match-record config <gascity-mail-configuration>
    (provider retention-ttl unread-retention-ttl)
    (append
     (gascity-serialize-string-or-gexp "provider" provider)
     (gascity-serialize-duration record "retention_ttl" retention-ttl)
     (gascity-serialize-duration
      record "unread_retention_ttl" unread-retention-ttl))))

;; `[usage]': where usage facts go.
(define-record-type* <gascity-usage-configuration>
  gascity-usage-configuration
  make-gascity-usage-configuration
  gascity-usage-configuration?
  ;; String or gexp: "local", "discard", "fake" or "exec:SCRIPT" (one JSON
  ;; fact per line on its standard input); a gexp lets SCRIPT be a store
  ;; item.  Unset: "local", the file .gc/usage.jsonl.
  (provider gascity-usage-configuration-provider
            (default 'unset)))

(define (gascity-usage-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-usage-configuration>."
  (match-record config <gascity-usage-configuration>
    (provider)
    (gascity-serialize-string-or-gexp "provider" provider)))


;;;
;;; Webhook records.
;;;

;; `[webhook.verify]': how an inbound delivery is authenticated.
(define-record-type* <gascity-webhook-verify-configuration>
  gascity-webhook-verify-configuration
  make-gascity-webhook-verify-configuration
  gascity-webhook-verify-configuration?
  ;; "github-hmac-sha256", "hmac-sha256", "slack-v0", "discord-ed25519" or
  ;; "jwt-jwks".  gc requires it on every webhook.
  (scheme           gascity-webhook-verify-configuration-scheme
                    (default 'unset))
  ;; String: the NAME of the environment variable holding the HMAC key (or,
  ;; for discord-ed25519, the application's public key); never the secret
  ;; itself.  It must start with "GC_WEBHOOK_".  Required for every scheme
  ;; but jwt-jwks.
  (secret-env       gascity-webhook-verify-configuration-secret-env
                    (default 'unset))
  ;; String: a stable identifier of the secret's rotation slot; a label, not
  ;; key material.  Unset: the value of `secret-env'.
  (secret-key       gascity-webhook-verify-configuration-secret-key
                    (default 'unset))
  ;; String: the request header carrying the signature, for example
  ;; "X-Plane-Signature".  Required for the generic hmac-sha256 scheme.
  ;; Unset: the scheme's own header.
  (signature-header gascity-webhook-verify-configuration-signature-header
                    (default 'unset))
  ;; String: the request header carrying the provider's event type.  Unset:
  ;; the scheme's own header.
  (event-header     gascity-webhook-verify-configuration-event-header
                    (default 'unset))
  ;; String: the request header reported as the delivery id on
  ;; webhook.received events.  It does not key deduplication.  Unset: none.
  (dedup-header     gascity-webhook-verify-configuration-dedup-header
                    (default 'unset))
  ;; String: a request header carrying a signed timestamp, for replay
  ;; defense.  Unset: none.
  (timestamp-header gascity-webhook-verify-configuration-timestamp-header
                    (default 'unset))
  ;; Go duration string: the accepted skew of the signed timestamp; gc caps
  ;; it at 15 minutes.  Unset: the scheme's default.
  (replay-window    gascity-webhook-verify-configuration-replay-window
                    (default 'unset))
  ;; Strings: the jwt-jwks trust anchor.  gc does not read them: the trust
  ;; anchor of a jwt-jwks webhook comes from `jwt-policies' of
  ;; <gascity-webhook-policy-configuration>, which a pack cannot write.
  ;; Unset: nothing emitted.
  (issuer           gascity-webhook-verify-configuration-issuer
                    (default 'unset))
  (jwks-url         gascity-webhook-verify-configuration-jwks-url
                    (default 'unset))
  (audience         gascity-webhook-verify-configuration-audience
                    (default 'unset))
  ;; String: the NAME of an environment variable holding a bearer token
  ;; checked in addition to the signature; never the token itself.  It must
  ;; start with "GC_WEBHOOK_".  Unset: no bearer check.
  (bearer-env       gascity-webhook-verify-configuration-bearer-env
                    (default 'unset))
  ;; List of strings: the source addresses deliveries are accepted from, in
  ;; CIDR notation or as bare addresses.  Unset: any address.
  (allowed-cidrs    gascity-webhook-verify-configuration-allowed-cidrs
                    (default 'unset)))

(define %gascity-webhook-schemes
  '("github-hmac-sha256" "hmac-sha256" "slack-v0" "discord-ed25519"
    "jwt-jwks"))

;; The namespace of the environment variables a webhook may read its secret
;; material from (gc's `OperatorWebhookSecretEnvPrefix').  A pack writes
;; `[webhook.verify]', so gc keeps it from naming an arbitrary variable.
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

(define (gascity-webhook-verify-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-verify-configuration>.  Raise when `scheme' is not one gc
knows, when a scheme that needs a secret has no `secret-env', when the
generic HMAC scheme has no `signature-header', and when `secret-env' or
`bearer-env' is not an environment variable name in the `GC_WEBHOOK_'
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
    (gascity-validate-webhook-env "bearer_env" bearer-env)
    (append
     (gascity-serialize-maybe-string "scheme" scheme)
     (gascity-serialize-maybe-string "secret_env" secret-env)
     (gascity-serialize-maybe-string "secret_key" secret-key)
     (gascity-serialize-maybe-string "signature_header" signature-header)
     (gascity-serialize-maybe-string "event_header" event-header)
     (gascity-serialize-maybe-string "dedup_header" dedup-header)
     (gascity-serialize-maybe-string "timestamp_header" timestamp-header)
     (gascity-serialize-duration record "replay_window" replay-window)
     (gascity-serialize-maybe-string "issuer" issuer)
     (gascity-serialize-maybe-string "jwks_url" jwks-url)
     (gascity-serialize-maybe-string "audience" audience)
     (gascity-serialize-maybe-string "bearer_env" bearer-env)
     (gascity-serialize-list-of-strings "allowed_cidrs" allowed-cidrs))))

;; `[[webhook.rule]]': one verified provider event mapped to a dispatch
;; target.
(define-record-type* <gascity-webhook-rule-configuration>
  gascity-webhook-rule-configuration
  make-gascity-webhook-rule-configuration
  gascity-webhook-rule-configuration?
  ;; String, required: the provider event type, for example "pull_request".
  (event  gascity-webhook-rule-configuration-event)
  ;; Alist of strings: dotted payload paths and the exact values they must
  ;; have.  Unset: every delivery of the event matches.
  (match  gascity-webhook-rule-configuration-match
          (default 'unset))
  ;; String: the order to dispatch.  Required unless `target' is
  ;; "conversation".
  (order  gascity-webhook-rule-configuration-order
          (default 'unset))
  ;; String: the rig the dispatched order runs in.  Unset: the webhook's
  ;; scope.
  (rig    gascity-webhook-rule-configuration-rig
          (default 'unset))
  ;; "order" or "conversation" (route into external messaging).  Unset:
  ;; "order".
  (target gascity-webhook-rule-configuration-target
          (default 'unset))
  ;; Alist of strings: order parameter names (identifiers) and the
  ;; "{{payload.path}}" projections that fill them.  Unset: no arguments.
  (args   gascity-webhook-rule-configuration-args
          (default 'unset)))

(define %gascity-reserved-exec-env-keys
  ;; gc's `IsReservedExecEnvKey' (internal/orders/env.go).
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

(define (gascity-webhook-rule-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-rule-configuration>.  Raise when `target' is not one gc
knows, when an order rule names no `order', and when a key of `args' is not an
identifier."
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
                args))
    (append
     (gascity-serialize-string "event" event)
     (gascity-serialize-string-map "match" match)
     (gascity-serialize-maybe-string "order" order)
     (gascity-serialize-maybe-string "rig" rig)
     (gascity-serialize-maybe-string "target" target)
     (gascity-serialize-string-map "args" args))))

;; `[[webhook]]' of `city.toml' and `pack.toml': an inbound HTTP receiver
;; mounted under /v0/city/CITY/hook/NAME.
(define-record-type* <gascity-webhook-configuration>
  gascity-webhook-configuration
  make-gascity-webhook-configuration
  gascity-webhook-configuration?
  ;; String, required: the unique webhook name and mount segment,
  ;; `[a-zA-Z0-9][a-zA-Z0-9_-]*'.
  (name           gascity-webhook-configuration-name)
  ;; "city" or "rig".  Unset: "city".
  (scope          gascity-webhook-configuration-scope
                  (default 'unset))
  ;; String: the rig a rig-scoped webhook is bound to.  Required with scope
  ;; "rig", refused otherwise.
  (rig            gascity-webhook-configuration-rig
                  (default 'unset))
  ;; A <gascity-service-publication-configuration>.  Unset: private.  A
  ;; public webhook that comes from a pack is capped to "tenant" unless the
  ;; city grants it in `allow-public' of
  ;; <gascity-webhook-policy-configuration>.
  (publication    gascity-webhook-configuration-publication
                  (default 'unset))
  ;; A <gascity-webhook-verify-configuration> with a `scheme'.  The schema
  ;; lets it be absent, but gc refuses a webhook without one, so it is
  ;; required when the record is serialized.
  (verify         gascity-webhook-configuration-verify
                  (default 'unset))
  ;; List of <gascity-webhook-rule-configuration>, the `[[webhook.rule]]'
  ;; tables.  gc requires at least one.
  (rules          gascity-webhook-configuration-rules
                  (default 'unset))
  ;; Integer: a per-minute request ceiling the webhook imposes on itself.  It
  ;; can only lower the limit the operator sets in `rate-limit' of
  ;; <gascity-webhook-policy-configuration>.  Unset or 0: the operator's
  ;; limit.
  (max-per-minute gascity-webhook-configuration-max-per-minute
                  (default 'unset)))

(define (gascity-webhook-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-configuration>.  Raise on what gc's `ValidateWebhooks'
rejects for a single webhook: a bad `name' or `scope', a `rig' that does not
go with the scope, a negative `max-per-minute', a missing `verify' scheme and
an empty list of `rules'."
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
    (when (or (eq? verify 'unset)
              (gascity-blank?
               (gascity-webhook-verify-configuration-scheme verify)))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'verify' is required and must set a \
'scheme'")
              record name)))
    (when (or (eq? rules 'unset) (null? rules))
      (raise (formatted-message
              (G_ "gascity: ~a ~s: field 'rules' needs at least one \
<gascity-webhook-rule-configuration>")
              record name)))
    (append
     (gascity-serialize-string "name" name)
     (gascity-serialize-maybe-string "scope" scope)
     (gascity-serialize-maybe-string "rig" rig)
     (gascity-serialize-subtable
      "publication" publication
      gascity-service-publication-configuration->toml)
     (gascity-serialize-subtable
      "verify" verify gascity-webhook-verify-configuration->toml)
     (gascity-serialize-subtables
      "rule" rules gascity-webhook-rule-configuration->toml)
     (gascity-serialize-maybe-integer "max_per_minute" max-per-minute))))


;;;
;;; Webhook policy records.
;;;

;; `[[webhooks.allow_public]]': the operator's consent to one public webhook
;; that a pack or fragment contributes.
(define-record-type* <gascity-webhook-allow-public-configuration>
  gascity-webhook-allow-public-configuration
  make-gascity-webhook-allow-public-configuration
  gascity-webhook-allow-public-configuration?
  ;; String, required: the name of the webhook.
  (name   gascity-webhook-allow-public-configuration-name)
  ;; String, required: the pack or fragment directory the webhook comes
  ;; from; the grant covers no other source.
  (source gascity-webhook-allow-public-configuration-source)
  ;; String: the digest of the webhook's security-relevant content, as gc
  ;; prints it when it caps the webhook; a hash, not a secret.  Unset: the
  ;; grant has no effect and the webhook stays capped to "tenant".
  (digest gascity-webhook-allow-public-configuration-digest
          (default 'unset)))

(define (gascity-webhook-allow-public-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-allow-public-configuration>."
  (define record "gascity-webhook-allow-public-configuration")
  (match-record config <gascity-webhook-allow-public-configuration>
    (name source digest)
    (gascity-validate-required-string record "name" name)
    (gascity-validate-required-string record "source" source)
    (append
     (gascity-serialize-string "name" name)
     (gascity-serialize-string "source" source)
     (gascity-serialize-maybe-string "digest" digest))))

;; `[[webhooks.jwt_policy]]': the trust anchor of one jwt-jwks webhook.  All
;; of it is public material.
(define-record-type* <gascity-webhook-jwt-policy-configuration>
  gascity-webhook-jwt-policy-configuration
  make-gascity-webhook-jwt-policy-configuration
  gascity-webhook-jwt-policy-configuration?
  ;; String, required: the name of the webhook the policy applies to.
  (name     gascity-webhook-jwt-policy-configuration-name)
  ;; String, required: the exact "iss" claim a token must carry.
  (issuer   gascity-webhook-jwt-policy-configuration-issuer)
  ;; String, required: the "aud" claim a token must carry.
  (audience gascity-webhook-jwt-policy-configuration-audience)
  ;; String, required: the https URL publishing the issuer's signing keys.
  (jwks-url gascity-webhook-jwt-policy-configuration-jwks-url))

(define (gascity-webhook-jwt-policy-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-jwt-policy-configuration>."
  (define record "gascity-webhook-jwt-policy-configuration")
  (match-record config <gascity-webhook-jwt-policy-configuration>
    (name issuer audience jwks-url)
    (gascity-validate-required-string record "name" name)
    (gascity-validate-required-string record "issuer" issuer)
    (gascity-validate-required-string record "audience" audience)
    (gascity-validate-required-string record "jwks_url" jwks-url)
    (append
     (gascity-serialize-string "name" name)
     (gascity-serialize-string "issuer" issuer)
     (gascity-serialize-string "audience" audience)
     (gascity-serialize-string "jwks_url" jwks-url))))

;; `[[webhooks.rate_limit.override]]': the operator's limit for one webhook.
(define-record-type* <gascity-webhook-rate-limit-override-configuration>
  gascity-webhook-rate-limit-override-configuration
  make-gascity-webhook-rate-limit-override-configuration
  gascity-webhook-rate-limit-override-configuration?
  ;; String, required: the name of the webhook.
  (name       gascity-webhook-rate-limit-override-configuration-name)
  ;; Integer: the sustained requests per minute for this webhook; it may
  ;; raise or lower the default.  Unset or 0: the default.
  (per-minute gascity-webhook-rate-limit-override-configuration-per-minute
              (default 'unset))
  ;; Integer: the burst allowance for this webhook.  Unset or 0: the
  ;; default.
  (burst      gascity-webhook-rate-limit-override-configuration-burst
              (default 'unset)))

(define (gascity-webhook-rate-limit-override-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-rate-limit-override-configuration>."
  (define record "gascity-webhook-rate-limit-override-configuration")
  (match-record config <gascity-webhook-rate-limit-override-configuration>
    (name per-minute burst)
    (gascity-validate-required-string record "name" name)
    (append
     (gascity-serialize-string "name" name)
     (gascity-serialize-maybe-integer "per_minute" per-minute)
     (gascity-serialize-maybe-integer "burst" burst))))

;; `[webhooks.rate_limit]': the operator's flood defense for every webhook.
(define-record-type* <gascity-webhook-rate-limit-configuration>
  gascity-webhook-rate-limit-configuration
  make-gascity-webhook-rate-limit-configuration
  gascity-webhook-rate-limit-configuration?
  ;; Integer: the sustained requests per minute of a webhook.  Unset or 0:
  ;; 300.
  (per-minute gascity-webhook-rate-limit-configuration-per-minute
              (default 'unset))
  ;; Integer: the token-bucket burst allowance.  Unset or 0: 60.
  (burst      gascity-webhook-rate-limit-configuration-burst
              (default 'unset))
  ;; List of <gascity-webhook-rate-limit-override-configuration>, the
  ;; `[[webhooks.rate_limit.override]]' tables.  Unset: no webhook differs
  ;; from the default.
  (overrides  gascity-webhook-rate-limit-configuration-overrides
              (default 'unset)))

(define (gascity-webhook-rate-limit-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-rate-limit-configuration>."
  (match-record config <gascity-webhook-rate-limit-configuration>
    (per-minute burst overrides)
    (append
     (gascity-serialize-maybe-integer "per_minute" per-minute)
     (gascity-serialize-maybe-integer "burst" burst)
     (gascity-serialize-subtables
      "override" overrides
      gascity-webhook-rate-limit-override-configuration->toml))))

;; `[webhooks]' of `city.toml': the operator's webhook governance.  gc reads
;; it from the root `city.toml' only, never from a pack or a fragment, so a
;; pack cannot grant itself public exposure, a trust anchor or a higher rate
;; limit.
(define-record-type* <gascity-webhook-policy-configuration>
  gascity-webhook-policy-configuration
  make-gascity-webhook-policy-configuration
  gascity-webhook-policy-configuration?
  ;; List of <gascity-webhook-allow-public-configuration>, the
  ;; `[[webhooks.allow_public]]' tables.  Unset: every public webhook of a
  ;; pack or fragment is capped to "tenant".
  (allow-public gascity-webhook-policy-configuration-allow-public
                (default 'unset))
  ;; List of <gascity-webhook-jwt-policy-configuration>, the
  ;; `[[webhooks.jwt_policy]]' tables.  Unset: no jwt-jwks webhook can
  ;; verify a delivery.
  (jwt-policies gascity-webhook-policy-configuration-jwt-policies
                (default 'unset))
  ;; A <gascity-webhook-rate-limit-configuration>.  Unset: 300 requests per
  ;; minute with a burst of 60 for every webhook.
  (rate-limit   gascity-webhook-policy-configuration-rate-limit
                (default 'unset)))

(define (gascity-webhook-policy-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-webhook-policy-configuration>."
  (match-record config <gascity-webhook-policy-configuration>
    (allow-public jwt-policies rate-limit)
    (append
     (gascity-serialize-subtables
      "allow_public" allow-public
      gascity-webhook-allow-public-configuration->toml)
     (gascity-serialize-subtables
      "jwt_policy" jwt-policies
      gascity-webhook-jwt-policy-configuration->toml)
     (gascity-serialize-subtable
      "rate_limit" rate-limit
      gascity-webhook-rate-limit-configuration->toml))))

;;; services.scm ends here
