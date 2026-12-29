;;; github-api.scm --- Shared GitHub REST API plumbing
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
;;; Plumbing shared by the GitHub REST API clients of this channel: the
;;; parameters that let tests stub the HTTP request procedure or point the
;;; API base URL at a mock server, request headers, response decoding, and
;;; the permissions an agent token must never hold.  The module depends on
;;; Guile core only, so it can be imported into store programs.
;;;
;;; Code:

(define-module (r0man guix github-api)
  #:use-module (rnrs bytevectors)
  #:use-module (web client)
  #:export (%github-api-base
            %http-request
            github-api-headers
            github-response-body->string
            %github-app-forbidden-permissions
            github-permission-name))

(define %http-request
  ;; Guile's 'http-request': (guix http-client) only supports GET.
  (make-parameter http-request))

(define %github-api-base
  ;; GITHUB_API_BASE lets tests point store programs at a mock server.
  (make-parameter (or (getenv "GITHUB_API_BASE") "https://api.github.com")))

(define* (github-api-headers token user-agent #:key api-version)
  "Return the headers of a GitHub REST API request authenticated with the
bearer TOKEN and sent as USER-AGENT, with an X-GitHub-Api-Version header
when API-VERSION is given.  The token becomes a symbol because Guile's
header validator only accepts symbols there."
  `((accept . ((application/vnd.github+json)))
    (authorization . (bearer ,(string->symbol token)))
    ,@(if api-version
          `((x-github-api-version . ,api-version))
          '())
    (user-agent . ,user-agent)))

(define (github-response-body->string body)
  "Return the response BODY as a string: Guile returns it as a bytevector,
a string, or #f when there is none."
  (cond ((bytevector? body) (utf8->string body))
        ((string? body) body)
        (else "")))

(define %github-app-forbidden-permissions
  ;; Permissions an agent token must never hold, as (PERMISSION . LEVELS)
  ;; pairs, LEVELS being #t for every level: they would let an agent change
  ;; CI, branch protection, deployment secrets or Pages.
  '((workflows . #t)
    (administration . #t)
    (secrets . #t)
    (environments . #t)
    (pages . #t)
    (actions . ("write"))))

(define (github-permission-name permission)
  "Return PERMISSION, a symbol or a string, as a symbol."
  (if (symbol? permission) permission (string->symbol permission)))

;;; github-api.scm ends here
