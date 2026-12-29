;;; api.scm --- GitHub Actions REST API client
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
;;; The GitHub REST API calls needed for the lifecycle of a runner, made
;;; with a personal access token (PAT): minting a registration token,
;;; removing a registered runner, and dispatching and cancelling workflow
;;; runs.
;;;
;;; The module deliberately depends on nothing beyond Guile core and
;;; guile-json, so that it can be imported both from the service module
;;; and from store programs built with 'program-file' (see
;;; 'github-actions-runner-mint-program' of (r0man guix services github
;;; actions registration-token) and
;;; 'github-actions-vm-remove-runner-program' of (r0man guix services
;;; github actions vm)).  '%http-request' and '%github-api-base' are
;;; re-exported from (r0man guix services github api), so store programs
;;; must import both modules.
;;;
;;; Code:

(define-module (r0man guix services github actions api)
  #:use-module (ice-9 match)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (srfi srfi-13)
  #:use-module (web client)
  #:use-module (web response)
  #:use-module (web uri)
  #:use-module (r0man guix services github api)
  #:re-export (%github-api-base
               %http-request)
  #:export (github-api-url
            read-pat-file
            mint-registration-token
            mint-and-store-registration-token
            remove-github-actions-runner
            dispatch-workflow-file
            cancel-queued-workflow-runs))

(define (github-api-url url path)
  "Return the full GitHub API URL for the API PATH, derived from URL,
the web URL of a repository, organization, or user (for instance
https://github.com/r0man/burningswell or https://github.com/my-org).

Repository and organization runners use different API paths
(/repos/{owner}/{repo}/... vs /orgs/{org}/...), so the number of path
segments of URL decides which one to use.  For hosts other than
github.com (GitHub Enterprise Server), the API is served from the same
host under /api/v3, and %github-api-base is ignored."
  (let* ((uri (string->uri url))
         (host (uri-host uri))
         (base (if (string=? host "github.com")
                   (%github-api-base)
                   (string-append (symbol->string (uri-scheme uri))
                                  "://" host "/api/v3")))
         (segments (filter (lambda (segment)
                             (not (string=? segment "")))
                           (split-and-decode-uri-path (uri-path uri))))
         (segments (match segments
                     ;; Already an organization URL: keep as-is.
                     (("orgs" . _) segments)
                     ;; owner/repo
                     ((_ _) (cons "repos" segments))
                     ;; An organization (or user) URL.
                     ((org) (list "orgs" org))
                     (_ (error "github-actions-vm: cannot derive an API path from" url))))
         (base-path (string-join (cons "" segments) "/")))
    (string-append base base-path path)))

(define (read-pat-file pat-file)
  "Return the personal access token stored in PAT-FILE, with
surrounding whitespace stripped."
  (string-trim-both (call-with-input-file pat-file get-string-all)))

(define (api-headers pat)
  "Return the HTTP headers for a GitHub API request authenticated with the
personal access token PAT."
  (github-api-headers pat "github-actions-runner-vm-guix"))

(define (mint-registration-token pat url)
  "Return a new runner registration token, minted with the personal
access token PAT at the repository, organization, or user URL.

Registration tokens remain valid for one hour and are reusable within
that hour.  Raise an error when GitHub responds with a non-2xx status
or a body without a token field."
  (let-values (((response body)
                ((%http-request) (string->uri
                                  (github-api-url
                                   url "/actions/runners/registration-token"))
                                 #:method 'POST
                                 #:headers (api-headers pat)
                                 #:body "")))
    (let ((code (response-code response)))
      (if (memv code '(200 201))
          (or (assoc-ref (json-string->scm
                          (github-response-body->string body))
                         "token")
              (error "github-actions-vm: registration-token response has no token field"
                     code body))
          (error "github-actions-vm: registration-token request failed"
                 code body)))))

(define* (mint-and-store-registration-token pat url token-file
                                           #:key (reuse-within 3300))
  "Mint a registration token and write it to TOKEN-FILE with mode 0600,
returning #t.

If TOKEN-FILE already exists and was written less than REUSE-WITHIN
seconds ago, it is kept as-is: registration tokens are valid for one
hour and are reusable, so a still-fresh token is reused instead of
putting more pressure on the API rate limits."
  (if (and (file-exists? token-file)
           (< (- (current-time) (stat:mtime (stat token-file))) reuse-within))
      #t
      (begin
        (let ((token (mint-registration-token pat url)))
          (call-with-output-file token-file
            (lambda (port) (display token port)))
          (chmod token-file #o600)
          #t))))

(define (remove-github-actions-runner pat url name)
  "Remove the runner registered as NAME (best effort), using the
personal access token PAT at the repository, organization, or user URL.

The runner is looked up by name in the runners list API and then
deleted with the 'force' parameter, which also removes runners that are
currently executing a job.  Return #t when the runner was removed, and
#f when no runner by that name is registered.  Raise an error when an
API request fails."
  (let-values (((response body)
                ((%http-request) (string->uri
                                  (github-api-url
                                   url "/actions/runners?per_page=100"))
                                 #:method 'GET
                                 #:headers (api-headers pat)
                                 #:body "")))
    (let ((code (response-code response)))
      (if (eqv? code 200)
          (let* ((runners (or (assoc-ref (json-string->scm
                                          (github-response-body->string body))
                                         "runners")
                              '()))
                 ;; guile-json parses JSON arrays as vectors.
                 (runners (cond ((vector? runners) (vector->list runners))
                                ((list? runners) runners)
                                (else '())))
                 (runner (find (lambda (runner)
                                 (string=? (or (assoc-ref runner "name") "")
                                           name))
                               runners)))
            (if runner
                (let-values (((response body)
                              ((%http-request)
                               (string->uri
                                (string-append
                                 (github-api-url url "/actions/runners/")
                                 (number->string (assoc-ref runner "id"))
                                 "?force=true"))
                               #:method 'DELETE
                               #:headers (api-headers pat)
                               #:body "")))
                  (let ((code (response-code response)))
                    (if (memv code '(200 204))
                        #t
                        (error "github-actions-vm: runner removal failed"
                               name code body))))
                #f))
          (error "github-actions-vm: runner list request failed" code body)))))

(define (workflow-id workflow-file)
  "Return the workflow identifier accepted by GitHub's workflow API:
a path such as .github/workflows/ci.yml is normalized to its file
name, ci.yml, since GitHub's workflow endpoints only accept a numeric
workflow ID or the workflow file name."
  (let ((prefix ".github/workflows/"))
    (if (string-prefix? prefix workflow-file)
        (substring workflow-file (string-length prefix))
        workflow-file)))

(define (dispatch-workflow-file pat url workflow-file ref)
  "Dispatch WORKFLOW-FILE (a path such as .github/workflows/ci.yml, or
a numeric workflow ID as a string) at repository/organization URL for
REF (a branch, tag, or commit SHA), using the PAT.  Return #t when
GitHub accepted the dispatch (204), raise an error otherwise.  Note
that GitHub only dispatches workflows that exist on the default
branch."
  (let-values (((response body)
                ((%http-request)
                 (string->uri
                  (github-api-url url
                                  (string-append "/actions/workflows/"
                                  (workflow-id workflow-file)
                                  "/dispatches")))
                 #:method 'POST
                 #:headers (api-headers pat)
                 #:body (scm->json-string
                         `((ref . ,ref))))))
    (let ((code (response-code response)))
      (if (eqv? code 204)
          #t
          (error "github-actions-vm: workflow dispatch failed"
                 workflow-file ref code
                 (github-response-body->string body))))))

(define (workflow-run-ids pat url workflow-file status)
  "Return the list of workflow run IDs of WORKFLOW-FILE at URL whose
status is STATUS (for instance \"queued\" or \"in_progress\")."
  (let-values (((response body)
                ((%http-request)
                 (string->uri
                  (string-append
                   (github-api-url url
                                   (string-append "/actions/workflows/"
                                   (workflow-id workflow-file)
                                   "/runs?per_page=100"))
                   "&status=" status))
                 #:method 'GET
                 #:headers (api-headers pat)
                 #:body "")))
    (let ((code (response-code response)))
      (if (eqv? code 200)
          (let* ((runs (or (assoc-ref (json-string->scm
                                       (github-response-body->string body))
                                      "workflow_runs")
                           '()))
                 (runs (cond ((vector? runs) (vector->list runs))
                             ((list? runs) runs)
                             (else '()))))
            (map (lambda (run) (assoc-ref run "id")) runs))
          (error "github-actions-vm: workflow runs request failed"
                 workflow-file status code
                 (github-response-body->string body))))))

(define (cancel-queued-workflow-runs pat url workflow-file)
  "Cancel all queued workflow runs of WORKFLOW-FILE at URL, using PAT.
Return the number of runs cancelled.  A self-hosted runner pool picks
up the oldest queued job when it registers, so stale queued dispatches
would hijack a freshly registered runner; cancel them before booting
one."
  (let ((ids (workflow-run-ids pat url workflow-file "queued")))
    (for-each
     (lambda (id)
       (let-values (((response body)
                     ((%http-request)
                      (string->uri
                       (github-api-url
                        url (string-append "/actions/runs/"
                        (number->string id) "/cancel")))
                      #:method 'POST
                      #:headers (api-headers pat)
                      #:body "")))
         (let ((code (response-code response)))
           (unless (memv code '(202 204))
             (error "github-actions-vm: cancelling workflow run failed"
                    id code (github-response-body->string body))))))
     ids)
    (length ids)))

;;; api.scm ends here
