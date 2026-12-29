;;; Unit tests for (r0man guix services github actions api): the derivation of
;;; API URLs, and the REST calls against a stubbed `%http-request' (no
;;; sockets needed).

(define-module (test-r0man-guix-services-github-actions-api)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix services github actions api)
  #:use-module (tests r0man guix services github test-support)
  #:use-module (srfi srfi-11)
  #:use-module (srfi srfi-64)
  #:use-module (web response)
  #:use-module (web uri))

;;;
;;; A stubbed HTTP layer.
;;;
;;; HANDLER is a procedure of (method path headers body) returning two
;;; values, the HTTP status code and a JSON body.  The requests seen by
;;; the stub are recorded as (method path headers body) so that tests
;;; can assert on the methods, paths, and headers the module produces.

(define (call-with-http-stub handler proc)
  "Install HANDLER as the HTTP layer of the API module and call PROC
with a thunk returning the requests seen so far, oldest first."
  (define requests '())
  (define (fake-http uri . kwargs)
    (define (kw-ref kw)
      (or (and=> (memq kw kwargs) cadr) #f))
    (let* ((method (or (kw-ref #:method) 'GET))
           (headers (or (kw-ref #:headers) '()))
           (body (or (kw-ref #:body) "")))
      (set! requests
            (cons (list method
                        (string-append
                         (uri-path uri)
                         (if (uri-query uri)
                             (string-append "?" (uri-query uri))
                             ""))
                        headers body)
                  requests))
      (let-values (((code json) (handler method (uri-path uri) headers body)))
        (values (build-response #:code code) json))))
  (parameterize ((%http-request fake-http))
    (proc (lambda () (reverse requests)))))

(test-begin "github-actions-api")

(test-group "api url derivation"
  (test-equal "repository runner"
    "https://api.github.com/repos/owner/repo/actions/runners/registration-token"
    (github-api-url "https://github.com/owner/repo"
                    "/actions/runners/registration-token"))
  (test-equal "repository runner with trailing slash"
    "https://api.github.com/repos/owner/repo/actions/runners"
    (github-api-url "https://github.com/owner/repo/" "/actions/runners"))
  (test-equal "organization runner"
    "https://api.github.com/orgs/my-org/actions/runners/registration-token"
    (github-api-url "https://github.com/my-org"
                    "/actions/runners/registration-token"))
  (test-equal "organization URL with orgs prefix"
    "https://api.github.com/orgs/my-org/actions/runners"
    (github-api-url "https://github.com/orgs/my-org" "/actions/runners"))
  (test-equal "enterprise server"
    "https://ghe.example.com/api/v3/repos/owner/repo/actions/runners"
    (github-api-url "https://ghe.example.com/owner/repo" "/actions/runners")))

(test-group "mint-registration-token"
  (call-with-http-stub
   (lambda (method path headers body)
     (values 201 "{\"token\":\"MINTED-123\"}"))
   (lambda (seen-requests)
     (test-equal "returns the token from the JSON body"
       "MINTED-123"
       (mint-registration-token "PAT-XYZ" "https://github.com/owner/repo"))
     (test-assert "POSTed to the registration-token endpoint"
       (match (seen-requests)
         (((method path headers body) _ ...)
          (and (eq? method 'POST)
               (string=? path
                         "/repos/owner/repo/actions/runners/registration-token")
               (equal? (assq-ref headers 'authorization)
                       (list 'bearer (string->symbol "PAT-XYZ")))
               (equal? (assq-ref headers 'accept)
                       '((application/vnd.github+json)))))))))
  (call-with-http-stub
   (lambda (method path headers body)
     (values 403 "{\"message\":\"Forbidden\"}"))
   (lambda (seen-requests)
     (test-assert "raises on a 403 response"
       (catch #t
         (lambda ()
           (mint-registration-token "PAT-XYZ" "https://github.com/owner/repo")
           #f)
         (lambda (key . args) #t))))))

(test-group "mint-and-store-registration-token"
  (call-with-work-dir
   (lambda (dir)
     (let ((token-file (string-append dir "/token")))
       (call-with-http-stub
        (lambda (method path headers body)
          (values 201 "{\"token\":\"MINTED-123\"}"))
        (lambda (seen-requests)
          (test-assert "writes the token with mode 0600"
            (and (mint-and-store-registration-token
                  "PAT-XYZ" "https://github.com/owner/repo" token-file)
                 (= #o600 (logand #o777 (stat:mode (stat token-file))))))
          (test-equal "token file contents"
            "MINTED-123"
            (call-with-input-file token-file get-string-all))
          (test-assert "reuses a fresh token without minting again"
            (let ((before (length (seen-requests))))
              (and (mint-and-store-registration-token
                    "PAT-XYZ" "https://github.com/owner/repo" token-file)
                   (= before (length (seen-requests))))))))))))

(test-group "remove-github-actions-runner"
  (call-with-http-stub
   (lambda (method path headers body)
     (if (eq? method 'GET)
         (values 200
                 "{\"total_count\":2,\"runners\":[{\"id\":7,\"name\":\"other\"},{\"id\":9,\"name\":\"github-actions-vm-1\"}]}")
         (values 204 "")))
   (lambda (seen-requests)
     (test-assert "removes the runner found by name"
       (remove-github-actions-runner
        "PAT-XYZ" "https://github.com/owner/repo" "github-actions-vm-1"))
     (test-assert "issued a forced DELETE for the right id"
       (match (seen-requests)
         ((_ delete _ ...)
          (and (eq? (car delete) 'DELETE)
               (string=? (cadr delete)
                         "/repos/owner/repo/actions/runners/9?force=true")))))))
  (call-with-http-stub
   (lambda (method path headers body)
     (values 200 "{\"total_count\":1,\"runners\":[{\"id\":7,\"name\":\"other\"}]}"))
   (lambda (seen-requests)
     (test-equal "returns #f when the runner is not registered"
       #f
       (remove-github-actions-runner
        "PAT-XYZ" "https://github.com/owner/repo" "github-actions-vm-1")))))

(test-end "github-actions-api")
