;;; Smoke test: load every service module in the channel and assert one
;;; known export is a `service-type'.  This catches typos, broken
;;; imports, and unused-binding regressions across the whole channel in
;;; one pass — far cheaper than a real `guix system' dry run.

(define-module (test-r0man-guix-services-smoke)
  #:use-module (gnu services)
  #:use-module (srfi srfi-64))

(test-begin "r0man-guix-services-smoke")

(define-syntax-rule (test-load-service name module export)
  (test-assert name
    (let ((mod (resolve-interface 'module)))
      (service-type? (module-ref mod 'export)))))

(test-load-service "github-actions-runner"
                   (r0man guix services github actions)
                   github-actions-runner-service-type)

(test-load-service "github-actions-runner-token-mint"
                   (r0man guix services github actions registration-token)
                   github-actions-runner-token-mint-service-type)

(test-load-service "github-actions-runner-vm"
                   (r0man guix services github actions vm)
                   github-actions-runner-vm-service-type)

(test-load-service "github-app-token"
                   (r0man guix services github app-token)
                   github-app-token-service-type)

;; The facade re-exports every service, but not the REST API clients.
(test-load-service "github: github-actions-runner"
                   (r0man guix services github)
                   github-actions-runner-service-type)

(test-load-service "github: github-actions-runner-token-mint"
                   (r0man guix services github)
                   github-actions-runner-token-mint-service-type)

(test-load-service "github: github-actions-runner-vm"
                   (r0man guix services github)
                   github-actions-runner-vm-service-type)

(test-load-service "github: github-app-token"
                   (r0man guix services github)
                   github-app-token-service-type)

(test-assert "github: github-git-config"
  (procedure? (module-ref (resolve-interface '(r0man guix services github))
                          'github-git-config)))

(test-assert "github: no REST API client"
  (not (module-variable (resolve-interface '(r0man guix services github))
                        'read-pat-file)))

(test-load-service "home-github-actions-runner"
                   (r0man guix home services github)
                   home-github-actions-runner-service-type)

(test-end "r0man-guix-services-smoke")
