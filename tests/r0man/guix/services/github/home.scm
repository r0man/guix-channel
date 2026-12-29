;;; Unit tests for (r0man guix home services github): the default value, the
;;; Shepherd services and the log files of the Home runner service.  Nothing
;;; is built or booted.

(define-module (test-r0man-guix-services-github-home)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (r0man guix home services github)
  #:use-module (tests r0man guix services github test-support)
  #:use-module (srfi srfi-64))

;; The extension procedure is private; reach it directly.
(define home-runner-shepherd-services
  (@@ (r0man guix home services github)
      home-github-actions-runner-shepherd-services))

(test-begin "github-actions-runner-home-service")

(test-equal "the home default value is one instance without id"
  '(github-actions-runner)
  (map github-actions-runner-provision
       (github-actions-runner-configurations
        (service-type-default-value
         home-github-actions-runner-service-type))))

(test-equal "one home shepherd service per instance"
  '((github-actions-runner) (github-actions-runner-a))
  (map shepherd-service-provision
       (home-runner-shepherd-services
        (list (runner) (runner #:id "a")))))

(test-equal "home log files live under XDG_STATE_HOME and derive from the id"
  '("/state/github-actions-runner.log"
    "/state/github-actions-runner-a.log"
    "/tmp/runner.log")
  (let ((state-home (getenv "XDG_STATE_HOME")))
    (dynamic-wind
      (lambda () (setenv "XDG_STATE_HOME" "/state"))
      (lambda ()
        (map home-github-actions-runner-log-file
             (list (runner) (runner #:id "a")
                   (runner #:id "b" #:log-file "/tmp/runner.log"))))
      (lambda ()
        (if state-home
            (setenv "XDG_STATE_HOME" state-home)
            (unsetenv "XDG_STATE_HOME"))))))

(test-end "github-actions-runner-home-service")
