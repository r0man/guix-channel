;;; Helpers shared by the GitHub unit tests.

(define-module (tests r0man guix services github test-support)
  #:use-module ((guix build syscalls) #:select (mkdtemp!))
  #:use-module ((guix build utils) #:select (delete-file-recursively))
  #:use-module (guix derivations)
  #:use-module (guix gexp)
  #:use-module (guix monads)
  #:use-module (guix store)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix services github actions)
  #:export (build
            call-with-work-dir
            read-file
            runner))

(define (build obj)
  "Lower OBJ to the store, build it, and return its output path."
  (with-store store
    (run-with-store store
      (mlet %store-monad ((drv (lower-object obj)))
        (mbegin %store-monad
          (built-derivations (list drv))
          (return (derivation->output-path drv)))))))

(define (call-with-work-dir proc)
  "Call PROC with a fresh, empty temporary directory, deleted on exit."
  (let ((work-dir (mkdtemp! "/tmp/github-test-XXXXXX")))
    (dynamic-wind
      (const #t)
      (lambda () (proc work-dir))
      (lambda () (delete-file-recursively work-dir)))))

(define (read-file file)
  "Return the contents of FILE as a string."
  (call-with-input-file file get-string-all))

(define (runner . fields)
  ;; Shorthand for a configuration pointed at a repository.
  (apply (lambda* (#:key (id #f) (instances 1) (name #f) (work-dir #f)
                   (log-file #f) (user "github-actions-runner")
                   (group "github-actions-runner")
                   (supplementary-groups '()))
           (github-actions-runner-configuration
            (id id) (instances instances) (name name)
            (work-dir work-dir) (log-file log-file)
            (user user) (group group)
            (supplementary-groups supplementary-groups)
            (url "https://github.com/example/example")))
         fields))
