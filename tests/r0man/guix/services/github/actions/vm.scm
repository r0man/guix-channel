;;; Unit tests for (r0man guix services github actions vm): the defaults of
;;; the configuration record, the registry cache, and the store programs and
;;; ephemeral start script variants, which are lowered to the store and
;;; checked.

(define-module (test-r0man-guix-services-github-actions-vm)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (r0man guix services github actions)
  #:use-module (r0man guix services github actions vm)
  #:use-module (ice-9 textual-ports)
  #:use-module (tests r0man guix services github test-support)
  #:use-module (srfi srfi-64))

;;;
;;; Start script helpers.
;;;

;; A stand-in for the runner package, referenced only via file-append
;; paths in the generated script.
(define %fake-runner-package
  (computed-file "fake-runner"
                 #~(begin (mkdir #$output)
                          (mkdir (string-append #$output "/bin")))))

(define (build-script . kwargs)
  (build (apply github-actions-runner-start-script
                #:package %fake-runner-package
                #:work-dir "/w"
                kwargs)))

(define (script-contains? script needle)
  (string-contains (call-with-input-file script get-string-all) needle))

;;;
;;; Tests.
;;;

(test-begin "github-actions-vm")

(test-group "configuration record"
  (let ((config (github-actions-runner-vm-configuration)))
    (test-assert "qemu-minimal default"
      (package? (github-actions-runner-vm-configuration-qemu config)))
    (test-equal "memory default"
      4096 (github-actions-runner-vm-configuration-memory-size config))
    (test-equal "cpus default"
      2 (github-actions-runner-vm-configuration-cpus config))
    (test-equal "parallel instances default"
      2 (github-actions-runner-vm-configuration-parallel-instances config))
    (test-equal "ephemeral default" #t
      (github-actions-runner-vm-configuration-ephemeral? config))))

(test-group "registry cache"
  (let ((config (github-actions-runner-vm-configuration)))
    (test-equal "registry enabled by default" #t
      (github-actions-runner-vm-configuration-registry? config))
    (test-equal "registry port default" 5000
      (github-actions-runner-vm-configuration-registry-port config)))
  (let ((config (github-actions-runner-vm-configuration
                 (registry? #f))))
    (test-equal "registry can be disabled" '()
      (github-actions-runner-vm-registry-service config)))
  (test-assert "registry proxy service is generated"
    (let* ((config (github-actions-runner-vm-configuration))
           (services (github-actions-runner-vm-registry-service config)))
      (= 1 (length services)))))

(test-group "store programs"
  (test-assert "mint program mints and stores tokens"
    (let ((program (call-with-input-file
                       (build (github-actions-runner-vm-mint-program))
                     get-string-all)))
      (and (string-contains program "mint-and-store-registration-token")
           (string-contains program "read-pat-file"))))
  (test-assert "remove program removes runners by name"
    (string-contains
     (call-with-input-file (build (github-actions-vm-remove-runner-program))
                           get-string-all)
     "remove-github-actions-runner")))

(test-group "start script"
  (test-assert "ephemeral script touches the shutdown file and the marker"
    (let ((script (build-script #:ephemeral? #t
                                #:shutdown-file "/run/shut"
                                #:registration-marker "/run/mark")))
      ;; The behaviour itself is exercised by runner-script.scm, which
      ;; executes the program.
      (and (script-contains? script "(define shutdown-file \"/run/shut\")")
           (script-contains? script
                             "(define registration-marker \"/run/mark\")"))))

  (test-assert "plain script touches no marker file"
    (let ((script (build-script)))
      (and (script-contains? script "(define shutdown-file #f)")
           (script-contains? script "(define registration-marker #f)"))))

  (test-assert "token read from an absolute path"
    (let ((script (build-script #:token "/run/github-actions-seed/token")))
      (script-contains? script "/run/github-actions-seed/token"))))

(test-end)
