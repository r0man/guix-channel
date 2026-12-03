;;; Loaded by bright-lights-home.scm and bright-lights-system.scm.
;;;
;;; GASCITY_DEMO_PROVIDER, read at build time, selects the agent CLIs:
;;; "claude" (the default), "pi", or both, comma-separated; the first is the
;;; city's default provider.  GASCITY_DEMO_PORT overrides the supervisor port.

(use-modules (r0man guix packages claude)
             (r0man guix packages pi)
             (r0man guix services gascity)
             (srfi srfi-1))

(define %demo-agent-clis
  ;; gc's builtin provider name and the package of its CLI.
  `(("claude" . ,claude-code)
    ("pi" . ,pi-coding-agent)))

(define %demo-providers
  ;; The selected (NAME . PACKAGE) pairs, the default first.
  (let ((names (delete-duplicates
                (remove string-null?
                        (map string-trim-both
                             (string-split
                              (or (getenv "GASCITY_DEMO_PROVIDER") "claude")
                              #\,))))))
    (when (null? names)
      (error "GASCITY_DEMO_PROVIDER names no provider"))
    (map (lambda (name)
           (or (assoc name %demo-agent-clis)
               (error "GASCITY_DEMO_PROVIDER: unknown provider (claude, pi)"
                      name)))
         names)))

(define %demo-default-provider
  (car (first %demo-providers)))

(define %demo-provider-packages
  (map cdr %demo-providers))

(define %demo-provider-records
  ;; gc wants every provider declared, builtin ones too.
  (map (lambda (provider)
         (cons (car provider)
               (gascity-provider-configuration
                (base (string-append "builtin:" (car provider))))))
       %demo-providers))

(define %demo-port
  ;; Not the default 8372: the demos share the host's network, where a host
  ;; supervisor may already listen.
  (or (and=> (getenv "GASCITY_DEMO_PORT") string->number)
      18372))
