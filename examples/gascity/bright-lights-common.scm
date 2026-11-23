;;; Shared by the bright-lights demos (bright-lights-home.scm and
;;; bright-lights-system.scm load this file): which agent CLIs the demo city
;;; uses.
;;;
;;; GASCITY_DEMO_PROVIDER, read when the configuration is built, names the
;;; providers: "claude" (the default), "pi", or both, comma-separated.  The
;;; first is the city's default provider.  The wrapper scripts
;;; (scripts/gascity-home-container, scripts/gascity-system-container) share
;;; the host's ~/.claude, ~/.claude.json and ~/.pi read-write with the demo,
;;; so an existing login works for either.

(use-modules (r0man guix packages claude)
             (r0man guix packages pi)
             (r0man guix services gascity)
             (srfi srfi-1))

(define %demo-agent-clis
  ;; The providers the demos know: the name gc gives the builtin provider,
  ;; and the package of its CLI.
  `(("claude" . ,claude-code)
    ("pi" . ,pi-coding-agent)))

(define %demo-providers
  ;; The selected providers, a list of (NAME . PACKAGE), the default first.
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
  ;; The `provider' of the city's workspace.
  (car (first %demo-providers)))

(define %demo-provider-packages
  ;; The CLIs, for the agents' PATH and for the interactive one.
  (map cdr %demo-providers))

(define %demo-provider-records
  ;; The city's `providers': gc wants every provider declared, the ones it
  ;; ships too.
  (map (lambda (provider)
         (cons (car provider)
               (gascity-provider-configuration
                (base (string-append "builtin:" (car provider))))))
       %demo-providers))

(define %demo-port
  ;; The demos share the host network namespace, where a host supervisor
  ;; usually owns 8372; GASCITY_DEMO_PORT overrides the default.
  (or (and=> (getenv "GASCITY_DEMO_PORT") string->number)
      18372))
