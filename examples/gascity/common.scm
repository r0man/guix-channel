;;; Shared definitions for the Gas City examples.
;;;
;;; The examples load this file relative to their own directory, so they keep
;;; working with `guix home build -L modules examples/gascity/...' from any
;;; directory.

(use-modules (r0man guix services gascity))

(define %builtin-pack-pin
  ;; The builtin packs gc ships, so genesis needs no network.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(define (builtin-provider name)
  "Return the provider catalog entry NAME, gc's builtin provider."
  (cons name
        (gascity-provider-configuration
         (base (string-append "builtin:" name)))))

(define (claude-provider)
  "Return the `claude' provider catalog entry."
  (builtin-provider "claude"))

(define (builtin-pack-imports)
  "Return the core and bd pack imports at %builtin-pack-pin, which gc
pre-seeds, so nothing is fetched."
  (list
   (cons "core"
         (gascity-import-configuration
          (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
          (version %builtin-pack-pin)))
   (cons "bd"
         (gascity-import-configuration
          (source "https://github.com/gastownhall/gascity.git//examples/bd")
          (version %builtin-pack-pin)))))

(define (builtin-pack name)
  "Return the schema-2 pack named NAME importing the builtin core and bd
packs."
  (gascity-pack-configuration
   (name name)
   (schema 2)
   (imports (builtin-pack-imports))))

(define (minimal-city name)
  "Return a minimal offline city configuration named NAME: the builtin
`claude' provider and the builtin core and bd packs, so nothing is fetched."
  (gascity-city-configuration
   (name name)
   ;; Fetch nothing: the example is self-contained and offline.
   (install-packs? #f)
   (workspace (gascity-workspace-configuration
               (name name)
               (provider "claude")))
   (providers (list (claude-provider)))
   (pack (builtin-pack name))))
