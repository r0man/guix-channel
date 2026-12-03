;;; A Home Gas City configuration with a split city: its work ledger stays in
;;; the bd store, while the five infrastructure classes (graph, sessions,
;;; messaging, orders and nudges) share one local SQLite bead store under
;;; .gc/store.  This is the `[storage]' block `gc init' gives a new city by
;;; default; gc creates the store on the city's first start.
;;;
;;; From the repository root, run it in a throwaway container:
;;;
;;;   guix home container -L modules --expose=/bin=/bin \
;;;     examples/gascity/home-split.scm
;;;
;;; and, inside it, `gc storage status --city ~/.local/state/gascity/split'.

(use-modules (gnu home)
             (gnu home services)
             (gnu services)
             (r0man guix home services gascity))

(define %pin
  ;; The builtin packs ship at this version, so nothing is fetched.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(home-environment
 (services
  (append
   (list
    (service home-gascity-service-type
             (gascity-service-config
              (dolt (gascity-supervisor-dolt-configuration
                     (user-name "Gas City")
                     (user-email "gascity@example.com")))
              (cities
               (list
                (gascity-city-configuration
                 (name "split")
                 (install-packs? #f)
                 (workspace (gascity-workspace-configuration
                             (name "split")
                             (provider "claude")))
                 (providers
                  (list (cons "claude"
                              (gascity-provider-configuration
                               (base "builtin:claude")))))
                 ;; gc serves this split or none: work on the work ledger
                 ;; and all five infrastructure classes on one binding.
                 (storage
                  (gascity-storage-configuration
                   (classes (gascity-storage-classes-configuration
                             (work "work")
                             (graph "infra")
                             (sessions "infra")
                             (messaging "infra")
                             (orders "infra")
                             (nudges "infra")))
                   (bindings
                    (list (cons "infra"
                                (gascity-storage-binding-configuration
                                 (provider "sqlite-beads")
                                 (path ".gc/store")))))))
                 (pack (gascity-pack-configuration
                        (name "split")
                        (schema 2)
                        (imports
                         (list
                          (cons "core"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                                 (version %pin)))
                          (cons "bd"
                                (gascity-import-configuration
                                 (source "https://github.com/gastownhall/gascity.git//examples/bd")
                                 (version %pin)))))))
                 (api (gascity-api-configuration
                       (bind "127.0.0.1")))))))))
   %base-home-services)))
