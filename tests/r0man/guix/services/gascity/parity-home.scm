;;; Home configuration run by `scripts/gascity/container-smoke-test parity'
;;; with the real `gc' in `guix home container'.  It covers a read-only
;;; `git-config', a directory installed at the city root, a symbolic link
;;; rig file, a declared rig initialized without `gc rig add', and an agent of
;;; the pack, which the service writes to agents/NAME/agent.toml.
;;;
;;; Paths written into the generated files are computed from HOME, which
;;; `guix home container' keeps; XDG_STATE_HOME is $HOME/.local/state there.

(use-modules (gnu home)
             (gnu home services)
             (gnu services)
             (guix gexp)
             (r0man guix home services gascity))

(define %state
  (string-append (or (getenv "HOME")
                     (error "gascity-parity-home: HOME must be set"))
                 "/.local/state"))

(define %pin
  ;; The pin the gc binary pre-seeds, so nothing is fetched.
  "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")

(define %city-pack
  (computed-file
   "parity-city-pack"
   #~(begin
       (mkdir #$output)
       (mkdir (string-append #$output "/formulas"))
       (call-with-output-file
           (string-append #$output "/formulas/parity-check.toml")
         (lambda (port)
           (display "formula = \"parity-check\"\nversion = 1\n\n[[steps]]\nid = \"noop\"\ntitle = \"Nothing to do\"\n"
                    port)))
       (mkdir (string-append #$output "/agents"))
       (mkdir (string-append #$output "/agents/reviewer"))
       (call-with-output-file
           (string-append #$output "/agents/reviewer/prompt.template.md")
         (lambda (port)
           (display "# Parity Reviewer\n\nReview what the bead names.\n" port)))
       (mkdir (string-append #$output "/prompts"))
       (call-with-output-file
           (string-append #$output "/prompts/parity.md")
         (lambda (port)
           (display "Parity prompt.\n" port))))))

(home-environment
 (services
  (append
   (list
    (service home-gascity-service-type
             (gascity-service-config
              (dolt (gascity-supervisor-dolt-configuration
                            (user-name "Gas City")
                            (user-email "gascity@example.com")))
              (git-config (plain-file "parity-git-config"
                                      "[user]\n\tname = Parity Agent\n\temail = parity@example.com\n"))
              (cities
               (list
                (gascity-city-configuration
                 (name "parity")
                 (install-packs? #f)
                 (workspace (gascity-workspace-configuration
                             (name "parity")
                             (provider "claude")))
                 (providers
                  (list (cons "claude"
                              (gascity-provider-configuration
                               (base "builtin:claude")))))
                 (rigs (list (gascity-rig-configuration
                              (name "app")
                              (path (string-append %state "/rig"))
                              (prefix "ap"))))
                 (pack (gascity-pack-configuration
                        (name "parity")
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
                                 (version %pin)))))
                        ;; As in the Gas City tutorial "Agents": an agent
                        ;; bound to the rig, with its prompt in the pack.
                        (agents
                         (list (gascity-agent-configuration
                                (name "reviewer")
                                (dir "app")
                                (provider "claude"))))))
                 (files (list (cons "." %city-pack)))
                 (rig-files
                  (list (cons "README.md" (plain-file "rig-readme" "A rig.\n"))
                        (cons ".gc/scripts/parity.md"
                              (gascity-symlink
                               (string-append %state
                                              "/gascity/parity/prompts/parity.md")))))))))))
   %base-home-services)))
