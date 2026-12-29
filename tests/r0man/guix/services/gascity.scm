;;; Unit tests for the Gas City records, TOML serialization, validation and
;;; service extensions in (r0man guix services gascity).  Serializers return
;;; gexps; the tests evaluate their approximate S-expression to get strings.

(define-module (test-r0man-guix-services-gascity)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system accounts)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module ((guix packages)
                #:select (package-name
                          package-transitive-propagated-inputs))
  #:use-module ((r0man guix packages task-management)
                #:select (gascity gascity-next beads))
  #:use-module ((r0man guix packages golang-dolthub) #:select (dolt))
  #:use-module ((gnu packages base) #:select (hello))
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix services gascity dolt-config)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity script)
  #:use-module (r0man guix toml)
  #:use-module (tests r0man guix services gascity test-support)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (ice-9 rdelim))

(define (git-output . arguments)
  "Return the standard output of git run with ARGUMENTS."
  (let* ((port (apply open-pipe* OPEN_READ "git" arguments))
         (output (read-string port)))
    (close-pipe port)
    output))

(test-begin "gascity")


;;;
;;; Shared serializer helpers.
;;;

(test-group "serializer helpers"
  (test-equal "a string, an integer, a real and a boolean"
    (string-append "s = \"x\"\n"
                   "i = 3\n"
                   "f = 1.5\n"
                   "b = true\n")
    (render-nodes
     (append (gascity-serialize-string "s" "x")
             (gascity-serialize-integer "i" 3)
             (gascity-serialize-real "f" 1.5)
             (gascity-serialize-boolean "b" #t))))

  (test-equal "maybe-* helpers skip 'unset"
    "a = \"kept\"\n"
    (render-nodes
     (append (gascity-serialize-maybe-string "gone" 'unset)
             (gascity-serialize-maybe-integer "gone-too" 'unset)
             (gascity-serialize-maybe-boolean "gone-three" 'unset)
             (gascity-serialize-maybe-real "gone-four" 'unset)
             (gascity-serialize-maybe-string "a" "kept"))))

  (test-equal "a list of strings is a TOML array and a string map an inline table"
    (string-append "xs = [\"a\", \"b\"]\n"
                   "env = { FOO = \"bar\", BAZ = \"qux\" }\n")
    (render-nodes
     (append (gascity-serialize-list-of-strings "xs" '("a" "b"))
             (gascity-serialize-string-map
              "env" '(("FOO" . "bar") ("BAZ" . "qux"))))))

  (test-equal "a string-or-gexp splices a gexp between the quotes"
    "cmd = \"spliced\"\n"
    (render-nodes
     (gascity-serialize-string-or-gexp "cmd" #~(string-append "spli" "ced"))))

  (test-equal "empty-serializer returns nothing"
    '()
    (gascity-empty-serializer "any" "args")))


;;;
;;; Golden documents for the design's worked examples.
;;;

(test-group "golden swarm city.toml"
  (test-equal "the §11 swarm mapping"
    ;; The workspace `name' is site identity: it goes to `.gc/site.toml'.
    (string-append "[workspace]\n"
                   "provider = \"claude\"\n"
                   "\n"
                   "[providers]\n"
                   "\n"
                   "[providers.claude]\n"
                   "base = \"builtin:claude\"\n"
                   "\n"
                   "[daemon]\n"
                   "patrol_interval = \"30s\"\n"
                   "max_restarts = 5\n"
                   "restart_window = \"1h\"\n"
                   "shutdown_timeout = \"5s\"\n"
                   "\n"
                   "[[rigs]]\n"
                   "name = \"checkout-service\"\n"
                   "prefix = \"cs\"\n"
                   "formula_vars = { push = \"true\", open_pr = \"true\", "
                   "drain_policy = \"separate\" }\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "swarm")
       (directory "/var/lib/gascity/swarm")
       (workspace (gascity-workspace-configuration
                   (name "swarm")
                   (provider "claude")))
       (providers
        (list (cons "claude"
                    (gascity-provider-configuration (base "builtin:claude")))))
       (daemon (gascity-daemon-configuration
                (patrol-interval "30s")
                (max-restarts 5)
                (restart-window "1h")
                (shutdown-timeout "5s")))
       (rigs (list (gascity-rig-configuration
                    (name "checkout-service")
                    (prefix "cs")
                    (formula-vars '(("push" . "true")
                                    ("open_pr" . "true")
                                    ("drain_policy" . "separate")))))))))))

(test-group "rig paths are site-local"
  (test-equal "city.toml omits rig.path (schema 2)"
    (string-append "[[rigs]]\n"
                   "name = \"my-project\"\n"
                   "prefix = \"mp\"\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "bright-lights")
       (rigs (list (gascity-rig-configuration
                    (name "my-project")
                    (path "/home/roman/my-project")
                    (prefix "mp"))))))))

  (test-equal ".gc/site.toml carries the path"
    (string-append "[[rig]]\n"
                   "name = \"my-project\"\n"
                   "path = \"/home/roman/my-project\"\n")
    (eval-gexp
     (gascity-city-site->toml-string
      (gascity-city-configuration
       (name "bright-lights")
       (rigs (list (gascity-rig-configuration
                    (name "my-project")
                    (path "/home/roman/my-project")
                    (prefix "mp")))))))))

(test-group "golden swarm pack.toml"
  (test-equal "the §11 swarm pack"
    (string-append "[pack]\n"
                   "name = \"swarm\"\n"
                   "schema = 2\n"
                   "\n"
                   "[imports]\n"
                   "\n"
                   "[imports.core]\n"
                   "source = \"https://github.com/gastownhall/gascity.git"
                   "//internal/bootstrap/packs/core\"\n"
                   "version = \"sha:f895c0ff47d6ee9334ed282a416387eb5b084d24\"\n"
                   "\n"
                   "[imports.bd]\n"
                   "source = \"https://github.com/gastownhall/gascity.git"
                   "//examples/bd\"\n"
                   "version = \"sha:f895c0ff47d6ee9334ed282a416387eb5b084d24\"\n"
                   "\n"
                   "[imports.swarm]\n"
                   "source = \"packs/swarm\"\n")
    (eval-gexp
     (gascity-pack->toml-string
      (gascity-pack-configuration
       (name "swarm")
       (schema 2)
       (imports
        (list
         (cons "core"
               (gascity-import-configuration
                (source "https://github.com/gastownhall/gascity.git//internal/bootstrap/packs/core")
                (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
         (cons "bd"
               (gascity-import-configuration
                (source "https://github.com/gastownhall/gascity.git//examples/bd")
                (version "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")))
         (cons "swarm"
               (gascity-import-configuration (source "packs/swarm"))))))))))

(test-group "the agents of a pack as agent.toml files"
  (define pack
    (gascity-pack-configuration
     (name "swarm")
     (schema 2)
     (agents
      (list (gascity-agent-configuration
             (name "mayor")
             (append-fragments '("rigs")))
            (gascity-agent-configuration
             (name "cto")
             (dir "app")
             (option-defaults '(("model" . "claude-fable-5-2")))
             (wake-mode "fresh"))
            (gascity-agent-configuration (name "plain"))))
     (named-sessions
      (list (gascity-named-session-configuration
             (template "mayor") (mode "always"))))))

  (define (with-schema schema)
    (gascity-pack-configuration (inherit pack) (schema schema)))

  (test-assert "a schema-2 pack with agents writes agent.toml files"
    (gascity-pack-agent-files? pack))

  (test-assert "a schema-1 pack keeps its agents in pack.toml"
    (not (gascity-pack-agent-files? (with-schema 1))))

  (test-assert "a pack without agents, and no pack, write none"
    (not (or (gascity-pack-agent-files?
              (gascity-pack-configuration (name "p") (schema 2)))
             (gascity-pack-agent-files? 'unset))))

  (test-equal "one agent.toml per agent, without the name"
    '(("agents/mayor/agent.toml"
       . "append_fragments = [\"rigs\"]\n")
      ("agents/cto/agent.toml"
       . "dir = \"app\"\noption_defaults = { model = \"claude-fable-5-2\" }\nwake_mode = \"fresh\"\n")
      ("agents/plain/agent.toml" . ""))
    (map (lambda (entry)
           (cons (car entry) (eval-gexp (cdr entry))))
         (gascity-pack-agent-documents pack)))

  (test-equal "pack.toml is then written without its agents"
    (string-append "[pack]\n"
                   "name = \"swarm\"\n"
                   "schema = 2\n"
                   "\n"
                   "[[named_session]]\n"
                   "template = \"mayor\"\n"
                   "mode = \"always\"\n")
    (eval-gexp (gascity-pack->toml-string pack #:inline-agents? #f)))

  (test-assert "by default the document has the agents, as before"
    (string-contains (eval-gexp (gascity-pack->toml-string pack))
                     "[[agent]]\nname = \"mayor\"\n"))

  (test-equal "a schema-1 pack has no agent.toml"
    '()
    (gascity-pack-agent-documents (with-schema 1)))

  (test-equal "the files of a city end with the agent.toml files of its pack"
    '("prompts/x.md" "agents/mayor/agent.toml" "agents/cto/agent.toml"
      "agents/plain/agent.toml")
    (map car
         (gascity-city-files
          (gascity-city-configuration
           (name "c")
           (pack pack)
           (files (list (cons "prompts/x.md" (plain-file "x.md" "x"))))))))

  (test-equal "two agents of one name cannot share a directory"
    "gascity: gascity-pack-configuration: two agents are named \"cto\"; a \
schema-2 pack keeps each agent in agents/NAME/, so the names must be distinct"
    (string-trim-right
     (error-message
     (lambda ()
       (gascity-pack-agent-documents
        (gascity-pack-configuration
         (name "swarm")
         (schema 2)
         (agents (list (gascity-agent-configuration (name "cto") (dir "a"))
                       (gascity-agent-configuration (name "cto")
                                                    (dir "b"))))))))
     #\newline))

  (test-assert "an agent.toml given as a file too is refused"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration
                (cities
                 (list (gascity-city-configuration
                        (name "c")
                        (pack pack)
                        (files
                         (list (cons "agents/cto/agent.toml"
                                     (plain-file "agent.toml" ""))))))))))))
     "declares \"agents/cto/agent.toml\" more than once")))

(test-group "the §11 agent example, on the typed core"
  (test-equal "an agent in pack.toml, in schema declaration order"
    ;; A pack.toml needs the name and the schema of its `[pack]' table: gc
    ;; does not load one without them.
    (string-append "[pack]\n"
                   "name = \"swarm\"\n"
                   "schema = 2\n"
                   "\n"
                   "[[agent]]\n"
                   "name = \"mayor\"\n"
                   "scope = \"city\"\n"
                   "prompt_template = \"agents/mayor/prompt.template.md\"\n"
                   "provider = \"claude\"\n"
                   "env = { GC_TARGET_BRANCH = \"$GC_TARGET_BRANCH\" }\n"
                   "option_defaults = { model = \"claude-sonnet-5-5\", "
                   "effort = \"medium\" }\n"
                   "idle_timeout = \"30m\"\n"
                   "inject_fragments = [\"bs-guix\", \"bs-gates\"]\n")
    (eval-gexp
     (gascity-pack->toml-string
      (gascity-pack-configuration
       (name "swarm")
       (schema 2)
       (agents
        (list (gascity-agent-configuration
               (name "mayor")
               (scope "city")
               (provider "claude")
               (prompt-template "agents/mayor/prompt.template.md")
               (inject-fragments '("bs-guix" "bs-gates"))
               (option-defaults '(("model" . "claude-sonnet-5-5")
                                  ("effort" . "medium")))
               (idle-timeout "30m")
               (env '(("GC_TARGET_BRANCH" . "$GC_TARGET_BRANCH")))))))))))

(test-group "golden gastown city.toml"
  ;; The gastown example of docs/gascity-service.org.
  (test-equal "fragments for every agent, default rig imports, patches, mail"
    (string-append "[workspace]\n"
                   "provider = \"claude\"\n"
                   "\n"
                   "[providers]\n"
                   "\n"
                   "[providers.claude]\n"
                   "base = \"builtin:claude\"\n"
                   "\n"
                   "[patches]\n"
                   "\n"
                   "[[patches.agent]]\n"
                   "name = \"mayor\"\n"
                   "max_session_age = \"6h\"\n"
                   "max_session_age_jitter = \"15m\"\n"
                   "\n"
                   "[[patches.agent]]\n"
                   "name = \"deacon\"\n"
                   "max_session_age = \"6h\"\n"
                   "max_session_age_jitter = \"15m\"\n"
                   "\n"
                   "[daemon]\n"
                   "formula_v2 = true\n"
                   "patrol_interval = \"30s\"\n"
                   "max_restarts = 5\n"
                   "restart_window = \"1h\"\n"
                   "shutdown_timeout = \"5s\"\n"
                   "\n"
                   "[mail]\n"
                   "provider = \"exec:scripts/deliver-mail\"\n"
                   "retention_ttl = \"168h\"\n"
                   "\n"
                   "[defaults]\n"
                   "\n"
                   "[defaults.rig]\n"
                   "\n"
                   "[defaults.rig.imports]\n"
                   "\n"
                   "[defaults.rig.imports.gastown]\n"
                   "source = \"https://github.com/gastownhall/gascity-packs"
                   "/tree/main/gastown\"\n"
                   "version = \"sha:33d3a430a67d1782ad364556cb566bdb01d0afe3\"\n"
                   "\n"
                   "[agent_defaults]\n"
                   "append_fragments = [\"command-glossary\", "
                   "\"operational-awareness\"]\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "gastown")
       (workspace (gascity-workspace-configuration
                   (name "gastown")
                   (provider "claude")))
       (agent-defaults (gascity-agent-defaults-configuration
                        (append-fragments '("command-glossary"
                                            "operational-awareness"))))
       (providers
        (list (cons "claude"
                    (gascity-provider-configuration (base "builtin:claude")))))
       (defaults
        (gascity-pack-defaults-configuration
         (rig (gascity-pack-rig-defaults-configuration
               (imports
                (list (cons "gastown"
                            (gascity-import-configuration
                             (source "https://github.com/gastownhall/gascity-packs/tree/main/gastown")
                             (version "sha:33d3a430a67d1782ad364556cb566bdb01d0afe3")))))))))
       (daemon (gascity-daemon-configuration
                (patrol-interval "30s")
                (max-restarts 5)
                (restart-window "1h")
                (shutdown-timeout "5s")
                (formula-v2 #t)))
       (patches (gascity-patches-configuration
                 (agents (list (gascity-agent-patch-configuration
                                (name "mayor")
                                (max-session-age "6h")
                                (max-session-age-jitter "15m"))
                               (gascity-agent-patch-configuration
                                (name "deacon")
                                (max-session-age "6h")
                                (max-session-age-jitter "15m"))))))
       (mail (gascity-mail-configuration
              (provider "exec:scripts/deliver-mail")
              (retention-ttl "168h")))))))

  ;; gc warns about `[workspace] global_fragments' but still loads it, so the
  ;; record keeps the field and renders it.
  (test-equal "a deprecated, warn-only key still renders"
    (string-append "[workspace]\n"
                   "provider = \"claude\"\n"
                   "global_fragments = [\"command-glossary\"]\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "legacy")
       (workspace (gascity-workspace-configuration
                   (provider "claude")
                   (global-fragments '("command-glossary")))))))))


;;;
;;; Escape hatches.
;;;

(test-group "extra-config precedence"
  (test-equal "a field at the same key replaces the generated field and a \
table merges recursively"
    (string-append "[workspace]\n"
                   "timezone = \"CET\"\n"
                   "max_active_sessions = 4\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "m")
       (workspace (gascity-workspace-configuration
                   (timezone "UTC")
                   (max-active-sessions 4)))
       (extra-config
        (list (toml-table "workspace" (toml-field "timezone" "CET"))))))))

  (test-equal "extra-config can put the workspace identity back into city.toml"
    (string-append "[workspace]\n"
                   "provider = \"claude\"\n"
                   "name = \"b\"\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "m")
       (workspace (gascity-workspace-configuration
                   (name "a")
                   (provider "claude")))
       (extra-config
        (list (toml-table "workspace" (toml-field "name" "b"))))))))

  (test-equal "symbol keys work everywhere a key is accepted"
    (string-append "[experimental]\n"
                   "feature_flag = \"true\"\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "s")
       (extra-config
        (list (toml-table 'experimental (toml-field 'feature_flag "true"))))))))

  (test-assert "a key declared twice at one level in extra-config is an error"
    (raises? (gascity-merge-extra-config
              (list (toml-field "a" 1))
              (list (toml-field "a" 2) (toml-field "a" 3)))))

  (test-equal "gascity-merge-extra-config leaves the generated nodes untouched \
without extra-config"
    (list (toml-field "a" 1))
    (gascity-merge-extra-config (list (toml-field "a" 1)) '())))

(test-group "extra-toml"
  (test-equal "a raw string is appended verbatim after the generated document"
    (string-append "[workspace]\n"
                   "timezone = \"UTC\"\n"
                   "[extra_table]\n"
                   "k = 1\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "t")
       (workspace (gascity-workspace-configuration (timezone "UTC")))
       (extra-toml "[extra_table]\nk = 1\n")))))

  (test-equal "no extra-toml appends nothing"
    "[workspace]\ntimezone = \"UTC\"\n"
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "t")
       (workspace (gascity-workspace-configuration (timezone "UTC")))
       (extra-toml #f))))))

(test-group "provider catalog"
  ;; gc refuses a city whose provider catalog is missing a referenced
  ;; provider, and the supervisor never starts.
  (define (validate . fields)
    (guard (c ((formatted-message? c) (formatted-message-text c)))
      (gascity-supervisor-configurations
       (list (gascity-supervisor-configuration
              (cities (list (apply (lambda* (#:key (workspace 'unset)
                                             (providers 'unset)
                                             (imports 'unset)
                                             (include 'unset)
                                             (pack 'unset)
                                             (extra-config '())
                                             (extra-toml #f))
                                     (gascity-city-configuration
                                      (name "town")
                                      (workspace workspace)
                                      (providers providers)
                                      (imports imports)
                                      (include include)
                                      (pack pack)
                                      (extra-config extra-config)
                                      (extra-toml extra-toml)))
                                   fields))))))
      #t))

  (define claude-workspace
    (gascity-workspace-configuration (provider "claude")))

  (test-assert "a workspace provider nothing declares is an error"
    (let ((message (validate #:workspace claude-workspace)))
      (and (string? message)
           (string-contains message "city 'town'")
           (string-contains message "\"claude\"")
           (string-contains message "builtin:claude"))))

  (test-equal "a declared provider, or a source gc composes, is accepted"
    '(#t #t #t #t #t #t #t)
    (list
     (validate #:workspace claude-workspace
               #:providers (list (cons "claude"
                                       (gascity-provider-configuration
                                        (base "builtin:claude")))))
     (validate #:workspace claude-workspace
               #:extra-config
               (list (toml-table "providers"
                                 (toml-table "claude"
                                             (toml-field "base"
                                                         "builtin:claude")))))
     ;; A pack, an import, a fragment or raw TOML may declare it: gc decides.
     (validate #:workspace claude-workspace
               #:pack (gascity-pack-configuration
                       (name "town") (schema 2)))
     (validate #:workspace claude-workspace
               #:imports (list (cons "gc" (gascity-import-configuration
                                           (source "./packs/gc")))))
     (validate #:workspace claude-workspace #:include '("providers.toml"))
     (validate #:workspace claude-workspace
               #:extra-toml "[providers.claude]\nbase = \"builtin:claude\"\n")
     (validate #:workspace (gascity-workspace-configuration
                            (timezone "UTC"))))))

(test-group "the shape of the service value"
  (define (message thunk)
    (let ((text (error-message thunk)))
      (and text (string-trim-right text))))

  (test-equal "a record instead of a list names its type and the remedy"
    (string-append
     "gascity: the service value must be a list of "
     "<gascity-supervisor-configuration> records, got a "
     "<gascity-city-configuration> record; write (list "
     "(gascity-supervisor-configuration ...)) or use gascity-service-config")
    (message (lambda ()
               (gascity-supervisor-configurations
                (gascity-city-configuration (name "ops"))))))

  (test-assert "a non-record in cities is rejected"
    (string-contains
     (message (lambda ()
                (gascity-supervisor-configurations
                 (list (gascity-supervisor-configuration
                        (cities (list (gascity-workspace-configuration)
                                      "ops")))))))
     "for field 'cities'"))

  (test-assert "a long service value is cut short"
    (< (string-length
        (message (lambda ()
                   (gascity-supervisor-configurations
                    (make-string 500 #\x)))))
       300)))

(test-group "workspace identity"
  ;; gc warns when a schema-2 city.toml carries `[workspace].name' or
  ;; `.prefix'; these belong in `.gc/site.toml'.
  (define city
    (gascity-city-configuration
     (name "swarm")
     (workspace (gascity-workspace-configuration
                 (name "swarm")
                 (prefix "sw")
                 (provider "claude")
                 (timezone "UTC")))))

  (test-equal "city.toml keeps every [workspace] field but name and prefix"
    (string-append "[workspace]\n"
                   "provider = \"claude\"\n"
                   "timezone = \"UTC\"\n")
    (eval-gexp (gascity-city->toml-string city)))

  (test-equal "the name and the prefix go to .gc/site.toml"
    (string-append "workspace_name = \"swarm\"\n"
                   "workspace_prefix = \"sw\"\n")
    (eval-gexp (gascity-city-site->toml-string city)))

  (test-equal "a [workspace] holding only the identity is not emitted at all"
    ""
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "t")
       (workspace (gascity-workspace-configuration
                   (name "t")
                   (prefix "tt")))))))

  (test-equal "a rig keeps its own prefix"
    (string-append "[[rigs]]\n"
                   "name = \"checkout\"\n"
                   "prefix = \"cs\"\n")
    (eval-gexp
     (gascity-city->toml-string
      (gascity-city-configuration
       (name "t")
       (workspace (gascity-workspace-configuration (name "t")))
       (rigs (list (gascity-rig-configuration
                    (name "checkout")
                    (prefix "cs")))))))))

(test-group "files and rig-files"
  (test-assert "files and rig-files are accepted data and are never emitted"
    (let* ((city (gascity-city-configuration
                  (name "f")
                  (files (list (cons "prompts/a.md" (plain-file "a" "A"))))
                  (rig-files (list (cons "b.sh" (plain-file "b" "B"))))))
           (rendered (eval-gexp (gascity-city->toml-string city))))
      (and (= (length (gascity-city-configuration-files city)) 1)
           (= (length (gascity-city-configuration-rig-files city)) 1)
           (not (string-contains rendered "prompts/a.md"))
           (not (string-contains rendered "b.sh"))))))


;;;
;;; The literal-secret guard.
;;;

(test-group "secrets"
  (test-assert "a literal Anthropic token is rejected"
    (raises? (gascity-sanitize-and-validate
              '("ANTHROPIC_API_KEY=sk-ant-abc123def456"))))

  (test-assert "a literal GitHub token is rejected"
    (raises? (gascity-sanitize-and-validate
              (list (toml-field "auth_token" "ghp_0123456789abcdef")))))

  (test-assert "a long high-entropy token is rejected"
    (raises? (gascity-sanitize-and-validate
              (list (toml-field "token" "AbCdEf0123456789AbCdEf0123456789AbCdEf0123456789")))))

  (test-assert "a $VAR reference is accepted"
    (gascity-sanitize-and-validate '("ANTHROPIC_API_KEY=$ANTHROPIC_API_KEY")))

  (test-assert "a sha: pin and a builtin: name are accepted"
    (gascity-sanitize-and-validate
     (list (toml-field "version" "sha:f895c0ff47d6ee9334ed282a416387eb5b084d24")
           (toml-field "base" "builtin:claude"))))

  (test-assert "a literal secret in a city document is rejected at emission"
    (raises? (gascity-city->toml-document
              (gascity-city-configuration
               (name "secret")
               (workspace (gascity-workspace-configuration
                           (env '(("ANTHROPIC_API_KEY" . "sk-ant-abc123"))))))))))


;;;
;;; Dotenv secrets parser.
;;;

(test-group "dotenv secrets parser"
  (define (parsed content)
    "Return (ENTRIES ERRORS), with ENTRIES sorted by key."
    (call-with-values (lambda () (gascity-parse-env-file content))
      (lambda (entries errors)
        (list (sort entries
                    (lambda (left right)
                      (string<? (car left) (car right))))
              errors))))

  (test-equal "core syntax, comments, export, quotes, empty and literal values"
    '((("ANTHROPIC_AUTH_TOKEN" . "sk-live-123")
       ("EMPTY_VALUE" . "")
       ("GC_DOLT_PASSWORD" . "secret with spaces")
       ("OPENAI_API_KEY" . "sk-openai-456")
       ("QUOTED_DOUBLE" . "value with = and # inside")
       ("QUOTED_SINGLE" . "single value")
       ("TRAILING_INLINE" . "keep#notacomment"))
      ())
    (parsed (string-append
             "# leading comment\n"
             "ANTHROPIC_AUTH_TOKEN=sk-live-123\n"
             "\n"
             "export OPENAI_API_KEY=sk-openai-456\n"
             "GC_DOLT_PASSWORD = secret with spaces\n"
             "QUOTED_DOUBLE=\"value with = and # inside\"\n"
             "QUOTED_SINGLE='single value'\n"
             "   # indented comment\n"
             "EMPTY_VALUE=\n"
             "TRAILING_INLINE=keep#notacomment\n")))

  (test-equal "empty content yields no entries and no errors"
    '(() ())
    (parsed ""))

  (test-equal "only an exact export prefix is stripped"
    '((("EXPORTED" . "yes")
       ("exportFLEX" . "no"))
      ("line 3: invalid key"))
    (parsed (string-append
             "  export EXPORTED=yes\n"
             "exportFLEX=no\n"
             "export\tTABBED=no\n")))

  (test-equal "quotes unquote one layer and literals keep = and #"
    '((("A" . "a=b#c")
       ("B" . "d=e#f")
       ("C" . "'inner'")
       ("D" . "\"inner\"")
       ("E" . "\"a\"b'"))
      ())
    (parsed (string-append
             "A=\"a=b#c\"\n"
             "B='d=e#f'\n"
             "C=\"'inner'\"\n"
             "D='\"inner\"'\n"
             "E=\"a\"b'\n")))

  (test-equal "last duplicate key wins"
    '((("KEY" . "second"))
      ())
    (parsed "KEY=first\nKEY=second\n"))

  (test-equal "malformed lines are reported individually and keep valid entries"
    '((("GOOD_ONE" . "first")
       ("GOOD_TWO" . "second"))
      ("line 2: missing '='"
       "line 3: empty key"))
    (parsed (string-append
             "GOOD_ONE=first\n"
             "MISSING EQUALS HERE\n"
             "=empty-key\n"
             "GOOD_TWO=second\n")))

  (test-equal "an empty key after whitespace is malformed"
    '((("KEY" . "x"))
      ("line 1: empty key"))
    (parsed "   =value\nKEY=x\n"))

  (test-equal "non-identifier keys are reported without their text"
    '((("GOOD" . "1")
       ("_ok_2" . "y"))
      ("line 2: invalid key"
       "line 3: invalid key"
       "line 4: invalid key"
       "line 5: invalid key"))
    (parsed (string-append
             "GOOD=1\n"
             "\"quoted\": \"x=\"\n"
             "1LEADING_DIGIT=x\n"
             "HAS-DASH=x\n"
             "export HAS SPACE=x\n"
             "_ok_2=y\n")))

  (test-equal "a multi-line quoted value skips the whole block"
    '((("AFTER" . "kept-after")
       ("BEFORE" . "kept-before"))
      ("lines 2-3: multi-line quoted value for \"GC_NOMAD_AGENT_LAUNCH_SCRIPT\" is not supported; skipped"))
    (parsed (string-append
             "BEFORE=kept-before\n"
             "GC_NOMAD_AGENT_LAUNCH_SCRIPT=\"export PATH=/mnt/nomad/gc/bin/current:$PATH\n"
             "export CODEX_HOME=$NOMAD_SECRETS_DIR/codex-home\"\n"
             "AFTER=kept-after\n")))

  (test-equal "a multi-line PEM or JSON paste is skipped as one block"
    '((("ANTHROPIC_AUTH_TOKEN" . "sk-after-block"))
      ("lines 1-3: multi-line quoted value for \"PEM_KEY\" is not supported; skipped"
       "lines 4-6: multi-line quoted value for \"CODEX_AUTH_JSON\" is not supported; skipped"))
    (parsed (string-append
             "PEM_KEY=\"-----BEGIN PRIVATE KEY-----\n"
             "MIIEvQIBADANBgkqhkiG9w0BAQEFAASC==\n"
             "-----END PRIVATE KEY-----\"\n"
             "CODEX_AUTH_JSON='{\n"
             "  \"token\": \"eyJhbGciOi\"\n"
             "}'\n"
             "ANTHROPIC_AUTH_TOKEN=sk-after-block\n")))

  (test-equal "a double-quoted JSON paste is one block"
    '((("AFTER" . "kept"))
      ("lines 1-7: multi-line quoted value for \"CODEX_AUTH_JSON\" is not supported; skipped"))
    (parsed (string-append
             "CODEX_AUTH_JSON=\"{\n"
             "  \"tokens\": {\n"
             "    \"access\": \"at-SECRET\",\n"
             "    \"refresh_token\": \"rt-SECRET=\"\n"
             "  },\n"
             "  \"last\": \"x\"\n"
             "}\"\n"
             "AFTER=kept\n")))

  (test-equal "a script block closed by a quoted assignment is one block"
    '((("AFTER" . "kept"))
      ("lines 1-3: multi-line quoted value for \"S\" is not supported; skipped"))
    (parsed (string-append
             "S=\"export PATH=/x:$PATH\n"
             "export CODEX_HOME=/c\n"
             "export FOO=\"bar\"\"\n"
             "AFTER=kept\n")))

  (test-equal "an unclosed quote at EOF skips only its opening line"
    '((("GOOD_ONE" . "first")
       ("GOOD_TWO" . "second"))
      ("line 2: unterminated quote in value for \"BROKEN\"; skipped"))
    (parsed "GOOD_ONE=first\nBROKEN=\"never closed\nGOOD_TWO=second\n"))

  (test-equal "an unclosed quote does not swallow later valid assignments"
    '((("GITHUB_TOKEN" . "ghp_plain")
       ("LAST" . "z")
       ("OPENAI_API_KEY" . "sk-o"))
      ("line 1: unterminated quote in value for \"ANTHROPIC_API_KEY\"; skipped"))
    (parsed (string-append
             "ANTHROPIC_API_KEY=\"sk-ant-1\n"
             "GITHUB_TOKEN=ghp_plain\n"
             "OPENAI_API_KEY=\"sk-o\"\n"
             "LAST=z\n")))

  (test-equal "a lone opening quote does not close on a balanced assignment"
    '((("B" . "sk-b"))
      ("line 1: unterminated quote in value for \"A\"; skipped"))
    (parsed "A=\"\nB=\"sk-b\"\n"))

  (test-equal "an apostrophe-opened value keeps later apostrophes literal"
    '((("GREETING" . "hello")
       ("LAST" . "z")
       ("SAY" . "it's"))
      ("line 1: unterminated quote in value for \"NOTE\"; skipped"))
    (parsed (string-append
             "NOTE='it\n"
             "SAY=it's\n"
             "GREETING='hello'\n"
             "LAST=z\n")))

  (test-equal "a quoted value with trailing text stays literal"
    '((("CONCAT" . "\"a\"'b'c")
       ("OPENAI_API_KEY" . "\"sk-o\" # work key"))
      ())
    (parsed (string-append
             "OPENAI_API_KEY=\"sk-o\" # work key\n"
             "CONCAT=\"a\"'b'c\n")))

  (test-equal "CRLF line endings work for quoted values and skipped blocks"
    '((("AFTER" . "after")
       ("DOUBLE" . "double value")
       ("SINGLE" . "single value"))
      ("lines 3-4: multi-line quoted value for \"BLOCK\" is not supported; skipped"))
    (parsed (string-append
             "DOUBLE=\"double value\"\r\n"
             "SINGLE='single value'\r\n"
             "BLOCK=\"first\r\n"
             "export STRAY=second\"\r\n"
             "AFTER=after\r\n")))

  (test-assert "malformed and skipped lines never leak secret material"
    (let* ((content (string-append
                     "  \"token\": \"s3cr3t-no-equals\"\n"
                     "=s3cr3t-empty-key\n"
                     "BLOCK_KEY=\"s3cr3t-block-open\n"
                     "s3cr3t-block-mid\n"
                     "s3cr3t-block-close\"\n"
                     "EOF_KEY='s3cr3t-eof\n"))
           (errors (cadr (parsed content)))
           (secrets '("s3cr3t-no-equals"
                      "s3cr3t-empty-key"
                      "s3cr3t-block-open"
                      "s3cr3t-block-mid"
                      "s3cr3t-block-close"
                      "s3cr3t-eof")))
      (and (= (length errors) 4)
           (string-prefix? "line 1:" (list-ref errors 0))
           (string-prefix? "line 2:" (list-ref errors 1))
           (string-prefix? "lines 3-5:" (list-ref errors 2))
           (string-prefix? "line 6:" (list-ref errors 3))
           (every (lambda (error)
                    (every (lambda (secret)
                             (not (string-contains error secret)))
                           secrets))
                  errors))))

  (test-assert "an unquoted JSON paste reports no secret material"
    (let* ((content (string-append
                     "CODEX_AUTH_JSON={\n"
                     "  \"refresh_token\": \"rt-SECRET=\"\n"
                     "}\n"))
           (result (parsed content))
           (errors (cadr result)))
      (and (= (length errors) 2)
           (every (lambda (error)
                    (not (or (string-contains error "rt-SECRET")
                             (string-contains error "refresh_token"))))
                  errors))))

  (test-assert "a double-quoted JSON paste reports no secret material"
    (let* ((content (string-append
                     "CODEX_AUTH_JSON=\"{\n"
                     "  \"access\": \"at-SECRET\"\n"))
           (result (parsed content))
           (errors (cadr result)))
      (and (= (length errors) 2)
           (every (lambda (error)
                    (not (or (string-contains error "at-SECRET")
                             (string-contains error "access"))))
                  errors))))

  (test-assert "an invalid key is not named in its error"
    (let* ((result (parsed "sk-live-SECRET=value\n"))
           (errors (cadr result)))
      (and (null? (car result))
           (= (length errors) 1)
           (string=? "line 1: invalid key" (car errors))
           (not (string-contains (car errors) "sk-live-SECRET")))))

  (test-assert "every parsed key is a valid environment variable name"
    (let ((entries (car (parsed (string-append
                                 "GOOD=1\n"
                                 "\"quoted\": \"x=\"\n"
                                 "1LEADING_DIGIT=x\n"
                                 "HAS-DASH=x\n"
                                 "_ok_2=y\n")))))
      (every (lambda (entry)
               (gascity-environment-variable-name? (car entry)))
             entries))))


;;;
;;; Optional Gas City validation.
;;;

;; Skipped when no `gc' is found.

(define (find-gc)
  "Return the `gc' program name or #f: $GASCITY_GC, or `gc' from PATH."
  (or (getenv "GASCITY_GC")
      (let ((port (false-if-exception
                   (open-input-pipe "command -v gc 2>/dev/null"))))
        (and port
             (let ((line (read-line port)))
               (close-pipe port)
               (and line
                    (not (eof-object? line))
                    (not (string-null? line))
                    line))))))

(test-group "gc config show --validate"
  (let ((gc (find-gc)))
    (if (not gc)
        (begin
          (test-skip 1)
          (test-assert "gc is available" #f))
        (let* ((directory (string-append "/tmp/gascity-validate-"
                                         (number->string (getpid))))
               (old-directory (getcwd))
               (city (gascity-city-configuration
                      (name "swarm")
                      (workspace (gascity-workspace-configuration
                                  (name "swarm")
                                  (provider "claude")))
                      (providers
                       (list (cons "claude"
                                   (gascity-provider-configuration
                                    (base "builtin:claude")))))
                      (daemon (gascity-daemon-configuration
                               (patrol-interval "30s")
                               (max-restarts 5)))))
               (cleanup (lambda ()
                          (false-if-exception (delete-file
                                               (string-append directory
                                                              "/city.toml")))
                          (false-if-exception (delete-file
                                               (string-append directory
                                                              "/pack.toml")))
                          (false-if-exception (rmdir directory)))))
          (dynamic-wind
            (lambda () (mkdir directory))
            (lambda ()
              (call-with-output-file (string-append directory "/city.toml")
                (lambda (port)
                  (display (eval-gexp (gascity-city->toml-string city)) port)))
              (chdir directory)
              (let ((status (false-if-exception
                             (system (string-append gc
                                                    " config show --validate")))))
                (chdir old-directory)
                (test-assert "the generated city validates with gc"
                  (and (integer? status) (zero? status)))))
            cleanup)))))

;;;
;;; Supervisor configurations and validation.
;;;

(test-group "supervisor configurations"
  (define supervisor-toml-string
    (@@ (r0man guix services gascity) gascity-supervisor-toml-string))

  (define file-name-key
    (@@ (r0man guix services gascity) gascity-file-name-key))

  (define (gc-home-duplicate-message first second)
    "Return the message when FIRST and SECOND are rejected as one gc-home."
    (error-message
     (lambda ()
       (gascity-supervisor-configurations
        (list (gascity-supervisor-configuration
               (id "a") (gc-home first) (port 8372))
              (gascity-supervisor-configuration
               (id "b") (gc-home second) (port 8373)))))))

  (test-equal "a lone instance defaults to port 8372"
    '(8372)
    (map gascity-supervisor-configuration-port
         (gascity-supervisor-configurations
          (list (gascity-supervisor-configuration)))))

  (test-equal "a supervisor without a bind defaults to 127.0.0.1"
    "127.0.0.1"
    (gascity-supervisor-bind (gascity-supervisor-configuration)))

  (test-equal "gascity-service-config wraps a single record in a list"
    '(8372)
    (map gascity-supervisor-configuration-port
         (gascity-supervisor-configurations
          (gascity-service-config (id "solo")))))

  (test-equal "two instances keep their explicit ports"
    '(8372 8373)
    (map gascity-supervisor-configuration-port
         (gascity-supervisor-configurations
          (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a") (port 8372))
                (gascity-supervisor-configuration (id "b") (gc-home "/gc-b") (port 8373))))))

  (test-assert "two instances require an explicit port"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a"))
                    (gascity-supervisor-configuration (id "b") (gc-home "/gc-b") (port 8373))))))

  (test-assert "an invalid id is rejected"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration (id "bad/id"))))))

  (test-assert "a non-list value is rejected"
    (raises? (gascity-supervisor-configurations "not-a-list")))

  (test-assert "a non-record element is rejected"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration) "nope"))))

  (test-assert "a duplicate gc-home is rejected"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration (id "a") (gc-home "/gc") (port 8372))
                    (gascity-supervisor-configuration (id "b") (gc-home "/gc") (port 8373))))))

  (test-equal "file name keys normalize lexical aliases"
    '("/srv/city" "/srv/city" "/srv/city" "/srv/city" "/srv/city" "/srv/city")
    (map file-name-key '("/srv/city" "/srv/city/" "/srv/./city"
                         "/srv//city" "/srv/a/../city" "/../srv/city")))

  (test-assert "gc-home aliases are rejected as duplicates"
    (every (lambda (alias)
             (let ((message (gc-home-duplicate-message "/srv/city" alias)))
               (and message
                    (string-contains message "'gc-home'")
                    (string-contains message "/srv/city"))))
           '("/srv/city/" "/srv/./city" "/srv//city"
             "/srv/a/../city" "/../srv/city")))

  (test-assert "distinct gc-home paths are accepted"
    (pair? (gascity-supervisor-configurations
            (list (gascity-supervisor-configuration
                   (id "a") (gc-home "/srv/city") (port 8372))
                  (gascity-supervisor-configuration
                   (id "b") (gc-home "/srv/city-other") (port 8373))))))

  (test-assert "a duplicate (bind, port) is rejected"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a") (port 8372))
                    (gascity-supervisor-configuration (id "b") (gc-home "/gc-b") (port 8372))))))

  (test-equal "settings.bind is used when the top-level bind is unset"
    (list "0.0.0.0"
          (string-append "[supervisor]\n"
                         "port = 8372\n"
                         "bind = \"0.0.0.0\"\n"))
    (let ((config (car (gascity-supervisor-configurations
                        (list (gascity-supervisor-configuration
                               (settings
                                (gascity-supervisor-settings-configuration
                                 (bind "0.0.0.0")))))))))
      (list (gascity-supervisor-bind config)
            (eval-gexp (supervisor-toml-string config)))))

  (test-equal "top-level bind overrides settings.bind"
    (list "192.0.2.1"
          (string-append "[supervisor]\n"
                         "port = 8372\n"
                         "bind = \"192.0.2.1\"\n"))
    (let ((config (car (gascity-supervisor-configurations
                        (list (gascity-supervisor-configuration
                               (bind "192.0.2.1")
                               (settings
                                (gascity-supervisor-settings-configuration
                                 (bind "0.0.0.0")))))))))
      (list (gascity-supervisor-bind config)
            (eval-gexp (supervisor-toml-string config)))))

  (test-assert "a duplicate (bind, port) is detected through settings.bind"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (bind "0.0.0.0"))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8372)
                         (settings
                          (gascity-supervisor-settings-configuration
                           (bind "0.0.0.0"))))))))))
      (and message (string-contains message "0.0.0.0:8372"))))

  (test-equal "an empty or blank settings bind falls back to 127.0.0.1"
    (let ((expected (list "127.0.0.1"
                          (string-append "[supervisor]\n"
                                         "port = 8372\n"
                                         "bind = \"127.0.0.1\"\n"))))
      (list expected expected))
    (map (lambda (bind)
           (let ((config (car (gascity-supervisor-configurations
                               (list (gascity-supervisor-configuration
                                      (settings
                                       (gascity-supervisor-settings-configuration
                                        (bind bind)))))))))
             (list (gascity-supervisor-bind config)
                   (eval-gexp (supervisor-toml-string config)))))
         '("" "   ")))

  (test-equal "a settings record without bind falls back to 127.0.0.1"
    (list "127.0.0.1"
          (string-append "[supervisor]\n"
                         "port = 8372\n"
                         "bind = \"127.0.0.1\"\n"
                         "patrol_interval = \"30s\"\n"))
    (let ((config (car (gascity-supervisor-configurations
                        (list (gascity-supervisor-configuration
                               (settings
                                (gascity-supervisor-settings-configuration
                                 (patrol-interval "30s")))))))))
      (list (gascity-supervisor-bind config)
            (eval-gexp (supervisor-toml-string config)))))

  (test-assert "a duplicate (bind, port) is detected through an empty settings bind"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8372)
                         (settings
                          (gascity-supervisor-settings-configuration
                           (bind ""))))))))))
      (and message (string-contains message "127.0.0.1:8372"))))

  (test-equal "a settings port <= 0 defaults to 8372 for a lone instance"
    (let ((expected (list 8372
                          (string-append "[supervisor]\n"
                                         "port = 8372\n"
                                         "bind = \"127.0.0.1\"\n"))))
      (list expected expected))
    (map (lambda (port)
           (let ((config (car (gascity-supervisor-configurations
                               (list (gascity-supervisor-configuration
                                      (settings
                                       (gascity-supervisor-settings-configuration
                                        (port port)))))))))
             (list (gascity-supervisor-port config)
                   (eval-gexp (supervisor-toml-string config)))))
         '(0 -1)))

  (test-assert "a settings port <= 0 does not satisfy the multi-instance port rule"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a")
                         (settings
                          (gascity-supervisor-settings-configuration
                           (port 0))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8372))))))))
      (and message
           (string-contains message "must set 'port' explicitly")))))


;;;
;;; Service-level field validation.
;;;

(test-group "service-level validation"
  (define (rejected? thunk)
    "Return #t when THUNK raises a `formatted-message'."
    (and (error-message thunk) #t))

  (define (city-directory-duplicate-message first second)
    "Return the message when FIRST and SECOND are rejected as one city
directory."
    (error-message
     (lambda ()
       (gascity-supervisor-configurations
        (list
         (gascity-supervisor-configuration
          (id "a") (gc-home "/gc-a") (port 8372)
          (state-directory "/srv/state-a")
          (cities (list (gascity-city-configuration
                         (name "one") (directory first)))))
         (gascity-supervisor-configuration
          (id "b") (gc-home "/gc-b") (port 8373)
          (state-directory "/srv/state-b")
          (cities (list (gascity-city-configuration
                         (name "two") (directory second))))))))))

  ;; `define-record-type*' expands its field specifiers at compile time, so
  ;; the helpers are macros rather than procedures.
  (define-syntax supervisor
    (syntax-rules ()
      ((_ field ...)
       (gascity-supervisor-configurations
        (list (gascity-supervisor-configuration field ...))))))

  (define-syntax city
    (syntax-rules ()
      ((_ field ...)
       (supervisor (cities (list (gascity-city-configuration field ...)))))))

  (test-assert "a lone instance with the defaults is accepted"
    (supervisor))

  (test-assert "a string port is rejected"
    (rejected? (lambda () (supervisor (port "8372")))))

  (test-assert "a port below 1 is rejected"
    (rejected? (lambda () (supervisor (port 0)))))

  (test-assert "a port above 65535 is rejected"
    (rejected? (lambda () (supervisor (port 70000)))))

  (test-assert "an inexact port is rejected"
    (rejected? (lambda () (supervisor (port 8372.0)))))

  (test-assert "an empty bind is rejected"
    (rejected? (lambda () (supervisor (bind "")))))

  (test-assert "a whitespace-only bind is rejected"
    (rejected? (lambda () (supervisor (bind " ")))))

  (test-assert "a settings port above 65535 is rejected"
    (let ((message (error-message
                    (lambda ()
                      (supervisor
                       (settings
                        (gascity-supervisor-settings-configuration
                         (port 70000))))))))
      (and message
           (string-contains message "70000")
           (string-contains message "65535"))))

  (test-assert "a non-package file-like is rejected for package"
    (let ((message (error-message
                    (lambda ()
                      (supervisor (package (plain-file "gc" "")))))))
      (and message
           (string-contains message "invalid value")
           (string-contains message "for field 'package'"))))

  (test-assert "an explicit package is accepted"
    (supervisor (package gascity)))

  (test-assert "a relative state-directory is rejected"
    (rejected? (lambda () (supervisor (state-directory "state")))))

  (test-assert "a relative gc-home is rejected"
    (rejected? (lambda () (supervisor (gc-home ".gc")))))

  (test-assert "a relative log-directory is rejected"
    (rejected? (lambda () (supervisor (log-directory "log")))))

  (test-assert "a relative secrets-file is rejected"
    (rejected? (lambda () (supervisor (secrets-file "secrets.env")))))

  (test-assert "a secrets-file whose content would land in the store is rejected"
    (every (lambda (file)
             (let ((message (error-message
                             (lambda () (supervisor (secrets-file file))))))
               (and message
                    (string-contains message "'secrets-file'")
                    (string-contains message "world-readable store")
                    (string-contains message "absolute file name"))))
           (list (plain-file "secrets.env" "A=b\n")
                 (local-file "gascity.scm")
                 (computed-file "secrets.env" #~(mkdir #$output))
                 (mixed-text-file "secrets.env" "A=" "b\n"))))

  ;; `sops-secret->secret-file' returns such a string.
  (test-assert "an absolute secrets-file is accepted"
    (supervisor (secrets-file "/run/secrets/gascity/dotenv")))

  (test-assert "a gexp secrets-file is accepted"
    (supervisor (secrets-file #~(string-append "/run/secrets" "/gascity"))))

  (test-assert "a relative git-config is rejected"
    (rejected? (lambda () (supervisor (git-config "gitconfig")))))

  (test-assert "a git-config file name with a newline is rejected"
    (rejected? (lambda ()
                 (supervisor (git-config "/etc/gitconfig\n[user]\n")))))

  (test-assert "an absolute git-config file name is accepted"
    (supervisor (git-config "/etc/gitconfig")))

  (test-assert "a packages entry that is not a file-like is rejected"
    (rejected? (lambda () (supervisor (packages (list "git"))))))

  (test-assert "a city that is not a record is rejected"
    (rejected? (lambda () (supervisor (cities (list "town"))))))

  (test-assert "a city name with a slash is rejected"
    (rejected? (lambda () (city (name "a/b")))))

  (test-assert "an empty city name is rejected"
    (rejected? (lambda () (city (name "")))))

  (test-assert "a city name with a leading '.', '-', '_' or a space is rejected"
    (and (rejected? (lambda () (city (name ".town"))))
         (rejected? (lambda () (city (name "-town"))))
         (rejected? (lambda () (city (name "_town"))))
         (rejected? (lambda () (city (name "two towns"))))))

  (test-assert "city names starting with an ASCII letter or digit are accepted"
    (and (city (name "Town"))
         (city (name "9town_1.a-b"))
         (city (name "a..b"))))

  (test-assert "two cities with the same name in one supervisor are rejected"
    (let ((message (error-message
                    (lambda ()
                      (supervisor
                       (cities
                        (list
                         (gascity-city-configuration (name "town"))
                         (gascity-city-configuration
                          (name "town")
                          (directory "/srv/town-copy")))))))))
      (and message
           (string-contains message "town")
           (string-contains message "more than once"))))

  (test-assert "two enabled cities sharing a directory in one supervisor are rejected"
    (let ((message (error-message
                    (lambda ()
                      (supervisor
                       (cities
                        (list
                         (gascity-city-configuration
                          (name "one") (directory "/srv/shared"))
                         (gascity-city-configuration
                          (name "two") (directory "/srv/shared")))))))))
      (and message
           (string-contains message "/srv/shared")
           (string-contains message "directory"))))

  (test-assert "two supervisors whose default city directories coincide are rejected"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (state-directory "/srv/gascity")
                         (cities (list (gascity-city-configuration
                                        (name "town")))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8373)
                         (state-directory "/srv/gascity")
                         (cities (list (gascity-city-configuration
                                        (name "town")))))))))))
      (and message
           (string-contains message "/srv/gascity/town")
           (string-contains message "directory"))))

  (test-assert "two supervisors sharing an explicit city directory are rejected"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (state-directory "/srv/state-a")
                         (cities (list (gascity-city-configuration
                                        (name "one")
                                        (directory "/srv/shared")))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8373)
                         (state-directory "/srv/state-b")
                         (cities (list (gascity-city-configuration
                                        (name "two")
                                        (directory "/srv/shared")))))))))))
      (and message
           (string-contains message "/srv/shared")
           (string-contains message "directory"))))

  (test-assert "city directory aliases are rejected as duplicates"
    (every (lambda (alias)
             (let ((message
                    (city-directory-duplicate-message "/srv/shared" alias)))
               (and message
                    (string-contains message "/srv/shared")
                    (string-contains message "directory"))))
           '("/srv/shared/" "/srv/./shared" "/srv//shared"
             "/srv/a/../shared" "/../srv/shared")))

  (test-assert "genuinely distinct city directories are accepted"
    (pair? (gascity-supervisor-configurations
            (list
             (gascity-supervisor-configuration
              (id "a") (gc-home "/gc-a") (port 8372)
              (state-directory "/srv/state-a")
              (cities (list (gascity-city-configuration
                             (name "one") (directory "/srv/shared")))))
             (gascity-supervisor-configuration
              (id "b") (gc-home "/gc-b") (port 8373)
              (state-directory "/srv/state-b")
              (cities (list (gascity-city-configuration
                             (name "two")
                             (directory "/srv/shared-other")))))))))

  (test-assert "two supervisors with the same user and city name are rejected"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (state-directory "/srv/state-a")
                         (cities (list (gascity-city-configuration
                                        (name "town")))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8373)
                         (state-directory "/srv/state-b")
                         (cities (list (gascity-city-configuration
                                        (name "town")))))))))))
      (and message
           (string-contains message "tmux socket")
           (string-contains message "town"))))

  (test-assert "distinct [session].socket values allow the same city name and user"
    (pair? (gascity-supervisor-configurations
            (list
             (gascity-supervisor-configuration
              (id "a") (gc-home "/gc-a") (port 8372)
              (state-directory "/srv/state-a")
              (cities (list (gascity-city-configuration
                             (name "town")
                             (session (gascity-session-configuration
                                       (socket "town-a")))))))
             (gascity-supervisor-configuration
              (id "b") (gc-home "/gc-b") (port 8373)
              (state-directory "/srv/state-b")
              (cities (list (gascity-city-configuration
                             (name "town")
                             (session (gascity-session-configuration
                                       (socket "town-b")))))))))))

  (test-assert "two supervisors sharing an explicit tmux socket for one user are rejected"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (state-directory "/srv/state-a")
                         (cities (list (gascity-city-configuration
                                        (name "one")
                                        (session (gascity-session-configuration
                                                  (socket "shared")))))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8373)
                         (state-directory "/srv/state-b")
                         (cities (list (gascity-city-configuration
                                        (name "two")
                                        (session (gascity-session-configuration
                                                  (socket "shared")))))))))))))
      (and message
           (string-contains message "tmux socket")
           (string-contains message "shared"))))

  (test-assert "a blank [session].socket falls back to the city name"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list
                        (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372)
                         (state-directory "/srv/state-a")
                         (cities (list (gascity-city-configuration
                                        (name "town")
                                        (session (gascity-session-configuration
                                                  (socket "  ")))))))
                        (gascity-supervisor-configuration
                         (id "b") (gc-home "/gc-b") (port 8373)
                         (state-directory "/srv/state-b")
                         (cities (list (gascity-city-configuration
                                        (name "town")))))))))))
      (and message
           (string-contains message "tmux socket")
           (string-contains message "town"))))

  (test-assert "different users may share a tmux socket name"
    (pair? (gascity-supervisor-configurations
            (list
             (gascity-supervisor-configuration
              (id "a") (user "alice") (group "alice")
              (gc-home "/gc-a") (port 8372)
              (state-directory "/srv/state-a")
              (cities (list (gascity-city-configuration (name "town")))))
             (gascity-supervisor-configuration
              (id "b") (user "bob") (group "bob")
              (gc-home "/gc-b") (port 8373)
              (state-directory "/srv/state-b")
              (cities (list (gascity-city-configuration (name "town")))))))))

  (test-assert "a disabled city may share a directory and socket with an enabled city"
    (pair? (gascity-supervisor-configurations
            (list
             (gascity-supervisor-configuration
              (id "a") (gc-home "/gc-a") (port 8372)
              (state-directory "/srv/state-a")
              (cities
               (list
                (gascity-city-configuration
                 (name "one")
                 (directory "/srv/shared")
                 (session (gascity-session-configuration
                           (socket "shared"))))
                (gascity-city-configuration
                 (name "two")
                 (enabled? #f)
                 (directory "/srv/shared")
                 (session (gascity-session-configuration
                           (socket "shared")))))))))))

  (test-assert "a relative city directory is rejected"
    (rejected? (lambda () (city (name "town") (directory "town")))))

  (test-assert "a non-boolean genesis? is rejected"
    (rejected? (lambda () (city (name "town") (genesis? 'yes)))))

  (test-assert "a rig that is not a record is rejected"
    (rejected? (lambda () (city (name "town") (rigs (list 'not-a-rig))))))

  (test-assert "a relative rig path is rejected"
    (rejected? (lambda ()
                 (city (name "town")
                       (rigs (list (gascity-rig-configuration
                                    (name "app")
                                    (path "app"))))))))

  (test-assert "an absolute rig path is accepted"
    (city (name "town")
          (rigs (list (gascity-rig-configuration
                       (name "app")
                       (path "/srv/app"))))))

  (test-assert "a well-formed environment entry is accepted"
    (supervisor (environment-variables
                 '("ANTHROPIC_API_KEY=$ANTHROPIC_API_KEY" "GC_DEBUG=1"))))

  (test-assert "an environment entry without '=' is rejected"
    (rejected? (lambda () (supervisor (environment-variables '("NOPE"))))))

  (test-assert "an environment entry with an invalid name is rejected"
    (rejected? (lambda ()
                 (supervisor (environment-variables '("1BAD=x"))))))

  (test-assert "a literal secret in environment-variables is rejected"
    (string-contains
     (guard (condition ((formatted-message? condition)
                        (formatted-message-text condition)))
       (supervisor (environment-variables
                    '("ANTHROPIC_API_KEY=sk-ant-api03-abcdefghijklmnop")))
       "")
     "secrets-file"))

  (test-assert "a literal secret in a raw extra-toml string is rejected"
    (rejected? (lambda ()
                 (city (name "town")
                       (extra-toml "token = \"ghp_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"\n")))))

  (test-assert "an absolute `files' destination is rejected"
    (rejected? (lambda ()
                 (city (name "town")
                       (files (list (cons "/abs" (plain-file "x" "x"))))))))

  )

;;;
;;; `cities.toml' locked read-merge-write.
;;;

(test-group "cities.toml merge"
  (define existing
    (string-append "# a comment\n\n"
                   "[[rigs]]\nname = \"r1\"\npath = \"/p\"\n\n"
                   "[[pending_city_requests]]\npath = \"/q\"\n"))

  (test-equal "an empty existing file and no cities is the empty string"
    ""
    (gascity-cities-toml-merge "" '()))

  (test-equal "a declared city is written and [[rigs]]/pending preserved"
    (string-append "# a comment\n\n"
                   "[[rigs]]\nname = \"r1\"\npath = \"/p\"\n\n"
                   "[[pending_city_requests]]\npath = \"/q\"\n\n"
                   "[[cities]]\npath = \"/new\"\nname = \"new\"\n")
    (gascity-cities-toml-merge existing (list (cons "/new" "new"))))

  (test-equal "a city without a name emits only its path"
    "[[cities]]\npath = \"/p\"\n"
    (gascity-cities-toml-merge "" (list (cons "/p" 'unset))))

  (test-equal "a removed city is unregistered and rigs are kept verbatim"
    "[[rigs]]\nname = \"r1\"\npath = \"/p\"\n"
    (gascity-cities-toml-merge
     (string-append "[[cities]]\npath = \"/a\"\nname = \"a\"\n\n"
                    "[[rigs]]\nname = \"r1\"\npath = \"/p\"\n")
     '()))

  (test-equal "the merge is deterministic (idempotent)"
    (gascity-cities-toml-merge existing (list (cons "/new" "new")))
    (gascity-cities-toml-merge
     (gascity-cities-toml-merge existing (list (cons "/new" "new")))
     (list (cons "/new" "new")))))


;;;
;;; `.gc/site.toml'.
;;;

(test-group "city site.toml"
  (test-equal "workspace name/prefix and [[rig]] entries"
    (string-append "workspace_name = \"swarm\"\n"
                   "workspace_prefix = \"sw\"\n"
                   "\n"
                   "[[rig]]\n"
                   "name = \"checkout-service\"\n"
                   "path = \"/var/lib/gascity/checkout-service\"\n")
    (eval-gexp
     (gascity-city-site->toml-string
      (gascity-city-configuration
       (name "swarm")
       (workspace (gascity-workspace-configuration (name "swarm") (prefix "sw")))
       (rigs (list (gascity-rig-configuration
                    (name "checkout-service")
                    (path "/var/lib/gascity/checkout-service")))))))))


;;;
;;; Accounts, activation and profile.
;;;

(define gascity-supervisor-accounts
  (@@ (r0man guix services gascity) gascity-supervisor-accounts))

(define gascity-supervisor-shepherd-services
  (@@ (r0man guix services gascity) gascity-supervisor-shepherd-services))

(test-group "supervisor accounts"
  (test-assert "a default instance creates one user and one group"
    (let ((created (gascity-supervisor-accounts
                    (list (gascity-supervisor-configuration)))))
      (and (= 1 (length (filter user-account? created)))
           (= 1 (length (filter user-group? created)))
           (string=? "gascity"
                     (user-account-name (car (filter user-account? created))))
           (string=? "gascity"
                     (user-group-name (car (filter user-group? created)))))))

  (test-assert "the account has a usable login shell, not nologin"
    ;; tmux's `default-shell' falls back to the login shell, so with
    ;; `nologin' every agent pane would exit at once.
    (let ((accounts (filter user-account?
                            (gascity-supervisor-accounts
                             (list (gascity-supervisor-configuration
                                    (id "a") (port 8372))
                                   (gascity-supervisor-configuration
                                    (id "b") (user "other") (group "other")
                                    (state-directory "/srv/b") (port 8373)))))))
      (and (= 2 (length accounts))
           (every (lambda (account)
                    (let ((shell (user-account-shell account)))
                      (and (file-append? shell)
                           (string=? "bash" (package-name
                                             (file-append-base shell)))
                           (equal? '("/bin/bash")
                                   (file-append-suffix shell)))))
                  accounts))))

  (test-equal "the account's home is the state directory"
    "/var/lib/gascity"
    (let ((created (gascity-supervisor-accounts
                    (list (gascity-supervisor-configuration)))))
      (user-account-home-directory (car (filter user-account? created)))))

  (test-equal "instances sharing a user union their groups as supplementary"
    '("extra")
    (let ((created
           (gascity-supervisor-accounts
            (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a")
                                                    (port 8372))
                  (gascity-supervisor-configuration (id "b") (gc-home "/gc-b")
                                                    (port 8373) (group "extra"))))))
      (user-account-supplementary-groups (car (filter user-account? created)))))

  (test-assert "create-account? #f declares neither the account nor its group"
    (null? (gascity-supervisor-accounts
            (list (gascity-supervisor-configuration
                   (user "gascity") (group "users")
                   (create-account? #f))))))

  (test-equal "create-account? #f leaves a pre-existing group to the operator"
    '("gascity")
    (map user-group-name
         (filter user-group?
                 (gascity-supervisor-accounts
                  (list (gascity-supervisor-configuration
                         (id "a") (gc-home "/gc-a") (port 8372))
                        (gascity-supervisor-configuration
                         (id "b") (state-directory "/srv/b") (port 8373)
                         (user "operator") (group "users")
                         (create-account? #f)))))))

  (test-assert "one instance of a shared user creates the account"
    (let ((created
           (gascity-supervisor-accounts
            (list (gascity-supervisor-configuration
                   (id "a") (gc-home "/gc-a") (port 8372)
                   (create-account? #f))
                  (gascity-supervisor-configuration
                   (id "b") (gc-home "/gc-b") (port 8373)
                   (group "extra"))))))
      (and (= 1 (length (filter user-account? created)))
           (lset= equal? '("extra" "gascity")
                  (map user-group-name (filter user-group? created)))))))

(test-group "supervisor shepherd services"
  (define value
    (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a") (port 8372))
          (gascity-supervisor-configuration (id "b") (gc-home "/gc-b") (port 8373))))

  (test-equal "a lone instance has unsuffixed names"
    '((gascity-provision) (gascity-supervisor))
    (map shepherd-service-provision
         (gascity-supervisor-shepherd-services
          (list (gascity-supervisor-configuration)))))

  (test-equal "two instances yield four id-suffixed services"
    '((gascity-provision-a) (gascity-supervisor-a)
      (gascity-provision-b) (gascity-supervisor-b))
    (map shepherd-service-provision
         (gascity-supervisor-shepherd-services value)))

  (test-assert "the provision services are one-shot"
    (let ((provisions (filter shepherd-service-one-shot?
                              (gascity-supervisor-shepherd-services value))))
      (and (= 2 (length provisions))
           (lset= equal?
                  '((gascity-provision-a) (gascity-provision-b))
                  (map shepherd-service-provision provisions)))))

  (test-assert "each supervisor requires its paired provision one-shot"
    (let* ((services (gascity-supervisor-shepherd-services value))
           (supervisors (remove shepherd-service-one-shot? services)))
      (and (memq 'gascity-provision-a
                 (shepherd-service-requirement (car supervisors)))
           (memq 'gascity-provision-b
                 (shepherd-service-requirement (cadr supervisors))))))

  (test-assert "the two instances are independent"
    (let* ((value (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a")
                                                          (port 8372))
                        (gascity-supervisor-configuration (id "b") (gc-home "/gc-b")
                                                          (port 8373))))
           (provisions (filter shepherd-service-one-shot?
                               (gascity-supervisor-shepherd-services value))))
      (and (equal? '(gascity-provision-a)
                   (shepherd-service-provision (car provisions)))
           (equal? '(gascity-provision-b)
                   (shepherd-service-provision (cadr provisions)))))))


;;;
;;; Stopping the supervisor.
;;;

(test-group "supervisor stop"
  (define shepherd-service-actions
    ;; Not exported by (gnu services shepherd).
    (@@ (gnu services shepherd) shepherd-service-actions))

  (define (supervisor-service config)
    (find (lambda (service)
            (not (shepherd-service-one-shot? service)))
          (gascity-supervisor-shepherd-services (list config))))

  (define (stop-source config)
    (format #f "~s" (gexp->approximate-sexp
                     (shepherd-service-stop (supervisor-service config)))))

  (define-syntax-rule (rejected-field config)
    ;; The record refuses a value of the wrong type when it is built.
    (error-message
     (lambda () (gascity-supervisor-configurations (list config)))))

  (test-equal "preserve-sessions-on-stop? defaults to #f and stop-timeout to 120"
    '(#f 120)
    (let ((config (gascity-supervisor-configuration)))
      (list (gascity-supervisor-configuration-preserve-sessions-on-stop? config)
            (gascity-supervisor-configuration-stop-timeout config))))

  (test-assert "both values of preserve-sessions-on-stop? are accepted"
    (and (pair? (gascity-supervisor-configurations
                 (list (gascity-supervisor-configuration
                        (preserve-sessions-on-stop? #t) (stop-timeout 300)))))
         (pair? (gascity-supervisor-configurations
                 (list (gascity-supervisor-configuration
                        (preserve-sessions-on-stop? #f) (stop-timeout 1)))))))

  (test-assert "a preserve-sessions-on-stop? that is not a boolean is rejected"
    (let ((message (rejected-field (gascity-supervisor-configuration
                                    (preserve-sessions-on-stop? 'yes)))))
      (and message
           (string-contains message
                            "for field 'preserve-sessions-on-stop?'"))))

  (test-equal "a stop-timeout that is not a positive integer is rejected"
    '(#t #t #t #t #t)
    (map (lambda (timeout)
           (let ((message (rejected-field (gascity-supervisor-configuration
                                           (stop-timeout timeout)))))
             (and message
                  (string-contains message "for field 'stop-timeout'")
                  #t)))
         (list 0 -5 1.5 "120" 'unset)))

  (let ((source (stop-source (gascity-supervisor-configuration
                              (stop-timeout 300)))))
    (test-assert "by default, stop runs gc supervisor stop --wait"
      (string-contains
       source
       "\"supervisor\" \"stop\" \"--wait\" \"--wait-timeout\" \"300s\""))
    (test-assert "the stop command runs as the service user and group"
      (string-contains source "#:user \"gascity\" #:group \"gascity\""))
    (test-assert "the stop command gets the supervisor's GC_HOME"
      (string-contains source "\"GC_HOME=/var/lib/gascity/.gc\""))
    (test-assert "a supervisor still running afterwards is killed after 10s"
      (string-contains source "(make-kill-destructor #:grace-period 10)"))
    (test-assert "the destructive stop does not preserve sessions on SIGTERM"
      (not (string-contains source "PRESERVE_SESSIONS"))))

  (let ((source (stop-source (gascity-supervisor-configuration
                              (user "agent") (group "agents")
                              (gc-home "/srv/gc")))))
    (test-assert "the stop command follows user, group and gc-home"
      (and (string-contains source "#:user \"agent\" #:group \"agents\"")
           (string-contains source "\"GC_HOME=/srv/gc\""))))

  (let ((source (stop-source (gascity-supervisor-configuration
                              (preserve-sessions-on-stop? #t)
                              (stop-timeout 200)))))
    (test-assert "preserving sessions, stop sends SIGTERM with a stop-timeout grace"
      (string-contains source "(make-kill-destructor #:grace-period 200)"))
    (test-assert "preserving sessions, stop-all still runs gc supervisor stop"
      (and (string-contains source "(memq (quote stop-all) args)")
           (string-contains source "\"--wait-timeout\" \"200s\""))))

  (test-equal "the environment preserves sessions on SIGTERM only when asked"
    '(#f "1")
    (map (lambda (preserve?)
           (assoc-ref (gascity-supervisor-static-environment
                       (gascity-supervisor-configuration
                        (preserve-sessions-on-stop? preserve?)))
                      "GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"))
         '(#f #t)))

  (test-equal "the supervisor has actions for operators"
    '(stop-all reload provision gc-status)
    (map shepherd-action-name
         (shepherd-service-actions
          (supervisor-service (gascity-supervisor-configuration)))))

  (test-assert "stop-all stops its own service with the stop-all argument"
    (let ((source (format #f "~s"
                          (gexp->approximate-sexp
                           (shepherd-action-procedure
                            (car (shepherd-service-actions
                                  (supervisor-service
                                   (gascity-supervisor-configuration
                                    (id "a") (port 8372))))))))))
      (string-contains
       source
       "(stop-service (lookup-service (quote gascity-supervisor-a)) (quote stop-all))")))

  ;; The actions run here with stand-ins for the procedures of Shepherd.
  (define %user (passwd:name (getpwuid (getuid))))

  (define* (run-action name #:key home? (status 0) (start (const #t)))
    "Run the action NAME of a supervisor.  Return its value, its output and
what it called: a command or the name of a service."
    (let* ((calls '())
           (service
            (find (lambda (service)
                    (not (shepherd-service-one-shot? service)))
                  (gascity-supervisor-shepherd-services
                   (list (gascity-supervisor-configuration
                          (id "a") (port 8372) (user %user) (group "agents")))
                   #:home? home?)))
           (action (find (lambda (action)
                           (eq? name (shepherd-action-name action)))
                         (shepherd-service-actions service)))
           (procedure
            (eval `(lambda (spawn-command start-service current-service)
                     (define lookup-service identity)
                     (define (default-environment-variables) '("LANG=C"))
                     ,(approximate-deeply (shepherd-action-procedure action)))
                  (current-module)))
           (service-parameter (make-parameter 'supervisor))
           (result #f))
      (define* (spawn-command command #:key user group directory
                              environment-variables)
        (match command
          ((_ "-c" _ file _ . arguments)
           (set! calls
                 (cons (list arguments user group directory
                             (and (member "GC_HOME=/var/lib/gascity/.gc"
                                          environment-variables)
                                  #t)
                             (service-parameter))
                       calls))
           (call-with-output-file file
             (lambda (port) (display "gc says so\n" port)))
           status)))
      (define (start-service service)
        (set! calls (cons service calls))
        (start))
      (let ((output (with-output-to-string
                      (lambda ()
                        (set! result
                              ((procedure spawn-command start-service
                                          service-parameter)
                               'process))))))
        (list result output calls))))

  (test-equal "reload runs gc as the service user, outside the service's log"
    `(#t "gc says so\n"
         ((("supervisor" "reload") ,%user "agents" "/var/lib/gascity" #t #f)))
    (run-action 'reload))

  (test-equal "gc-status runs gc in the Home service as the current user"
    '(#t "gc says so\n"
         ((("supervisor" "status") #f #f "/var/lib/gascity" #t #f)))
    (run-action 'gc-status #:home? #t))

  (test-equal "an action reports that gc failed"
    '(#f "gc says so\ngc supervisor reload failed with status 1\n")
    (take (run-action 'reload #:status 256) 2))

  (test-equal "provision starts the one-shot of its instance"
    '((#t "" (gascity-provision-a)) (#t "" (home-gascity-provision-a)))
    (list (run-action 'provision) (run-action 'provision #:home? #t)))

  (test-equal "provision reports a failure and where to read about it"
    '(#f "provisioning failed; see /var/log/gascity/supervisor-a-provision.log\n")
    (take (run-action 'provision #:start (const #f)) 2)))


;;;
;;; Hardening hooks: requirements, environment, git config, groups.
;;;

(test-group "supervisor hardening"
  (define (environment config)
    "Return the source of the supervisor's environment gexp, as a string."
    (format #f "~s" (gexp->approximate-sexp
                     (gascity-supervisor-environment config))))

  (test-equal "shepherd-requirement extends both services"
    '((user-processes networking sops-secret-gascity)
      (user-processes networking gascity-provision sops-secret-gascity))
    (map shepherd-service-requirement
         (gascity-supervisor-shepherd-services
          (list (gascity-supervisor-configuration
                 (shepherd-requirement '(sops-secret-gascity)))))))

  (test-assert "shepherd-requirement must be a list of symbols"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration
                (shepherd-requirement "sops"))))))
     "for field 'shepherd-requirement'"))

  (let ((source (environment (gascity-supervisor-configuration))))
    (test-assert "the environment exports the CA bundle variables"
      (and (string-contains source "SSL_CERT_FILE")
           (string-contains source "SSL_CERT_DIR")
           (string-contains source "GIT_SSL_CAINFO")
           (string-contains source "/etc/ssl/certs/ca-certificates.crt")))
    (test-assert "the environment leaves out what the tools default anyway"
      (not (any (lambda (name) (string-contains source name))
                '("TMPDIR" "GIT_TERMINAL_PROMPT" "GUIX_LOCPATH"
                  "DOLT_ROOT_PATH"))))
    (test-assert "HOME is the state directory"
      (string-contains source "HOME=/var/lib/gascity"))
    (test-assert "no GIT_CONFIG_GLOBAL without git-config"
      (not (string-contains source "GIT_CONFIG_GLOBAL"))))

  (test-equal "USER and LOGNAME name the account the supervisor runs as"
    '("gascity" "gascity" "agent" "agent")
    (let ((default (gascity-supervisor-static-environment
                    (gascity-supervisor-configuration)))
          (agent (gascity-supervisor-static-environment
                  (gascity-supervisor-configuration (user "agent")))))
      (list (assoc-ref default "USER") (assoc-ref default "LOGNAME")
            (assoc-ref agent "USER") (assoc-ref agent "LOGNAME"))))

  (let ((source (environment (gascity-supervisor-configuration
                              (user "agent")))))
    (test-assert "the Shepherd environment carries USER and LOGNAME"
      (and (string-contains source "\"USER=agent\"")
           (string-contains source "\"LOGNAME=agent\""))))

  (let ((source (environment (gascity-supervisor-configuration
                              (environment-variables
                               '("USER=alice" "SSL_CERT_FILE=/etc/own.pem"
                                 "EXTRA=1"))))))
    (test-assert "an environment-variables entry replaces the service's own"
      (and (string-contains source "\"USER=alice\"")
           (not (string-contains source "\"USER=gascity\""))
           ;; LOGNAME is not overridden, so it stays.
           (string-contains source "\"LOGNAME=gascity\"")))
    (test-assert "an override also drops the entry resolved at startup"
      (string-contains source "(\"USER\" \"SSL_CERT_FILE\" \"EXTRA\")")))

  (test-equal "the Home environment adds the Home Shepherd's other variables"
    '("HOME=/var/lib/gascity" "LANG=en_US.utf8" "USER=alice"
      "XDG_RUNTIME_DIR=/run/user/1000")
    (let* ((entries
            (eval `(let ((default-environment-variables
                          (lambda ()
                            '("USER=bob" "LANG=en_US.utf8" "HOME=/home/bob"
                              "XDG_RUNTIME_DIR=/run/user/1000" "PATH=/bob"))))
                     ,(approximate-deeply
                       (gascity-supervisor-environment
                        (gascity-supervisor-configuration
                         (environment-variables '("USER=alice")))
                        #:home? #t)))
                  (current-module)))
           (names (map (lambda (entry)
                         (substring entry 0 (string-index entry #\=)))
                       entries)))
      (and (equal? names (delete-duplicates names))
           (not (member "PATH=/bob" entries))
           (sort (filter (lambda (entry)
                           (any (lambda (prefix)
                                  (string-prefix? prefix entry))
                                '("HOME=" "USER=" "LANG=" "XDG_RUNTIME_DIR=")))
                         entries)
                 string<?))))

  (test-assert "the system environment does not inherit Shepherd's"
    (not (string-contains
          (format #f "~s" (gexp->approximate-sexp
                           (gascity-supervisor-environment
                            (gascity-supervisor-configuration))))
          "default-environment-variables")))

  (test-equal "every name appears once in the Shepherd environment"
    '("HOME=/var/lib/gascity" "LOGNAME=gascity" "USER=alice")
    (let* ((entries (eval (approximate-deeply
                           (gascity-supervisor-environment
                            (gascity-supervisor-configuration
                             (environment-variables
                              '("USER=alice" "SSL_CERT_FILE=/etc/own.pem")))))
                          (current-module)))
           (names (map (lambda (entry)
                         (substring entry 0 (string-index entry #\=)))
                       entries)))
      (and (equal? names (delete-duplicates names))
           (member "SSL_CERT_FILE=/etc/own.pem" entries)
           (sort (filter (lambda (entry)
                           (any (lambda (prefix)
                                  (string-prefix? prefix entry))
                                '("HOME=" "USER=" "LOGNAME=")))
                         entries)
                 string<?))))

  ;; Otherwise the activation would follow the field and the supervisor the
  ;; variable.
  (test-equal "environment-variables cannot set what a field decides"
    '(("HOME" "state-directory") ("GC_HOME" "gc-home")
      ("PATH" "path-directories")
      ("GIT_CONFIG_GLOBAL" "git-config")
      ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"
       "preserve-sessions-on-stop?"))
    (filter-map
     (lambda (expected)
       (let ((message (error-message
                       (lambda ()
                         (gascity-supervisor-configurations
                          (list (gascity-supervisor-configuration
                                 (environment-variables
                                  (list (string-append (car expected)
                                                       "=/x"))))))))))
         (and message
              (string-contains message "environment-variables")
              (string-contains message (car expected))
              (string-contains message (cadr expected))
              expected)))
     '(("HOME" "state-directory") ("GC_HOME" "gc-home")
       ("PATH" "path-directories")
       ("GIT_CONFIG_GLOBAL" "git-config")
       ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"
        "preserve-sessions-on-stop?"))))

  (test-assert "the variables without a field stay overridable"
    (pair? (gascity-supervisor-configurations
            (list (gascity-supervisor-configuration
                   (environment-variables
                    '("USER=gascity" "LOGNAME=gascity" "GIT_TERMINAL_PROMPT=0"
                      "SSL_CERT_FILE=/etc/own.pem" "SSL_CERT_DIR=/etc/own"
                      "GIT_SSL_CAINFO=/etc/own.pem" "GUIX_LOCPATH=/l"
                      "TMPDIR=/t" "DOLT_ROOT_PATH=/d" "ANYTHING_ELSE=1")))))))

  (test-assert "a name set twice in environment-variables is an error"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list (gascity-supervisor-configuration
                              (environment-variables '("A=1" "B=2" "A=3")))))))))
      (and message
           (string-contains message "A more than once"))))

  (test-equal "a malformed environment-variables entry is an error"
    '(#t #t #t #t)
    (map (lambda (entry)
           (and (string-contains
                 (or (error-message
                      (lambda ()
                        (gascity-supervisor-configurations
                         (list (gascity-supervisor-configuration
                                (environment-variables (list entry)))))))
                     "")
                 "for field 'environment-variables'")
                #t))
         '("NOEQUALS" "=value" "1A=x" "A B=x")))

  (test-assert "path-directories follow the package bin directories on PATH"
    (let* ((config (gascity-supervisor-configuration
                    (path-directories '("/run/current-system/profile/bin"
                                        "/run/privileged/bin"))))
           (path (format #f "~s"
                         (approximate-deeply
                          (gexp->approximate-sexp
                           (assoc-ref
                            (gascity-supervisor-static-environment config)
                            "PATH")))))
           (expected (string-append
                      "\"/nonexistent\" \"/run/current-system/profile/bin\""
                      " \"/run/privileged/bin\") \":\")")))
      ;; `approximate-deeply' turns each package bin directory into
      ;; "/nonexistent": the two directories come after the last of them.
      (string-suffix? expected path)))

  ;; PATH is first-wins and starts with `package' and what it propagates.
  (test-assert "the gc package and what it propagates head PATH, before packages"
    (let* ((packages ((@@ (r0man guix services gascity)
                          gascity-supervisor-path-packages)
                      (gascity-supervisor-configuration
                       (package gascity-next)
                       (packages (list hello)))))
           (names (map package-name packages))
           (hello-index (list-index (lambda (name)
                                      (string=? name "hello"))
                                    names))
           (propagated (cons gascity-next
                             (filter-map
                              (@@ (r0man guix services gascity)
                                  gascity-input-package)
                              (package-transitive-propagated-inputs
                               gascity-next)))))
      (and
       ;; dolt-next is an alias of dolt; coreutils-minimal and the other
       ;; propagated tools may come before it, but all of them must be here.
       (every (lambda (name) (member name names))
              '("gascity-next" "beads-for-gascity-next" "dolt"))
       ;; Every package gc propagates precedes the operator's packages.
       (every (lambda (package)
                (let ((index (list-index
                              (lambda (name)
                                (string=? name (package-name package)))
                              names)))
                  (and index hello-index (< index hello-index))))
              propagated)
       ;; No package appears twice, so PATH has no dead bin directory.
       (= (length names) (length (delete-duplicates names))))))

  (test-assert "another build of a propagated tool in packages is refused"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list (gascity-supervisor-configuration
                              (package gascity-next)
                              (packages (list hello beads dolt)))))))))
      (and message
           (string-contains message "'packages' lists beads@")
           (string-contains message "beads-for-gascity-next@")
           (string-contains message "drop it"))))

  (test-assert "the other gc in packages is refused too"
    (let ((message (error-message
                    (lambda ()
                      (gascity-supervisor-configurations
                       (list (gascity-supervisor-configuration
                              (package gascity-next)
                              (packages (list gascity)))))))))
      (and message (string-contains message "'packages' lists gascity@"))))

  (test-assert "the very packages gc propagates may be listed, and others too"
    (pair? (gascity-supervisor-configurations
            (list (gascity-supervisor-configuration
                   (package gascity)
                   (packages (list gascity beads dolt hello)))))))

  (test-assert "PATH is the package bin directories alone by default"
    (not (string-contains
          (environment (gascity-supervisor-configuration))
          "/run/current-system/profile/bin")))

  (test-assert "path-directories must be absolute and free of ':'"
    (and (string-contains
          (error-message
           (lambda ()
             (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration
                     (path-directories '("bin")))))))
          "path-directories")
         (string-contains
          (error-message
           (lambda ()
             (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration
                     (path-directories '("/a:/b")))))))
          "path-directories")
         (string-contains
          (error-message
           (lambda ()
             (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration
                     (path-directories "/run/privileged/bin"))))))
          "path-directories")))

  (test-assert "HOME follows the state directory"
    (string-contains
     (environment (gascity-supervisor-configuration
                   (state-directory "/var/lib/agent")))
     "HOME=/var/lib/agent"))

  (test-equal "the Dolt identity lives where Dolt looks for it, below HOME"
    "/var/lib/agent/.dolt/config_global.json"
    (gascity-supervisor-dolt-config-file
     (gascity-supervisor-configuration (state-directory "/var/lib/agent"))))

  (test-assert "git-config is exported as GIT_CONFIG_GLOBAL"
    (string-contains
     (environment (gascity-supervisor-configuration
                   (git-config (plain-file "gitconfig" "[user]\n"))))
     "GIT_CONFIG_GLOBAL"))

  (test-assert "the provision program sets the same environment as the supervisor"
    (let ((source (format #f "~s"
                          (approximate-deeply
                           (program-file-gexp
                            (gascity-supervisor-provision-program
                             (gascity-supervisor-configuration
                              (git-config "/etc/gascity/gitconfig"))))))))
      (and (string-contains source "(setenv \"HOME\" \"/var/lib/gascity\")")
           (string-contains source "(setenv \"USER\" \"gascity\")")
           (string-contains source "(setenv \"LOGNAME\" \"gascity\")")
           (string-contains source "GIT_CONFIG_GLOBAL")
           (not (string-contains source "TMPDIR")))))

  (test-equal "the global git config declares beads.role, then includes git-config"
    '("[beads]\n\trole = maintainer\n" "[include]\n\tpath = "
      "\"/etc/gascity/gitconfig\"" "\n")
    (gascity-git-config-text "/etc/gascity/gitconfig"))

  (test-equal "git-config paths are quoted and escaped for git config syntax"
    (string-append
     "[beads]\n\trole = maintainer\n"
     "[include]\n\tpath = \"/etc/gascity/team's \\\"git\\\" \\\\config\"\n")
    (string-concatenate
     (gascity-git-config-text "/etc/gascity/team's \"git\" \\config")))

  (test-assert "gascity-git-config-text rejects a relative file name"
    (string-contains
     (error-message (lambda () (gascity-git-config-text "gitconfig")))
     "absolute file name"))

  (test-assert "gascity-git-config-text rejects a file name with a newline"
    (string-contains
     (error-message
      (lambda () (gascity-git-config-text "/etc/gitconfig\n[user]\n")))
     "absolute file name"))

  ;; These three run git; `guix shell -D -f guix.scm --pure' has none.
  (unless (search-path (parse-path (getenv "PATH")) "git")
    (test-skip 3))

  (test-assert "gc's beads.role write is unnecessary with a read-only git-config"
    ;; gc's bd lifecycle script writes beads.role only when reading it
    ;; with `git config --global' fails.
    (let* ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                     "/gascity-git-config-"
                                     (number->string (getpid))))
           (user-config (string-append directory "/user"))
           (global (string-append directory "/global")))
      (mkdir directory)
      (call-with-output-file user-config
        (lambda (port) (display "[user]\n\tname = Agent\n" port)))
      (call-with-output-file global
        (lambda (port)
          (for-each (lambda (piece) (display piece port))
                    (gascity-git-config-text user-config))))
      ;; Read-only like the store: git writes through a lock file in the
      ;; same directory.
      (chmod global #o444)
      (dynamic-wind
        (lambda () (chmod directory #o555))
        (lambda ()
          (with-environment `(("GIT_CONFIG_GLOBAL" . ,global))
            (lambda ()
              (let ((role (git-output "config" "--global" "beads.role"))
                    ;; Git follows the include for every read but `--global'
                    ;; without `--includes', which is the read gc makes.
                    (name (git-output "config" "--includes" "--global"
                                      "user.name"))
                    (write-status (status:exit-val
                                   (system* "git" "config" "--global"
                                            "beads.role" "maintainer"))))
                (and (string=? role "maintainer\n")
                     (string=? name "Agent\n")
                     (not (zero? write-status)))))))
        (lambda ()
          (chmod directory #o755)
          (for-each delete-file (list user-config global))
          (rmdir directory)))))

  (test-equal "a beads.role in git-config wins over the default"
    "contributor\n"
    (let* ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                     "/gascity-git-role-"
                                     (number->string (getpid))))
           (user-config (string-append directory "/user"))
           (global (string-append directory "/global")))
      (mkdir directory)
      (call-with-output-file user-config
        (lambda (port) (display "[beads]\n\trole = contributor\n" port)))
      (call-with-output-file global
        (lambda (port)
          (for-each (lambda (piece) (display piece port))
                    (gascity-git-config-text user-config))))
      (dynamic-wind
        (const #t)
        (lambda ()
          (with-environment `(("GIT_CONFIG_GLOBAL" . ,global))
            (lambda ()
              (git-output "config" "--includes" "--global" "beads.role"))))
        (lambda ()
          (for-each delete-file (list user-config global))
          (rmdir directory)))))

  (test-equal "a git-config path with spaces, quotes and a backslash is included"
    "Agent\n"
    (let* ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                     "/gascity-git-quote-"
                                     (number->string (getpid))))
           (user-config (string-append directory "/user's \"git\" \\config"))
           (global (string-append directory "/global")))
      (mkdir directory)
      (call-with-output-file user-config
        (lambda (port) (display "[user]\n\tname = Agent\n" port)))
      (call-with-output-file global
        (lambda (port)
          (for-each (lambda (piece) (display piece port))
                    (gascity-git-config-text user-config))))
      (dynamic-wind
        (const #t)
        (lambda ()
          (with-environment `(("GIT_CONFIG_GLOBAL" . ,global))
            (lambda ()
              (git-output "config" "--includes" "--global" "user.name"))))
        (lambda ()
          (for-each delete-file (list user-config global))
          (rmdir directory)))))

  (test-assert "a privileged group is rejected"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration (group "docker"))))))
     "privileged group"))

  (test-assert "an own group is accepted"
    (gascity-supervisor-configurations
     (list (gascity-supervisor-configuration (group "gascity-a")))))

  (test-assert "create-account? must be a boolean"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration (create-account? 'yes))))))
     "for field 'create-account?'"))

  (test-assert "the log directory may not be the state directory"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration
                (state-directory "/srv/gascity")
                (log-directory "/srv/gascity/"))))))
     "'log-directory' must not be the 'state-directory'"))

  (define* (layout-message a b #:key (runtime-file-names? #f))
    "Return the message when two supervisors with the (USER STATE-DIRECTORY
LOG-DIRECTORY) lists A and B are rejected, #f when they are accepted."
    (define (instance name port layout)
      (apply (lambda (account state log)
               (gascity-supervisor-configuration
                (id name) (port port) (user account)
                (gc-home (string-append "/srv/gc-" name))
                (state-directory state) (log-directory log)))
             layout))
    (error-message
     (lambda ()
       (gascity-supervisor-configurations
        (list (instance "a" 8372 a) (instance "b" 8373 b))
        #:runtime-file-names? runtime-file-names?))))

  (define (names? message . fragments)
    (and message
         (every (lambda (fragment) (string-contains message fragment))
                (cons* "gascity-supervisor-a" "gascity-supervisor-b"
                       fragments))))

  (test-assert "supervisors of different users may not share a state directory"
    (and (names? (layout-message '("alice" unset unset) '("bob" unset unset))
                 "'state-directory'" "/var/lib/gascity" "alice" "bob")
         (names? (layout-message '("alice" "/srv/state" unset)
                                 '("root" "/srv/x/..//state/" unset))
                 "'state-directory'" "\"/srv/state\"")))

  (test-equal "supervisors of one user may share a state directory"
    #f
    (layout-message '("alice" "/srv/state" unset)
                    '("alice" "/srv/state" unset)))

  (test-assert "a state directory may not lie below another's"
    (every (lambda (user)
             (and (names? (layout-message '("alice" "/srv/state" unset)
                                          (list user "/srv/state/b" 'unset))
                          "'state-directory'" "\"/srv/state/b\"")
                  (names? (layout-message (list user "/srv/state/b" 'unset)
                                          '("alice" "/srv/state/" unset))
                          "'state-directory'" "\"/srv/state/b\"")))
           '("alice" "bob" "root")))

  (test-assert "a log directory may not be or lie below another's state directory"
    (every (lambda (log)
             (names? (layout-message '("alice" "/srv/a" unset)
                                     (list "bob" "/srv/b" log))
                     "'log-directory'" log))
           '("/srv/a" "/srv/a/log")))

  (test-assert "a log directory may not lie below its own state directory"
    (string-contains
     (or (error-message
          (lambda ()
            (gascity-supervisor-configurations
             (list (gascity-supervisor-configuration
                    (log-directory "/var/lib/gascity/log"))))))
         "")
     "'log-directory'"))

  (test-equal "sibling and root-owned parent directories are accepted"
    '(#f #f #f #f)
    (list (layout-message '("alice" "/var/lib/gascity" unset)
                          '("bob" "/var/lib/gascity-b" unset))
          ;; The log directory stays root's.
          (layout-message '("alice" "/srv/log/state" "/srv/log")
                          '("bob" "/srv/b" "/srv/log/b"))
          ;; So does the state directory of a supervisor that runs as root.
          (layout-message '("root" "/srv/state" "/srv/state/log")
                          '("root" "/srv/state/b" "/srv/state/log"))
          (layout-message '("alice" "/srv/a" unset)
                          '("bob" "/srv/b" unset))))

  (test-equal "the Home service, without a root step, has no such rules"
    #f
    (layout-message '(current "/srv/state" "/srv/state")
                    '(current "/srv/state/b" "/srv/state/log")
                    #:runtime-file-names? #t))

  (test-assert "two enabled cities may not share a rig"
    (string-contains
     (error-message
      (lambda ()
        (gascity-supervisor-configurations
         (list (gascity-supervisor-configuration
                (cities
                 (list (gascity-city-configuration
                        (name "one")
                        (rigs (list (gascity-rig-configuration
                                     (name "app") (path "/src/app")))))
                       (gascity-city-configuration
                        (name "two")
                        (rigs (list (gascity-rig-configuration
                                     (name "app") (path "/src/app/"))))))))))))
     "share the rig \"/src/app\"")))


;;;
;;; Provision one-shot idempotency.
;;;

(test-group "provision one-shot idempotency"
  (define (provision-source config)
    "Return the generated provision program's source, as a string, for
inspection."
    (format #f "~s"
            (gexp->approximate-sexp
             (program-file-gexp
              (gascity-supervisor-provision-program config)))))

  (test-equal "the provision stamp lives under gc-home"
    "/var/lib/gascity/.gc/.gascity-provision-stamp"
    (gascity-supervisor-provision-stamp-file
     (gascity-supervisor-configuration)))

  (test-equal "an explicit gc-home moves the provision stamp"
    "/custom/.gc/.gascity-provision-stamp"
    (gascity-supervisor-provision-stamp-file
     (gascity-supervisor-configuration (gc-home "/custom/.gc"))))

  (let ((source (provision-source (gascity-supervisor-configuration))))
    (test-assert "the program stamps the generated inputs"
      (string-contains source ".gascity-provision-stamp"))

    (test-assert "the program tolerates gc init's already-initialized exit"
      (let ((module (module-source '(r0man guix services gascity provision))))
        (and (string-contains module "already-initialized?")
             (string-contains module "status:exit-val"))))

    (test-assert "the program skips a rerun whose inputs still match"
      (string-contains (module-source '(r0man guix services gascity provision))
                       "provision-complete?"))))


;;;
;;; Dolt author identity.
;;;

(test-group "Dolt author identity"
  (test-equal "the identity file lives under the state directory"
    "/var/lib/gascity/.dolt/config_global.json"
    (gascity-supervisor-dolt-config-file (gascity-supervisor-configuration)))

  (test-equal "the effective helpers expose the default identity"
    '("Gas City" "gascity@localhost")
    (let ((config (gascity-supervisor-configuration)))
      (list (gascity-supervisor-dolt-user-name config)
            (gascity-supervisor-dolt-user-email config))))

  (test-assert "the default dolt record declares nothing"
    (let ((dolt (gascity-supervisor-configuration-dolt
                        (gascity-supervisor-configuration))))
      (and (toml-unset? (gascity-supervisor-dolt-configuration-user-name
                         dolt))
           (toml-unset? (gascity-supervisor-dolt-configuration-user-email
                         dolt))
           (null? (gascity-supervisor-dolt-configuration-extra-settings
                   dolt)))))

  (test-equal "the identity the activation merges, and which keys are defaults"
    '((("user.name" . "Gas City") ("user.email" . "gascity@localhost"))
      ("user.name" "user.email")
      (("user.name" . "Alice") ("user.email" . "gascity@localhost"))
      ("user.email")
      (("user.name" . "Alice") ("user.email" . "alice@example.com"))
      ())
    (append-map
     (lambda (config)
       (list (gascity-supervisor-dolt-settings config)
             (gascity-supervisor-dolt-defaults config)))
     (list (gascity-supervisor-configuration)
           (gascity-supervisor-configuration
            (dolt (gascity-supervisor-dolt-configuration
                          (user-name "Alice"))))
           (gascity-supervisor-configuration
            (dolt (gascity-supervisor-dolt-configuration
                          (user-name "Alice")
                          (user-email "alice@example.com"))))))))

(test-group "Dolt global settings"
  (define (supervisor-with . fields)
    (gascity-supervisor-configuration
     (dolt (apply make-dolt fields))))

  (define* (make-dolt #:key (user-name 'unset) (user-email 'unset)
                             (extra-settings '()))
    (gascity-supervisor-dolt-configuration
     (user-name user-name)
     (user-email user-email)
     (extra-settings extra-settings)))

  (define (validation-message . fields)
    (error-message
     (lambda ()
       ((@@ (r0man guix services gascity) gascity-validate-supervisor)
        (apply supervisor-with fields)))))

  (test-equal "extra settings follow the identity and are never defaults"
    '((("user.name" . "Gas City")
       ("user.email" . "gascity@localhost")
       ("metrics.disabled" . "true")
       ("init.defaultbranch" . "main"))
      ("user.name" "user.email"))
    (let ((config (supervisor-with
                   #:extra-settings '(("metrics.disabled" . "true")
                                      ("init.defaultbranch" . "main")))))
      (list (gascity-supervisor-dolt-settings config)
            (gascity-supervisor-dolt-defaults config))))

  (test-equal "a well-formed record validates"
    #f
    (validation-message #:user-name "Alice"
                        #:extra-settings '(("metrics.disabled" . "true"))))

  (test-assert "the identity keys have their own fields"
    (let ((message (validation-message
                    #:extra-settings '(("user.name" . "Alice")))))
      (and message
           (string-contains message "dolt")
           (string-contains message "extra-settings")
           (string-contains message "\"user.name\"")
           (string-contains message "'user-name'"))))

  (test-assert "a key may not be declared twice"
    (let ((message (validation-message
                    #:extra-settings '(("metrics.disabled" . "true")
                                       ("metrics.disabled" . "false")))))
      (and message
           (string-contains message "extra-settings")
           (string-contains message "more than once"))))

  (test-assert "keys and values are strings"
    (and (string-contains
          (or (validation-message #:extra-settings '(("metrics.disabled" . #t)))
              "")
          "for field 'extra-settings'")
         (string-contains
          (or (validation-message #:extra-settings '(("" . "x"))) "")
          "extra-settings")
         (string-contains
          (or (validation-message #:extra-settings '((metrics . "x"))) "")
          "extra-settings")))

  (test-assert "an empty user-name is refused"
    (let ((message (validation-message #:user-name "")))
      (and message
           (string-contains message "for field 'user-name'"))))

  (test-assert "the field takes the record, nothing else"
    (guard (condition ((formatted-message? condition) #t))
      ((@@ (r0man guix services gascity) gascity-validate-supervisor)
       (gascity-supervisor-configuration (dolt "Alice")))
      #f)))

;; Dolt keeps `sqlserver.global.server_uuid' next to the identity in
(test-group "JSON object merge"
  (define identity
    '(("user.name" . "Alice Liddell") ("user.email" . "alice@example.com")))

  (test-equal "missing keys are appended, other members are kept"
    '(("sqlserver.global.server_uuid" . "e53a")
      ("nested" ("a" . #(1 2500.0)) ("b" . null))
      ("user.name" . "Alice Liddell")
      ("user.email" . "alice@example.com"))
    (gascity-json-object-merge
     '(("sqlserver.global.server_uuid" . "e53a")
       ("nested" ("a" . #(1 2500.0)) ("b" . null)))
     identity))

  (test-equal "an existing key is replaced in place"
    '(("user.email" . "alice@example.com") ("a" . 1)
      ("user.name" . "Alice Liddell"))
    (gascity-json-object-merge
     '(("user.email" . "old@example.com") ("a" . 1) ("user.name" . 42))
     identity))

  (test-assert "an object that already holds the updates is unchanged"
    (let ((object '(("a" . #t) ("user.name" . "Alice Liddell")
                    ("user.email" . "alice@example.com"))))
      (equal? object (gascity-json-object-merge object identity))))

  (test-equal "a keep-existing key is only a default"
    '((("user.email" . "own@example.com"))
      (("user.email" . "alice@example.com"))
      (("user.email" . "alice@example.com"))
      (("user.email" . "alice@example.com"))
      (("a" . 1) ("user.email" . "alice@example.com")))
    (map (lambda (object)
           (gascity-json-object-merge
            object '(("user.email" . "alice@example.com"))
            #:keep-existing '("user.email")))
         '((("user.email" . "own@example.com"))
           ;; Genesis needs an identity: "", blanks and null are none.
           (("user.email" . ""))
           (("user.email" . "  "))
           (("user.email" . null))
           (("a" . 1))))))

(test-group "installing a JSON object file"
  (define identity
    '(("user.name" . "Alice Liddell") ("user.email" . "alice@example.com")))

  (define (call-with-temporary-directory proc)
    (let ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                    "/gascity-json-test-"
                                    (number->string (getpid)))))
      (mkdir directory)
      (dynamic-wind
        (const #t)
        (lambda () (proc directory))
        (lambda ()
          (for-each (lambda (name)
                      (unless (member name '("." ".."))
                        (delete-file (string-append directory "/" name))))
                    ((@ (ice-9 ftw) scandir) directory))
          (rmdir directory)))))

  (define (slurp file)
    (call-with-input-file file (@ (ice-9 textual-ports) get-string-all)))

  (define (spit file content)
    (call-with-output-file file (lambda (port) (display content port))))

  (define (parse file)
    (json-string->scm (slurp file) #:ordered #t))

  (define (backups directory)
    (filter (lambda (name) (string-contains name ".unparseable-"))
            ((@ (ice-9 ftw) scandir) directory)))

  (test-equal "a missing or blank file becomes the object of the updates"
    (list 'written identity #o600 'written identity)
    (call-with-temporary-directory
     (lambda (directory)
       (let* ((file (string-append directory "/config_global.json"))
              (missing (gascity-install-json-object file identity error))
              (missing-object (parse file))
              (mode (stat:perms (stat file)))
              (blank (begin
                       (spit file " \n")
                       (gascity-install-json-object file identity error))))
         (list missing missing-object mode blank (parse file))))))

  (test-equal "other members survive, and an unchanged object is not rewritten"
    (list 'written
          '(("sqlserver.global.server_uuid" . "e53a")
            ("user.name" . "Alice Liddell")
            ("user.email" . "alice@example.com"))
          'unchanged #t)
    (call-with-temporary-directory
     (lambda (directory)
       (let ((file (string-append directory "/config_global.json")))
         (spit file "{\"sqlserver.global.server_uuid\":\"e53a\"}")
         (let* ((first (gascity-install-json-object file identity error))
                (object (parse file))
                (before (stat:ino (stat file)))
                (second (gascity-install-json-object file identity error)))
           (list first object second
                 (= before (stat:ino (stat file)))))))))

  (test-equal "an identity the file already has is only a default"
    (list 'unchanged "{\"user.name\": \"Own\", \"user.email\": \"o@x\"}")
    (call-with-temporary-directory
     (lambda (directory)
       (let ((file (string-append directory "/config_global.json"))
             (text "{\"user.name\": \"Own\", \"user.email\": \"o@x\"}"))
         (spit file text)
         (list (gascity-install-json-object
                file identity error
                #:keep-existing '("user.name" "user.email"))
               (slurp file))))))

  (test-equal "a file that is not a JSON object is moved aside and replaced"
    (list 'replaced "{\"a\":1" identity 1)
    (call-with-temporary-directory
     (lambda (directory)
       (let* ((file (string-append directory "/config_global.json"))
              (logged 0)
              (log (lambda _ (set! logged (+ logged 1)))))
         (spit file "{\"a\":1")
         (let ((result (gascity-install-json-object file identity log)))
           (list result
                 (match (backups directory)
                   ((backup) (slurp (string-append directory "/" backup))))
                 (parse file)
                 logged))))))

  ;; A link belongs to whoever made it (a secrets manager): it is neither
  ;; replaced by a regular file nor written through.
  (test-equal "a symbolic link is never replaced nor written through"
    (list 'skipped 'symlink "{\"a\":1}" 1
          'unchanged 0
          'skipped "not json" 1 '())
    (call-with-temporary-directory
     (lambda (directory)
       (let* ((file (string-append directory "/config_global.json"))
              (target (string-append directory "/target.json"))
              (logged 0)
              (log (lambda _ (set! logged (+ logged 1))))
              (count (lambda ()
                       (let ((n logged)) (set! logged 0) n))))
         (spit target "{\"a\":1}")
         (symlink target file)
         (let* ((lacking (gascity-install-json-object file identity log))
                (lacking-result (list lacking (stat:type (lstat file))
                                      (slurp target) (count)))
                (complete (begin
                            (spit target (scm->json-string identity))
                            (gascity-install-json-object file identity log)))
                (complete-result (list complete (count)))
                (broken (begin
                          (spit target "not json")
                          (gascity-install-json-object file identity log)))
                (broken-result (list broken (slurp target) (count)
                                     (backups directory))))
           (append lacking-result complete-result broken-result)))))))

(test-group "installing a text file"
  (test-equal "non-ASCII content is not rewritten under a C locale"
    '(#t #f)
    (let ((file (string-append (or (getenv "TMPDIR") "/tmp")
                               "/gascity-install-test-"
                               (number->string (getpid))))
          (content "prompt = \"Café — naïve\"\n"))
      (dynamic-wind
        (const #t)
        (lambda ()
          ;; Activation and Shepherd run without a locale.
          (with-fluids ((%default-port-encoding "ANSI_X3.4-1968"))
            (list (gascity-install-file file content #o600)
                  (gascity-install-file file content #o600))))
        (lambda ()
          (when (file-exists? file)
            (delete-file file)))))))

(test-rendered-documents)

(test-end "gascity")
