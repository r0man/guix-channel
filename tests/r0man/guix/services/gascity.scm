;;; Unit tests for the Gas City records, TOML serialization, validation and
;;; service extensions in (r0man guix services gascity).  Serializers return
;;; gexps; the tests evaluate their approximate S-expression to get strings.

(define-module (test-r0man-guix-services-gascity)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system accounts)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module ((guix packages) #:select (package-name))
  #:use-module ((r0man guix packages task-management)
                #:select (gascity gascity-next beads))
  #:use-module ((r0man guix packages golang-dolthub) #:select (dolt))
  #:use-module ((gnu packages base) #:select (hello))
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix toml)
  #:use-module (tests r0man guix services gascity test-support)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64)
  #:use-module (ice-9 popen)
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

  (test-equal "a non-record in cities is described, not dumped"
    (string-append
     "gascity: gascity-supervisor: 'cities' must be a list of "
     "<gascity-city-configuration> records, got a list of "
     "a <gascity-workspace-configuration> record, \"ops\"")
    (message (lambda ()
               (gascity-supervisor-configurations
                (list (gascity-supervisor-configuration
                       (cities (list (gascity-workspace-configuration)
                                     "ops"))))))))

  (test-assert "a long value is cut short"
    (< (string-length
        (message (lambda ()
                   (gascity-supervisor-configurations
                    (list (gascity-supervisor-configuration
                           (bind (make-string 500 #\x))
                           (port "8372")))))))
       200)))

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
  (test-equal "a lone instance defaults to port 8372"
    '(8372)
    (map gascity-supervisor-configuration-port
         (gascity-supervisor-configurations
          (list (gascity-supervisor-configuration)))))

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

  (test-assert "a duplicate (bind, port) is rejected"
    (raises? (gascity-supervisor-configurations
              (list (gascity-supervisor-configuration (id "a") (gc-home "/gc-a") (port 8372))
                    (gascity-supervisor-configuration (id "b") (gc-home "/gc-b") (port 8372)))))))


;;;
;;; Service-level field validation.
;;;

(test-group "service-level validation"
  (define (rejected? thunk)
    "Return #t when THUNK raises a `formatted-message'."
    (and (error-message thunk) #t))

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

  (test-assert "a relative state-directory is rejected"
    (rejected? (lambda () (supervisor (state-directory "state")))))

  (test-assert "a relative gc-home is rejected"
    (rejected? (lambda () (supervisor (gc-home ".gc")))))

  (test-assert "a relative log-directory is rejected"
    (rejected? (lambda () (supervisor (log-directory "log")))))

  (test-assert "a relative secrets-file is rejected"
    (rejected? (lambda () (supervisor (secrets-file "secrets.env")))))

  (test-assert "a file-like secrets-file is accepted"
    (supervisor (secrets-file (plain-file "secrets.env" "A=b\n"))))

  (test-assert "a packages entry that is not a file-like is rejected"
    (rejected? (lambda () (supervisor (packages (list "git"))))))

  (test-assert "a city that is not a record is rejected"
    (rejected? (lambda () (supervisor (cities (list "town"))))))

  (test-assert "a city name with a slash is rejected"
    (rejected? (lambda () (city (name "a/b")))))

  (test-assert "an empty city name is rejected"
    (rejected? (lambda () (city (name "")))))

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
                                    (gc-home "/gc-b") (port 8373)))))))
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
                         (id "b") (gc-home "/gc-b") (port 8373)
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

  (define (rejected-field config)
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
           (string-contains message "preserve-sessions-on-stop?")
           (string-contains message "a boolean"))))

  (test-equal "a stop-timeout that is not a positive integer is rejected"
    '(#t #t #t #t #t)
    (map (lambda (timeout)
           (let ((message (rejected-field (gascity-supervisor-configuration
                                           (stop-timeout timeout)))))
             (and message
                  (string-contains message "stop-timeout")
                  (string-contains message "positive integer")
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
    (test-assert "the supervisor runs without XDG_RUNTIME_DIR"
      (not (string-contains source "XDG_RUNTIME_DIR")))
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

  (test-equal "the supervisor has a stop-all action"
    '(stop-all)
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
       "(stop-service (lookup-service (quote gascity-supervisor-a)) (quote stop-all))"))))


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
     "list of symbols"))

  (let ((source (environment (gascity-supervisor-configuration))))
    (test-assert "the environment exports the CA bundle variables"
      (and (string-contains source "SSL_CERT_FILE")
           (string-contains source "SSL_CERT_DIR")
           (string-contains source "GIT_SSL_CAINFO")
           (string-contains source "/etc/ssl/certs/ca-certificates.crt")))
    (test-assert "the environment has a private TMPDIR"
      (string-contains source "TMPDIR=/var/lib/gascity/tmp"))
    (test-assert "git never prompts"
      (string-contains source "GIT_TERMINAL_PROMPT=0"))
    (test-assert "the environment resolves GUIX_LOCPATH where the process starts"
      (string-contains source "GUIX_LOCPATH"))
    (test-assert "HOME defaults to the state directory"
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
    '(("HOME" "home-directory") ("GC_HOME" "gc-home")
      ("XDG_RUNTIME_DIR" "gc-home") ("DOLT_ROOT_PATH" "state-directory")
      ("TMPDIR" "state-directory") ("PATH" "path-directories")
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
     '(("HOME" "home-directory") ("GC_HOME" "gc-home")
       ("XDG_RUNTIME_DIR" "gc-home") ("DOLT_ROOT_PATH" "state-directory")
       ("TMPDIR" "state-directory") ("PATH" "path-directories")
       ("GIT_CONFIG_GLOBAL" "git-config")
       ("GC_SUPERVISOR_PRESERVE_SESSIONS_ON_SIGNAL"
        "preserve-sessions-on-stop?"))))

  (test-assert "the variables without a field stay overridable"
    (pair? (gascity-supervisor-configurations
            (list (gascity-supervisor-configuration
                   (environment-variables
                    '("USER=gascity" "LOGNAME=gascity" "GIT_TERMINAL_PROMPT=1"
                      "SSL_CERT_FILE=/etc/own.pem" "SSL_CERT_DIR=/etc/own"
                      "GIT_SSL_CAINFO=/etc/own.pem" "GUIX_LOCPATH=/l"
                      "ANYTHING_ELSE=1")))))))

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
                 "NAME=value")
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
  (test-equal "the gc package and what it propagates head PATH, before packages"
    '("gascity-next" "beads-for-gascity-next" "dolt-next")
    (let ((names (map package-name
                      ((@@ (r0man guix services gascity)
                           gascity-supervisor-path-packages)
                       (gascity-supervisor-configuration
                        (package gascity-next)
                        (packages (list hello)))))))
      (and (< (list-index (lambda (name) (string=? name "dolt-next")) names)
              (list-index (lambda (name) (string=? name "hello")) names))
           (list-head names 3))))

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

  (test-assert "an explicit home-directory becomes HOME"
    (string-contains
     (environment (gascity-supervisor-configuration
                   (home-directory "/home/agent")))
     "HOME=/home/agent"))

  (test-assert "DOLT_ROOT_PATH stays on the state directory"
    (string-contains
     (environment (gascity-supervisor-configuration
                   (home-directory "/home/agent")
                   (state-directory "/var/lib/agent")))
     "DOLT_ROOT_PATH=/var/lib/agent"))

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
      (and (string-contains source "/var/lib/gascity/tmp")
           (string-contains source "(setenv \"USER\" \"gascity\")")
           (string-contains source "(setenv \"LOGNAME\" \"gascity\")")
           (string-contains source "TMPDIR")
           (string-contains source "DOLT_ROOT_PATH")
           (string-contains source "GUIX_LOCPATH")
           (string-contains source "GIT_TERMINAL_PROMPT")
           (string-contains source "GIT_CONFIG_GLOBAL"))))

  (test-equal "the global git config declares beads.role, then includes git-config"
    '("[beads]\n\trole = maintainer\n" "[include]\n\tpath = "
      "/etc/gascity/gitconfig" "\n")
    (gascity-git-config-text "/etc/gascity/gitconfig"))

  ;; These two run git; `guix shell -D -f guix.scm --pure' has none.
  (unless (search-path (parse-path (getenv "PATH")) "git")
    (test-skip 2))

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
     "boolean")))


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
      (and (string-contains source "already-initialized?")
           (string-contains source "status:exit-val")))

    (test-assert "the program skips a rerun whose inputs still match"
      (string-contains source "provision-complete?"))))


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

  (test-equal "JSON strings escape quotes, backslashes and control characters"
    "\"a\\\"b\\\\c\\n\""
    (gascity-json-string "a\"b\\c\n"))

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
          "alist of non-empty strings to strings")
         (string-contains
          (or (validation-message #:extra-settings '(("" . "x"))) "")
          "extra-settings")
         (string-contains
          (or (validation-message #:extra-settings '((metrics . "x"))) "")
          "extra-settings")))

  (test-assert "an empty user-name is refused"
    (let ((message (validation-message #:user-name "")))
      (and message
           (string-contains message "dolt")
           (string-contains message "'user-name'"))))

  (test-assert "the field takes the record, nothing else"
    (guard (condition ((formatted-message? condition) #t))
      ((@@ (r0man guix services gascity) gascity-validate-supervisor)
       (gascity-supervisor-configuration (dolt "Alice")))
      #f)))

;; Dolt keeps `sqlserver.global.server_uuid' next to the identity in
;; `config_global.json', so the identity is merged into it.
(test-group "JSON object merge"
  (define alice-json
    (string-append "{\n"
                   "  \"user.name\": \"Alice Liddell\",\n"
                   "  \"user.email\": \"alice@example.com\"\n"
                   "}\n"))

  (define identity
    '(("user.name" . "Alice Liddell") ("user.email" . "alice@example.com")))

  (define (merge-error text)
    (catch 'gascity-json-error
      (lambda ()
        (gascity-json-object-merge text identity)
        #f)
      (lambda (key message position) message)))

  (test-equal "a missing file becomes the object of the updates"
    alice-json
    (gascity-json-object-merge #f identity))

  (test-equal "a blank file is an empty object"
    alice-json
    (gascity-json-object-merge " \n" identity))

  (test-equal "an existing server_uuid survives an explicit identity"
    (string-append
     "{\n"
     "  \"sqlserver.global.server_uuid\": \"e53ad8f5-f085\",\n"
     "  \"user.email\": \"alice@example.com\",\n"
     "  \"user.name\": \"Alice Liddell\"\n"
     "}\n")
    (gascity-json-object-merge
     (string-append "{\"sqlserver.global.server_uuid\":\"e53ad8f5-f085\","
                    "\"user.email\":\"old@example.com\","
                    "\"user.name\":\"Old\"}")
     identity))

  (test-equal "missing keys are appended after the existing ones"
    (string-append
     "{\n"
     "  \"sqlserver.global.server_uuid\": \"e53a\",\n"
     "  \"user.name\": \"Alice Liddell\",\n"
     "  \"user.email\": \"alice@example.com\"\n"
     "}\n")
    (gascity-json-object-merge "{\"sqlserver.global.server_uuid\":\"e53a\"}"
                               identity))

  (test-assert "an object that already holds the updates is returned as it is"
    (let ((text (string-append "{\"user.name\":\"Alice Liddell\",\n"
                               " \"a\":1, \"user.email\" : "
                               "\"alice@example.com\"}")))
      (eq? text (gascity-json-object-merge text identity))))

  (test-assert "an escaped spelling of the same value is not a change"
    (let ((text (string-append "{\"user.name\":\"\\u0041lice Liddell\","
                               "\"user.email\":\"alice@example.com\"}")))
      (eq? text (gascity-json-object-merge text identity))))

  (test-equal "other values keep their source text, whatever their type"
    (string-append
     "{\n"
     "  \"nested\": {\"a\" : [1, 2.5e3, {\"b\":null}], \"c\":\"}\\\"]\"},\n"
     "  \"flag\": true,\n"
     "  \"k\\u00e9y\": \"caf\\u00e9 \\ud83d\\ude00\",\n"
     "  \"user.name\": \"Alice Liddell\",\n"
     "  \"user.email\": \"alice@example.com\"\n"
     "}\n")
    (gascity-json-object-merge
     (string-append
      "{ \"nested\" : {\"a\" : [1, 2.5e3, {\"b\":null}], \"c\":\"}\\\"]\"},\n"
      "  \"flag\":true,\t\"k\\u00e9y\": \"caf\\u00e9 \\ud83d\\ude00\" }\n")
     identity))

  (test-equal "a non-string value of an updated key is replaced"
    "{\n  \"user.name\": \"Alice Liddell\"\n}\n"
    (gascity-json-object-merge "{\"user.name\": 42}"
                               '(("user.name" . "Alice Liddell"))))

  (test-equal "a duplicated key is set once"
    "{\n  \"user.name\": \"Alice Liddell\",\n  \"a\": 1\n}\n"
    (gascity-json-object-merge
     "{\"user.name\":\"x\",\"a\":1,\"user.name\":\"Alice Liddell\"}"
     '(("user.name" . "Alice Liddell"))))

  (test-equal "a default replaces a blank or non-string value"
    ;; Genesis needs an identity: "" and null are none.
    (make-list 3 "{\n  \"user.email\": \"alice@example.com\"\n}\n")
    (map (lambda (text)
           (gascity-json-object-merge
            text '(("user.email" . "alice@example.com"))
            #:keep-existing '("user.email")))
         '("{\"user.email\":\"\"}" "{\"user.email\": \"  \"}"
           "{\"user.email\":null}")))

  (test-equal "a lone surrogate is U+FFFD, as for Go, not a parse error"
    (string-append "{\n"
                   "  \"k\\ud800\": \"v\\udc00x\",\n"
                   "  \"user.name\": \"Alice Liddell\",\n"
                   "  \"user.email\": \"alice@example.com\"\n"
                   "}\n")
    (gascity-json-object-merge "{\"k\\ud800\":\"v\\udc00x\"}" identity))

  (test-assert "a value holding a lone surrogate compares as U+FFFD"
    (let ((text "{\"user.name\":\"a\\ud800b\"}"))
      (eq? text (gascity-json-object-merge
                 text '(("user.name" . "a\ufffdb"))))))

  (test-equal "a keep-existing key is only a default"
    (list
     ;; Present: left alone, and with nothing else to set, nothing changes.
     "{\"user.email\":\"own@example.com\"}"
     ;; Absent: set.
     "{\n  \"a\": 1,\n  \"user.email\": \"alice@example.com\"\n}\n")
    (list (gascity-json-object-merge
           "{\"user.email\":\"own@example.com\"}"
           '(("user.email" . "alice@example.com"))
           #:keep-existing '("user.email"))
          (gascity-json-object-merge
           "{\"a\":1}"
           '(("user.email" . "alice@example.com"))
           #:keep-existing '("user.email"))))

  (test-equal "values are escaped and non-ASCII text is kept"
    "{\n  \"user.name\": \"Zo\u00eb \\\"Z\\\" \\\\ M\u00fcller\"\n}\n"
    (gascity-json-object-merge
     #f '(("user.name" . "Zo\u00eb \"Z\" \\ M\u00fcller"))))

  (test-equal "text that is not one JSON object is an error, never a guess"
    '("expected an object" "expected an object" "expected a string key"
      "expected a string key" "expected a colon" "text after the object"
      "expected a value" "unterminated string" "unterminated value")
    (map merge-error
         '("[1]" "garbage" "{" "{\"a\":1,}" "{\"a\" 1}" "{} {}"
           "{\"a\":tru}" "{\"a\":\"b}" "{\"a\":[1,2")))

  (test-equal "installing into a file: written, unchanged, moved aside"
    (list 'written 'unchanged 'written 'replaced
          "{\"sqlserver.global.server_uuid\":\"e53a\""
          #o600 #t
          '("config_global.json"))
    (let* ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                     "/gascity-json-test-"
                                     (number->string (getpid))))
           (file (string-append directory "/config_global.json"))
           (logged '())
           (log (lambda (fmt . args)
                  (set! logged (cons (apply format #f fmt args) logged))))
           (read (lambda (file)
                   (call-with-input-file file
                     (@ (ice-9 textual-ports) get-string-all))))
           (write (lambda (content)
                    (call-with-output-file file
                      (lambda (port) (display content port))))))
      (mkdir directory)
      (let* ((first (gascity-install-json-object file identity log))
             (second (gascity-install-json-object file identity log))
             (third (begin
                      (write "{\"sqlserver.global.server_uuid\":\"e53a\"}")
                      (chmod file #o644)
                      (gascity-install-json-object file identity log)))
             (merged? (string-contains (read file)
                                       "\"sqlserver.global.server_uuid\""))
             (fourth (begin
                       (write "{\"sqlserver.global.server_uuid\":\"e53a\"")
                       (gascity-install-json-object file identity log)))
             (backups (filter (lambda (name)
                                (string-contains name ".unparseable-"))
                              (or ((@ (ice-9 ftw) scandir) directory) '())))
             (result
              (list first second third fourth
                    (and (= 1 (length backups))
                         (read (string-append directory "/" (car backups))))
                    (stat:perms (stat file))
                    (and merged?
                         (= 1 (length logged))
                         (string=? (read file) alice-json))
                    (remove (lambda (name)
                              (or (member name '("." ".."))
                                  (member name backups)))
                            ((@ (ice-9 ftw) scandir) directory)))))
        (for-each (lambda (name)
                    (delete-file (string-append directory "/" name)))
                  (cons "config_global.json" backups))
        (rmdir directory)
        result)))

  ;; A link belongs to whoever made it (a secrets manager): it is neither
  ;; replaced by a regular file nor written through.
  (test-equal "a symbolic link is never replaced nor written through"
    (list 'skipped 'symlink "{\"a\":1}" 1
          'unchanged 'symlink 0
          'skipped "not json" 1)
    (let* ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                     "/gascity-json-link-test-"
                                     (number->string (getpid))))
           (file (string-append directory "/config_global.json"))
           (target (string-append directory "/target.json"))
           (logged '())
           (log (lambda (fmt . args)
                  (set! logged (cons (apply format #f fmt args) logged))))
           (read (lambda (file)
                   (call-with-input-file file
                     (@ (ice-9 textual-ports) get-string-all))))
           (write (lambda (content)
                    (call-with-output-file target
                      (lambda (port) (display content port)))))
           (type (lambda () (stat:type (lstat file))))
           (count (lambda ()
                    (let ((n (length logged)))
                      (set! logged '())
                      n))))
      (mkdir directory)
      (write "{\"a\":1}")
      (symlink target file)
      (let* ((lacking (gascity-install-json-object file identity log))
             (lacking-result (list lacking (type) (read target) (count)))
             (complete (begin
                         (write alice-json)
                         (gascity-install-json-object file identity log)))
             (complete-result (list complete (type) (count)))
             (broken (begin
                       (write "not json")
                       (gascity-install-json-object file identity log)))
             (broken-result (list broken (read target) (count)))
             (names ((@ (ice-9 ftw) scandir) directory)))
        (for-each (lambda (name)
                    (unless (member name '("." ".."))
                      (delete-file (string-append directory "/" name))))
                  names)
        (rmdir directory)
        (append lacking-result complete-result broken-result)))))

(test-rendered-documents)

(test-end "gascity")
