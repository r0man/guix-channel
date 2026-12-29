;;; Loaded by bright-lights-home.scm and bright-lights-system.scm.
;;;
;;; It also defines the agent of the Gas City tutorial "Agents"
;;; (https://docs.gascity.com/tutorials/02-agents): `reviewer', a code
;;; reviewer for the rig `my-project'.  Where the tutorial runs `gc agent add'
;;; and writes agents/reviewer/agent.toml by hand, the pack record declares
;;; the agent, and the service writes that file.
;;;
;;; GASCITY_DEMO_PROVIDER, read at build time, selects the agent CLIs:
;;; "claude" (the default), "pi", or both, comma-separated; the first is the
;;; city's default provider.  GASCITY_DEMO_PORT overrides the supervisor port.

(use-modules (guix gexp)
             (r0man guix packages claude)
             (r0man guix packages pi)
             (r0man guix services gascity)
             (srfi srfi-1))

;;; The builtin-pack and minimal-city helpers.
(load (string-append (dirname (current-filename)) "/common.scm"))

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
         (builtin-provider (car provider)))
       %demo-providers))

(define %demo-port
  ;; Not the default 8372: the demos share the host's network, where a host
  ;; supervisor may already listen.
  (or (and=> (getenv "GASCITY_DEMO_PORT") string->number)
      18372))

(define %demo-reviewer-agent
  ;; The service writes this to agents/reviewer/agent.toml in the city.
  (gascity-agent-configuration
   (name "reviewer")
   (dir "my-project")
   (provider %demo-default-provider)))

(define %demo-reviewer-prompt
  ;; gc reads an agent's prompt from agents/NAME/prompt.template.md.
  (plain-file "reviewer-prompt.template.md" "\
# Code Reviewer Agent

You are an agent in a Gas City workspace.  Claim the work that is waiting for
you and carry it out.

## Your tools

- `gc hook --claim --json` claims your next piece of work.
- `bd show <id>` shows what a bead asks for.
- `bd close <id>` closes a bead when its work is done.

## How to work

1. Claim work with `gc hook --claim --json`.
2. Read the bead with `bd show <id>`.
3. Do what it asks.
4. Close it with `bd close <id>`, then claim the next one.

## Reviewing code

Read the code the bead names before you write anything.  Report bugs,
security problems and style issues, each with the file and line it is in.
When you find nothing, say so.
"))

(define %demo-files
  ;; The `files' of the city: what gc reads as files, here the prompt.
  (list (cons "agents/reviewer/prompt.template.md" %demo-reviewer-prompt)))

(define (bright-lights-city rig-path)
  "Return the bright-lights city configuration with its rig at RIG-PATH."
  (gascity-city-configuration
   (inherit (minimal-city "bright-lights"))
   (workspace (gascity-workspace-configuration
               (name "bright-lights")
               (provider %demo-default-provider)))
   (providers %demo-provider-records)
   ;; The controller initializes a declared rig itself, as the service
   ;; account; do not also run `gc rig add'.
   (rigs
    (list
     (gascity-rig-configuration
      (name "my-project")
      (path rig-path)
      (prefix "mp"))))
   (daemon (gascity-daemon-configuration
            (patrol-interval "30s")
            (max-restarts 5)))
   ;; The tutorial's code reviewer, bound to the rig: sling to
   ;; `my-project/reviewer'.
   (pack (gascity-pack-configuration
          (inherit (builtin-pack "bright-lights"))
          (agents (list %demo-reviewer-agent))))
   ;; Its prompt.
   (files %demo-files)
   ;; Read mail is purged a day after it was read; mail itself stays
   ;; with the default provider (beads).
   (mail (gascity-mail-configuration
          (retention-ttl "24h")))
   ;; The city API listens on the loopback interface only.
   (api (gascity-api-configuration
         (bind "127.0.0.1")))))
