;;; tests/gascity-records-operations.scm --- golden-TOML tests for the Gas
;;; City operational records.
;;;
;;; The records of `(r0man guix services gascity records operations)' cover
;;; the `[convergence]', `[doctor]', `[events]', `[formulas]',
;;; `[maintenance]', `[orders]', `[ops]' and `[github]' tables of `city.toml'
;;; and the `[[patches.github_pr_monitor]]' patch.  For each record the tests
;;; check that an all-unset record emits nothing, that a fully populated one
;;; emits exactly the expected TOML in the order of the Go struct, that a
;;; tri-state #f is emitted, that every closed value set rejects a value
;;; outside it and that a required field is required.

(define-module (tests r0man guix services gascity-records-operations)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records operations)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(define (eval-gexp x)
  "Get the serialized config as a string."
  (eval (gexp->approximate-sexp x) (current-module)))

(define (render-nodes nodes)
  "Return the TOML text that NODES, a list of TOML nodes, lowers to."
  (eval-gexp (toml-document->string (apply toml-document nodes))))

(define (render-in key nodes)
  "Return the TOML text of NODES as the body of the table KEY, the way the
city record places a record of this module."
  (render-nodes (list (apply toml-table key nodes))))

(define-syntax-rule (raises? body ...)
  ;; Return #t if evaluating BODY raises, #f if it returns.
  (guard (condition (#t #t))
    body ...
    #f))

(define (constructs? expression)
  "Return #t if EXPRESSION, a record construction form, expands and
evaluates; #f if it is an error, as a form that omits a required field is."
  (catch #t
    (lambda ()
      (eval expression (current-module))
      #t)
    (lambda _ #f)))

(test-begin "gascity-records-operations")


;;;
;;; Convergence.
;;;

(test-group "convergence"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-convergence-configuration->toml
     (gascity-convergence-configuration)))

  (test-equal "a fully populated record"
    (string-append "max_per_agent = 3\n"
                   "max_total = 12\n")
    (render-nodes
     (gascity-convergence-configuration->toml
      (gascity-convergence-configuration
       (max-per-agent 3)
       (max-total 12))))))


;;;
;;; Doctor.
;;;

(test-group "doctor"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-doctor-configuration->toml (gascity-doctor-configuration)))

  (test-equal "a fully populated record"
    (string-append "[doctor]\n"
                   "worktree_rig_warn_size = \"5GB\"\n"
                   "worktree_rig_error_size = \"20GB\"\n"
                   "nested_worktree_prune = true\n"
                   "\n"
                   "[[doctor.check]]\n"
                   "name = \"disk\"\n"
                   "script = \"checks/disk.sh\"\n"
                   "description = \"Enough free disk space\"\n"
                   "fix = \"checks/disk-fix.sh\"\n"
                   "\n"
                   "[[doctor.check]]\n"
                   "name = \"dolt\"\n"
                   "script = \"checks/dolt.sh\"\n")
    (render-in
     "doctor"
     (gascity-doctor-configuration->toml
      (gascity-doctor-configuration
       (worktree-rig-warn-size "5GB")
       (worktree-rig-error-size "20GB")
       (nested-worktree-prune? #t)
       (checks
        (list (gascity-local-doctor-check-configuration
               (name "disk")
               (script "checks/disk.sh")
               (description "Enough free disk space")
               (fix "checks/disk-fix.sh"))
              (gascity-local-doctor-check-configuration
               (name "dolt")
               (script "checks/dolt.sh"))))))))

  (test-equal "an explicit nested_worktree_prune=false emits false"
    "nested_worktree_prune = false\n"
    (render-nodes
     (gascity-doctor-configuration->toml
      (gascity-doctor-configuration (nested-worktree-prune? #f)))))

  (test-equal "an empty list of checks emits nothing"
    '()
    (gascity-doctor-configuration->toml
     (gascity-doctor-configuration (checks '()))))

  (test-equal "gexp script and fix are spliced between the quotes"
    (string-append "name = \"disk\"\n"
                   "script = \"/gnu/store/abc-check\"\n"
                   "fix = \"/gnu/store/abc-fix\"\n")
    (render-nodes
     (gascity-local-doctor-check-configuration->toml
      (gascity-local-doctor-check-configuration
       (name "disk")
       (script #~(string-append "/gnu/store/" "abc-check"))
       (fix #~(string-append "/gnu/store/" "abc-fix"))))))

  (test-assert "a check with a name and a script constructs"
    (constructs? '(gascity-local-doctor-check-configuration
                   (name "disk") (script "checks/disk.sh"))))

  (test-assert "a check requires a name"
    (not (constructs? '(gascity-local-doctor-check-configuration
                        (script "checks/disk.sh")))))

  (test-assert "a check requires a script"
    (not (constructs? '(gascity-local-doctor-check-configuration
                        (name "disk"))))))


;;;
;;; Events.
;;;

(test-group "events"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-events-configuration->toml (gascity-events-configuration)))

  (test-equal "all-unset rotation and mirror records emit no table"
    '()
    (gascity-events-configuration->toml
     (gascity-events-configuration
      (rotation (gascity-events-rotation-configuration))
      (mirror (gascity-events-mirror-configuration)))))

  (test-equal "a fully populated record"
    (string-append "[events]\n"
                   "provider = \"exec:/run/current-system/bin/events\"\n"
                   "\n"
                   "[events.rotation]\n"
                   "enabled = true\n"
                   "max_size_bytes = 1048576\n"
                   "check_interval_records = 512\n"
                   "check_interval_seconds = 30\n"
                   "archive_retain_age = \"720h\"\n"
                   "\n"
                   "[events.mirror]\n"
                   "path = \"/var/log/gascity/events.jsonl\"\n"
                   "mode = \"0640\"\n"
                   "max_size_bytes = 0\n")
    (render-in
     "events"
     (gascity-events-configuration->toml
      (gascity-events-configuration
       (provider "exec:/run/current-system/bin/events")
       (rotation (gascity-events-rotation-configuration
                  (enabled? #t)
                  (max-size-bytes 1048576)
                  (check-interval-records 512)
                  (check-interval-seconds 30)
                  (archive-retain-age "720h")))
       (mirror (gascity-events-mirror-configuration
                (path "/var/log/gascity/events.jsonl")
                (mode "0640")
                (max-size-bytes 0)))))))

  (test-equal "a gexp provider is spliced between the quotes"
    "provider = \"exec:/gnu/store/abc-events\"\n"
    (render-nodes
     (gascity-events-configuration->toml
      (gascity-events-configuration
       (provider #~(string-append "exec:" "/gnu/store/abc-events"))))))

  (test-equal "the tri-state rotation enabled=false emits false"
    "enabled = false\n"
    (render-nodes
     (gascity-events-rotation-configuration->toml
      (gascity-events-rotation-configuration (enabled? #f)))))

  (test-equal "the mirror mode accepts the bounds 0001 and 0777"
    '("mode = \"0001\"\n" "mode = \"777\"\n")
    (map (lambda (mode)
           (render-nodes
            (gascity-events-mirror-configuration->toml
             (gascity-events-mirror-configuration (mode mode)))))
         '("0001" "777")))

  (test-assert "the mirror mode rejects a non-octal string"
    (raises? (gascity-events-mirror-configuration->toml
              (gascity-events-mirror-configuration (mode "rw-r-----")))))

  (test-assert "the mirror mode rejects a mode above 0777"
    (raises? (gascity-events-mirror-configuration->toml
              (gascity-events-mirror-configuration (mode "1777")))))

  (test-assert "the mirror mode rejects 0000"
    (raises? (gascity-events-mirror-configuration->toml
              (gascity-events-mirror-configuration (mode "0000")))))

  (test-assert "the mirror mode rejects an integer"
    (raises? (gascity-events-mirror-configuration->toml
              (gascity-events-mirror-configuration (mode #o640)))))

  (test-assert "the mirror rejects a negative max-size-bytes"
    (raises? (gascity-events-mirror-configuration->toml
              (gascity-events-mirror-configuration (max-size-bytes -1))))))


;;;
;;; Formulas.
;;;

(test-group "formulas"
  (test-assert "the record has no field and constructs"
    (gascity-formulas-configuration? (gascity-formulas-configuration)))

  (test-equal "the record emits nothing"
    '()
    (gascity-formulas-configuration->toml (gascity-formulas-configuration)))

  (test-assert "the rejected `dir' key is not a field"
    (not (constructs? '(gascity-formulas-configuration (dir "formulas"))))))


;;;
;;; Maintenance.
;;;

(test-group "maintenance"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-maintenance-configuration->toml
     (gascity-maintenance-configuration)))

  (test-equal "an all-unset dolt record emits no table"
    '()
    (gascity-maintenance-configuration->toml
     (gascity-maintenance-configuration
      (dolt (gascity-dolt-maintenance-configuration)))))

  (test-equal "a fully populated record"
    (string-append "[maintenance]\n"
                   "\n"
                   "[maintenance.dolt]\n"
                   "enabled = true\n"
                   "interval = \"24h\"\n"
                   "alert_to = \"gascity/mayor\"\n"
                   "gc_timeout = \"30m\"\n")
    (render-in
     "maintenance"
     (gascity-maintenance-configuration->toml
      (gascity-maintenance-configuration
       (dolt (gascity-dolt-maintenance-configuration
              (enabled? #t)
              (interval "24h")
              (alert-to "gascity/mayor")
              (gc-timeout "30m")))))))

  (test-equal "an explicit enabled=false emits false"
    "enabled = false\n"
    (render-nodes
     (gascity-dolt-maintenance-configuration->toml
      (gascity-dolt-maintenance-configuration (enabled? #f))))))


;;;
;;; Orders.
;;;

(test-group "orders"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-orders-configuration->toml (gascity-orders-configuration)))

  (test-equal "a fully populated record"
    (string-append "[orders]\n"
                   "skip = [\"nightly-report\", \"gc-sweep\"]\n"
                   "max_timeout = \"60s\"\n"
                   "max_dispatches_per_tick = 1\n"
                   "\n"
                   "[[orders.overrides]]\n"
                   "name = \"queue-drain\"\n"
                   "rig = \"backend\"\n"
                   "enabled = true\n"
                   "trigger = \"condition\"\n"
                   "gate = \"cooldown\"\n"
                   "interval = \"15m\"\n"
                   "schedule = \"0 3 * * *\"\n"
                   "check = \"bd ready --count\"\n"
                   "on = \"bead.closed\"\n"
                   "pool = \"polecat\"\n"
                   "timeout = \"45s\"\n"
                   "check_timeout = \"20s\"\n"
                   "idempotent = true\n"
                   "env = { QUEUE = \"main\", VERBOSE = \"1\" }\n"
                   "\n"
                   "[[orders.overrides]]\n"
                   "name = \"digest\"\n")
    (render-in
     "orders"
     (gascity-orders-configuration->toml
      (gascity-orders-configuration
       (skip '("nightly-report" "gc-sweep"))
       (max-timeout "60s")
       (max-dispatches-per-tick 1)
       (overrides
        (list (gascity-order-override-configuration
               (name "queue-drain")
               (rig "backend")
               (enabled? #t)
               (trigger "condition")
               (gate "cooldown")
               (interval "15m")
               (schedule "0 3 * * *")
               (check "bd ready --count")
               (on "bead.closed")
               (pool "polecat")
               (timeout "45s")
               (check-timeout "20s")
               (idempotent? #t)
               (env '(("QUEUE" . "main") ("VERBOSE" . "1"))))
              (gascity-order-override-configuration
               (name "digest"))))))))

  (test-equal "the tri-state override fields emit an explicit false"
    (string-append "name = \"digest\"\n"
                   "enabled = false\n"
                   "idempotent = false\n")
    (render-nodes
     (gascity-order-override-configuration->toml
      (gascity-order-override-configuration
       (name "digest")
       (enabled? #f)
       (idempotent? #f)))))

  (test-equal "a gexp check command is spliced between the quotes"
    (string-append "name = \"digest\"\n"
                   "check = \"/gnu/store/abc-check --quiet\"\n")
    (render-nodes
     (gascity-order-override-configuration->toml
      (gascity-order-override-configuration
       (name "digest")
       (check #~(string-append "/gnu/store/abc-check" " --quiet"))))))

  (test-assert "an override requires a name"
    (not (constructs? '(gascity-order-override-configuration
                        (rig "backend"))))))


;;;
;;; Ops.
;;;

(test-group "ops"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-ops-configuration->toml (gascity-ops-configuration)))

  (test-equal "a fully populated record"
    (string-append "content = \"auto\"\n"
                   "control = \"require\"\n"
                   "lifecycle = \"off\"\n"
                   "authoritative = [\"message\", \"interrupt\", \"respond\"]\n")
    (render-nodes
     (gascity-ops-configuration->toml
      (gascity-ops-configuration
       (content "auto")
       (control "require")
       (lifecycle "off")
       (authoritative '("message" "interrupt" "respond"))))))

  (test-equal "an explicit empty authoritative list is emitted"
    "authoritative = []\n"
    (render-nodes
     (gascity-ops-configuration->toml
      (gascity-ops-configuration (authoritative '())))))

  (test-assert "content rejects a value outside its set"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration (content "requre")))))

  (test-assert "control rejects a value outside its set"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration (control "on")))))

  (test-assert "lifecycle rejects a value outside its set"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration (lifecycle #t)))))

  (test-assert "authoritative rejects an unknown kind"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration
               (authoritative '("message" "wake"))))))

  (test-assert "authoritative rejects a kind listed twice"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration
               (authoritative '("message" "message"))))))

  (test-assert "authoritative rejects a bare string"
    (raises? (gascity-ops-configuration->toml
              (gascity-ops-configuration (authoritative "message")))))

  (test-equal "the error names the record, the field and the allowed values"
    "gascity: gascity-ops-configuration: field 'content' must be one of \
\"off\", \"auto\", \"require\", got \"requre\""
    (guard (condition
            ((formatted-message? condition)
             (string-trim-right
              (apply format #f
                     (formatted-message-string condition)
                     (formatted-message-arguments condition)))))
      (gascity-ops-configuration->toml
       (gascity-ops-configuration (content "requre")))
      #f)))


;;;
;;; GitHub.
;;;

(define %monitor
  ;; A monitor with only its required fields.
  (gascity-github-pr-monitor-configuration
   (name "backend-main")
   (owner "burningswell")
   (repo "backend")
   (base-branches '("main"))
   (rig "backend")
   (repair-route "backend/polecat")))

(test-group "github"
  (test-equal "an all-unset record emits nothing"
    '()
    (gascity-github-configuration->toml (gascity-github-configuration)))

  (test-equal "a monitor with only its required fields"
    (string-append "name = \"backend-main\"\n"
                   "owner = \"burningswell\"\n"
                   "repo = \"backend\"\n"
                   "base_branches = [\"main\"]\n"
                   "rig = \"backend\"\n"
                   "repair_route = \"backend/polecat\"\n")
    (render-nodes (gascity-github-pr-monitor-configuration->toml %monitor)))

  (test-equal "a fully populated record"
    (string-append "[github]\n"
                   "\n"
                   "[[github.pr_monitor]]\n"
                   "name = \"backend-main\"\n"
                   "owner = \"burningswell\"\n"
                   "repo = \"backend\"\n"
                   "base_branches = [\"main\", \"release\"]\n"
                   "rig = \"backend\"\n"
                   "authors = [\"r0man\"]\n"
                   "notify = [\"mayor\", \"backend/witness\"]\n"
                   "repair_route = \"backend/polecat\"\n"
                   "repair_workflow = \"mol-polecat-work\"\n"
                   "webhook_secret_env = \"GITHUB_WEBHOOK_SECRET\"\n"
                   "webhook_secret_key = \"backend-2026\"\n"
                   "poll_interval = \"5m\"\n"
                   "merge_queue = \"repair\"\n"
                   "\n"
                   "[[github.pr_monitor]]\n"
                   "name = \"frontend-main\"\n"
                   "owner = \"burningswell\"\n"
                   "repo = \"frontend\"\n"
                   "base_branches = [\"main\"]\n"
                   "rig = \"frontend\"\n"
                   "repair_route = \"frontend/polecat\"\n")
    (render-in
     "github"
     (gascity-github-configuration->toml
      (gascity-github-configuration
       (pr-monitors
        (list (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (base-branches '("main" "release"))
               (authors '("r0man"))
               (notify '("mayor" "backend/witness"))
               (repair-workflow "mol-polecat-work")
               (webhook-secret-env "GITHUB_WEBHOOK_SECRET")
               (webhook-secret-key "backend-2026")
               (poll-interval "5m")
               (merge-queue "repair"))
              (gascity-github-pr-monitor-configuration
               (name "frontend-main")
               (owner "burningswell")
               (repo "frontend")
               (base-branches '("main"))
               (rig "frontend")
               (repair-route "frontend/polecat"))))))))

  (test-assert "the required fields alone construct a monitor"
    (constructs? '(gascity-github-pr-monitor-configuration
                   (name "m") (owner "o") (repo "r") (base-branches '("main"))
                   (rig "g") (repair-route "g/polecat"))))

  (test-equal "each required monitor field is required"
    '()
    (let ((fields '((name "m") (owner "o") (repo "r")
                    (base-branches '("main")) (rig "g")
                    (repair-route "g/polecat"))))
      (filter (lambda (field)
                (constructs? `(gascity-github-pr-monitor-configuration
                               ,@(delete field fields))))
              fields)))

  (test-assert "base-branches rejects the empty list"
    (raises? (gascity-github-pr-monitor-configuration->toml
              (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (base-branches '())))))

  (test-assert "base-branches rejects a bare string"
    (raises? (gascity-github-pr-monitor-configuration->toml
              (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (base-branches "main")))))

  (test-assert "merge-queue rejects a value outside its set"
    (raises? (gascity-github-pr-monitor-configuration->toml
              (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (merge-queue "fix")))))

  (test-assert "webhook-secret-env rejects what is not a variable name"
    (raises? (gascity-github-pr-monitor-configuration->toml
              (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (webhook-secret-env "$GITHUB_WEBHOOK_SECRET")))))

  (test-assert "webhook-secret-env rejects a name that starts with a digit"
    (raises? (gascity-github-pr-monitor-configuration->toml
              (gascity-github-pr-monitor-configuration
               (inherit %monitor)
               (webhook-secret-env "1SECRET")))))

  (test-assert "the nodes of a monitor with a secret env name pass the guard"
    (gascity-sanitize-and-validate
     (gascity-github-pr-monitor-configuration->toml
      (gascity-github-pr-monitor-configuration
       (inherit %monitor)
       (webhook-secret-env "GITHUB_WEBHOOK_SECRET")))))

  (test-assert "two monitors with the same name are rejected"
    (raises? (gascity-github-configuration->toml
              (gascity-github-configuration
               (pr-monitors (list %monitor %monitor)))))))


;;;
;;; The GitHub pull-request monitor patch.
;;;

(test-group "github pr monitor patch"
  (test-equal "a patch with only its name emits only the name"
    "name = \"backend-main\"\n"
    (render-nodes
     (gascity-github-pr-monitor-patch-configuration->toml
      (gascity-github-pr-monitor-patch-configuration
       (name "backend-main")))))

  (test-equal "a fully populated record"
    (string-append "[patches]\n"
                   "\n"
                   "[[patches.github_pr_monitor]]\n"
                   "name = \"backend-main\"\n"
                   "owner = \"burningswell\"\n"
                   "repo = \"backend\"\n"
                   "base_branches = [\"main\", \"release\"]\n"
                   "rig = \"backend\"\n"
                   "notify = [\"mayor\"]\n"
                   "notify_append = [\"backend/witness\"]\n"
                   "repair_route = \"backend/polecat\"\n"
                   "repair_workflow = \"mol-polecat-work\"\n"
                   "webhook_secret_env = \"GITHUB_WEBHOOK_SECRET\"\n"
                   "webhook_secret_key = \"backend-2026\"\n"
                   "poll_interval = \"5m\"\n"
                   "merge_queue = \"ignore\"\n")
    (render-in
     "patches"
     (list
      (toml-array-of-tables
       "github_pr_monitor"
       (gascity-github-pr-monitor-patch-configuration->toml
        (gascity-github-pr-monitor-patch-configuration
         (name "backend-main")
         (owner "burningswell")
         (repo "backend")
         (base-branches '("main" "release"))
         (rig "backend")
         (notify '("mayor"))
         (notify-append '("backend/witness"))
         (repair-route "backend/polecat")
         (repair-workflow "mol-polecat-work")
         (webhook-secret-env "GITHUB_WEBHOOK_SECRET")
         (webhook-secret-key "backend-2026")
         (poll-interval "5m")
         (merge-queue "ignore")))))))

  (test-equal "explicitly empty lists are emitted, since they clear a field"
    (string-append "name = \"backend-main\"\n"
                   "base_branches = []\n"
                   "notify = []\n")
    (render-nodes
     (gascity-github-pr-monitor-patch-configuration->toml
      (gascity-github-pr-monitor-patch-configuration
       (name "backend-main")
       (base-branches '())
       (notify '())))))

  (test-assert "a patch requires a name"
    (not (constructs? '(gascity-github-pr-monitor-patch-configuration
                        (owner "burningswell")))))

  (test-assert "merge-queue rejects a value outside its set"
    (raises? (gascity-github-pr-monitor-patch-configuration->toml
              (gascity-github-pr-monitor-patch-configuration
               (name "backend-main")
               (merge-queue "Observe")))))

  (test-assert "webhook-secret-env rejects what is not a variable name"
    (raises? (gascity-github-pr-monitor-patch-configuration->toml
              (gascity-github-pr-monitor-patch-configuration
               (name "backend-main")
               (webhook-secret-env "not a name"))))))

(test-end "gascity-records-operations")
