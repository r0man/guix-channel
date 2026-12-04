;;; operations.scm --- Gas City operational configuration records
;;; Copyright © 2026 Roman Scherer <roman@burningswell.com>
;;;
;;; This file is part of the r0man Guix channel.
;;;
;;; This program is free software: you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by the
;;; Free Software Foundation, either version 3 of the License, or (at your
;;; option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License along
;;; with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:
;;;
;;; Records for the operational tables of `city.toml': `[convergence]',
;;; `[doctor]', `[events]', `[formulas]', `[maintenance]', `[orders]', `[ops]'
;;; and `[github]', plus `[[patches.github_pr_monitor]]'.  The conventions
;;; are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records operations)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (;; Record types, for `match-record' and introspection.
            <gascity-convergence-configuration>
            <gascity-doctor-configuration>
            <gascity-local-doctor-check-configuration>
            <gascity-events-configuration>
            <gascity-events-rotation-configuration>
            <gascity-events-mirror-configuration>
            <gascity-formulas-configuration>
            <gascity-maintenance-configuration>
            <gascity-dolt-maintenance-configuration>
            <gascity-orders-configuration>
            <gascity-order-override-configuration>
            <gascity-ops-configuration>
            <gascity-github-configuration>
            <gascity-github-pr-monitor-configuration>
            <gascity-github-pr-monitor-patch-configuration>

            gascity-convergence-configuration
            make-gascity-convergence-configuration
            gascity-convergence-configuration?
            gascity-convergence-configuration-max-per-agent
            gascity-convergence-configuration-max-total

            gascity-doctor-configuration
            make-gascity-doctor-configuration
            gascity-doctor-configuration?
            gascity-doctor-configuration-worktree-rig-warn-size
            gascity-doctor-configuration-worktree-rig-error-size
            gascity-doctor-configuration-nested-worktree-prune?
            gascity-doctor-configuration-checks

            gascity-local-doctor-check-configuration
            make-gascity-local-doctor-check-configuration
            gascity-local-doctor-check-configuration?
            gascity-local-doctor-check-configuration-name
            gascity-local-doctor-check-configuration-script
            gascity-local-doctor-check-configuration-description
            gascity-local-doctor-check-configuration-fix

            gascity-events-configuration
            make-gascity-events-configuration
            gascity-events-configuration?
            gascity-events-configuration-provider
            gascity-events-configuration-rotation
            gascity-events-configuration-mirror

            gascity-events-rotation-configuration
            make-gascity-events-rotation-configuration
            gascity-events-rotation-configuration?
            gascity-events-rotation-configuration-enabled?
            gascity-events-rotation-configuration-max-size-bytes
            gascity-events-rotation-configuration-check-interval-records
            gascity-events-rotation-configuration-check-interval-seconds
            gascity-events-rotation-configuration-archive-retain-age

            gascity-events-mirror-configuration
            make-gascity-events-mirror-configuration
            gascity-events-mirror-configuration?
            gascity-events-mirror-configuration-path
            gascity-events-mirror-configuration-mode
            gascity-events-mirror-configuration-max-size-bytes

            gascity-formulas-configuration
            make-gascity-formulas-configuration
            gascity-formulas-configuration?

            gascity-maintenance-configuration
            make-gascity-maintenance-configuration
            gascity-maintenance-configuration?
            gascity-maintenance-configuration-dolt

            gascity-dolt-maintenance-configuration
            make-gascity-dolt-maintenance-configuration
            gascity-dolt-maintenance-configuration?
            gascity-dolt-maintenance-configuration-enabled?
            gascity-dolt-maintenance-configuration-interval
            gascity-dolt-maintenance-configuration-alert-to
            gascity-dolt-maintenance-configuration-gc-timeout

            gascity-orders-configuration
            make-gascity-orders-configuration
            gascity-orders-configuration?
            gascity-orders-configuration-skip
            gascity-orders-configuration-max-timeout
            gascity-orders-configuration-max-dispatches-per-tick
            gascity-orders-configuration-overrides

            gascity-order-override-configuration
            make-gascity-order-override-configuration
            gascity-order-override-configuration?
            gascity-order-override-configuration-name
            gascity-order-override-configuration-rig
            gascity-order-override-configuration-enabled?
            gascity-order-override-configuration-trigger
            gascity-order-override-configuration-gate
            gascity-order-override-configuration-interval
            gascity-order-override-configuration-schedule
            gascity-order-override-configuration-check
            gascity-order-override-configuration-on
            gascity-order-override-configuration-pool
            gascity-order-override-configuration-timeout
            gascity-order-override-configuration-check-timeout
            gascity-order-override-configuration-idempotent?
            gascity-order-override-configuration-env

            gascity-ops-configuration
            make-gascity-ops-configuration
            gascity-ops-configuration?
            gascity-ops-configuration-content
            gascity-ops-configuration-control
            gascity-ops-configuration-lifecycle
            gascity-ops-configuration-authoritative

            gascity-github-configuration
            make-gascity-github-configuration
            gascity-github-configuration?
            gascity-github-configuration-pr-monitors

            gascity-github-pr-monitor-configuration
            make-gascity-github-pr-monitor-configuration
            gascity-github-pr-monitor-configuration?
            gascity-github-pr-monitor-configuration-name
            gascity-github-pr-monitor-configuration-owner
            gascity-github-pr-monitor-configuration-repo
            gascity-github-pr-monitor-configuration-base-branches
            gascity-github-pr-monitor-configuration-rig
            gascity-github-pr-monitor-configuration-authors
            gascity-github-pr-monitor-configuration-notify
            gascity-github-pr-monitor-configuration-repair-route
            gascity-github-pr-monitor-configuration-repair-workflow
            gascity-github-pr-monitor-configuration-webhook-secret-env
            gascity-github-pr-monitor-configuration-webhook-secret-key
            gascity-github-pr-monitor-configuration-poll-interval
            gascity-github-pr-monitor-configuration-merge-queue

            gascity-github-pr-monitor-patch-configuration
            make-gascity-github-pr-monitor-patch-configuration
            gascity-github-pr-monitor-patch-configuration?
            gascity-github-pr-monitor-patch-configuration-name
            gascity-github-pr-monitor-patch-configuration-owner
            gascity-github-pr-monitor-patch-configuration-repo
            gascity-github-pr-monitor-patch-configuration-base-branches
            gascity-github-pr-monitor-patch-configuration-rig
            gascity-github-pr-monitor-patch-configuration-notify
            gascity-github-pr-monitor-patch-configuration-notify-append
            gascity-github-pr-monitor-patch-configuration-repair-route
            gascity-github-pr-monitor-patch-configuration-repair-workflow
            gascity-github-pr-monitor-patch-configuration-webhook-secret-env
            gascity-github-pr-monitor-patch-configuration-webhook-secret-key
            gascity-github-pr-monitor-patch-configuration-poll-interval
            gascity-github-pr-monitor-patch-configuration-merge-queue

            gascity-convergence-configuration->toml
            gascity-doctor-configuration->toml
            gascity-local-doctor-check-configuration->toml
            gascity-events-configuration->toml
            gascity-events-rotation-configuration->toml
            gascity-events-mirror-configuration->toml
            gascity-formulas-configuration->toml
            gascity-maintenance-configuration->toml
            gascity-dolt-maintenance-configuration->toml
            gascity-orders-configuration->toml
            gascity-order-override-configuration->toml
            gascity-ops-configuration->toml
            gascity-github-configuration->toml
            gascity-github-pr-monitor-configuration->toml
            gascity-github-pr-monitor-patch-configuration->toml))


;;;
;;; Convergence.
;;;

;; `[convergence]': the limits on active convergence loops.
(define-configuration gascity-convergence-configuration
  (max-per-agent
   maybe-integer
   "Active convergence loops per agent in each bead store scope.  Unset (or
0): 2.")
  (max-total
   maybe-integer
   "Active convergence loops in total.  Unset (or 0): 10.")
  (prefix gascity-))

(define-gascity-record gascity-convergence-configuration)


;;;
;;; Doctor.
;;;

;; `[[doctor.check]]': a city-local `gc doctor' check.
(define-configuration gascity-local-doctor-check-configuration
  (name
   required-string
   "The bare check name; gc adds the \"local:\" prefix.")
  (script
   required-string-or-gexp
   "The check script, relative to the city root.  gc refuses to run a script
outside the city directory.")
  (description
   maybe-string
   "Text for the verbose output.  Unset: none.")
  (fix
   maybe-string-or-gexp
   "The remediation script `gc doctor --fix' runs, relative to the city root.
Unset: the check has no fix.")
  (prefix gascity-))

(define-gascity-record gascity-local-doctor-check-configuration)

;; `[doctor]': the settings of `gc doctor'.
(define-configuration gascity-doctor-configuration
  (worktree-rig-warn-size
   maybe-string
   "The size of one rig's worktrees at which doctor warns, as a human size
(\"10GB\", \"500MB\").  Unset (or unparseable): \"10GB\".")
  (worktree-rig-error-size
   maybe-string
   "The size at which doctor reports an error instead.  Unset (or
unparseable): \"50GB\".")
  (nested-worktree-prune?
   maybe-boolean
   "Report safely prunable nested worktrees as an error instead of a warning;
removal still needs `gc doctor --fix'.  Unset: #f.")
  (checks
   maybe-list-of-gascity-local-doctor-check-configuration
   "The city-local checks, emitted as `[[doctor.check]]'.")
  (prefix gascity-))

(define-gascity-record gascity-doctor-configuration)


;;;
;;; Events.
;;;

;; `[events.rotation]': rotation of the file-backed event log.
(define-configuration gascity-events-rotation-configuration
  (enabled?
   maybe-boolean
   "Rotate events.jsonl when it grows past the size threshold.  Unset: #t; an
explicit #f turns rotation off.")
  (max-size-bytes
   maybe-integer
   "The size of events.jsonl, in bytes, that triggers a rotation.  Unset:
268435456 (256 MiB).")
  (check-interval-records
   maybe-integer
   "The number of records between size checks.  Unset: 1024.")
  (check-interval-seconds
   maybe-integer
   "The seconds between size checks, whatever the record count.  Unset: 60.")
  (archive-retain-age
   maybe-duration
   "A Go duration (\"720h\") after which an archive is deleted.  Unset:
archives are kept forever.")
  (prefix gascity-))

(define-gascity-record gascity-events-rotation-configuration)

;; `[events.mirror]': a second copy of the event log outside `.gc', for a log
;; shipper that may not enter `.gc'.
(define-configuration gascity-events-mirror-configuration
  (path
   maybe-string
   "The absolute file name of the mirror, outside the city's `.gc'.  Its
directory must exist and be writable only by the city's user; gc creates the
file only.  Unset: nothing is mirrored.")
  (mode
   maybe-string
   "The octal permission of the mirror file, \"0001\" to \"0777\", as a string
(a TOML integer does not load).  Unset: \"0640\".")
  (max-size-bytes
   maybe-integer
   "The size, in bytes, at which the mirror is renamed to PATH.1 and started
anew; 0 leaves rotation to an external logrotate.  Unset: 104857600 (100 MiB)."
   (serializer (gascity-integer-serializer #:minimum 0)))
  (prefix gascity-))

(define (events-mirror-mode? value)
  "Return #t if VALUE is a string gc accepts as the mode of the events mirror:
octal digits that denote a permission from 0001 to 0777."
  (and (string? value)
       (not (string-null? value))
       (string-every (string->char-set "01234567") value)
       (<= 1 (string->number value 8) #o777)))

(define (validate-events-mirror config)
  "Raise when the `mode' of CONFIG is not an octal permission string: gc would
skip the mirror with a warning."
  (let ((mode (gascity-events-mirror-configuration-mode config)))
    (unless (or (toml-unset? mode) (events-mirror-mode? mode))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an octal permission \
string between \"0001\" and \"0777\", got ~s")
              "gascity-events-mirror-configuration" "mode" mode)))))

(define-gascity-record gascity-events-mirror-configuration
  (validate validate-events-mirror))

;; `[events]': the events backend.
(define-configuration gascity-events-configuration
  (provider
   maybe-string-or-gexp
   "The events backend, \"fake\", \"fail\" or \"exec:SCRIPT\".  Unset: the
file-backed JSONL log.")
  (rotation
   maybe-gascity-events-rotation-configuration
   "The rotation of the file-backed event log, `[events.rotation]'.")
  (mirror
   maybe-gascity-events-mirror-configuration
   "A second copy of the event log, `[events.mirror]'.")
  (prefix gascity-))

(define-gascity-record gascity-events-configuration)


;;;
;;; Formulas.
;;;

;; `[formulas]': a legacy table with no supported keys (gc rejects
;; `[formulas].dir'), kept so that every Gas City configuration type has a
;; record.  It emits nothing.
(define-configuration gascity-formulas-configuration
  (prefix gascity-))

(define-gascity-record gascity-formulas-configuration)


;;;
;;; Maintenance.
;;;

;; `[maintenance.dolt]': the periodic Dolt store maintenance loop.  The loop
;; is observe-only: a cycle runs the disk-space pre-flight and records run
;; history; it takes no backup and runs no `CALL DOLT_GC()'.
(define-configuration gascity-dolt-maintenance-configuration
  (enabled?
   maybe-boolean
   "Run the maintenance loop.  Unset: #f (opt-in).")
  (interval
   maybe-duration
   "The Go duration between runs.  Unset: \"168h\" (weekly).")
  (alert-to
   maybe-string
   "The agent identity to mail on failure (\"gascity/mayor\").  Unset: no
alert mail.  Without effect while the loop is observe-only.")
  (gc-timeout
   maybe-duration
   "The Go duration `CALL DOLT_GC()' may take.  Unset: \"10m\".  Without
effect while the loop is observe-only.")
  (prefix gascity-))

(define-gascity-record gascity-dolt-maintenance-configuration)

;; `[maintenance]': the periodic store-maintenance sections.
(define-configuration gascity-maintenance-configuration
  (dolt
   maybe-gascity-dolt-maintenance-configuration
   "The Dolt store maintenance loop, `[maintenance.dolt]'.")
  (prefix gascity-))

(define-gascity-record gascity-maintenance-configuration)


;;;
;;; Orders.
;;;

;; `[[orders.overrides]]': changes to the scheduling fields and the exec
;; environment of one scanned order.  Every field but `name' and `rig' is
;; presence-aware: unset leaves the order as it was written.
(define-configuration gascity-order-override-configuration
  (name
   required-string
   "The name of the order to change.")
  (rig
   maybe-string
   "The rig whose order to change.  Unset: the city-level order.")
  (enabled?
   maybe-boolean
   "Whether the order is active.")
  (trigger
   maybe-string
   "The trigger type (\"cooldown\", \"cron\", \"condition\", \"event\", ...).")
  (gate
   maybe-string
   "The deprecated alias of `trigger', read only when `trigger' is unset.
Prefer `trigger'.")
  (interval
   maybe-duration
   "The cooldown interval, a Go duration.")
  (schedule
   maybe-string
   "The cron expression.")
  (check
   maybe-string-or-gexp
   "The check command of a condition trigger.")
  (on
   maybe-string
   "The event type of an event trigger.")
  (pool
   maybe-string
   "The target session configuration.")
  (timeout
   maybe-duration
   "The per-order dispatch timeout, a Go duration.")
  (check-timeout
   maybe-duration
   "The deadline of the check command, a Go duration.")
  (idempotent?
   maybe-boolean
   "Whether the dispatch is safe to repeat (an idempotent order fails open
when the open-work gate times out).")
  (env
   maybe-string-map
   "Environment variables added to, or replaced in, the environment of an
exec order.  Unset: none.")
  (prefix gascity-))

(define-gascity-record gascity-order-override-configuration)

;; `[orders]': settings for the orders gc discovers in the `orders/'
;; directories of the packs, the city and the rigs.
(define-configuration gascity-orders-configuration
  (skip
   maybe-list-of-strings
   "The names of orders to leave out of the scan.  Unset: none.")
  (max-timeout
   maybe-duration
   "A hard cap on every order's dispatch timeout, a Go duration (\"60s\").
Unset: uncapped.")
  (max-dispatches-per-tick
   maybe-integer
   "How many clock-driven orders (cooldown, cron, event) one pass dispatches.
Unset (or not positive): 4.")
  (overrides
   maybe-list-of-gascity-order-override-configuration
   "Changes to scanned orders, emitted as `[[orders.overrides]]'.")
  (prefix gascity-))

(define-gascity-record gascity-orders-configuration)


;;;
;;; Ops.
;;;

;; An operation-journal gate: "off" (record nothing), "auto" (record where
;; the sessions store can, warn where it cannot) or "require" (refuse a
;; request that cannot be recorded).
(define-gascity-enumeration gascity-ops-mode ("off" "auto" "require"))

(define %ops-authoritative-kinds
  ;; The op kinds the conversation lane can execute.
  '("message" "interrupt" "respond"))

;; `[ops]': the operation-journal gates, which record the requests a session
;; receives as ops, and `authoritative', the conversation lane's switch.  A
;; change takes effect at the next process start.
(define-configuration gascity-ops-configuration
  (content
   maybe-gascity-ops-mode
   "\"off\", \"auto\" or \"require\": record message deliveries.  Unset:
record only over a SQLite sessions store, quietly unrecorded elsewhere.")
  (control
   maybe-gascity-ops-mode
   "\"off\", \"auto\" or \"require\": record interrupt and respond requests.
Unset: as for `content'.")
  (lifecycle
   maybe-gascity-ops-mode
   "\"off\", \"auto\" or \"require\": record wake, suspend, reset, kill and
close requests.  Unset: as for `content'.")
  (authoritative
   maybe-list-of-strings
   "The op kinds among \"message\", \"interrupt\" and \"respond\" that the
conversation lane executes instead of their legacy path.  An explicit empty
list is emitted and keeps legacy delivery.  Unset: all three on a city whose
SQLite sessions store applies guarded batches, none elsewhere."
   (serializer (gascity-enum-list-serializer %ops-authoritative-kinds)))
  (prefix gascity-))

(define-gascity-record gascity-ops-configuration)


;;;
;;; GitHub.
;;;

;; What to do with merge-queue signals.
(define-gascity-enumeration gascity-merge-queue-policy
  ("ignore" "observe" "repair"))

;; `[[github.pr_monitor]]': how the pull requests of one repository and set
;; of base branches are monitored, and where repair work goes when a pull
;; request is not ready.
(define-configuration gascity-github-pr-monitor-configuration
  (name
   required-string
   "The monitor's stable identity, used by patches and diagnostics; unique in
the city.")
  (owner
   required-string
   "The GitHub repository owner or organization.")
  (repo
   required-string
   "The GitHub repository name.")
  (base-branches
   list-of-strings
   "The base branches the monitor owns; at least one.")
  (rig
   required-string
   "The name of the declared rig that owns repair work for the repository.")
  (authors
   maybe-list-of-strings
   "The GitHub logins whose pull requests the monitor acts on, matched
exactly.  Unset: every open pull request.")
  (notify
   maybe-list-of-strings
   "The session or mail recipients of readiness notifications.  Unset: none.")
  (repair-route
   required-string
   "The route target for repair work.")
  (repair-workflow
   maybe-string
   "The formula attached to repair beads.  Unset: \"mol-polecat-work\".")
  (webhook-secret-env
   maybe-string
   "The NAME of the environment variable that holds the webhook HMAC secret,
never the secret itself.  Unset: no webhook secret."
   (serializer (gascity-environment-variable-name-serializer)))
  (webhook-secret-key
   maybe-string
   "A stable key that identifies the webhook secret across rotations.  Unset:
the value of `webhook-secret-env'.")
  (poll-interval
   maybe-string
   "A positive Go duration that turns on polling and backfill at that
cadence.  Unset: no polling."
   (serializer (gascity-duration-serializer #:sign 'positive)))
  (merge-queue
   maybe-gascity-merge-queue-policy
   "\"ignore\", \"observe\" or \"repair\": what to do with merge-queue
signals.  Unset: \"observe\".")
  (prefix gascity-))

(define (validate-github-pr-monitor config)
  "Raise when the `base-branches' of CONFIG is empty."
  (let ((base-branches
         (gascity-github-pr-monitor-configuration-base-branches config)))
    (unless (pair? base-branches)
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be a non-empty list of \
branch names, got ~s")
              "gascity-github-pr-monitor-configuration" "base_branches"
              base-branches)))))

(define-gascity-record gascity-github-pr-monitor-configuration
  (validate validate-github-pr-monitor))

;; `[github]': the GitHub-facing repository monitors.
(define-configuration gascity-github-configuration
  (pr-monitors
   maybe-list-of-gascity-github-pr-monitor-configuration
   "The monitors, emitted as `[[github.pr_monitor]]'; their names are
distinct.")
  (prefix gascity-))

(define (validate-github config)
  "Raise when two monitors of CONFIG have the same name."
  (let ((pr-monitors (gascity-github-configuration-pr-monitors config)))
    (when (gascity-set? pr-monitors)
      (let loop ((names (map gascity-github-pr-monitor-configuration-name
                             pr-monitors)))
        (unless (null? names)
          (when (member (car names) (cdr names))
            (raise (formatted-message
                    (G_ "gascity: ~a: field ~a declares the monitor ~s \
more than once")
                    "gascity-github-configuration"
                    (gascity-key-description "pr_monitor")
                    (car names))))
          (loop (cdr names)))))))

(define-gascity-record gascity-github-configuration
  (validate validate-github))

;; `[[patches.github_pr_monitor]]': changes to the monitor called `name'.
;; Every other field is presence-aware: unset leaves the monitor's value as it
;; is, and a list that is set, the empty list included, replaces it.
(define-configuration gascity-github-pr-monitor-patch-configuration
  (name
   required-string
   "The name of the monitor to patch.")
  (owner
   maybe-string
   "The GitHub repository owner or organization.")
  (repo
   maybe-string
   "The GitHub repository name.")
  (base-branches
   maybe-list-of-strings
   "Replaces the base branches.  An empty list clears them, which gc rejects
unless another patch fills them.")
  (rig
   maybe-string
   "The owning rig.")
  (notify
   maybe-list-of-strings
   "Replaces the notification recipients; an empty list clears them.")
  (notify-append
   maybe-list-of-strings
   "Recipients appended after `notify' is applied.  Unset: none.")
  (repair-route
   maybe-string
   "The route target for repair work.")
  (repair-workflow
   maybe-string
   "The formula attached to repair beads.")
  (webhook-secret-env
   maybe-string
   "The NAME of the environment variable that holds the webhook secret, never
the secret itself."
   (serializer (gascity-environment-variable-name-serializer)))
  (webhook-secret-key
   maybe-string
   "The stable webhook secret key.")
  (poll-interval
   maybe-string
   "The polling cadence, a positive Go duration."
   (serializer (gascity-duration-serializer #:sign 'positive)))
  (merge-queue
   maybe-gascity-merge-queue-policy
   "\"ignore\", \"observe\" or \"repair\": merge-queue signal handling.")
  (prefix gascity-))

(define-gascity-record gascity-github-pr-monitor-patch-configuration)

;;; operations.scm ends here
