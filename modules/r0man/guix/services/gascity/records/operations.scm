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
;;; The hand-written records for the operational tables of `city.toml':
;;; `[convergence]', `[doctor]', `[events]', `[formulas]', `[maintenance]',
;;; `[orders]', `[ops]' and `[github]', plus the `[[patches.github_pr_monitor]]'
;;; patch record.  One `define-record-type*' record per Gas City configuration
;;; type, each with a `->toml' procedure that returns the ordered list of TOML
;;; nodes of its body.
;;;
;;; The conventions and the serializer helpers are documented in
;;; `(r0man guix services gascity fields)'.  Field order is the declaration
;;; order of the Go struct, which is the TOML emission order.  Every optional
;;; field defaults to `unset' and then emits nothing, so gc applies its own
;;; default; a field without a default is one gc requires.
;;;
;;; The `->toml' procedures validate what gc itself rejects and what is cheap
;;; and certain to check here (the closed value sets, the required lists), so
;;; that a typo fails when the configuration is built rather than when the
;;; city starts.
;;;
;;; Code:

(define-module (r0man guix services gascity records operations)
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
(define-record-type* <gascity-convergence-configuration>
  gascity-convergence-configuration
  make-gascity-convergence-configuration
  gascity-convergence-configuration?
  ;; Integer: active convergence loops per agent in each bead store scope.
  ;; Unset (or 0): 2.
  (max-per-agent gascity-convergence-configuration-max-per-agent
                 (default 'unset))
  ;; Integer: active convergence loops in total.  Unset (or 0): 10.
  (max-total     gascity-convergence-configuration-max-total
                 (default 'unset)))

(define (gascity-convergence-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-convergence-configuration>."
  (match-record config <gascity-convergence-configuration>
    (max-per-agent max-total)
    (append
     (gascity-serialize-maybe-integer "max_per_agent" max-per-agent)
     (gascity-serialize-maybe-integer "max_total" max-total))))


;;;
;;; Doctor.
;;;

;; `[[doctor.check]]': a city-local `gc doctor' check.
(define-record-type* <gascity-local-doctor-check-configuration>
  gascity-local-doctor-check-configuration
  make-gascity-local-doctor-check-configuration
  gascity-local-doctor-check-configuration?
  ;; String, required: the bare check name; gc adds the "local:" prefix.
  (name        gascity-local-doctor-check-configuration-name)
  ;; String or gexp, required: the check script, relative to the city root.
  ;; gc refuses to run a script outside the city directory.
  (script      gascity-local-doctor-check-configuration-script)
  ;; String: text for the verbose output.  Unset: none.
  (description gascity-local-doctor-check-configuration-description
               (default 'unset))
  ;; String or gexp: the remediation script `gc doctor --fix' runs, relative
  ;; to the city root.  Unset: the check has no fix.
  (fix         gascity-local-doctor-check-configuration-fix
               (default 'unset)))

(define (gascity-local-doctor-check-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-local-doctor-check-configuration>."
  (match-record config <gascity-local-doctor-check-configuration>
    (name script description fix)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-required-string-or-gexp "script" script)
     (gascity-serialize-maybe-string "description" description)
     (gascity-serialize-string-or-gexp "fix" fix))))

;; `[doctor]': the settings of `gc doctor'.
(define-record-type* <gascity-doctor-configuration>
  gascity-doctor-configuration
  make-gascity-doctor-configuration
  gascity-doctor-configuration?
  ;; String: the size of one rig's worktrees at which doctor warns, as a
  ;; human size ("10GB", "500MB").  Unset (or unparseable): "10GB".
  (worktree-rig-warn-size  gascity-doctor-configuration-worktree-rig-warn-size
                           (default 'unset))
  ;; String: the size at which doctor reports an error instead.  Unset (or
  ;; unparseable): "50GB".
  (worktree-rig-error-size gascity-doctor-configuration-worktree-rig-error-size
                           (default 'unset))
  ;; Boolean: report safely prunable nested worktrees as an error instead of
  ;; a warning; removal still needs `gc doctor --fix'.  Unset: #f.
  (nested-worktree-prune?  gascity-doctor-configuration-nested-worktree-prune?
                           (default 'unset))
  ;; List of <gascity-local-doctor-check-configuration>, the
  ;; `[[doctor.check]]' tables.  Unset: no city-local checks.
  (checks                  gascity-doctor-configuration-checks
                           (default 'unset)))

(define (gascity-doctor-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-doctor-configuration>.  The `checks' field is the `[[doctor.check]]'
array of tables."
  (match-record config <gascity-doctor-configuration>
    (worktree-rig-warn-size worktree-rig-error-size nested-worktree-prune?
                            checks)
    (append
     (gascity-serialize-maybe-string "worktree_rig_warn_size"
                                     worktree-rig-warn-size)
     (gascity-serialize-maybe-string "worktree_rig_error_size"
                                     worktree-rig-error-size)
     (gascity-serialize-maybe-boolean "nested_worktree_prune"
                                      nested-worktree-prune?)
     (gascity-serialize-subtables
      "check" checks
      gascity-local-doctor-check-configuration->toml))))


;;;
;;; Events.
;;;

;; `[events.rotation]': rotation of the file-backed event log.
(define-record-type* <gascity-events-rotation-configuration>
  gascity-events-rotation-configuration
  make-gascity-events-rotation-configuration
  gascity-events-rotation-configuration?
  ;; Tri-state boolean: rotate events.jsonl when it grows past the size
  ;; threshold.  Unset: #t; an explicit #f turns rotation off.
  (enabled?               gascity-events-rotation-configuration-enabled?
                          (default 'unset))
  ;; Integer: the size of events.jsonl, in bytes, that triggers a rotation.
  ;; Unset: 268435456 (256 MiB).
  (max-size-bytes         gascity-events-rotation-configuration-max-size-bytes
                          (default 'unset))
  ;; Integer: the number of records between size checks.  Unset: 1024.
  (check-interval-records
   gascity-events-rotation-configuration-check-interval-records
   (default 'unset))
  ;; Integer: the seconds between size checks, whatever the record count.
  ;; Unset: 60.
  (check-interval-seconds
   gascity-events-rotation-configuration-check-interval-seconds
   (default 'unset))
  ;; String: a Go duration ("720h") after which an archive is deleted.
  ;; Unset: archives are kept forever.
  (archive-retain-age
   gascity-events-rotation-configuration-archive-retain-age
   (default 'unset)))

(define (gascity-events-rotation-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-events-rotation-configuration>.  `enabled' is tri-state."
  (define record "gascity-events-rotation-configuration")
  (match-record config <gascity-events-rotation-configuration>
    (enabled? max-size-bytes check-interval-records check-interval-seconds
              archive-retain-age)
    (append
     (gascity-serialize-tri-state "enabled" enabled?)
     (gascity-serialize-maybe-integer "max_size_bytes" max-size-bytes)
     (gascity-serialize-maybe-integer "check_interval_records"
                                      check-interval-records)
     (gascity-serialize-maybe-integer "check_interval_seconds"
                                      check-interval-seconds)
     (gascity-serialize-duration
      record "archive_retain_age" archive-retain-age))))

;; `[events.mirror]': a second copy of the event log outside `.gc', for a log
;; shipper that may not enter `.gc'.
(define-record-type* <gascity-events-mirror-configuration>
  gascity-events-mirror-configuration
  make-gascity-events-mirror-configuration
  gascity-events-mirror-configuration?
  ;; String: the absolute file name of the mirror, outside the city's `.gc'.
  ;; Its directory must exist and be writable only by the city's user; gc
  ;; creates the file only.  Unset: nothing is mirrored.
  (path           gascity-events-mirror-configuration-path
                  (default 'unset))
  ;; String: the octal permission of the mirror file, "0001" to "0777", as a
  ;; string (a TOML integer does not load).  Unset: "0640".
  (mode           gascity-events-mirror-configuration-mode
                  (default 'unset))
  ;; Integer: the size, in bytes, at which the mirror is renamed to PATH.1
  ;; and started anew; 0 leaves rotation to an external logrotate.
  ;; Unset: 104857600 (100 MiB).
  (max-size-bytes gascity-events-mirror-configuration-max-size-bytes
                  (default 'unset)))

(define (events-mirror-mode? value)
  "Return #t if VALUE is a string gc accepts as the mode of the events mirror:
octal digits that denote a permission from 0001 to 0777."
  (and (string? value)
       (not (string-null? value))
       (string-every (string->char-set "01234567") value)
       (<= 1 (string->number value 8) #o777)))

(define (gascity-events-mirror-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-events-mirror-configuration>.  Raise when `mode' is not an octal
permission string or `max-size-bytes' is negative: gc would skip the mirror
with a warning."
  (define record "gascity-events-mirror-configuration")
  (match-record config <gascity-events-mirror-configuration>
    (path mode max-size-bytes)
    (unless (or (eq? mode 'unset) (events-mirror-mode? mode))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an octal permission \
string between \"0001\" and \"0777\", got ~s")
              record "mode" mode)))
    (gascity-validate-integer
     record "max_size_bytes" max-size-bytes #:minimum 0)
    (append
     (gascity-serialize-maybe-string "path" path)
     (gascity-serialize-maybe-string "mode" mode)
     (gascity-serialize-maybe-integer "max_size_bytes" max-size-bytes))))

;; `[events]': the events backend.
(define-record-type* <gascity-events-configuration>
  gascity-events-configuration
  make-gascity-events-configuration
  gascity-events-configuration?
  ;; String or gexp: the events backend, "fake", "fail" or "exec:SCRIPT".
  ;; Unset: the file-backed JSONL log.
  (provider gascity-events-configuration-provider
            (default 'unset))
  ;; <gascity-events-rotation-configuration>, the `[events.rotation]' table.
  ;; Unset: gc's rotation defaults.
  (rotation gascity-events-configuration-rotation
            (default 'unset))
  ;; <gascity-events-mirror-configuration>, the `[events.mirror]' table.
  ;; Unset: nothing is mirrored.
  (mirror   gascity-events-configuration-mirror
            (default 'unset)))

(define (gascity-events-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-events-configuration>."
  (match-record config <gascity-events-configuration>
    (provider rotation mirror)
    (append
     (gascity-serialize-string-or-gexp "provider" provider)
     (gascity-serialize-subtable "rotation" rotation
                                 gascity-events-rotation-configuration->toml)
     (gascity-serialize-subtable "mirror" mirror
                                 gascity-events-mirror-configuration->toml))))


;;;
;;; Formulas.
;;;

;; `[formulas]': a legacy table without supported keys.  gc rejects
;; `[formulas].dir' at load time (formulas live in the well-known `formulas/'
;; directory), so the record has no field and serializes to nothing; it
;; exists so that every Gas City configuration type has a record.
(define-record-type* <gascity-formulas-configuration>
  gascity-formulas-configuration
  make-gascity-formulas-configuration
  gascity-formulas-configuration?)

(define (gascity-formulas-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-formulas-configuration>: always the empty list, since `[formulas]'
has no supported key."
  '())


;;;
;;; Maintenance.
;;;

;; `[maintenance.dolt]': the periodic Dolt store maintenance loop.  The loop
;; is observe-only: a cycle runs the disk-space pre-flight and records run
;; history; it takes no backup and runs no `CALL DOLT_GC()'.
(define-record-type* <gascity-dolt-maintenance-configuration>
  gascity-dolt-maintenance-configuration
  make-gascity-dolt-maintenance-configuration
  gascity-dolt-maintenance-configuration?
  ;; Boolean: run the maintenance loop.  Unset: #f (opt-in).
  (enabled?   gascity-dolt-maintenance-configuration-enabled?
              (default 'unset))
  ;; String: the Go duration between runs.  Unset: "168h" (weekly).
  (interval   gascity-dolt-maintenance-configuration-interval
              (default 'unset))
  ;; String: the agent identity to mail on failure ("gascity/mayor").
  ;; Unset: no alert mail.  Without effect while the loop is observe-only.
  (alert-to   gascity-dolt-maintenance-configuration-alert-to
              (default 'unset))
  ;; String: the Go duration `CALL DOLT_GC()' may take.  Unset: "10m".
  ;; Without effect while the loop is observe-only.
  (gc-timeout gascity-dolt-maintenance-configuration-gc-timeout
              (default 'unset)))

(define (gascity-dolt-maintenance-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-dolt-maintenance-configuration>."
  (define record "gascity-dolt-maintenance-configuration")
  (match-record config <gascity-dolt-maintenance-configuration>
    (enabled? interval alert-to gc-timeout)
    (append
     (gascity-serialize-maybe-boolean "enabled" enabled?)
     (gascity-serialize-duration record "interval" interval)
     (gascity-serialize-maybe-string "alert_to" alert-to)
     (gascity-serialize-duration record "gc_timeout" gc-timeout))))

;; `[maintenance]': the periodic store-maintenance sections.
(define-record-type* <gascity-maintenance-configuration>
  gascity-maintenance-configuration
  make-gascity-maintenance-configuration
  gascity-maintenance-configuration?
  ;; <gascity-dolt-maintenance-configuration>, the `[maintenance.dolt]'
  ;; table.  Unset: the loop is off.
  (dolt gascity-maintenance-configuration-dolt
        (default 'unset)))

(define (gascity-maintenance-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-maintenance-configuration>."
  (match-record config <gascity-maintenance-configuration> (dolt)
    (gascity-serialize-subtable "dolt" dolt
                                gascity-dolt-maintenance-configuration->toml)))


;;;
;;; Orders.
;;;

;; `[[orders.overrides]]': changes to the scheduling fields and the exec
;; environment of one scanned order.  Every field but `name' and `rig' is
;; presence-aware: unset leaves the order as it was written.
(define-record-type* <gascity-order-override-configuration>
  gascity-order-override-configuration
  make-gascity-order-override-configuration
  gascity-order-override-configuration?
  ;; String, required: the name of the order to change.
  (name          gascity-order-override-configuration-name)
  ;; String: the rig whose order to change.  Unset: the city-level order.
  (rig           gascity-order-override-configuration-rig
                 (default 'unset))
  ;; Tri-state boolean: whether the order is active.  Unset: unchanged.
  (enabled?      gascity-order-override-configuration-enabled?
                 (default 'unset))
  ;; String: the trigger type ("cooldown", "cron", "condition", "event",
  ;; ...).  Unset: unchanged.
  (trigger       gascity-order-override-configuration-trigger
                 (default 'unset))
  ;; String: the deprecated alias of `trigger', read only when `trigger' is
  ;; unset.  Prefer `trigger'.  Unset: unchanged.
  (gate          gascity-order-override-configuration-gate
                 (default 'unset))
  ;; String: the cooldown interval, a Go duration.  Unset: unchanged.
  (interval      gascity-order-override-configuration-interval
                 (default 'unset))
  ;; String: the cron expression.  Unset: unchanged.
  (schedule      gascity-order-override-configuration-schedule
                 (default 'unset))
  ;; String or gexp: the check command of a condition trigger.
  ;; Unset: unchanged.
  (check         gascity-order-override-configuration-check
                 (default 'unset))
  ;; String: the event type of an event trigger.  Unset: unchanged.
  (on            gascity-order-override-configuration-on
                 (default 'unset))
  ;; String: the target session configuration.  Unset: unchanged.
  (pool          gascity-order-override-configuration-pool
                 (default 'unset))
  ;; String: the per-order dispatch timeout, a Go duration.
  ;; Unset: unchanged.
  (timeout       gascity-order-override-configuration-timeout
                 (default 'unset))
  ;; String: the deadline of the check command, a Go duration.
  ;; Unset: unchanged.
  (check-timeout gascity-order-override-configuration-check-timeout
                 (default 'unset))
  ;; Tri-state boolean: whether the dispatch is safe to repeat (an
  ;; idempotent order fails open when the open-work gate times out).
  ;; Unset: unchanged.
  (idempotent?   gascity-order-override-configuration-idempotent?
                 (default 'unset))
  ;; Alist of strings: environment variables added to, or replaced in, the
  ;; environment of an exec order.  Unset: none.
  (env           gascity-order-override-configuration-env
                 (default 'unset)))

(define (gascity-order-override-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-order-override-configuration>.  `enabled' and `idempotent' are
tri-state."
  (define record "gascity-order-override-configuration")
  (match-record config <gascity-order-override-configuration>
    (name rig enabled? trigger gate interval schedule check on pool timeout
          check-timeout idempotent? env)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-maybe-string "rig" rig)
     (gascity-serialize-tri-state "enabled" enabled?)
     (gascity-serialize-maybe-string "trigger" trigger)
     (gascity-serialize-maybe-string "gate" gate)
     (gascity-serialize-duration record "interval" interval)
     (gascity-serialize-maybe-string "schedule" schedule)
     (gascity-serialize-string-or-gexp "check" check)
     (gascity-serialize-maybe-string "on" on)
     (gascity-serialize-maybe-string "pool" pool)
     (gascity-serialize-duration record "timeout" timeout)
     (gascity-serialize-duration record "check_timeout" check-timeout)
     (gascity-serialize-tri-state "idempotent" idempotent?)
     (gascity-serialize-string-map "env" env))))

;; `[orders]': settings for the orders gc discovers in the `orders/'
;; directories of the packs, the city and the rigs.
(define-record-type* <gascity-orders-configuration>
  gascity-orders-configuration
  make-gascity-orders-configuration
  gascity-orders-configuration?
  ;; List of strings: the names of orders to leave out of the scan.
  ;; Unset: none.
  (skip                    gascity-orders-configuration-skip
                           (default 'unset))
  ;; String: a hard cap on every order's dispatch timeout, a Go duration
  ;; ("60s").  Unset: uncapped.
  (max-timeout             gascity-orders-configuration-max-timeout
                           (default 'unset))
  ;; Integer: how many clock-driven orders (cooldown, cron, event) one pass
  ;; dispatches.  Unset (or not positive): 4.
  (max-dispatches-per-tick gascity-orders-configuration-max-dispatches-per-tick
                           (default 'unset))
  ;; List of <gascity-order-override-configuration>, the
  ;; `[[orders.overrides]]' tables.  Unset: none.
  (overrides               gascity-orders-configuration-overrides
                           (default 'unset)))

(define (gascity-orders-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-orders-configuration>.  The `overrides' field is the
`[[orders.overrides]]' array of tables."
  (define record "gascity-orders-configuration")
  (match-record config <gascity-orders-configuration>
    (skip max-timeout max-dispatches-per-tick overrides)
    (append
     (gascity-serialize-list-of-strings "skip" skip)
     (gascity-serialize-duration record "max_timeout" max-timeout)
     (gascity-serialize-maybe-integer "max_dispatches_per_tick"
                                      max-dispatches-per-tick)
     (gascity-serialize-subtables "overrides" overrides
                                  gascity-order-override-configuration->toml))))


;;;
;;; Ops.
;;;

(define %ops-modes
  ;; The values of the `[ops]' gates.
  '("off" "auto" "require"))

(define %ops-authoritative-kinds
  ;; The op kinds the conversation lane can execute.
  '("message" "interrupt" "respond"))

;; `[ops]': the operation-journal gates, which record the requests a session
;; receives as ops, and `authoritative', the conversation lane's switch.  A
;; gate is "off" (record nothing), "auto" (record where the sessions store
;; can, warn where it cannot) or "require" (refuse a request that cannot be
;; recorded).  A change takes effect at the next process start.
(define-record-type* <gascity-ops-configuration>
  gascity-ops-configuration
  make-gascity-ops-configuration
  gascity-ops-configuration?
  ;; String, "off", "auto" or "require": record message deliveries.  Unset:
  ;; record only over a SQLite sessions store, quietly unrecorded elsewhere.
  (content       gascity-ops-configuration-content
                 (default 'unset))
  ;; String, "off", "auto" or "require": record interrupt and respond
  ;; requests.  Unset: as for `content'.
  (control       gascity-ops-configuration-control
                 (default 'unset))
  ;; String, "off", "auto" or "require": record wake, suspend, reset, kill
  ;; and close requests.  Unset: as for `content'.
  (lifecycle     gascity-ops-configuration-lifecycle
                 (default 'unset))
  ;; List of strings among "message", "interrupt" and "respond": the op
  ;; kinds the conversation lane executes instead of their legacy path.  An
  ;; explicit empty list is emitted and keeps legacy delivery.  Unset: all
  ;; three on a city whose SQLite sessions store applies guarded batches,
  ;; none elsewhere.
  (authoritative gascity-ops-configuration-authoritative
                 (default 'unset)))

(define (gascity-ops-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-ops-configuration>.  Raise when a gate is not \"off\", \"auto\" or
\"require\", or when `authoritative' lists an unknown kind or a kind twice."
  (define record "gascity-ops-configuration")
  (match-record config <gascity-ops-configuration>
    (content control lifecycle authoritative)
    (gascity-validate-enum record "content" content %ops-modes)
    (gascity-validate-enum record "control" control %ops-modes)
    (gascity-validate-enum record "lifecycle" lifecycle %ops-modes)
    (gascity-validate-enum-list record "authoritative" authoritative
                                %ops-authoritative-kinds)
    (append
     (gascity-serialize-maybe-string "content" content)
     (gascity-serialize-maybe-string "control" control)
     (gascity-serialize-maybe-string "lifecycle" lifecycle)
     (gascity-serialize-list-of-strings "authoritative" authoritative))))


;;;
;;; GitHub.
;;;

(define %github-merge-queue-policies
  ;; The values of `merge_queue'.
  '("ignore" "observe" "repair"))

;; `[[github.pr_monitor]]': how the pull requests of one repository and set
;; of base branches are monitored, and where repair work goes when a pull
;; request is not ready.
(define-record-type* <gascity-github-pr-monitor-configuration>
  gascity-github-pr-monitor-configuration
  make-gascity-github-pr-monitor-configuration
  gascity-github-pr-monitor-configuration?
  ;; String, required: the monitor's stable identity, used by patches and
  ;; diagnostics; unique in the city.
  (name               gascity-github-pr-monitor-configuration-name)
  ;; String, required: the GitHub repository owner or organization.
  (owner              gascity-github-pr-monitor-configuration-owner)
  ;; String, required: the GitHub repository name.
  (repo               gascity-github-pr-monitor-configuration-repo)
  ;; Non-empty list of strings, required: the base branches the monitor
  ;; owns.
  (base-branches      gascity-github-pr-monitor-configuration-base-branches)
  ;; String, required: the name of the declared rig that owns repair work
  ;; for the repository.
  (rig                gascity-github-pr-monitor-configuration-rig)
  ;; List of strings: the GitHub logins whose pull requests the monitor acts
  ;; on, matched exactly.  Unset: every open pull request.
  (authors            gascity-github-pr-monitor-configuration-authors
                      (default 'unset))
  ;; List of strings: the session or mail recipients of readiness
  ;; notifications.  Unset: none.
  (notify             gascity-github-pr-monitor-configuration-notify
                      (default 'unset))
  ;; String, required: the route target for repair work.
  (repair-route       gascity-github-pr-monitor-configuration-repair-route)
  ;; String: the formula attached to repair beads.
  ;; Unset: "mol-polecat-work".
  (repair-workflow    gascity-github-pr-monitor-configuration-repair-workflow
                      (default 'unset))
  ;; String: the NAME of the environment variable that holds the webhook
  ;; HMAC secret, never the secret itself.  Unset: no webhook secret.
  (webhook-secret-env gascity-github-pr-monitor-configuration-webhook-secret-env
                      (default 'unset))
  ;; String: a stable key that identifies the webhook secret across
  ;; rotations.  Unset: the value of `webhook-secret-env'.
  (webhook-secret-key gascity-github-pr-monitor-configuration-webhook-secret-key
                      (default 'unset))
  ;; String: a positive Go duration that turns on polling and backfill at
  ;; that cadence.  Unset: no polling.
  (poll-interval      gascity-github-pr-monitor-configuration-poll-interval
                      (default 'unset))
  ;; String, "ignore", "observe" or "repair": what to do with merge-queue
  ;; signals.  Unset: "observe".
  (merge-queue        gascity-github-pr-monitor-configuration-merge-queue
                      (default 'unset)))

(define (gascity-github-pr-monitor-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-github-pr-monitor-configuration>.  Raise when `base-branches' is not
a non-empty list, `webhook-secret-env' is not an environment variable name or
`merge-queue' is not one of its values."
  (define record "gascity-github-pr-monitor-configuration")
  (match-record config <gascity-github-pr-monitor-configuration>
    (name owner repo base-branches rig authors notify repair-route
          repair-workflow webhook-secret-env webhook-secret-key poll-interval
          merge-queue)
    (unless (and (pair? base-branches) (list? base-branches))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be a non-empty list of \
branch names, got ~s")
              record "base_branches" base-branches)))
    (gascity-validate-environment-variable-name
     record "webhook_secret_env" webhook-secret-env)
    (gascity-validate-enum record "merge_queue" merge-queue
                          %github-merge-queue-policies)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-required-string "owner" owner)
     (gascity-serialize-required-string "repo" repo)
     (gascity-serialize-list-of-strings "base_branches" base-branches)
     (gascity-serialize-required-string "rig" rig)
     (gascity-serialize-list-of-strings "authors" authors)
     (gascity-serialize-list-of-strings "notify" notify)
     (gascity-serialize-required-string "repair_route" repair-route)
     (gascity-serialize-maybe-string "repair_workflow" repair-workflow)
     (gascity-serialize-maybe-string "webhook_secret_env" webhook-secret-env)
     (gascity-serialize-maybe-string "webhook_secret_key" webhook-secret-key)
     (gascity-serialize-duration
      record "poll_interval" poll-interval #:sign 'positive)
     (gascity-serialize-maybe-string "merge_queue" merge-queue))))

;; `[github]': the GitHub-facing repository monitors.
(define-record-type* <gascity-github-configuration>
  gascity-github-configuration
  make-gascity-github-configuration
  gascity-github-configuration?
  ;; List of <gascity-github-pr-monitor-configuration>, the
  ;; `[[github.pr_monitor]]' tables.  Unset: no monitors.
  (pr-monitors gascity-github-configuration-pr-monitors
               (default 'unset)))

(define (gascity-github-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-github-configuration>.  The `pr-monitors' field is the
`[[github.pr_monitor]]' array of tables.  Raise when two monitors have the
same name."
  (define record "gascity-github-configuration")
  (match-record config <gascity-github-configuration> (pr-monitors)
    (unless (eq? pr-monitors 'unset)
      (let loop ((names (map gascity-github-pr-monitor-configuration-name
                             pr-monitors)))
        (unless (null? names)
          (when (member (car names) (cdr names))
            (raise (formatted-message
                    (G_ "gascity: ~a: field ~a declares the monitor ~s \
more than once")
                    record (gascity-key-description "pr_monitor")
                    (car names))))
          (loop (cdr names)))))
    (gascity-serialize-subtables
     "pr_monitor" pr-monitors
     gascity-github-pr-monitor-configuration->toml)))

;; `[[patches.github_pr_monitor]]': changes to the monitor called `name'.
;; Every other field is presence-aware: unset leaves the monitor's value as it
;; is, and a list that is set, the empty list included, replaces it.
(define-record-type* <gascity-github-pr-monitor-patch-configuration>
  gascity-github-pr-monitor-patch-configuration
  make-gascity-github-pr-monitor-patch-configuration
  gascity-github-pr-monitor-patch-configuration?
  ;; String, required: the name of the monitor to patch.
  (name               gascity-github-pr-monitor-patch-configuration-name)
  ;; String: the GitHub repository owner or organization.  Unset: unchanged.
  (owner              gascity-github-pr-monitor-patch-configuration-owner
                      (default 'unset))
  ;; String: the GitHub repository name.  Unset: unchanged.
  (repo               gascity-github-pr-monitor-patch-configuration-repo
                      (default 'unset))
  ;; List of strings: replaces the base branches.  An empty list clears them,
  ;; which gc rejects unless another patch fills them.  Unset: unchanged.
  (base-branches
   gascity-github-pr-monitor-patch-configuration-base-branches
   (default 'unset))
  ;; String: the owning rig.  Unset: unchanged.
  (rig                gascity-github-pr-monitor-patch-configuration-rig
                      (default 'unset))
  ;; List of strings: replaces the notification recipients; an empty list
  ;; clears them.  Unset: unchanged.
  (notify             gascity-github-pr-monitor-patch-configuration-notify
                      (default 'unset))
  ;; List of strings: recipients appended after `notify' is applied.
  ;; Unset: none.
  (notify-append
   gascity-github-pr-monitor-patch-configuration-notify-append
   (default 'unset))
  ;; String: the route target for repair work.  Unset: unchanged.
  (repair-route
   gascity-github-pr-monitor-patch-configuration-repair-route
   (default 'unset))
  ;; String: the formula attached to repair beads.  Unset: unchanged.
  (repair-workflow
   gascity-github-pr-monitor-patch-configuration-repair-workflow
   (default 'unset))
  ;; String: the NAME of the environment variable that holds the webhook
  ;; secret, never the secret itself.  Unset: unchanged.
  (webhook-secret-env
   gascity-github-pr-monitor-patch-configuration-webhook-secret-env
   (default 'unset))
  ;; String: the stable webhook secret key.  Unset: unchanged.
  (webhook-secret-key
   gascity-github-pr-monitor-patch-configuration-webhook-secret-key
   (default 'unset))
  ;; String: the polling cadence, a Go duration.  Unset: unchanged.
  (poll-interval
   gascity-github-pr-monitor-patch-configuration-poll-interval
   (default 'unset))
  ;; String, "ignore", "observe" or "repair": merge-queue signal handling.
  ;; Unset: unchanged.
  (merge-queue
   gascity-github-pr-monitor-patch-configuration-merge-queue
   (default 'unset)))

(define (gascity-github-pr-monitor-patch-configuration->toml config)
  "Return the ordered list of TOML nodes for the body of CONFIG, a
<gascity-github-pr-monitor-patch-configuration>.  Raise when
`webhook-secret-env' is not an environment variable name or `merge-queue' is
not one of its values."
  (define record "gascity-github-pr-monitor-patch-configuration")
  (match-record config <gascity-github-pr-monitor-patch-configuration>
    (name owner repo base-branches rig notify notify-append repair-route
          repair-workflow webhook-secret-env webhook-secret-key poll-interval
          merge-queue)
    (gascity-validate-environment-variable-name
     record "webhook_secret_env" webhook-secret-env)
    (gascity-validate-enum record "merge_queue" merge-queue
                          %github-merge-queue-policies)
    (append
     (gascity-serialize-required-string "name" name)
     (gascity-serialize-maybe-string "owner" owner)
     (gascity-serialize-maybe-string "repo" repo)
     (gascity-serialize-list-of-strings "base_branches" base-branches)
     (gascity-serialize-maybe-string "rig" rig)
     (gascity-serialize-list-of-strings "notify" notify)
     (gascity-serialize-list-of-strings "notify_append" notify-append)
     (gascity-serialize-maybe-string "repair_route" repair-route)
     (gascity-serialize-maybe-string "repair_workflow" repair-workflow)
     (gascity-serialize-maybe-string "webhook_secret_env" webhook-secret-env)
     (gascity-serialize-maybe-string "webhook_secret_key" webhook-secret-key)
     (gascity-serialize-duration
      record "poll_interval" poll-interval #:sign 'positive)
     (gascity-serialize-maybe-string "merge_queue" merge-queue))))

;;; operations.scm ends here
