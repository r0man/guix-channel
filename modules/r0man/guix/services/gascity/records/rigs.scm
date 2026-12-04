;;; rigs.scm --- Gas City rig records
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
;;; Records for rigs and what refers to them: `[[rigs]]', `[[patches.rigs]]',
;;; the `[patches]' table and `[defaults]'.
;;; The conventions are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records rigs)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records providers)
  #:use-module (r0man guix services gascity records agents)
  #:use-module (r0man guix services gascity records storage)
  #:use-module ((r0man guix services gascity records operations)
                #:select (maybe-list-of-gascity-github-pr-monitor-patch-configuration?
                          gascity-serialize-maybe-list-of-gascity-github-pr-monitor-patch-configuration))
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (<gascity-rig-configuration>
            <gascity-rig-patch-configuration>
            <gascity-patches-configuration>
            <gascity-pack-defaults-configuration>
            <gascity-pack-rig-defaults-configuration>
            gascity-rig-configuration
            gascity-rig-configuration?
            gascity-rig-configuration-name
            gascity-rig-configuration-path
            gascity-rig-configuration-prefix
            gascity-rig-configuration-default-branch
            gascity-rig-configuration-default-merge-strategy
            gascity-rig-configuration-suspended?
            gascity-rig-configuration-suspended-on-start?
            gascity-rig-configuration-formulas-dir
            gascity-rig-configuration-includes
            gascity-rig-configuration-imports
            gascity-rig-configuration-max-active-sessions
            gascity-rig-configuration-overrides
            gascity-rig-configuration-patches
            gascity-rig-configuration-default-sling-target
            gascity-rig-configuration-default-sling-targets
            gascity-rig-configuration-federation
            gascity-rig-configuration-namespace
            gascity-rig-configuration-session-sleep
            gascity-rig-configuration-dolt-host
            gascity-rig-configuration-dolt-port
            gascity-rig-configuration-formula-vars
            gascity-rig-configuration-beads-proxied-idle-timeout
            gascity-rig-patch-configuration
            gascity-rig-patch-configuration?
            gascity-rig-patch-configuration-name
            gascity-rig-patch-configuration-path
            gascity-rig-patch-configuration-prefix
            gascity-rig-patch-configuration-default-branch
            gascity-rig-patch-configuration-default-merge-strategy
            gascity-rig-patch-configuration-suspended?
            gascity-rig-patch-configuration-suspended-on-start?
            gascity-rig-patch-configuration-formula-vars
            gascity-rig-patch-configuration-beads-proxied-idle-timeout
            gascity-patches-configuration
            gascity-patches-configuration?
            gascity-patches-configuration-agents
            gascity-patches-configuration-named-sessions
            gascity-patches-configuration-rigs
            gascity-patches-configuration-providers
            gascity-patches-configuration-github-pr-monitors
            gascity-pack-defaults-configuration
            gascity-pack-defaults-configuration?
            gascity-pack-defaults-configuration-rig
            gascity-pack-rig-defaults-configuration
            gascity-pack-rig-defaults-configuration?
            gascity-pack-rig-defaults-configuration-imports
            gascity-rig-configuration->city-toml
            gascity-pack-rig-defaults-configuration->toml))

(define-configuration gascity-rig-configuration
  (name
   required-string
   "The `name' key.")
  (path
   maybe-string-or-gexp
   "The `path' key.")
  (prefix
   maybe-string
   "The `prefix' key.")
  (default-branch
   maybe-string
   "The `default_branch' key.")
  (default-merge-strategy
   maybe-string
   "The merge strategy `gc sling' stamps on beads routed into the rig,
\"direct\", \"mr\" or \"local\"."
   (serializer (gascity-enum-serializer %gascity-merge-strategies)))
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (suspended-on-start?
   maybe-boolean
   "The `suspended_on_start' key.")
  (formulas-dir
   maybe-string
   "The `formulas_dir' key.")
  (includes
   maybe-list-of-strings
   "The `includes' key.")
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.NAME]' tables, by name.")
  (max-active-sessions
   maybe-integer
   "The `max_active_sessions' key.")
  (overrides
   maybe-list-of-gascity-agent-override-configuration
   "Emitted as `[[overrides]]'.")
  (patches
   maybe-list-of-gascity-agent-override-configuration
   "Emitted as `[[patches]]'.")
  (default-sling-target
   maybe-string
   "The `default_sling_target' key.")
  (default-sling-targets
   maybe-list-of-strings
   "The `default_sling_targets' key.")
  (federation
   maybe-string
   "Which agents may act on the rig's bead store, \"city\" (the default) or
\"rig\"."
   (serializer (gascity-enum-serializer '("city" "rig"))))
  (namespace
   maybe-string
   "Whether another city may serve this rig's namespace, \"shared\" (the
default) or \"exclusive\" (which requires federation \"rig\")."
   (serializer (gascity-enum-serializer '("shared" "exclusive"))))
  (session-sleep
   maybe-gascity-session-sleep-configuration
   "The `[session_sleep]' table.")
  (dolt-host
   maybe-string
   "The `dolt_host' key.")
  (dolt-port
   maybe-string
   "The `dolt_port' key.")
  (formula-vars
   maybe-string-map
   "The `formula_vars' key.")
  (beads-proxied-idle-timeout
   maybe-string
   "Overrides `[beads] proxied_idle_timeout' for this rig."
   (serializer (gascity-field-serializer gascity-serialize-proxied-idle-timeout)))
  (prefix gascity-))

(define (validate-rig config)
  "Raise, for CONFIG, a <gascity-rig-configuration>, when CONFIG breaks a
rule gc enforces."
  (define record "gascity-rig-configuration")
  (match-record config <gascity-rig-configuration>
    (name path prefix default-branch default-merge-strategy suspended?
          suspended-on-start? formulas-dir includes imports
          max-active-sessions overrides patches default-sling-target
          default-sling-targets federation namespace session-sleep dolt-host
          dolt-port formula-vars beads-proxied-idle-timeout)
    (when (equal? name "*")
      (raise (formatted-message
              (G_ "gascity: ~a: field 'name' may not be \"*\", which gc \
reserves as the wildcard of [[orders.overrides]]")
              record)))
    (gascity-validate-default-branch record default-branch)
    (when (and (equal? namespace "exclusive")
               (not (equal? federation "rig")))
      (raise (formatted-message
              (G_ "gascity: gascity-rig-configuration: field 'namespace' set \
to \"exclusive\" requires field 'federation' set to \"rig\", got ~s")
              federation)))))

(define-gascity-record gascity-rig-configuration
  (validate validate-rig))


(define (gascity-rig-configuration->city-toml config)
  "Return the `[[rigs]]' body of CONFIG, a <gascity-rig-configuration>,
with the schema-2 machine-local `path' omitted.  The path belongs in
`.gc/site.toml' (see `gascity-rig-site->toml'); emitting it in `city.toml'
makes `gc init' reject the whole city as a pre-1.0 site binding."
  (remove (lambda (node)
            (and (toml-field? node)
                 (string=? (toml-field-key node) "path")))
          (gascity-rig-configuration->toml config)))

(define-configuration gascity-rig-patch-configuration
  (name
   required-string
   "The `name' key.")
  (path
   maybe-string-or-gexp
   "The `path' key.")
  (prefix
   maybe-string
   "The `prefix' key.")
  (default-branch
   maybe-string
   "The `default_branch' key.")
  (default-merge-strategy
   maybe-string
   "\"direct\", \"mr\" or \"local\"; \"\" clears the rig's merge strategy."
   (serializer (gascity-enum-serializer %gascity-merge-strategies)))
  (suspended?
   maybe-boolean
   "The `suspended' key.")
  (suspended-on-start?
   maybe-boolean
   "The `suspended_on_start' key.")
  (formula-vars
   maybe-string-map
   "The `formula_vars' key.")
  (beads-proxied-idle-timeout
   maybe-string
   "The `beads_proxied_idle_timeout' key."
   (serializer (gascity-field-serializer gascity-serialize-proxied-idle-timeout)))
  (prefix gascity-))

(define (validate-rig-patch config)
  "Raise, for CONFIG, a <gascity-rig-patch-configuration>, when CONFIG breaks
a rule gc enforces."
  (define record "gascity-rig-patch-configuration")
  (match-record config <gascity-rig-patch-configuration>
    (name path prefix default-branch default-merge-strategy suspended?
          suspended-on-start? formula-vars beads-proxied-idle-timeout)
    (gascity-validate-default-branch record default-branch)))

(define-gascity-record gascity-rig-patch-configuration
  (validate validate-rig-patch))


;; The `[patches]' table of `city.toml'.
(define-configuration gascity-patches-configuration
  (agents
   maybe-list-of-gascity-agent-patch-configuration
   "Emitted as `[[agent]]'.")
  (named-sessions
   maybe-list-of-gascity-named-session-patch-configuration
   "Emitted as `[[patches.named_session]]'.")
  (rigs
   maybe-list-of-gascity-rig-patch-configuration
   "Emitted as `[[rigs]]'.")
  (providers
   maybe-list-of-gascity-provider-patch-configuration
   "Emitted as `[[providers]]'.")
  (github-pr-monitors
   maybe-list-of-gascity-github-pr-monitor-patch-configuration
   "Emitted as `[[patches.github_pr_monitor]]'.")
  (prefix gascity-))

(define-gascity-record gascity-patches-configuration)


(define-configuration gascity-pack-rig-defaults-configuration
  (imports
   maybe-alist-of-gascity-import-configuration
   "The `[imports.NAME]' tables, by name.")
  (prefix gascity-))

(define-gascity-record gascity-pack-rig-defaults-configuration)


(define-configuration gascity-pack-defaults-configuration
  (rig
   maybe-gascity-pack-rig-defaults-configuration
   "The `[rig]' table.")
  (prefix gascity-))

(define-gascity-record gascity-pack-defaults-configuration)

;;; rigs.scm ends here
