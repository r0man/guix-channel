;;; pack.scm --- Gas City pack records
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
;;; Records for the tables only a `pack.toml' has: `[[pack.requires]]',
;;; `[patches]', `[global]', `[runtimes.NAME]', `[[doctor]]' and `[[commands]]'.
;;; The conventions are described in `(r0man guix services gascity fields)'.
;;;
;;; Code:

(define-module (r0man guix services gascity records pack)
  #:use-module (gnu services configuration)
  #:use-module (guix diagnostics)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix services gascity fields)
  #:use-module (r0man guix services gascity records agents)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (<gascity-pack-requirement-configuration>
            <gascity-pack-patches-configuration>
            <gascity-pack-global-configuration>
            <gascity-pack-runtime-entry-configuration>
            <gascity-pack-doctor-entry-configuration>
            <gascity-pack-command-entry-configuration>
            gascity-pack-requirement-configuration
            gascity-pack-requirement-configuration?
            gascity-pack-requirement-configuration-scope
            gascity-pack-requirement-configuration-agent
            gascity-pack-patches-configuration
            gascity-pack-patches-configuration?
            gascity-pack-patches-configuration-agents
            gascity-pack-global-configuration
            gascity-pack-global-configuration?
            gascity-pack-global-configuration-session-live
            gascity-pack-runtime-entry-configuration
            gascity-pack-runtime-entry-configuration?
            gascity-pack-runtime-entry-configuration-command
            gascity-pack-runtime-entry-configuration-protocol
            gascity-pack-runtime-entry-configuration-prompt-delivery
            gascity-pack-doctor-entry-configuration
            gascity-pack-doctor-entry-configuration?
            gascity-pack-doctor-entry-configuration-name
            gascity-pack-doctor-entry-configuration-script
            gascity-pack-doctor-entry-configuration-description
            gascity-pack-doctor-entry-configuration-fix
            gascity-pack-doctor-entry-configuration-warmup?
            gascity-pack-command-entry-configuration
            gascity-pack-command-entry-configuration?
            gascity-pack-command-entry-configuration-name
            gascity-pack-command-entry-configuration-description
            gascity-pack-command-entry-configuration-long-description
            gascity-pack-command-entry-configuration-script
            gascity-pack-command-entry-configuration->toml))

(define-configuration gascity-pack-requirement-configuration
  (scope
   string
   "The `scope' key."
   (serializer (gascity-enum-serializer '("city" "rig") #:allow-empty? #f)))
  (agent
   required-string
   "The `agent' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-requirement-configuration)  ;string


;; The `[patches]' table of `pack.toml', which only holds agent patches.
(define-configuration gascity-pack-patches-configuration
  (agents
   maybe-list-of-gascity-agent-patch-configuration
   "Emitted as `[[agent]]'.")
  (prefix gascity-))

(define-gascity-record gascity-pack-patches-configuration)


(define-configuration gascity-pack-global-configuration
  (session-live
   maybe-list-of-strings-or-gexps
   "The `session_live' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-global-configuration)


(define-configuration gascity-pack-runtime-entry-configuration
  (command
   required-string-or-gexp
   "The `command' key.")
  (protocol
   maybe-integer
   "The `protocol' key.")
  (prompt-delivery
   maybe-string
   "The `prompt_delivery' key."
   (serializer (gascity-enum-serializer '("nudge-fallback"))))
  (prefix gascity-))

(define-gascity-record gascity-pack-runtime-entry-configuration)


(define-configuration gascity-pack-doctor-entry-configuration
  (name
   required-string
   "The `name' key.")
  (script
   required-string-or-gexp
   "The `script' key.")
  (description
   maybe-string
   "The `description' key.")
  (fix
   maybe-string-or-gexp
   "The `fix' key.")
  (warmup?
   maybe-boolean
   "The `warmup' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-doctor-entry-configuration)


(define-configuration gascity-pack-command-entry-configuration
  (name
   required-string
   "The `name' key.")
  (description
   string
   "The `description' key.")
  (long-description
   string
   "The `long_description' key.")
  (script
   required-string-or-gexp
   "The `script' key.")
  (prefix gascity-))

(define-gascity-record gascity-pack-command-entry-configuration)

;;; pack.scm ends here
