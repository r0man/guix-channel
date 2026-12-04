;;; records.scm --- Gas City leaf configuration records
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
;;; The records for the nested tables of `city.toml' and `pack.toml', one per
;;; Gas City configuration type.  They are defined in the modules below this
;;; one, by subject; this module re-exports them all:
;;;
;;;   (r0man guix services gascity records providers)
;;;   (r0man guix services gascity records agents)
;;;   (r0man guix services gascity records storage)
;;;   (r0man guix services gascity records rigs)
;;;   (r0man guix services gascity records pack)
;;;
;;; `(… records operations)' and `(… records services)' hold the operational
;;; and the service and webhook tables, and `(… records root)' the supervisor,
;;; city and pack records; `(r0man guix services gascity)' re-exports
;;; everything.  The schema coverage test in
;;; tests/r0man/guix/services/gascity/records.scm checks the records against
;;; Gas City's JSON schemas.
;;;
;;; Code:

(define-module (r0man guix services gascity records)
  #:use-module (r0man guix services gascity records providers)
  #:use-module (r0man guix services gascity records agents)
  #:use-module (r0man guix services gascity records storage)
  #:use-module (r0man guix services gascity records rigs)
  #:use-module (r0man guix services gascity records pack))

;; Binding by binding, so that a module that re-exports this one's interface
;; gets them too (see `(r0man guix services gascity)').
(eval-when (expand load eval)
  (for-each (lambda (name)
              (module-re-export! (current-module)
                                 (module-map (lambda (symbol variable) symbol)
                                             (resolve-interface name))))
            '((r0man guix services gascity records providers)
              (r0man guix services gascity records agents)
              (r0man guix services gascity records storage)
              (r0man guix services gascity records rigs)
              (r0man guix services gascity records pack))))

;;; records.scm ends here
