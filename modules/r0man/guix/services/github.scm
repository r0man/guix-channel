;;; github.scm --- GitHub services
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
;;; The GitHub services of this channel.  This module re-exports the public
;;; names of the modules below `(r0man guix services github ...)':
;;;
;;;   token                       git and gh credentials from a token file
;;;   app-token                   mint GitHub App installation tokens
;;;   actions                     self-hosted GitHub Actions runners
;;;   actions registration-token  mint runner registration tokens
;;;   actions vm                  runners in disposable virtual machines
;;;
;;; `api', `app' and `actions api' are not re-exported: they are the REST API
;;; clients the generated programs import.  `app' in particular loads
;;; (gnutls), so no service module may import it.
;;;
;;; Code:

(define-module (r0man guix services github)
  #:use-module (r0man guix services github actions)
  #:use-module (r0man guix services github actions registration-token)
  #:use-module (r0man guix services github actions vm)
  #:use-module (r0man guix services github app-token)
  #:use-module (r0man guix services github token))

(for-each (lambda (name)
            (module-re-export! (current-module)
                               (module-map (lambda (name variable) name)
                                           (resolve-interface name))))
          '((r0man guix services github actions)
            (r0man guix services github actions registration-token)
            (r0man guix services github actions vm)
            (r0man guix services github app-token)
            (r0man guix services github token)))

;;; github.scm ends here
