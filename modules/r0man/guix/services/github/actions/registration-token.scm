;;; registration-token.scm --- Mint runner registration tokens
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
;;; A GitHub runner registration token is valid for ONE HOUR only, so it
;;; cannot be stored declaratively: the persistent runner service wants
;;; one the moment it starts unregistered, and never again.  This
;;; service type is the general, native building block for that: a
;;; one-shot Shepherd service that, at every boot where a runner is not
;;; yet registered, mints a fresh registration token from a PAT (the
;;; same REST endpoint the VM-backed runner service uses, via the
;;; pure-Guile module it shares) and hands it to the runner's user.
;;;
;;; The PAT is consumed only by this one-shot, which the deploying OS
;;; is expected to run as a user that can read it (typically root, with
;;; the PAT decrypted from a secrets store) and that the runner's own
;;; account does NOT have to be able to read.  The runner receives only
;;; the minted token, which expires within the hour and grants nothing
;;; but registering runners.  Pair this service with
;;; `github-actions-runner-service-type' whose instances' `token' field
;;; names the same TOKEN-FILE, and whose `requirements' include this
;;; service's provision.  One token registers any number of runners
;;; while it is valid, so all the instances of one repository or
;;; organization share a single mint service.
;;;
;;; Code:

(define-module (r0man guix services github actions registration-token)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages tls)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:export (github-actions-runner-mint-program
            github-actions-runner-token-configuration
            github-actions-runner-token-configuration?
            github-actions-runner-token-configuration-url
            github-actions-runner-token-configuration-pat-file
            github-actions-runner-token-configuration-token-file
            github-actions-runner-token-configuration-runner-config-files
            github-actions-runner-token-configuration-user
            github-actions-runner-token-configuration-group
            github-actions-runner-token-configuration-requirements
            github-actions-runner-token-mint-script
            github-actions-runner-token-mint-service-type))

(define (github-actions-runner-mint-program)
  "Return a store program that mints a runner registration token: it
takes a PAT-FILE, a repository/organization URL, and a TOKEN-FILE as
arguments, minting a fresh token when needed (reusing one younger than
55 minutes) and writing it to TOKEN-FILE with mode 0600.  GITHUB_API_BASE
overrides the API base URL for testing."
  ;; Note: guile-gnutls must be among the extensions and its foreign
  ;; library directory exported as GUILE_EXTENSIONS_PATH: shepherd runs
  ;; programs with a clean environment, where the ambient
  ;; GUILE_EXTENSIONS_PATH (which is how the (gnutls) module is
  ;; normally found) is absent, and (web client) HTTPS calls would fail
  ;; with gnutls-not-available.
  (program-file "github-actions-runner-mint-registration-token"
                (with-extensions (list guile-json-4 guile-gnutls)
                  (with-imported-modules '((r0man guix services github api)
                                          (r0man guix services
                                           github actions api))
                    #~(begin
                      (use-modules (ice-9 match)
                                   (ice-9 textual-ports)
                                   (r0man guix services github actions api))
                      (setenv "GUILE_EXTENSIONS_PATH"
                              #$(file-append guile-gnutls
                                             "/lib/guile/3.0/extensions"))
                      (match (cdr (command-line))
                        ((pat-file url token-file)
                         (catch #t
                           (lambda ()
                             (mint-and-store-registration-token
                              (read-pat-file pat-file) url token-file))
                           (lambda args
                             (format (current-error-port)
                                     "github-actions-runner: token minting failed: ~a~%"
                                     args)
                             (exit 1))))
                        (args
                         (format (current-error-port)
                                 "github-actions-runner: usage: ~a PAT-FILE URL TOKEN-FILE~%"
                                 "github-actions-runner-mint-registration-token")
                         (exit 2))))))))

(define-record-type* <github-actions-runner-token-configuration>
  github-actions-runner-token-configuration
  make-github-actions-runner-token-configuration
  github-actions-runner-token-configuration?
  (url        github-actions-runner-token-configuration-url)  ;string
  (pat-file   github-actions-runner-token-configuration-pat-file) ;string
  (token-file github-actions-runner-token-configuration-token-file
              (default "/var/lib/github-actions-runner/registration-token"))
  (runner-config-files
   github-actions-runner-token-configuration-runner-config-files
   (default (list "/var/lib/github-actions-runner/.runner"))) ;list of strings
  (user       github-actions-runner-token-configuration-user
              (default "github-actions-runner"))
  (group      github-actions-runner-token-configuration-group
              (default "github-actions-runner"))
  (requirements github-actions-runner-token-configuration-requirements
                (default '()))                     ;list of shepherd symbols
  )

(define (github-actions-runner-token-mint-script config)
  "Return a Guile program, as a file-like object, that is the token
minting one-shot of CONFIG: exit successfully when every runner is
already registered, mint a fresh registration token from the PAT file
otherwise (reusing one younger than 55 minutes, see
`github-actions-runner-mint-program'), and hand the token file to the
runners' USER and GROUP.  The program depends on no ambient
environment, as Shepherd's clean service environment requires."
  (match-record config <github-actions-runner-token-configuration>
    (url pat-file token-file runner-config-files user group)
    ;; See `github-actions-runner-mint-program' for why guile-gnutls is
    ;; an extension and GUILE_EXTENSIONS_PATH is set explicitly.
    (program-file
     "github-actions-runner-token-mint"
     (with-extensions (list guile-json-4 guile-gnutls)
       (with-imported-modules '((guix build utils)
                                (r0man guix services github api)
                                (r0man guix services github actions api))
         #~(begin
             (use-modules (guix build utils)
                          (srfi srfi-1)
                          (r0man guix services github actions api))

             (define (log fmt . args)
               (apply format (current-error-port)
                      (string-append "github-actions-runner: " fmt "~%")
                      args))

             (setenv "GUILE_EXTENSIONS_PATH"
                     #$(file-append guile-gnutls
                                    "/lib/guile/3.0/extensions"))

             ;; The runner directories themselves are created by the
             ;; runner service's activation, owned by the runner
             ;; account; only the token file's directory is ensured
             ;; here.
             (mkdir-p (dirname #$token-file))

             ;; The runners' registered credentials do not expire, so
             ;; once every runner is registered there is nothing to
             ;; mint.
             (when (every file-exists? '#$runner-config-files)
               (log "registered; not minting")
               (exit 0))
             (unless (access? #$pat-file R_OK)
               (log "PAT file ~a is not readable" #$pat-file)
               (exit 1))

             ;; The token expires one hour after minting, so it is
             ;; minted only when a runner is about to register, and
             ;; kept out of everyone's reach but the runner account's.
             (catch #t
               (lambda ()
                 (mint-and-store-registration-token
                  (read-pat-file #$pat-file) #$url #$token-file))
               (lambda args
                 (log "token minting failed: ~a" args)
                 (exit 1)))
             (chown #$token-file
                    (passwd:uid (getpwnam #$user))
                    (group:gid (getgrnam #$group)))))))))

(define (github-actions-runner-token-shepherd-service config)
  "Return the one-shot Shepherd service of CONFIG: mint a registration
token, once per boot, unless every runner is already registered."
  (shepherd-service
   (documentation "Mint a GitHub Actions runner registration token
(one hour validity) from a PAT, when a runner is not yet registered.")
   (provision '(github-actions-runner-token))
   ;; The runner services `require' this, so no runner starts until the
   ;; token it needs exists (or the one-shot proves none was needed).
   ;; The fields' own requirements (typically the one-shot that
   ;; decrypts the PAT) must be up first.
   (requirement `(user-processes networking
                  ,@(github-actions-runner-token-configuration-requirements
                     config)))
   (one-shot? #t)
   (start #~(lambda args
              (zero? (spawn-command
                      (list #$(github-actions-runner-token-mint-script
                               config))))))
   (stop #~(const #f))))

(define github-actions-runner-token-mint-service-type
  (service-type
   (name 'github-actions-runner-token-mint)
   (extensions
    (list (service-extension shepherd-root-service-type
                             (lambda (config)
                               (list
                                (github-actions-runner-token-shepherd-service
                                 config))))))
   (default-value
     ;; No defaults for the two fields every deployment must state.
     (github-actions-runner-token-configuration
      (url #f) (pat-file #f)))
   (description
    "Mint GitHub Actions runner registration tokens from a personal
access token.  A one-shot Shepherd service that runs at every boot
where one of the runners configured by RUNNER-CONFIG-FILES (the
@file{.runner} file of each instance's work directory; see
@code{github-actions-runner-config-files}) is not yet registered, mints
a one-hour-valid registration token from the PAT at PAT-FILE using the
GitHub REST API, and writes it to TOKEN-FILE (mode 0600, owned by USER
and GROUP) --- the file the instances of a
@code{github-actions-runner-service-type} whose @code{token} field
names the same TOKEN-FILE read while they are unregistered.  Pair the
two service types to have persistent runners register themselves
automatically, with the PAT kept out of the runner account's reach.
One token registers any number of runners while it is valid, so the
instances of one repository or organization share one mint service.")))

;;; registration-token.scm ends here
