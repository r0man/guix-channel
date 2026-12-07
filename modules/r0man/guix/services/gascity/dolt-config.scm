;;; dolt-config.scm --- merge keys into Dolt's global configuration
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
;;; Sets keys of a JSON object file such as Dolt's `config_global.json',
;;; keeping its other members.  Dolt rewrites that file itself, so it is
;;; parsed and re-serialized with guile-json rather than edited as text.
;;; Only the activation program imports this module (with guile-json as an
;;; extension), which keeps `(json)' off the host side of the service.
;;;
;;; Code:

(define-module (r0man guix services gascity dolt-config)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix services gascity script)
  #:export (gascity-json-object-merge
            gascity-install-json-object))

(define* (gascity-json-object-merge object updates #:key (keep-existing '()))
  "Return OBJECT, a JSON object as an alist, with UPDATES, an alist of string
keys and string values, set in it.  A key listed in KEEP-EXISTING is only a
default: it is left alone when OBJECT holds a non-blank string for it."
  (define (valued? key)
    (let ((value (assoc-ref object key)))
      (and (string? value) (not (string-null? (string-trim-both value))))))

  (fold (lambda (update object)
          (cond
           ((and (member (car update) keep-existing) (valued? (car update)))
            object)
           ((assoc (car update) object)
            ;; Replace the value in place, so that an object that already
            ;; holds UPDATES comes back `equal?' to itself.
            (map (lambda (member)
                   (if (equal? (car member) (car update)) update member))
                 object))
           (else
            (append object (list update)))))
        object
        updates))

(define (read-json-object file)
  "Return the JSON object in FILE as an alist (an empty one for a missing or
blank FILE), or #f when FILE does not hold a JSON object."
  (if (not (file-exists? file))
      '()
      (catch #t
        (lambda ()
          (let ((text (call-with-input-file file get-string-all
                        #:encoding "UTF-8")))
            (if (string-null? (string-trim-both text))
                '()
                (let ((value (json-string->scm text #:ordered #t)))
                  ;; Of duplicate keys keep the last, as Go's
                  ;; `encoding/json' (Dolt's reader) does.
                  (and (list? value)
                       (reverse (delete-duplicates
                                 (reverse value)
                                 (lambda (a b) (equal? (car a) (car b))))))))))
        (lambda args #f))))

(define* (gascity-install-json-object file updates log
                                      #:key (keep-existing '()) (mode #o600))
  "Make the JSON object in FILE hold UPDATES (see
`gascity-json-object-merge'), keeping its other members.  FILE is rewritten
atomically with the permission bits MODE, and only when the object changes.
The directory of FILE must exist.  Run this as the user who owns that
directory.

A FILE that is not a JSON object is renamed to `FILE.unparseable-<seconds>'
and replaced.  A FILE that is a symbolic link (to a secret, say) is never
written through; a mismatch is only reported.  LOG is a `format'-style
procedure for these reports.

Return `unchanged', `written', `replaced' (the old FILE was moved aside) or
`skipped' (a symbolic link that does not hold UPDATES)."
  (let* ((st (false-if-exception (lstat file)))
         (link? (and st (eq? 'symlink (stat:type st))))
         (existing (read-json-object file))
         (merged (gascity-json-object-merge (or existing '()) updates
                                            #:keep-existing keep-existing)))
    (define (write!)
      (gascity-write-file-atomically file (string-append
                                           (scm->json-string merged
                                                             #:pretty #t)
                                           "\n")
                                     mode))
    (cond
     ((and existing (equal? existing merged))
      'unchanged)
     (link?
      (log "~a is a symbolic link and does not hold ~a; leaving it alone: \
set them where the link points" file (string-join (map car updates) ", "))
      'skipped)
     ((not existing)
      (let ((backup (string-append file ".unparseable-"
                                   (number->string (current-time)))))
        (rename-file file backup)
        (log "~a is not a JSON object; kept it as ~a and wrote a new one"
             file backup)
        (write!)
        'replaced))
     (else
      (write!)
      'written))))
