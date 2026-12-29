;;; runner.scm --- run the activation program of a Gas City supervisor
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
;;; Runs the activation program of a supervisor instance and records its
;;; failure.  The system's activation script loads this module, so it imports
;;; only modules that need no Guile extension.
;;;
;;; Code:

(define-module (r0man guix services gascity runner)
  #:use-module (guix build utils)
  #:use-module (ice-9 format)
  #:export (gascity-unsafe-root-directory
            gascity-run-activation))

(define (lstat-existing file)
  "Return the lstat of FILE, or #f when FILE does not exist.  Only ENOENT and
ENOTDIR mean absence."
  (catch 'system-error
    (lambda () (lstat file))
    (lambda args
      (if (memv (system-error-errno args) (list ENOENT ENOTDIR))
          #f
          (apply throw args)))))

(define (ensure-directory-entry directory mode)
  "Create DIRECTORY with MODE unless something has that name, and return its
lstat."
  (or (lstat-existing directory)
      (begin
        (catch 'system-error
          (lambda () (mkdir directory mode))
          (lambda args
            (unless (= EEXIST (system-error-errno args))
              (apply throw args))))
        (lstat-existing directory))))

(define (directory-stat? st)
  (and st (eq? 'directory (stat:type st))))

(define (gascity-unsafe-root-directory directory)
  "Return #f when DIRECTORY, an absolute file name, and every ancestor are
real root-owned directories that group and others cannot write, creating
missing ones with mode 0755.  Return the first path that is not, otherwise.
Never follow a symbolic link."
  (let loop ((components (string-tokenize directory
                                          (char-set-complement
                                           (char-set #\/))))
             (path ""))
    (and (pair? components)
         (let* ((path (string-append path "/" (car components)))
                (st (ensure-directory-entry path #o755)))
           (if (and (directory-stat? st)
                    (zero? (stat:uid st))
                    (zero? (logand (stat:perms st) #o022)))
               (loop (cdr components) path)
               path)))))

(define (unsafe-user-directory directory)
  "Return #f when DIRECTORY is a real directory, creating it with mode 0700
when missing, and DIRECTORY when it is anything else, such as a symbolic
link."
  (unless (lstat-existing directory)
    (mkdir-p (dirname directory)))
  (if (directory-stat? (ensure-directory-entry directory #o700))
      #f
      directory))

(define* (gascity-run-activation name program
                                 #:key state-directory failure-file root?)
  "Run PROGRAM, the activation program of the supervisor service NAME, after
creating STATE-DIRECTORY unless that is #f.  Return #t and remove FAILURE-FILE
when it succeeds; report the failure, record it in FAILURE-FILE and return #f
otherwise.  Never raise.  With ROOT?, record only below directories that
`gascity-unsafe-root-directory' accepts."
  (define (report fmt . args)
    (apply format (current-error-port)
           (string-append "gascity: " fmt "~%") args))

  (define status
    ;; #f when the program could not be run at all.
    (catch #t
      (lambda ()
        (when state-directory
          (mkdir-p state-directory))
        (system* program))
      (lambda args
        (report "activation of ~a failed: ~s" name args)
        #f)))

  (define success?
    (and status (zero? status)))

  (define (record-failure)
    ;; The raw status when a signal killed the program.
    (define code
      (and status (or (status:exit-val status) status)))
    (define directory (dirname failure-file))

    (report "activation of ~a failed~@[ (status ~a)~]; see the messages \
above.  ~a will not start until an activation succeeds."
            name code name)
    (let ((unsafe (if root?
                      (gascity-unsafe-root-directory directory)
                      (unsafe-user-directory directory))))
      (if unsafe
          (report (if root?
                      "~a is not a root-owned, non-writable directory; the \
failure of ~a is not recorded"
                      "~a is not a directory; the failure of ~a is not \
recorded")
                  unsafe name)
          (let ((fd (open-fdes failure-file
                               (logior O_WRONLY O_CREAT O_TRUNC
                                       O_NOFOLLOW O_CLOEXEC)
                               #o600)))
            (chmod fd #o600)
            (let ((port (fdopen fd "w")))
              (format port "activation of ~a failed at ~a~@[ with status \
~a~]~%"
                      name (current-time) code)
              (close-port port))))))

  (catch #t
    (lambda ()
      (cond ((not success?) (record-failure))
            ((lstat-existing failure-file) (delete-file failure-file))))
    (lambda args
      (report "cannot record the activation result of ~a: ~s" name args)))
  success?)
