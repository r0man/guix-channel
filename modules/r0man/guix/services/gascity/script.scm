;;; script.scm --- helpers shared by the Gas City activation programs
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
;;; Helpers shared by the Gas City service and the activation and provision
;;; programs it generates.  Those programs cannot import
;;; `(r0man guix services gascity)', which pulls in the whole package graph,
;;; so this module depends on Guile core and SRFI-1 only.
;;;
;;; The `cities.toml' merge replaces only the `[[cities]]' entries and keeps
;;; every other section verbatim, because `gc' stores `[[rigs]]' and
;;; `[[pending_city_requests]]' in the same file.  The merge into Dolt's
;;; `config_global.json' needs guile-json, so it lives in
;;; `(r0man guix services gascity dolt-config)', which only the activation
;;; program imports: this module is also loaded on the host side.
;;;
;;; The reload and import helpers never fail their caller: the generated
;;; files are correct on disk either way, and `gc' applies them on its next
;;; reload or start.

(define-module (r0man guix services gascity script)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:export (gascity-toml-quote-string
            gascity-cities-toml-entries
            gascity-cities-toml-merge
            gascity-write-file-atomically
            gascity-install-file
            gascity-user-logger
            gascity-relative-file-name?
            gascity-environment-variable-name?
            gascity-parse-env-file
            gascity-gc-init-supports?
            gascity-add-builtin-imports
            gascity-soft-reload
            gascity-sync-packs))


;;;
;;; Small helpers of the generated programs.
;;;

(define (gascity-user-logger user)
  "Return a `format'-style procedure that writes a line prefixed with
`gascity[USER]: ' to the current error port."
  (lambda (fmt . args)
    (apply format (current-error-port)
           (string-append "gascity[" user "]: " fmt "~%")
           args)))

(define (gascity-relative-file-name? name)
  "Return true when NAME is a non-empty relative file name whose components
are neither empty, `.' nor `..', so it cannot escape the directory it is
resolved against."
  (and (string? name)
       (not (string-null? name))
       (not (string-prefix? "/" name))
       (every (lambda (component)
                (not (member component '("" "." ".."))))
              (string-split name #\/))))

(define (gascity-environment-variable-name? name)
  "Return #t when NAME is a shell identifier: an ASCII letter or `_' followed
by ASCII letters, digits and `_'."
  (define (start? character)
    (or (char=? character #\_)
        (and (char>=? character #\a) (char<=? character #\z))
        (and (char>=? character #\A) (char<=? character #\Z))))
  (define (rest? character)
    (or (start? character)
        (and (char>=? character #\0) (char<=? character #\9))))
  (and (string? name)
       (not (string-null? name))
       (start? (string-ref name 0))
       (string-every rest? name)))


;;;
;;; Dotenv secrets files.
;;;
;;; `gc' parses an EnvironmentFile / docker --env-file subset.  Errors name
;;; only line numbers and valid identifier keys, never line contents,
;;; values or invalid keys, because the input holds secrets.
;;;

(define (gascity-env-unquote-value value)
  "Strip one layer of matching surrounding single or double quotes from
VALUE; otherwise return VALUE unchanged."
  (let ((length (string-length value)))
    (if (and (>= length 2)
             (let ((first (string-ref value 0))
                   (last (string-ref value (- length 1))))
               (and (or (char=? first #\")
                        (char=? first #\'))
                    (char=? first last))))
        (substring value 1 (- length 1))
        value)))

(define (gascity-env-unclosed-quote value)
  "Return the quote character opening VALUE when it does not appear again in
VALUE, #f otherwise.  Such a value continues past the end of its line."
  (and (not (string-null? value))
       (let ((quote (string-ref value 0)))
         (and (or (char=? quote #\")
                  (char=? quote #\'))
              (not (string-index (substring value 1) quote))
              quote))))

(define (gascity-env-quote-count string quote)
  "Return the number of occurrences of QUOTE in STRING."
  (let loop ((index 0)
             (count 0))
    (if (= index (string-length string))
        count
        (loop (1+ index)
              (if (char=? (string-ref string index) quote)
                  (1+ count)
                  count)))))

(define (gascity-env-multiline-quote-end lines from quote)
  "Return the index of the first line at or after FROM whose trimmed text
ends with QUOTE and holds an odd number of QUOTE, or #f if no line does."
  (let ((count (vector-length lines)))
    (let loop ((index from))
      (if (>= index count)
          #f
          (let* ((line (string-trim-both (vector-ref lines index)))
                 (length (string-length line)))
            (if (and (> length 0)
                     (char=? (string-ref line (- length 1)) quote)
                     (odd? (gascity-env-quote-count line quote)))
                index
                (loop (1+ index))))))))

(define (gascity-env-set entries key value)
  "Return ENTRIES with KEY bound to VALUE, replacing any previous binding."
  (append (filter (lambda (entry)
                    (not (string=? (car entry) key)))
                  entries)
          (list (cons key value))))

(define (gascity-env-assignment line)
  "Split LINE, a trimmed non-comment dotenv line, into an identifier key and
a trimmed raw value.  Return three values KEY, VALUE and REASON; REASON is
#f on success, otherwise a message that names no text from LINE."
  (let* ((line (if (string-prefix? "export " line)
                   (substring line 7)
                   line))
         (equals (string-index line #\=)))
    (if (not equals)
        (values #f #f "missing '='")
        (let ((key (string-trim-both (substring line 0 equals)))
              (value (string-trim-both (substring line (1+ equals)))))
          (cond
           ((string-null? key)
            (values #f #f "empty key"))
           ((not (gascity-environment-variable-name? key))
            (values #f #f "invalid key"))
           (else
            (values key value #f)))))))

(define (gascity-parse-env-file content)
  "Parse CONTENT, the text of a dotenv secrets file, into two values: an alist
of (KEY . VALUE) entries with the last duplicate key winning, and a list of
error strings.  The accepted format mirrors `gc': one KEY=VALUE assignment
per line, blank lines and comments ignored, an optional exact `export '
prefix, surrounding whitespace trimmed, one layer of matching quotes removed
from a fully quoted value, and values otherwise literal (no interpolation,
no inline-comment stripping).  A quote opened on a line without a matching
quote on that line starts an unsupported multi-line value: the block through
the closing line is skipped and reported once.  Malformed lines and skipped
blocks are reported by line number, and identifier key where one is valid,
never by value or raw line content; other entries survive."
  (let* ((lines (string-split (or content "") #\newline))
         (vector (list->vector lines))
         (count (vector-length vector)))
    (let loop ((index 0)
               (entries '())
               (errors '()))
      (if (>= index count)
          (values entries (reverse errors))
          (let* ((line-number (1+ index))
                 (line (string-trim-both (vector-ref vector index))))
            (if (or (string-null? line)
                    (string-prefix? "#" line))
                (loop (1+ index) entries errors)
                (call-with-values
                    (lambda () (gascity-env-assignment line))
                  (lambda (key value reason)
                    (if reason
                        (loop (1+ index)
                              entries
                              (cons (format #f "line ~a: ~a"
                                            line-number reason)
                                    errors))
                        (let ((quote (gascity-env-unclosed-quote value)))
                          (if quote
                              (let ((end (gascity-env-multiline-quote-end
                                          vector (1+ index) quote)))
                                (if end
                                    (loop (1+ end)
                                          entries
                                          (cons (format #f "lines ~a-~a: \
multi-line quoted value for ~s is not supported; skipped"
                                                        line-number (1+ end) key)
                                                errors))
                                    (loop (1+ index)
                                          entries
                                          (cons (format #f "line ~a: \
unterminated quote in value for ~s; skipped"
                                                        line-number key)
                                                errors))))
                              (loop (1+ index)
                                    (gascity-env-set
                                     entries key
                                     (gascity-env-unquote-value value))
                                    errors))))))))))))


;;;
;;; `cities.toml' read-merge-write.
;;;

(define (gascity-toml-table-header line)
  "Return (KIND . KEY) when LINE is a table header, #f otherwise.  KIND is
`table' for `[KEY]' and `array' for `[[KEY]]'."
  (let ((line (string-trim-both line)))
    (cond
     ((string-prefix? "[[" line)
      (let ((end (string-index line #\])))
        (and end (> end 2)
             (cons 'array (string-trim-both (substring line 2 end))))))
     ((string-prefix? "[" line)
      (let ((end (string-index line #\])))
        (and end (> end 1)
             (cons 'table (string-trim-both (substring line 1 end))))))
     (else #f))))

(define (gascity-toml-sections text)
  "Return the sections of TEXT as a list of (HEADER . LINES): each HEADER is
(KIND . KEY) or #f for the preamble, and LINES are the raw lines of the
section, in order."
  (let loop ((lines (string-split (or text "") #\newline))
             (header #f)
             (current '())
             (sections '()))
    (if (null? lines)
        (reverse
         (if (or header (pair? current))
             (cons (cons header (reverse current)) sections)
             sections))
        (let* ((line (car lines))
               (found (gascity-toml-table-header line)))
          (if found
              (loop (cdr lines) found (list line)
                    (if (pair? current)
                        (cons (cons header (reverse current)) sections)
                        sections))
              (loop (cdr lines) header (cons line current) sections))))))

(define (gascity-toml-quote-string string)
  "Return STRING as a TOML basic string literal, quotes included."
  (call-with-output-string
   (lambda (port)
     (write-char #\" port)
     (string-for-each
      (lambda (character)
        (case character
          ((#\") (display "\\\"" port))
          ((#\\) (display "\\\\" port))
          ((#\newline) (display "\\n" port))
          ((#\return) (display "\\r" port))
          ((#\tab) (display "\\t" port))
          (else (write-char character port))))
      string)
     (write-char #\" port))))

(define (gascity-toml-string-value line key)
  "Return the string LINE assigns to the bare KEY, or #f when it does not."
  (let ((equals (string-index line #\=)))
    (and equals
         (string=? key (string-trim-both (substring line 0 equals)))
         (let ((value (string-trim-both (substring line (1+ equals)))))
           (cond
            ((string-prefix? "\"" value)
             ;; The escapes `gc' writes are Guile's too.
             (false-if-exception (call-with-input-string value read)))
            ((string-prefix? "'" value)
             (let ((end (string-index value #\' 1)))
               (and end (substring value 1 end))))
            (else #f))))))

(define (gascity-cities-toml-entries text)
  "Return the `[[cities]]' entries of TEXT, the contents of `cities.toml', as
a list of (PATH . NAME) pairs; NAME is #f for an entry without one."
  (define (value lines key)
    (any (lambda (line) (gascity-toml-string-value line key)) lines))

  (filter-map (lambda (section)
                (and (equal? (car section) (cons 'array "cities"))
                     (let ((path (value (cdr section) "path")))
                       (and path
                            (cons path (value (cdr section) "name"))))))
              (gascity-toml-sections text)))

(define (gascity-cities->toml-lines cities)
  "Return the lines of the `[[cities]]' blocks for CITIES, a list of
(PATH . NAME) pairs, NAME being a string, `unset' or #f."
  (append-map
   (lambda (city)
     (let ((path (car city))
           (name (cdr city)))
       (append
        (list "[[cities]]"
              (string-append "path = " (gascity-toml-quote-string path)))
        (if (and (string? name) (not (string-null? name)))
            (list (string-append "name = " (gascity-toml-quote-string name)))
            '()))))
   cities))

(define (gascity-strip-leading-blank-lines lines)
  "Return LINES without the blank lines that precede the first non-blank
line."
  (cond ((null? lines) '())
        ((string-null? (car lines))
         (gascity-strip-leading-blank-lines (cdr lines)))
        (else lines)))

(define (gascity-trim-blank-lines lines)
  "Return LINES without the blank lines that precede the first and follow the
last non-blank line."
  (reverse
   (gascity-strip-leading-blank-lines
    (reverse (gascity-strip-leading-blank-lines lines)))))

(define (gascity-cities-toml-merge existing cities)
  "Return new `cities.toml' text: replace the `[[cities]]' set of EXISTING (a
string, or #f for an empty file) with CITIES while preserving the raw text of
every other section, in particular `[[rigs]]' and
`[[pending_city_requests]]'."
  (let* ((sections (gascity-toml-sections (or existing "")))
         (kept (filter (lambda (section)
                         (not (equal? (car section)
                                      (cons 'array "cities"))))
                       sections))
         (body (gascity-trim-blank-lines (append-map cdr kept)))
         (cities-lines (gascity-cities->toml-lines cities)))
    (cond
     ((and (null? body) (null? cities-lines)) "")
     ((null? cities-lines)
      (string-append (string-join body "\n") "\n"))
     (else
      (string-append
       (string-join (if (null? body)
                        cities-lines
                        (append body (list "") cities-lines))
                    "\n")
       "\n")))))


;;;
;;; Writing files.
;;;

(define (gascity-write-file-atomically file content mode)
  "Write CONTENT, a string, to FILE as UTF-8 with the permission bits MODE.
The text goes to a freshly created temporary file in the same directory,
which is synced and renamed over FILE, so FILE always holds either its old
contents or CONTENT."
  (let* ((template (string-append file ".XXXXXX"))
         (port (mkstemp! template)))
    (catch #t
      (lambda ()
        (set-port-encoding! port "UTF-8")
        (chmod port mode)
        (display content port)
        (force-output port)
        (fsync port)
        (close-port port)
        (rename-file template file)
        ;; Make the rename itself durable.
        (false-if-exception
         (let ((directory (open-fdes (dirname file) O_RDONLY)))
           (fsync directory)
           (close-fdes directory))))
      (lambda args
        (false-if-exception (close-port port))
        (false-if-exception (delete-file template))
        (apply throw args)))))

(define (gascity-install-file file content mode)
  "Make FILE hold CONTENT, a string, with the permission bits MODE.  FILE is
rewritten atomically only when its contents differ; otherwise only its mode
is set.  Return #t when FILE was written, #f otherwise."
  (if (and (file-exists? file)
           (string=? content
                    (call-with-input-file file get-string-all
                      #:encoding "UTF-8")))
      (begin
        (chmod file mode)
        #f)
      (begin
        (gascity-write-file-atomically file content mode)
        #t)))


;;;
;;; Bringing a running city up to date.
;;;

(define (gascity-gc-init-supports? gc flag)
  "Return true when `GC init --help' mentions the option FLAG (a string such
as \"--adopt-store\"), so that options newer than GC can be left out."
  (let* ((pipe (open-pipe* OPEN_READ gc "init" "--help"))
         (help (get-string-all pipe)))
    (close-pipe pipe)
    (and (string-contains help flag) #t)))

(define (gascity-add-builtin-imports gc directory log)
  "Add the imports of gc's builtin packs that the pack.toml of the city in
DIRECTORY lacks, as `gc init' does, from the copy GC ships.  Return true on
success."
  (or (zero? (system* gc "doctor" "--fix" "--check" "builtin-pack-imports"
                      "--city" directory))
      (begin
        (log "gc doctor could not add the builtin pack imports of ~a; run \
`gc doctor --fix' there" directory)
        #f)))

(define (gascity-sync-packs gc directory log)
  "Make the installed imports of the city in DIRECTORY match its declaration:
run `gc import install' when `gc import check' reports drift.  Return true
when the imports are in sync."
  (or (zero? (system* gc "import" "check" "--city" directory))
      (begin
        (log "imports of ~a differ from the declaration; running gc \
import install" directory)
        (or (zero? (system* gc "import" "install" "--city" directory))
            (begin
              (log "gc import install failed for ~a; the city keeps its \
previous configuration until the next attempt" directory)
              #f)))))

(define (gascity-soft-reload gc directory log)
  "Ask the controller of the city in DIRECTORY to reload its configuration
and to accept the config drift of its open sessions instead of draining them.
Return true when the controller accepted the request."
  ;; `--async' returns once the controller accepted the request (gc refuses
  ;; it together with `--timeout').
  (or (zero? (system* gc "reload" "--soft" "--async" directory))
      (begin
        (log "gc reload --soft of ~a did not complete (no running \
controller?); it picks the change up when it next loads" directory)
        #f)))
