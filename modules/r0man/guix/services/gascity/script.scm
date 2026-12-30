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
  #:use-module (ice-9 iconv)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (rnrs bytevectors)
  #:export (gascity-toml-quote-string
            gascity-cities-toml-entries
            gascity-cities-toml-merge
            gascity-write-file-atomically
            gascity-install-file
            gascity-user-logger
            gascity-relative-file-name?
            gascity-environment-variable-name?
            gascity-parse-env-file
            gascity-env-file-errors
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
;;; The parser implements a strict, non-shell dotenv grammar.  It never
;;; evaluates shell syntax, never expands variables or backticks and never
;;; echoes values in diagnostics.  A file is used only when it has the
;;; expected regular-file type, owner and mode and parses without errors.
;;;

(define %gascity-env-max-bytes 65536)
(define %gascity-env-max-lines 4096)
(define %gascity-env-max-key-length 128)

(define (gascity-env-char-hazardous? character)
  "Return true when CHARACTER is a shell metacharacter forbidden in bare or
quoted dotenv values."
  (memv character '(#\$ #\` #\; #\& #\| #\< #\> #\( #\) #\{ #\}
                    #\* #\? #\! #\~ #\[ #\])))

(define (gascity-env-safe-escape? quote-char character)
  "Return the replacement string for CHARACTER escaped inside a value quoted
with QUOTE, or #f when the escape is not in the frozen escape list."
  (cond
   ((char=? quote-char #\")
    (case character
      ((#\\) "\\")
      ((#\") "\"")
      ((#\n) "\n")
      ((#\t) "\t")
      ((#\r) "\r")
      (else #f)))
   ((char=? quote-char #\')
    (case character
      ((#\\) "\\")
      ((#\') "'")
      (else #f)))
   (else #f)))

(define (gascity-env-parse-quoted value)
  "Parse VALUE, a non-empty string starting with a single or double quote.
Return two values: the decoded string, or #f, and an error reason string or
#f."
  (let ((quote-char (string-ref value 0))
        (length (string-length value)))
    (if (not (or (char=? quote-char #\") (char=? quote-char #\')))
        (values #f "malformed line")
        (let loop ((index 1)
                   (chars '()))
          (if (>= index length)
              (values #f "unterminated quote in value")
              (let ((character (string-ref value index)))
                (cond
                 ((char=? character quote-char)
                  (if (= index (1- length))
                      (values (list->string (reverse chars)) #f)
                      (values #f "unexpected text after closing quote")))
                 ((char=? character #\\)
                  (if (>= (1+ index) length)
                      (values #f "unterminated escape in value")
                      (let ((escaped (string-ref value (1+ index))))
                        (if (and (char=? quote-char #\')
                                 (char=? escaped #\'))
                            (loop (+ index 2)
                                  (cons #\' chars))
                            (let ((replacement
                                   (gascity-env-safe-escape? quote-char escaped)))
                              (if replacement
                                  (loop (+ index 2)
                                        (append (reverse (string->list replacement))
                                                chars))
                                  (values #f "unknown escape sequence")))))))
                 ((and (char=? character #\$)
                       (< (1+ index) length)
                       (memv (string-ref value (1+ index)) '(#\( #\{)))
                  (values #f "hazardous input"))
                 ((char=? character #\`)
                  (values #f "hazardous input"))
                 (else
                  (loop (1+ index) (cons character chars))))))))))

(define (gascity-env-parse-bare value)
  "Parse VALUE, a bare dotenv value.  Return two values: the value, or #f,
and an error reason string or #f."
  (cond
   ((string-null? value) (values "" #f))
   ((string-any char-whitespace? value)
    (values #f "bare value must not contain whitespace"))
   ((string-any gascity-env-char-hazardous? value)
    (values #f "hazardous input"))
   ((string-any (lambda (c) (memv c '(#\" #\'))) value)
    (values #f "malformed value"))
   (else (values value #f))))

(define (gascity-env-parse-value value)
  "Parse VALUE as a dotenv value (bare, single-quoted or double-quoted).
Return two values: the decoded value, or #f, and an error reason string or
#f."
  (cond
   ((string-null? value) (values "" #f))
   ((or (char=? (string-ref value 0) #\")
        (char=? (string-ref value 0) #\'))
    (gascity-env-parse-quoted value))
   (else (gascity-env-parse-bare value))))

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
           ((> (string-length key) %gascity-env-max-key-length)
            (values #f #f "key too long"))
           ((not (gascity-environment-variable-name? key))
            (values #f #f "invalid key"))
           (else
            (values key value #f)))))))

(define (gascity-parse-env-file content)
  "Parse CONTENT, the text of a dotenv secrets file, into two values: an alist
of (KEY . VALUE) entries and a list of error strings.  The grammar is strict
and non-shell:
  - blank lines, `#` comments and an optional exact `export ' prefix;
  - KEY=VALUE with KEY an ASCII identifier of at most 128 characters;
  - bare values contain no whitespace or shell metacharacters;
  - single-quoted values are literal except `\\\\` and `\\'`;
  - double-quoted values support `\\\\`, `\\\"`, `\\n`, `\\t` and `\\r`;
  - duplicate keys, multiline quotes, unknown escapes and hazardous
    `$(...)`, `${...}` or backtick forms are rejected;
  - CRLF is accepted and a leading UTF-8 BOM is stripped;
  - files are limited to 65536 bytes, 4096 lines and 128-character keys.
Values are never expanded, sourced or echoed in errors; errors name only a
line number and a fixed reason."
  (define (bom-stripped text)
    (if (and (> (string-length text) 0)
             (char=? (string-ref text 0) #\xFEFF))
        (substring text 1)
        text))
  (define (content-bytes text)
    (bytevector-length (string->utf8 text)))
  (let ((text (bom-stripped (or content ""))))
    (if (> (content-bytes text) %gascity-env-max-bytes)
        (values '() (list (format #f "file too large: ~a bytes (maximum ~a)"
                                  (content-bytes text)
                                  %gascity-env-max-bytes)))
        (let* ((lines (string-split text #\newline))
               (count (length lines)))
          (if (> count %gascity-env-max-lines)
              (values '() (list (format #f "file has too many lines: ~a \
(maximum ~a)"
                                        count %gascity-env-max-lines)))
              (let loop ((index 0)
                         (entries '())
                         (errors '())
                         (seen '()))
                (if (>= index count)
                    (values entries (reverse errors))
                    (let* ((line-number (1+ index))
                           (line (string-trim-both (list-ref lines index))))
                      (if (or (string-null? line)
                              (string-prefix? "#" line))
                          (loop (1+ index) entries errors seen)
                          (call-with-values
                              (lambda () (gascity-env-assignment line))
                            (lambda (key value reason)
                              (cond
                               (reason
                                (loop (1+ index)
                                      entries
                                      (cons (format #f "line ~a: ~a"
                                                    line-number reason)
                                            errors)
                                      seen))
                               ((member key seen)
                                (loop (1+ index)
                                      entries
                                      (cons (format #f "line ~a: duplicate key ~a"
                                                    line-number key)
                                            errors)
                                      seen))
                               (else
                                (call-with-values
                                    (lambda () (gascity-env-parse-value value))
                                  (lambda (parsed parse-error)
                                    (if parse-error
                                        (loop (1+ index)
                                              entries
                                              (cons (format #f "line ~a: ~a for ~a"
                                                            line-number
                                                            parse-error
                                                            key)
                                                    errors)
                                              seen)
                                        (loop (1+ index)
                                              (gascity-env-set
                                               entries key parsed)
                                              errors
                                              (cons key seen))))))))))))))))))

(define* (gascity-env-file-errors file
                                   #:key (user #f) (group #f) (mode #o400))
  "Return the list of metadata and parse errors of the dotenv FILE.  USER and
GROUP, when given, are expected account names; MODE is the exact expected
permission bits.  The checks are fail-closed: a missing file, symlink or
non-regular file, unreadable file, wrong owner/group/mode, or any parse error
is reported.  Messages name only the file, fixed reasons and metadata; they
never include line contents or values."
  (let* ((st (false-if-exception (lstat file))))
    (cond
     ((not st)
      (list (format #f "secrets file ~a: missing file" file)))
     ((not (eq? 'regular (stat:type st)))
      (list (format #f "secrets file ~a: ~a; expected regular file"
                    file
                    (if (eq? 'symlink (stat:type st)) "symlink" "non-regular"))))
     ((not (false-if-exception (call-with-input-file file
                                  (lambda (port) #t))))
      (list (format #f "secrets file ~a: unreadable" file)))
     (else
      (let ((errors '()))
        (when user
          (let ((expected (false-if-exception
                           (passwd:uid (getpwnam user)))))
            (when expected
              (unless (= (stat:uid st) expected)
                (set! errors
                      (cons (format #f "secrets file ~a: wrong owner uid ~a; \
expected ~a"
                                    file (stat:uid st) expected)
                            errors))))))
        (when group
          (let ((expected (false-if-exception
                           (group:gid (getgrnam group)))))
            (when expected
              (unless (= (stat:gid st) expected)
                (set! errors
                      (cons (format #f "secrets file ~a: wrong group gid ~a; \
expected ~a"
                                    file (stat:gid st) expected)
                            errors))))))
        (unless (= (logand (stat:perms st) #o7777) mode)
          (set! errors
                (cons (format #f "secrets file ~a: wrong mode ~a; expected ~a"
                              file
                              (number->string (logand (stat:perms st) #o7777) 8)
                              (number->string mode 8))
                      errors)))
        (reverse errors))))))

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
