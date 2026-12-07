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
;;; `[[pending_city_requests]]' in the same file.  Likewise the JSON merge
;;; sets only the requested keys of Dolt's `config_global.json' and keeps the
;;; source text of every other member (such as Dolt's server UUID).  Guile
;;; has no JSON reader and guile-json is not available to the generated
;;; programs, hence the small scanner below.
;;;
;;; The reload and import helpers never fail their caller: the generated
;;; files are correct on disk either way, and `gc' applies them on its next
;;; reload or start.

(define-module (r0man guix services gascity script)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:export (gascity-cities-toml-merge
            gascity-json-string
            gascity-json-object-merge
            gascity-install-json-object
            gascity-write-file-atomically
            gascity-install-file
            gascity-user-logger
            gascity-relative-file-name?
            gascity-environment-variable-name?
            gascity-gc-init-supports?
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
  "Return #t when NAME is a shell identifier: a letter or `_' followed by
letters, digits and `_'."
  (and (string? name)
       (not (string-null? name))
       (let ((first (string-ref name 0)))
         (and (or (char-alphabetic? first) (char=? first #\_))
              (string-every (lambda (character)
                              (or (char-alphabetic? character)
                                  (char-numeric? character)
                                  (char=? character #\_)))
                            name)))))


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

(define (gascity-cities->toml-lines cities)
  "Return the lines of the `[[cities]]' blocks for CITIES, a list of
(PATH . NAME) pairs, NAME being a string or `unset'."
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
;;; JSON object read-merge-write.
;;;

(define (gascity-json-string value)
  "Return VALUE, a string, quoted and escaped as a JSON string."
  (define (hex character)
    (string-pad (number->string (char->integer character) 16) 4 #\0))
  (string-append
   "\""
   (call-with-output-string
    (lambda (port)
      (string-for-each
       (lambda (character)
         (cond
          ((char=? character #\") (display "\\\"" port))
          ((char=? character #\\) (display "\\\\" port))
          ((char=? character #\newline) (display "\\n" port))
          ((char=? character #\return) (display "\\r" port))
          ((char=? character #\tab) (display "\\t" port))
          ((char<? character #\space)
           (display "\\u" port)
           (display (hex character) port))
          (else (display character port))))
       value)))
   "\""))

(define (gascity-json-error position message)
  (throw 'gascity-json-error message position))

(define (gascity-json-skip-whitespace text position)
  "Return the index of the first character of TEXT at or after POSITION that
is not JSON whitespace."
  (let loop ((position position))
    (if (and (< position (string-length text))
             (memv (string-ref text position)
                   '(#\space #\tab #\newline #\return)))
        (loop (+ position 1))
        position)))

(define (gascity-json-scan-string text start)
  "Return the index after the closing quote of the JSON string that starts at
START in TEXT."
  (let loop ((position (+ start 1)))
    (if (>= position (string-length text))
        (gascity-json-error start "unterminated string")
        (let ((character (string-ref text position)))
          (cond ((char=? character #\") (+ position 1))
                ((char=? character #\\) (loop (+ position 2)))
                ((char<? character #\space)
                 (gascity-json-error position "control character in a string"))
                (else (loop (+ position 1))))))))

(define (gascity-json-scan-members text start close scan-member)
  "Return the index after the CLOSE character of the JSON object or array
that starts at START in TEXT.  SCAN-MEMBER is called with the index of each
member and returns the index after it."
  (let ((position (gascity-json-skip-whitespace text (+ start 1))))
    (if (and (< position (string-length text))
             (char=? (string-ref text position) close))
        (+ position 1)
        (let loop ((position position))
          (let ((position (gascity-json-skip-whitespace
                           text (scan-member position))))
            (cond ((>= position (string-length text))
                   (gascity-json-error start "unterminated value"))
                  ((char=? (string-ref text position) #\,)
                   (loop (gascity-json-skip-whitespace text (+ position 1))))
                  ((char=? (string-ref text position) close)
                   (+ position 1))
                  (else
                   (gascity-json-error
                    position "expected a comma or a closing bracket"))))))))

(define (gascity-json-scan-member text position)
  "Return the index after the `\"key\": value' member of a JSON object that
starts at POSITION in TEXT."
  (unless (and (< position (string-length text))
               (char=? (string-ref text position) #\"))
    (gascity-json-error position "expected a string key"))
  (let ((colon (gascity-json-skip-whitespace
                text (gascity-json-scan-string text position))))
    (unless (and (< colon (string-length text))
                 (char=? (string-ref text colon) #\:))
      (gascity-json-error colon "expected a colon"))
    (gascity-json-scan-value
     text (gascity-json-skip-whitespace text (+ colon 1)))))

(define (gascity-json-scan-value text start)
  "Return the index after the JSON value that starts at START in TEXT."
  (when (>= start (string-length text))
    (gascity-json-error start "expected a value"))
  (let ((character (string-ref text start)))
    (cond
     ((char=? character #\") (gascity-json-scan-string text start))
     ((char=? character #\{)
      (gascity-json-scan-members text start #\}
                                 (lambda (position)
                                   (gascity-json-scan-member text position))))
     ((char=? character #\[)
      (gascity-json-scan-members text start #\]
                                 (lambda (position)
                                   (gascity-json-scan-value text position))))
     (else
      (let* ((end (or (string-index text
                                    (lambda (character)
                                      (memv character
                                            '(#\, #\} #\] #\space #\tab
                                              #\newline #\return)))
                                    start)
                      (string-length text)))
             (literal (substring text start end)))
        (unless (or (member literal '("true" "false" "null"))
                    (and (string-every
                          (lambda (character)
                            (or (char-numeric? character)
                                (memv character '(#\- #\+ #\. #\e #\E))))
                          literal)
                         (string->number literal)))
          (gascity-json-error start "expected a value"))
        end)))))

(define (gascity-json-decode-string text)
  "Return the string that TEXT, the source of a JSON string with its quotes,
denotes."
  (define end (- (string-length text) 1))
  (define (code-unit position)
    (or (and (<= (+ position 4) end)
             (string-every (lambda (character)
                             (char-set-contains? char-set:hex-digit character))
                           text position (+ position 4))
             (string->number (substring text position (+ position 4)) 16))
        (gascity-json-error position "invalid \\u escape")))
  (call-with-output-string
   (lambda (port)
     (let loop ((position 1))
       (when (< position end)
         (let ((character (string-ref text position)))
           (if (not (char=? character #\\))
               (begin
                 (write-char character port)
                 (loop (+ position 1)))
               (let ((escape (string-ref text (+ position 1))))
                 (case escape
                   ((#\" #\\ #\/)
                    (write-char escape port)
                    (loop (+ position 2)))
                   ((#\b) (write-char #\backspace port) (loop (+ position 2)))
                   ((#\f) (write-char #\page port) (loop (+ position 2)))
                   ((#\n) (write-char #\newline port) (loop (+ position 2)))
                   ((#\r) (write-char #\return port) (loop (+ position 2)))
                   ((#\t) (write-char #\tab port) (loop (+ position 2)))
                   ((#\u)
                    (let* ((high (code-unit (+ position 2)))
                           (low (and (<= #xD800 high #xDBFF)
                                     (<= (+ position 12) end)
                                     (string=? "\\u"
                                               (substring text (+ position 6)
                                                          (+ position 8)))
                                     (code-unit (+ position 8)))))
                      (cond
                       ;; A surrogate pair is one character.
                       ((and low (<= #xDC00 low #xDFFF))
                        (write-char
                         (integer->char (+ #x10000
                                           (ash (- high #xD800) 10)
                                           (- low #xDC00)))
                         port)
                        (loop (+ position 12)))
                       ;; A surrogate without its other half is not an
                       ;; error for Go's `encoding/json', which Dolt reads
                       ;; the file with: it stands for U+FFFD.
                       ((<= #xD800 high #xDFFF)
                        (write-char #\xFFFD port)
                        (loop (+ position 6)))
                       (else
                        (write-char (integer->char high) port)
                        (loop (+ position 6))))))
                   (else
                    (gascity-json-error position "invalid escape")))))))))))

(define (gascity-json-object-members text)
  "Return the members of the JSON object TEXT as a list of (KEY RAW-KEY
RAW-VALUE): KEY is the decoded key, RAW-KEY and RAW-VALUE are the source text
of the key and of its value.  Throw `gascity-json-error' when TEXT is not
exactly one JSON object."
  (let ((start (gascity-json-skip-whitespace text 0))
        (members '()))
    (unless (and (< start (string-length text))
                 (char=? (string-ref text start) #\{))
      (gascity-json-error start "expected an object"))
    (let ((end (gascity-json-scan-members
                text start #\}
                (lambda (position)
                  (let* ((after (gascity-json-scan-member text position))
                         (key-end (gascity-json-scan-string text position))
                         (colon (gascity-json-skip-whitespace text key-end))
                         (value (gascity-json-skip-whitespace
                                 text (+ colon 1)))
                         (raw-key (substring text position key-end)))
                    (set! members
                          (cons (list (gascity-json-decode-string raw-key)
                                      raw-key
                                      (substring text value after))
                                members))
                    after)))))
      (unless (= (gascity-json-skip-whitespace text end)
                 (string-length text))
        (gascity-json-error end "text after the object"))
      (reverse members))))

(define* (gascity-json-object-merge existing updates
                                    #:key (keep-existing '()))
  "Return the text of the JSON object EXISTING (a string, or #f for a missing
file; a blank string counts as an empty object) with UPDATES, an alist of
string keys and string values, set in it.  Every other member keeps its key
and its value exactly as they are written in EXISTING, in the same order; a
new key is appended in the order of UPDATES.  A key listed in KEEP-EXISTING is
only a default: it is left alone when EXISTING gives it a value, and set when
EXISTING lacks it or holds nothing usable for it (a blank string, or a value
that is not a string).

EXISTING itself is returned when it already holds UPDATES, so a caller can
tell that there is nothing to write and a file another program wrote is not
reformatted for nothing.  Throw `gascity-json-error' when EXISTING is not a
JSON object."
  (define members
    (if (or (not existing) (string-null? (string-trim-both existing)))
        '()
        (gascity-json-object-members existing)))

  (define (present? key)
    (any (lambda (entry) (string=? key (car entry))) members))

  (define (current key)
    ;; The value KEY has for a reader that keeps the last duplicate (Go's
    ;; `encoding/json', which Dolt uses): a string, or #f when KEY is absent
    ;; or its value is not a string.
    (let ((found (find (lambda (entry) (string=? key (car entry)))
                       (reverse members))))
      (and found
           (string-prefix? "\"" (caddr found))
           (gascity-json-decode-string (caddr found)))))

  (define (valued? key)
    (let ((value (current key)))
      (and value (not (string-null? (string-trim-both value))))))

  (define effective
    ;; The updates, minus the defaults the object already overrides.
    (remove (lambda (update)
              (and (member (car update) keep-existing)
                   (valued? (car update))))
            updates))

  (define (duplicated? key)
    (> (count (lambda (entry) (string=? key (car entry))) members) 1))

  (if (and existing
           (pair? members)
           (every (lambda (update)
                    (and (equal? (current (car update)) (cdr update))
                         (not (duplicated? (car update)))))
                  effective))
      existing
      (let* ((replaced
              ;; Set the first occurrence of an updated key and drop its
              ;; duplicates, so that no reader sees a stale value.
              (let loop ((members members)
                         (seen '())
                         (result '()))
                (if (null? members)
                    (reverse result)
                    (let* ((entry (car members))
                           (update (assoc (car entry) effective)))
                      (cond
                       ((not update)
                        (loop (cdr members) seen (cons entry result)))
                       ((member (car update) seen)
                        (loop (cdr members) seen result))
                       (else
                        (loop (cdr members)
                              (cons (car update) seen)
                              (cons (list (car entry) (cadr entry)
                                          (gascity-json-string (cdr update)))
                                    result))))))))
             (added
              (filter-map (lambda (update)
                            (and (not (present? (car update)))
                                 (list (car update)
                                       (gascity-json-string (car update))
                                       (gascity-json-string (cdr update)))))
                          effective))
             (all (append replaced added)))
        (if (null? all)
            "{}\n"
            (string-append
             "{\n"
             (string-join (map (lambda (entry)
                                 (string-append "  " (cadr entry) ": "
                                                (caddr entry)))
                               all)
                          ",\n")
             "\n}\n")))))

(define (gascity-read-utf-8 file)
  "Return the contents of FILE decoded as UTF-8, or #f when they are not
valid UTF-8."
  (catch 'decoding-error
    (lambda ()
      (with-fluids ((%default-port-conversion-strategy 'error))
        (call-with-input-file file get-string-all #:encoding "UTF-8")))
    (lambda args #f)))

(define (gascity-backup-file-name file)
  "Return a file name next to FILE that does not exist yet, to move an
unparseable FILE aside."
  (let ((base (string-append file ".unparseable-"
                             (number->string (current-time)))))
    (let loop ((candidate base)
               (count 1))
      (if (false-if-exception (lstat candidate))
          (loop (string-append base "-" (number->string count)) (+ count 1))
          candidate))))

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

(define* (gascity-install-json-object file updates log
                                      #:key (keep-existing '()) (mode #o600))
  "Make the JSON object in FILE hold UPDATES (see
`gascity-json-object-merge'), preserving every other member.  FILE is
rewritten atomically with the permission bits MODE, and only when its
contents change.  The directory of FILE must exist.

Run this as the user who owns that directory, never as a more privileged
one: it follows symbolic links when reading and renames files in that
directory.

A missing or blank FILE becomes an object of UPDATES alone.  A FILE that is
not a JSON object (or not UTF-8) is renamed to `FILE.unparseable-<seconds>'
and replaced.  A FILE that is a symbolic link (to a secret, say) is never
replaced nor written through; a mismatch is only reported.  LOG is a
`format'-style procedure for these reports.

Return `unchanged', `written', `replaced' (the old FILE was moved aside) or
`skipped' (a symbolic link that does not hold UPDATES)."
  (define (merge existing)
    (gascity-json-object-merge existing updates
                               #:keep-existing keep-existing))

  (define link?
    (let ((st (false-if-exception (lstat file))))
      (and st (eq? 'symlink (stat:type st)))))

  (define exists?
    (file-exists? file))

  (define existing
    (and exists? (gascity-read-utf-8 file)))

  (define failure
    ;; Why FILE cannot be merged into, as (MESSAGE POSITION), or #f.
    #f)

  (define merged
    (catch 'gascity-json-error
      (lambda ()
        (if (and exists? (not existing))
            (gascity-json-error 0 "not valid UTF-8")
            (merge existing)))
      (lambda (key message position)
        (set! failure (list message position))
        #f)))

  (cond
   ((and existing merged (string=? existing merged))
    'unchanged)
   (link?
    (if failure
        (log "~a is a symbolic link to something that is not a JSON object \
(~a at character ~a); leaving it alone" file (car failure) (cadr failure))
        (log "~a is a symbolic link and does not hold ~a; leaving it alone: \
set ~a where the link points" file
             (string-join (map car updates) ", ")
             (if (= 1 (length updates)) "it" "them")))
    'skipped)
   (failure
    (let ((backup (gascity-backup-file-name file)))
      (rename-file file backup)
      (log "~a is not a JSON object (~a at character ~a); kept it as ~a \
and wrote a new one" file (car failure) (cadr failure) backup)
      (gascity-write-file-atomically file (merge #f) mode)
      'replaced))
   (else
    (gascity-write-file-atomically file merged mode)
    'written)))
(define (gascity-install-file file content mode)
  "Make FILE hold CONTENT, a string, with the permission bits MODE.  FILE is
rewritten atomically only when its contents differ; otherwise only its mode
is set.  Return #t when FILE was written, #f otherwise."
  (if (and (file-exists? file)
           (string=? content (call-with-input-file file get-string-all)))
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
