;;; fields.scm --- Gas City field conventions and TOML serializer helpers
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
;;; What a Gas City configuration record needs to turn itself into TOML: the
;;; field value predicates, the per-field serializer helpers, the
;;; `extra-config' precedence merge and the literal-secret guard.  The record
;;; modules, `(r0man guix services gascity records)' and
;;; `(r0man guix services gascity)', build on it; it does not import the
;;; package graph, so loading it is cheap.
;;;
;;; Records are plain `define-record-type*' records, and each has an explicit
;;; `->toml' procedure that returns an ordered list of TOML IR nodes for its
;;; body, built by appending the lists the helpers here return.  Declaration
;;; order is emission order.
;;;
;;; Conventions:
;;;
;;;   - a Scheme field name is the TOML key with `_' replaced by `-'; where
;;;     Gas City spells an array table in the singular (`[[agent]]',
;;;     `[[named_session]]') the record field is plural (`agents',
;;;     `named-sessions'), the TOML key is not;
;;;   - field order is the declaration order of the Go struct;
;;;   - the absent marker is the symbol `unset': an optional field defaults to
;;;     it and then emits nothing, so gc applies its own default; a field
;;;     without a default is one gc requires;
;;;   - a boolean field ends in `?', whether gc reads it as a plain boolean or
;;;     as a tri-state one.  Three fields that predate the rule keep their
;;;     names: `formula-v2' of the daemon record, and
;;;     `emits-permission-warning' and `inject-assigned-skills' of the
;;;     provider and agent records;
;;;   - strings that may embed a store path are `maybe-string-or-gexp', i.e. a
;;;     string, a gexp, or `unset' (the IR treats a gexp as a first-class TOML
;;;     value kind and splices it between the surrounding quotes);
;;;   - tri-state booleans use `unset'/`#t'/`#f'; the serializer emits nothing,
;;;     `true' or `false';
;;;   - string maps are alists `(("K" . "v") ...)' serialized as TOML inline
;;;     tables; ordered lists of strings serialize to TOML arrays.
;;;   - a nested table is a field holding another record, serialized with
;;;     `gascity-serialize-subtable'; a list of records is an array of tables
;;;     (`gascity-serialize-subtables'); an alist of `(NAME . record)' pairs
;;;     is a table of named subtables (`gascity-serialize-alist-subtables').
;;;   - a `->toml' procedure checks what gc itself rejects or misreads and
;;;     what is cheap and certain to check here (closed value sets, ranges,
;;;     durations, required values), with the validators below, so that a typo
;;;     fails when the system or home is built rather than when the city
;;;     starts.  It does not invent rules gc does not have.
;;;
;;; Code:

(define-module (r0man guix services gascity fields)
  #:use-module (ice-9 regex)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (gascity-tri-state?
            gascity-maybe-string?
            gascity-maybe-string-or-gexp?

            gascity-call-with-context
            gascity-key-description

            gascity-serialize-string
            gascity-serialize-required-string
            gascity-serialize-required-string-or-gexp
            gascity-serialize-maybe-string
            gascity-serialize-string-or-gexp
            gascity-serialize-boolean
            gascity-serialize-maybe-boolean
            gascity-serialize-tri-state
            gascity-serialize-integer
            gascity-serialize-maybe-integer
            gascity-serialize-real
            gascity-serialize-maybe-real
            gascity-serialize-list-of-strings
            gascity-serialize-string-map
            gascity-serialize-subtable
            gascity-serialize-subtables
            gascity-serialize-alist-subtables
            gascity-empty-serializer
            gascity-serialize-list-of-string-lists

            gascity-set?
            gascity-blank?
            gascity-identifier?
            gascity-name?
            gascity-dns-label?
            gascity-parse-duration
            gascity-parse-duration-with-days

            gascity-validate-required-string
            gascity-validate-enum
            gascity-validate-enum-list
            gascity-validate-integer
            gascity-validate-environment-variable-name
            gascity-validate-duration

            gascity-serialize-enum
            gascity-serialize-bounded-integer
            gascity-serialize-duration

            gascity-merge-extra-config

            gascity-secret-value?
            gascity-sanitize-and-validate))


;;;
;;; Field value conventions.
;;;

(define (gascity-tri-state? value)
  "Return #t if VALUE is a tri-state boolean: `unset', #t or #f."
  (memq value '(unset #t #f)))

(define (gascity-maybe-string? value)
  "Return #t if VALUE is a string or `unset'."
  (or (eq? value 'unset) (string? value)))

(define (gascity-maybe-string-or-gexp? value)
  "Return #t if VALUE is a string, a gexp or `unset'."
  (or (eq? value 'unset) (string? value) (gexp? value)))


;;;
;;; Serializer helpers.
;;;

;; Each helper returns an ordered list of TOML IR nodes for one field, or the
;; empty list when the field is absent.  The document builder appends the
;; lists, so declaration order stays emission order.  The gexp-valued string
;; field is the one place a gexp enters the IR: the emitter splices it between
;; the surrounding quotes (see `(r0man guix toml)').

(define (gascity-serialize-string key value)
  "Return a field node for KEY with the string VALUE.  Raise unless VALUE is a
string."
  (unless (string? value)
    (raise (formatted-message
            (G_ "gascity: field '~a' must be a string, got ~s")
            key value)))
  (list (toml-field key value)))

(define (gascity-serialize-required-string key value)
  "Return a field node for KEY with the string VALUE.  Raise unless VALUE is a
string that is not blank: the key is one gc requires."
  (unless (and (string? value)
               (not (string-null? (string-trim-both value))))
    (raise (formatted-message
            (G_ "gascity: field '~a' is required and must be a non-empty \
string, got ~s")
            key value)))
  (list (toml-field key value)))

(define (gascity-serialize-required-string-or-gexp key value)
  "Return a field node for KEY with VALUE, a string that is not blank or a
gexp.  Raise otherwise: the key is one gc requires."
  (unless (or (gexp? value)
              (and (string? value)
                   (not (string-null? (string-trim-both value)))))
    (raise (formatted-message
            (G_ "gascity: field '~a' is required and must be a non-empty \
string or a gexp, got ~s")
            key value)))
  (list (toml-field key value)))

(define (gascity-serialize-maybe-string key value)
  "Return a field node for KEY with VALUE, or nothing when VALUE is `unset'."
  (if (eq? value 'unset)
      '()
      (list (toml-field key value))))

(define (gascity-serialize-string-or-gexp key value)
  "Return a field node for KEY with VALUE, a string or a gexp, or nothing when
VALUE is `unset'."
  (cond
   ((eq? value 'unset) '())
   ((or (string? value) (gexp? value)) (list (toml-field key value)))
   (else
    (raise (formatted-message
            (G_ "gascity: field '~a' must be a string, a gexp or 'unset, \
got ~s")
            key value)))))

(define (gascity-serialize-boolean key value)
  "Return a boolean field node for KEY."
  (list (toml-field key (if value #t #f))))

(define (gascity-serialize-maybe-boolean key value)
  "Return a boolean field node for KEY, or nothing when VALUE is `unset'."
  (if (eq? value 'unset) '() (gascity-serialize-boolean key value)))

(define (gascity-serialize-tri-state key value)
  "Return a boolean field node for KEY, or nothing when VALUE is `unset'."
  (if (eq? value 'unset) '() (gascity-serialize-boolean key value)))

(define (gascity-serialize-integer key value)
  "Return an integer field node for KEY."
  (list (toml-field key value)))

(define (gascity-serialize-maybe-integer key value)
  "Return an integer field node for KEY, or nothing when VALUE is `unset'."
  (if (eq? value 'unset) '() (list (toml-field key value))))

(define (gascity-serialize-real key value)
  "Return a real field node for KEY with the number VALUE, as a TOML float: an
exact number such as 3/10 or 15 is converted.  Raise unless VALUE is a real
number."
  (unless (real? value)
    (raise (formatted-message
            (G_ "gascity: field '~a' must be a number, got ~s")
            key value)))
  (list (toml-field key (exact->inexact value))))

(define (gascity-serialize-maybe-real key value)
  "Return a real field node for KEY (see `gascity-serialize-real'), or nothing
when VALUE is `unset'."
  (if (eq? value 'unset) '() (gascity-serialize-real key value)))

(define (gascity-serialize-list-of-strings key value)
  "Return an array field node for KEY with the list VALUE, or nothing when
VALUE is `unset'."
  (if (eq? value 'unset)
      '()
      (list (toml-field key (apply toml-array value)))))

(define (gascity-serialize-string-map key value)
  "Return an inline-table field node for KEY with the alist VALUE, or nothing
when VALUE is `unset'.  Raise unless VALUE is an alist of strings (or symbols)
to strings or gexps."
  (cond
   ((eq? value 'unset) '())
   ((and (list? value)
         (every (lambda (entry)
                  (and (pair? entry)
                       (or (string? (car entry)) (symbol? (car entry)))
                       (or (string? (cdr entry)) (gexp? (cdr entry)))))
                value))
    (list (toml-field key (apply toml-inline-table value))))
   (else
    (raise (formatted-message
            (G_ "gascity: field '~a' must be an alist of strings to strings, \
such as ((\"KEY\" . \"value\")), got ~s")
            key value)))))

;; An error names the TOML key.  Where the record field the user typed is
;; spelled differently in more than `-' for `_' and a trailing `?' (the plural
;; fields of the singular array tables, mostly), it names that field too.

(define %gascity-field-names
  ;; TOML key to record field, for the keys whose field is not the key with
  ;; `_' turned into `-'.  `webhooks', the policy table of a city, is not
  ;; here: `[[webhook]]' is the field `webhooks', and saying so for the key
  ;; `webhooks' would mislead.
  '(("agent" . "agents")
    ("named_session" . "named-sessions")
    ("service" . "services")
    ("webhook" . "webhooks")
    ("rule" . "rules")
    ("check" . "checks")
    ("pr_monitor" . "pr-monitors")
    ("github_pr_monitor" . "github-pr-monitors")
    ("default_route" . "default-routes")
    ("jwt_policy" . "jwt-policies")
    ("override" . "overrides")
    ("_replace" . "replace?")))

(define (gascity-key-description key)
  "Return KEY, a TOML key, quoted for an error message, followed by the record
field that sets it when that is not simply KEY with `-' for `_'."
  (let ((field (assoc-ref %gascity-field-names key)))
    (if field
        (format #f "'~a' (record field '~a')" key field)
        (format #f "'~a'" key))))

;; The three table serializers below are what nests one record in another, so
;; they are also where an error gets its context and where a value that is
;; not the expected record is caught.

(define (gascity-call-with-context label thunk)
  "Call THUNK and return its values.  When THUNK raises one of this service's
`formatted-message' errors, raise it again with LABEL, a string that says
where in the configuration THUNK was working, inserted after the `gascity:'
prefix.  Nested calls build a path, outermost first, as in

  gascity: city 'c': rigs[0] 'app': overrides[1] 'polecat': …: field …"
  (guard (condition
          ((and (formatted-message? condition)
                (string-prefix? "gascity: "
                                (formatted-message-string condition)))
           (raise (formatted-message
                   (G_ "gascity: ~a: ~a")
                   label
                   (apply format #f
                          (string-drop (formatted-message-string condition)
                                       (string-length "gascity: "))
                          (formatted-message-arguments condition))))))
    (thunk)))

(define %gascity-identity-fields
  ;; The fields that name an element of an array of tables, most telling
  ;; first.
  '(name agent key value template event provider))

(define (gascity-element-label key index element)
  "Return the context label of ELEMENT, the element number INDEX of the array
of tables KEY: `KEY[INDEX]', followed by the quoted name of ELEMENT when it is
a record with a string in one of `%gascity-identity-fields'."
  (let ((name (and (record? element)
                   (let* ((type (record-type-descriptor element))
                          (fields (record-type-fields type)))
                     (any (lambda (field)
                            (and (memq field fields)
                                 (let ((value ((record-accessor type field)
                                               element)))
                                   (and (string? value) value))))
                          %gascity-identity-fields)))))
    (if name
        (format #f "~a[~a] '~a'" key index name)
        (format #f "~a[~a]" key index))))

(define (gascity-expected-record-type proc)
  "Return the name of the record type that PROC, a record serializer named
`gascity-…-configuration->toml', takes, as a symbol such as
`<gascity-agent-configuration>'; or #f when PROC is not named that way."
  (let* ((name (and (procedure? proc) (procedure-name proc)))
         (name (and name (symbol->string name)))
         (arrow (and name (string-contains name "-configuration->"))))
    (and arrow
         (string-prefix? "gascity-" name)
         (string->symbol
          (string-append "<"
                         (substring name 0
                                    (+ arrow (string-length "-configuration")))
                         ">")))))

(define (gascity-validate-record key value proc)
  "Raise unless VALUE is a record of the type PROC serializes (see
`gascity-expected-record-type').  KEY is the TOML key VALUE is for."
  (let ((expected (gascity-expected-record-type proc)))
    (when (and expected
               (not (and (record? value)
                         (eq? expected
                              (record-type-name
                               (record-type-descriptor value))))))
      (raise (formatted-message
              (G_ "gascity: field ~a must be a ~a record, got ~s")
              (gascity-key-description key) expected value)))))

(define (gascity-serialize-subtable key value proc)
  "Return a `[KEY]' table node whose body is (PROC VALUE), or nothing when
VALUE is `unset' or has an empty body.  Raise when VALUE is not the record
PROC serializes; an error PROC raises gets KEY as its context."
  (if (eq? value 'unset)
      '()
      (let ((nodes (gascity-call-with-context
                    key
                    (lambda ()
                      (gascity-validate-record key value proc)
                      (proc value)))))
        (if (null? nodes) '() (list (apply toml-table key nodes))))))

(define (gascity-serialize-subtables key values proc)
  "Return a `[[KEY]]' array-of-tables node with one element per element of
VALUES, each element the body (PROC VALUE), or nothing when VALUES is `unset'
or empty.  Raise when VALUES is not a list of the records PROC serializes; an
error PROC raises gets the index and the name of the element as its context."
  (cond
   ((or (eq? values 'unset) (null? values)) '())
   ((not (list? values))
    (raise (formatted-message
            (G_ "gascity: field ~a must be a list of records, got ~s")
            (gascity-key-description key) values)))
   (else
    (list (apply toml-array-of-tables key
                 (map (lambda (value index)
                        (gascity-call-with-context
                         (gascity-element-label key index value)
                         (lambda ()
                           (gascity-validate-record key value proc)
                           (proc value))))
                      values
                      (iota (length values))))))))

(define (gascity-serialize-alist-subtables key value proc)
  "Return a `[KEY]' table node holding one `[KEY.NAME]' child table per
`(NAME . ITEM)' pair of the alist VALUE, each child the body (PROC ITEM), or
nothing when VALUE is `unset' or empty.  Raise when VALUE is not an alist of
names to the records PROC serializes; an error PROC raises gets `KEY.NAME' as
its context."
  (cond
   ((or (eq? value 'unset) (null? value)) '())
   ((not (and (list? value)
              (every (lambda (entry)
                       (and (pair? entry)
                            (or (string? (car entry)) (symbol? (car entry)))))
                     value)))
    (raise (formatted-message
            (G_ "gascity: field '~a' must be an alist of names to records, \
got ~s")
            key value)))
   ((let loop ((names (map (lambda (entry) (format #f "~a" (car entry)))
                           value)))
      (and (pair? names)
           (or (and (member (car names) (cdr names)) (car names))
               (loop (cdr names)))))
    => (lambda (name)
         (raise (formatted-message
                 (G_ "gascity: field '~a' has the name ~s more than once")
                 key name))))
   (else
    (list (apply toml-table key
                 (map (lambda (entry)
                        (gascity-call-with-context
                         (format #f "~a.~a" key (car entry))
                         (lambda ()
                           (gascity-validate-record key (cdr entry) proc)
                           (apply toml-table (car entry)
                                  (proc (cdr entry))))))
                      value))))))

(define (gascity-empty-serializer . _)
  "Return nothing; a serializer for fields that own no TOML key (a package, a
directory)."
  '())

(define (gascity-serialize-list-of-string-lists key value)
  "Return an array-of-arrays field node for KEY with VALUE, a list of lists of
strings, or nothing when VALUE is `unset'."
  (if (eq? value 'unset)
      '()
      (list (toml-field key
                        (apply toml-array
                               (map (lambda (strings)
                                      (apply toml-array strings))
                                    value))))))


;;;
;;; Value predicates.
;;;

(define (gascity-set? value)
  "Return #t unless VALUE is the absent marker `unset'."
  (not (eq? value 'unset)))

(define (gascity-blank? value)
  "Return #t if VALUE is `unset' or a string that is empty or whitespace
only, which is what gc treats as absent."
  (or (eq? value 'unset)
      (and (string? value) (string-null? (string-trim-both value)))))

(define %gascity-identifier-start
  (string->char-set
   "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_"))

(define %gascity-identifier-rest
  (char-set-union %gascity-identifier-start (string->char-set "0123456789")))

(define (gascity-identifier? value)
  "Return #t if VALUE is a string of the shape `[A-Za-z_][A-Za-z0-9_]*': the
name of an environment variable, or of an order parameter."
  (and (string? value)
       (not (string-null? value))
       (char-set-contains? %gascity-identifier-start (string-ref value 0))
       (string-every %gascity-identifier-rest value)))

(define %gascity-name-rest
  (char-set-adjoin %gascity-identifier-rest #\-))

(define (gascity-name? value)
  "Return #t if VALUE is a string of the shape `[a-zA-Z0-9][a-zA-Z0-9_-]*',
which is what gc requires of the name of an agent, a named session, a service
and a webhook: no spaces, slashes or dots."
  (and (string? value)
       (not (string-null? value))
       (not (memv (string-ref value 0) '(#\_ #\-)))
       (string-every %gascity-name-rest value)))

(define %gascity-dns-label-characters
  (string->char-set "abcdefghijklmnopqrstuvwxyz0123456789-"))

(define (gascity-dns-label? value)
  "Return #t if VALUE is a single DNS label once trimmed and lowercased, as gc
does: 1 to 63 of `a-z', `0-9' and `-', not starting or ending with `-'."
  (and (string? value)
       (let ((label (string-downcase (string-trim-both value))))
         (and (<= 1 (string-length label) 63)
              (string-every %gascity-dns-label-characters label)
              (not (string-prefix? "-" label))
              (not (string-suffix? "-" label))))))


;;;
;;; Go durations.
;;;

;; gc reads its durations with Go's `time.ParseDuration': an optional sign and
;; one or more decimal numbers, each with a unit, as in "30s", "1h30m" or
;; "1.5h"; the bare "0" is the one number without a unit.  There is no day
;; unit, so "2d" does not parse, except in the fields gc reads with its own
;; `parseConfigDurationWithDays' (see `gascity-parse-duration-with-days').

(define %gascity-duration-units
  ;; Unit name to nanoseconds.  Go accepts both U+00B5 and U+03BC for micro.
  `(("ns" . 1)
    ("us" . 1000)
    ("\u00b5s" . 1000)
    ("\u03bcs" . 1000)
    ("ms" . 1000000)
    ("s" . 1000000000)
    ("m" . ,(* 60 1000000000))
    ("h" . ,(* 3600 1000000000))))

(define (gascity-digit? character)
  (and (char>=? character #\0) (char<=? character #\9)))

(define %gascity-duration-maximum
  ;; The largest `time.Duration': 2^63 - 1 nanoseconds, about 292 years.
  (- (expt 2 63) 1))

(define (gascity-parse-duration text)
  "Return the number of nanoseconds that TEXT denotes as a Go duration, as
`time.ParseDuration' reads it, or #f when it is not one or does not fit a
`time.Duration' (a signed 64-bit count of nanoseconds)."
  (define end
    (if (string? text) (string-length text) 0))
  (define (digits-end start)
    (let loop ((index start))
      (if (and (< index end) (gascity-digit? (string-ref text index)))
          (loop (+ index 1))
          index)))
  (define (terms start total)
    ;; Parse `NUMBER UNIT' terms from START on.
    (if (= start end)
        total
        (let* ((whole-end (digits-end start))
               (dot? (and (< whole-end end)
                          (char=? (string-ref text whole-end) #\.)))
               (fraction-start (if dot? (+ whole-end 1) whole-end))
               (fraction-end (if dot? (digits-end fraction-start) whole-end))
               (unit-end (let loop ((index fraction-end))
                           (if (and (< index end)
                                    (let ((character (string-ref text index)))
                                      (not (or (char=? character #\.)
                                               (gascity-digit? character)))))
                               (loop (+ index 1))
                               index)))
               (unit (assoc-ref %gascity-duration-units
                                (substring text fraction-end unit-end))))
          (and (or (> whole-end start) (> fraction-end fraction-start))
               unit
               (let ((whole (if (> whole-end start)
                                (string->number
                                 (substring text start whole-end))
                                0))
                     (fraction (if (> fraction-end fraction-start)
                                   (/ (string->number
                                       (substring text fraction-start
                                                  fraction-end))
                                      (expt 10 (- fraction-end fraction-start)))
                                   0)))
                 ;; Go keeps whole nanoseconds: what is left of the
                 ;; fraction is dropped, so "0.0000000001ns" is 0.
                 (terms unit-end
                        (+ total
                           (* unit whole)
                           (truncate (* unit fraction)))))))))
  (and (string? text)
       (not (string-null? text))
       (let* ((sign (case (string-ref text 0)
                      ((#\-) -1)
                      ((#\+) 1)
                      (else #f)))
              (start (if sign 1 0)))
         (cond
          ((= start end) #f)
          ((string=? (substring text start) "0") 0)
          (else
           (let ((total (terms start 0)))
             (and total
                  (<= total %gascity-duration-maximum)
                  (* (or sign 1) total))))))))

(define (gascity-parse-duration-with-days text)
  "Return the number of nanoseconds that TEXT denotes as gc's
`parseConfigDurationWithDays' reads it, or #f: a Go duration, or a positive
whole number of days (\"7d\"), optionally followed by a Go duration
(\"1d12h\").  Surrounding whitespace is ignored."
  (and (string? text)
       (let* ((text (string-trim-both text))
              (day (string-index text #\d)))
         (if (not day)
             (gascity-parse-duration text)
             (let ((days (substring text 0 day))
                   (rest (substring text (+ day 1))))
               (and (not (string-null? days))
                    (string-every gascity-digit? days)
                    (positive? (string->number days))
                    ;; gc's `maxConfigDurationDays'.
                    (<= (string->number days)
                        (quotient %gascity-duration-maximum
                                  (* 24 3600 1000000000)))
                    (let* ((rest (if (string-null? rest)
                                     0
                                     (gascity-parse-duration rest)))
                           (total (and rest
                                       (+ (* (string->number days)
                                             24 3600 1000000000)
                                          rest))))
                      (and total
                           (<= (abs total) %gascity-duration-maximum)
                           total))))))))


;;;
;;; Validators.
;;;

;; Each validator raises a `formatted-message' unless VALUE is acceptable, and
;; returns VALUE otherwise.  RECORD is the name of the record constructor, a
;; string or a symbol, and KEY the TOML key of the field, so the error names
;; what the user wrote: the record, the key, what is allowed and, unless it
;; could be a secret, the offending value.  `unset' is acceptable to every
;; validator but `gascity-validate-required-string'; the empty string, which
;; gc reads as unset, is acceptable wherever a string is.

(define (gascity-validate-required-string record key value)
  "Raise unless VALUE is a string that is not blank.  Return VALUE."
  (unless (and (string? value) (not (gascity-blank? value)))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' is required and must be a non-empty \
string, got ~s")
            record key value)))
  value)

(define (gascity-quoted-list strings)
  "Return STRINGS as a text of quoted, comma-separated items."
  (string-join (map (lambda (string) (format #f "~s" string)) strings) ", "))

(define* (gascity-validate-enum record key value allowed
                                #:key (allow-empty? #t))
  "Raise unless VALUE is `unset' or one of ALLOWED, a list of strings.  Return
VALUE.  The empty string is accepted too, since gc reads it as unset, unless
ALLOW-EMPTY? is #f, for the few keys where gc does not."
  (unless (or (eq? value 'unset)
              (and allow-empty? (equal? value ""))
              (member value allowed))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must be one of ~a, got ~s")
            record key (gascity-quoted-list allowed) value)))
  value)

(define (gascity-validate-enum-list record key value allowed)
  "Raise unless VALUE is `unset' or a list, without duplicates, of strings
among ALLOWED.  Return VALUE."
  (unless (eq? value 'unset)
    (unless (and (list? value)
                 (every (lambda (element) (member element allowed)) value))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be a list of values among ~a, \
got ~s")
              record key (gascity-quoted-list allowed) value)))
    (unless (= (length value) (length (delete-duplicates value)))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must not list a value twice, got ~s")
              record key value))))
  value)

(define* (gascity-validate-integer record key value
                                   #:key (minimum #f) (maximum #f))
  "Raise unless VALUE is `unset' or an exact integer that is at least MINIMUM
and at most MAXIMUM; a bound that is #f is not checked.  Return VALUE."
  (unless (or (eq? value 'unset)
              (and (exact-integer? value)
                   (or (not minimum) (>= value minimum))
                   (or (not maximum) (<= value maximum))))
    (cond
     ((and minimum maximum)
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an integer from ~a to ~a, \
got ~s")
              record key minimum maximum value)))
     (minimum
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an integer of at least ~a, \
got ~s")
              record key minimum value)))
     (maximum
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an integer of at most ~a, \
got ~s")
              record key maximum value)))
     (else
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be an integer, got ~s")
              record key value)))))
  value)

(define (gascity-validate-environment-variable-name record key value)
  "Raise unless VALUE is `unset', the empty string or the name of an
environment variable (see `gascity-identifier?').  Return VALUE.  The message
shows VALUE: a field of this kind names a variable and never holds its value,
and a literal credential is refused by `gascity-sanitize-and-validate'
anyway."
  (unless (or (eq? value 'unset)
              (equal? value "")
              (gascity-identifier? value))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must be the name of an environment \
variable, not its value, got ~s")
            record key value)))
  value)

(define* (gascity-validate-duration record key value
                                    #:key (days? #f) (off? #f) (sign 'any))
  "Raise unless VALUE is `unset', the empty string or a duration string gc
accepts for the field.  Return VALUE.  By default that is a Go duration, as
`time.ParseDuration' reads it (see `gascity-parse-duration').  With DAYS?, the
field is one gc reads with `parseConfigDurationWithDays', which also takes
whole days (\"7d\", \"1d12h\").  With OFF?, the field is one gc reads with
`ParseSleepAfterIdle', which also takes \"off\".  SIGN is `any',
`non-negative' or `positive', for the fields where gc rejects the rest."
  (define trimmed
    (and (string? value) (string-trim-both value)))
  (define nanoseconds
    (cond
     ((not (string? value)) #f)
     (days? (gascity-parse-duration-with-days value))
     ;; `ParseSleepAfterIdle' trims; `time.ParseDuration' alone does not.
     (off? (if (string-ci=? trimmed "off")
               'off
               (gascity-parse-duration trimmed)))
     (else (gascity-parse-duration value))))
  (unless (or (eq? value 'unset) (equal? value ""))
    (unless nanoseconds
      (cond
       (days?
        (raise (formatted-message
                (G_ "gascity: ~a: field '~a' must be a Go duration such as \
\"30s\", \"5m\" or \"1h30m\", or one with whole days such as \"7d\", got ~s")
                record key value)))
       (off?
        (raise (formatted-message
                (G_ "gascity: ~a: field '~a' must be a Go duration such as \
\"30s\", \"5m\" or \"1h30m\", or \"off\", got ~s")
                record key value)))
       (else
        (raise (formatted-message
                (G_ "gascity: ~a: field '~a' must be a Go duration such as \
\"30s\", \"5m\" or \"1h30m\" (there is no day unit), got ~s")
                record key value)))))
    (when (number? nanoseconds)
      (case sign
        ((non-negative)
         (when (negative? nanoseconds)
           (raise (formatted-message
                   (G_ "gascity: ~a: field '~a' must not be a negative \
duration, got ~s")
                   record key value))))
        ((positive)
         (unless (positive? nanoseconds)
           (raise (formatted-message
                   (G_ "gascity: ~a: field '~a' must be a positive duration, \
got ~s")
                   record key value)))))))
  value)


;;;
;;; Validating serializers.
;;;

;; Like the serializer helpers above, each returns the ordered list of TOML
;; nodes of one field; like the validators, each takes the RECORD name first
;; and raises on a value gc does not accept.

(define (gascity-serialize-enum record key value allowed . options)
  "Return a field node for KEY with the string VALUE, or nothing when VALUE is
`unset'.  Raise unless VALUE is one of ALLOWED; OPTIONS are the keyword
arguments of `gascity-validate-enum'."
  (gascity-serialize-maybe-string
   key (apply gascity-validate-enum record key value allowed options)))

(define (gascity-serialize-bounded-integer record key value minimum maximum)
  "Return a field node for KEY with the integer VALUE, or nothing when VALUE
is `unset'.  Raise unless VALUE is an exact integer from MINIMUM to MAXIMUM,
either of which may be #f (see `gascity-validate-integer')."
  (gascity-serialize-maybe-integer
   key (gascity-validate-integer record key value
                                 #:minimum minimum #:maximum maximum)))

(define (gascity-serialize-duration record key value . options)
  "Return a field node for KEY with the duration string VALUE, or nothing when
VALUE is `unset'.  Raise unless gc accepts VALUE for the field; OPTIONS are
the keyword arguments of `gascity-validate-duration'."
  (gascity-serialize-maybe-string
   key (apply gascity-validate-duration record key value options)))


;;;
;;; The escape-hatch precedence merge.
;;;

;; The merge is an explicit, pure pre-emission pass over the generated node
;; tree.  It produces a clean tree; the emitter never learns about escape
;; hatches and always rejects duplicate keys.

(define (gascity-node-key node)
  "Return the TOML key of NODE, a field, table or array-of-tables node."
  (cond
   ((toml-field? node) (toml-field-key node))
   ((toml-table? node) (toml-table-key node))
   ((toml-array-of-tables? node) (toml-array-of-tables-key node))
   (else
    (raise (formatted-message (G_ "gascity: not a TOML node: ~s") node)))))

(define (gascity-duplicate-keys nodes)
  "Return, once each, the keys of NODES that appear more than once."
  (let loop ((nodes nodes) (seen '()) (duplicates '()))
    (if (null? nodes)
        (reverse duplicates)
        (let ((key (gascity-node-key (car nodes))))
          (loop (cdr nodes)
                (cons key seen)
                (if (and (member key seen) (not (member key duplicates)))
                    (cons key duplicates)
                    duplicates))))))

(define (gascity-merge-level base extra)
  "Return BASE, a list of TOML nodes, with EXTRA layered over it: an EXTRA field
replaces a BASE field with the same key, an EXTRA table merges recursively with
a BASE table of the same key, and any other EXTRA node replaces the BASE node
of the same key.  Raise when EXTRA declares the same key twice at one level."
  (let ((duplicates (gascity-duplicate-keys extra)))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "gascity: extra-config declares key '~a' more than once at \
the same level")
              (car duplicates)))))
  (append
   (map (lambda (node)
          (let ((match (find (lambda (candidate)
                               (equal? (gascity-node-key candidate)
                                       (gascity-node-key node)))
                             extra)))
            (cond
             ((not match) node)
             ((and (toml-table? node) (toml-table? match))
              (apply toml-table (toml-table-key node)
                     (gascity-merge-level (toml-table-nodes node)
                                          (toml-table-nodes match))))
             (else match))))
        base)
   (filter (lambda (node)
             (not (any (lambda (candidate)
                         (equal? (gascity-node-key candidate)
                                 (gascity-node-key node)))
                       base)))
           extra)))

(define (gascity-merge-extra-config nodes extra)
  "Return NODES, a generated list of TOML nodes, with EXTRA, the `extra-config'
list of TOML nodes, layered over it (see `gascity-merge-level')."
  (if (null? extra)
      nodes
      (gascity-merge-level nodes extra)))


;;;
;;; The literal-secret guard.
;;;

;; No field may hold a literal secret: a secret is named by an environment
;; variable or written as a `$VAR' reference that the supervisor resolves from
;; its secrets file.  The guard is the safety net behind that rule.  It
;; refuses, anywhere in a document:
;;
;;   - a token of a known credential family (Anthropic, GitHub, Slack, GitLab,
;;     Google API keys, AWS access key IDs), recognized as a token: at the
;;     start of a word and followed by what such a token consists of;
;;   - a URL with a password in its userinfo (`https://user:secret@host');
;;   - a PEM private key block;
;;
;; and, only where a credential is what the value is for (the keys of
;; `%gascity-credential-keys', and environment variables whose name says so),
;; a long opaque token.  Elsewhere a long string is just a long string: a
;; branch name, a model identifier, a digest, a path.

(define %gascity-secret-token-rx
  ;; A known credential, at a word boundary.  The lengths are lower bounds of
  ;; what the issuers hand out, so that `task-ant-colony' or `weighs_in' is
  ;; not one.
  (make-regexp
   (string-append
    "(^|[]=:,;/@\"'(){}<>[:space:][])"
    "(sk-ant-[A-Za-z0-9_-]{20,}"
    "|gh[pousr]_[A-Za-z0-9]{30,}"
    "|github_pat_[A-Za-z0-9_]{22,}"
    "|xox[bpars]-[A-Za-z0-9-]{10,}"
    "|glpat-[A-Za-z0-9_-]{20,}"
    "|AIza[A-Za-z0-9_-]{35}"
    "|AKIA[A-Z0-9]{16})")))

(define %gascity-url-userinfo-rx
  ;; `scheme://user:password@'; sub-match 1 is the password.
  (make-regexp
   "[A-Za-z][A-Za-z0-9+.-]*://[^/@:[:space:]]+:([^/@[:space:]]+)@"))

(define %gascity-private-key-rx
  (make-regexp "-----BEGIN [A-Z0-9 ]*PRIVATE KEY-----"))

(define %gascity-credential-keys
  ;; The TOML keys whose value is a credential: `api_key' and `auth_token' of
  ;; an upstream, `token' and `actor_salt' of the supervisor's events export.
  '("api_key" "auth_token" "token" "actor_salt"))

(define (gascity-credential-name? name)
  "Return #t if NAME, the name of an environment variable or a TOML key, says
that its value is a credential: one of `%gascity-credential-keys', or a name
that ends in KEY, TOKEN or SECRET or contains PASSWORD.  A name that ends in
`_ENV' or `_FILE' holds a reference, not the credential."
  (let ((name (string-upcase
               (if (symbol? name) (symbol->string name) name))))
    (and (not (string-suffix? "_ENV" name))
         (not (string-suffix? "_FILE" name))
         (or (member (string-downcase name) %gascity-credential-keys)
             (string-suffix? "KEY" name)
             (string-suffix? "TOKEN" name)
             (string-suffix? "SECRET" name)
             (string-contains name "PASSWORD")))))

(define %gascity-secret-prefixes
  ;; How the tokens of the known credential families start.
  (list "sk-ant-" "ghp_" "gho_" "ghu_" "ghs_" "ghr_" "github_pat_"
        "xoxb-" "xoxp-" "xoxa-" "xoxr-" "xoxs-" "glpat-" "AIza" "AKIA"))

(define (gascity-reference? value)
  "Return #t if VALUE is a `$VAR' or `${VAR}' reference."
  (string-prefix? "$" value))

(define (gascity-opaque-token? value)
  "Return #t if VALUE looks like an opaque credential: 20 characters or more
of letters, digits and `_+=-', with both a letter and a digit, that is not
just lowercase words joined by hyphens (a model or a branch name)."
  (and (>= (string-length value) 20)
       (string-every (lambda (character)
                       (or (char-alphabetic? character)
                           (char-numeric? character)
                           (memv character '(#\_ #\+ #\- #\=))))
                     value)
       (string-any char-numeric? value)
       (string-any char-alphabetic? value)
       (not (and (string-index value #\-)
                 (string-every (lambda (character)
                                 (or (char-lower-case? character)
                                     (char-numeric? character)
                                     (char=? character #\-)))
                               value)))))

(define (gascity-secret-anywhere? value)
  "Return #t if VALUE, a string, holds a literal secret whatever it is the
value of: a known credential token, a URL password or a private key."
  (or (regexp-exec %gascity-secret-token-rx value)
      (regexp-exec %gascity-private-key-rx value)
      (let loop ((start 0))
        (let ((match (regexp-exec %gascity-url-userinfo-rx value start)))
          (and match
               (or (not (gascity-reference? (match:substring match 1)))
                   (loop (match:end match))))))
      #f))

(define (gascity-assignment value)
  "Return the name and the value of VALUE as a pair when VALUE, a string, is a
`NAME=value' or `export NAME=value' assignment or a `key = \"value\"' line of
TOML, or #f."
  (define (padding? character)
    ;; In a line of TOML the value is quoted.
    (or (char-whitespace? character)
        (char=? character #\")
        (char=? character #\')))
  (let* ((text (string-trim-both value))
         (text (if (string-prefix? "export " text)
                   (string-trim (substring text 7))
                   text))
         (equals (string-index text #\=))
         (name (and equals
                    (string-trim-both (substring text 0 equals)))))
    (and name
         (gascity-identifier? name)
         (cons name
               (string-trim-both (substring text (+ equals 1)) padding?)))))

(define* (gascity-secret-value? value #:optional (credential? #f))
  "Return #t if VALUE, a string, holds a literal secret.  A known credential
token, a URL password and a private key are one anywhere.  When CREDENTIAL? is
true, VALUE is in a position that holds a credential, and a long opaque token
is one too.  A `NAME=value' assignment (an environment-variable entry) is
judged by its NAME.  A `$VAR' reference is never a secret."
  (and (string? value)
       (let ((assignment (gascity-assignment value)))
         (or (and (gascity-secret-anywhere? value) #t)
             (let ((credential? (or credential?
                                    (and assignment
                                         (gascity-credential-name?
                                          (car assignment)))))
                   (text (string-trim-both
                          (if assignment (cdr assignment) value))))
               ;; Where a credential belongs, the start of a known token is
               ;; enough, whatever follows it.
               (and credential?
                    (not (gascity-reference? text))
                    (or (any (lambda (prefix) (string-prefix? prefix text))
                             %gascity-secret-prefixes)
                        (gascity-opaque-token? text))))))))

(define (gascity-walk-secrets thing)
  "Raise when THING contains a literal secret (see `gascity-secret-value?').
THING is a TOML node list or any value tree: a list of `KEY=value'
environment-variable strings, an alist, a text.  The value of a TOML field or
of an inline-table or alist entry is judged by its key; a multi-line text is
judged line by line; a gexp is opaque."
  (define (refuse value)
    (raise (formatted-message
            (G_ "gascity: refusing a literal secret in the configuration \
(~a...); write a $VAR reference and let the supervisor resolve it from the \
secrets-file instead")
            ;; Show enough to find it, not enough to leak it.
            (substring value 0 (min 12 (string-length value))))))
  (define (walk thing credential?)
    (cond
     ((string? thing)
      (if (string-index thing #\newline)
          (for-each (lambda (line) (walk line credential?))
                    (string-split thing #\newline))
          (when (gascity-secret-value? thing credential?)
            (refuse thing))))
     ((gexp? thing) #t)
     ((toml-field? thing)
      (let ((key (toml-field-key thing))
            (value (toml-field-value thing)))
        (walk value (and (member key %gascity-credential-keys) #t))))
     ((toml-inline-table? thing)
      (for-each (lambda (pair)
                  (walk (cdr pair)
                        (and (string? (car pair))
                             (gascity-credential-name? (car pair)))))
                ;; An inline table is its tag consed onto its pairs.
                (cdr thing)))
     ((and (pair? thing)
           (string? (car thing))
           (string? (cdr thing)))
      ;; An alist entry: (NAME . VALUE).
      (walk (car thing) #f)
      (walk (cdr thing) (gascity-credential-name? (car thing))))
     ((pair? thing)
      (walk (car thing) credential?)
      (walk (cdr thing) credential?))
     (else #t)))
  (walk thing #f))

(define (gascity-sanitize-and-validate thing)
  "Raise when THING, a TOML node list or any value tree (for example a list of
`KEY=value' environment-variable strings), contains an obviously literal
secret.  Return #t otherwise.  The document builders call this before
emission."
  (gascity-walk-secrets thing)
  #t)

;;; fields.scm ends here
