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
;;; What the Gas City configuration records share: the conventions of the
;;; service, the serializers `define-configuration' looks for under the
;;; `gascity-' prefix, validators, Go durations and the literal-secret guard.
;;; The serializers and the `extra-config' merge are those of
;;; `(r0man guix toml configuration)', called with these conventions.
;;;
;;; A record is declared with `define-configuration' and `(prefix gascity-)',
;;; followed by `define-gascity-record', which defines its `->toml' procedure
;;; (the ordered TOML nodes of its body, see `(r0man guix toml)') and the
;;; field types that let another record hold it:
;;;
;;;   (define-configuration gascity-foo-configuration
;;;     (name     required-string "The name.")
;;;     (interval maybe-duration "How often, a Go duration.")
;;;     (mode     maybe-string "\"a\" or \"b\"."
;;;               (serializer (gascity-enum-serializer '("a" "b"))))
;;;     (prefix gascity-))
;;;
;;;   (define-gascity-record gascity-foo-configuration
;;;     (validate validate-foo))        ;optional: rules across fields
;;;
;;; Conventions:
;;;
;;;   - a field name is the TOML key with `_' replaced by `-'; an array of
;;;     tables spelled in the singular (`[[agent]]') is a plural field
;;;     (`agents'), see `%gascity-keys';
;;;   - fields are declared, and emitted, in the order of gc's Go structs;
;;;   - an optional field has a `maybe-' type and no default: it is unset and
;;;     emits nothing, so gc applies its own default.  The symbol `unset' is
;;;     accepted for an unset value too.  A field of another type without a
;;;     default is required;
;;;   - a boolean field ends in `?', except `formula-v2',
;;;     `emits-permission-warning' and `inject-assigned-skills';
;;;   - a string that may embed a store path has a `-or-gexp' type and may
;;;     also be a gexp or a file-like object;
;;;   - a string map is an alist `(("K" . "v") ...)', emitted as an inline
;;;     table;
;;;   - a nested table is a record, a list of records is an array of tables,
;;;     and an alist of `(NAME . record)' pairs is a table of named subtables;
;;;   - a value of the wrong type is refused when the record is built; the
;;;     serializers reject what gc would reject (closed value sets, ranges,
;;;     durations, required values) so that mistakes fail when the system or
;;;     home is built rather than when the city starts.
;;;
;;; Code:

(define-module (r0man guix services gascity fields)
  #:use-module (ice-9 regex)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (r0man guix toml)
  #:use-module (r0man guix toml configuration)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:re-export (toml-unset?
               list-of-strings?
               required-string?
               maybe-string?
               string-or-gexp?
               required-string-or-gexp?
               maybe-string-or-gexp?
               maybe-boolean?
               maybe-integer?
               maybe-real?
               maybe-list-of-strings?
               list-of-strings-or-gexps?
               maybe-list-of-strings-or-gexps?
               list-of-string-lists?
               maybe-list-of-string-lists?
               string-map?
               maybe-string-map?
               toml-extra-config?
               serialize-toml-configuration)
  #:export (gascity-conventions
            %gascity-merge-strategies
            %gascity-branch-characters
            gascity-validate-default-branch
            gascity-validate-name
            gascity-validate-session-bounds
            gascity-serialize-proxied-idle-timeout
            gascity-find-duplicates
            define-gascity-record
            define-gascity-enumeration
            gascity-enum-serializer
            gascity-enum-list-serializer
            gascity-integer-serializer
            gascity-duration-serializer
            gascity-environment-variable-name-serializer
            gascity-field-serializer
            maybe-duration?
            gascity-serialize-maybe-duration
            gascity-call-with-context
            gascity-key-description

            gascity-serialize-string
            gascity-serialize-required-string
            gascity-serialize-required-string-or-gexp
            gascity-serialize-maybe-string
            gascity-serialize-string-or-gexp
            gascity-serialize-maybe-string-or-gexp
            gascity-serialize-boolean
            gascity-serialize-maybe-boolean
            gascity-serialize-integer
            gascity-serialize-maybe-integer
            gascity-serialize-real
            gascity-serialize-maybe-real
            gascity-serialize-list-of-strings
            gascity-serialize-maybe-list-of-strings
            gascity-serialize-list-of-strings-or-gexps
            gascity-serialize-maybe-list-of-strings-or-gexps
            gascity-serialize-string-map
            gascity-serialize-maybe-string-map
            gascity-serialize-maybe-list-of-string-lists
            gascity-serialize-toml-extra-config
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


            gascity-merge-extra-config

            gascity-secret-value?
            gascity-sanitize-and-validate))


;;;
;;; Serializer helpers.
;;;

;; The serializers, the error context and the `extra-config' merge are the
;; generic ones of `(r0man guix toml configuration)', called with this
;; service's conventions: its name in front of every error message, the
;; record fields behind the keys that are not spelled like them, and the
;; fields that name an element of an array of tables.

(define %gascity-keys
  ;; The TOML keys that are not the name of their record field with `_' for
  ;; `-' and without a trailing `?': an array of tables that gc spells in
  ;; the singular is a plural field.
  '((agents . "agent")
    (named-sessions . "named_session")
    (services . "service")
    (webhooks . "webhook")
    (rules . "rule")
    (checks . "check")
    (pr-monitors . "pr_monitor")
    (github-pr-monitors . "github_pr_monitor")
    (default-routes . "default_route")
    (jwt-policies . "jwt_policy")
    ((gascity-webhook-rate-limit-configuration . overrides) . "override")
    ;; The city has both the `[[webhook]]' array and the `[webhooks]' policy.
    ((gascity-city-configuration . webhook-policy) . "webhooks")
    (replace? . "_replace")))

(define gascity-conventions
  (toml-conventions
   #:name "gascity"
   #:keys %gascity-keys
   ;; Fields that name an element of an array of tables in error messages.
   #:identity-fields '(name agent key value template event provider)))

;; `gascity-serialize-string', `gascity-serialize-maybe-string', … for
;; `define-configuration' with `(prefix gascity-)', and `gascity-validate-enum',
;; `gascity-call-with-context', `gascity-merge-extra-config', …
(define-toml-serializers gascity- gascity-conventions)

(define-syntax-rule (define-gascity-record stem option ...)
  "Make STEM, a configuration defined with `define-configuration', a TOML
record of Gas City (see `define-toml-record'): define `STEM->toml' and the
field types that hold STEM records, and export them with `STEM-fields'."
  (define-toml-record stem
    (prefix gascity-)
    (conventions gascity-conventions)
    (export? #t)
    option ...))

(define-syntax-rule (define-gascity-enumeration name (value ...) option ...)
  "Define the field type NAME, a string among VALUES (see
`define-toml-enumeration')."
  (define-toml-enumeration name (value ...)
    (prefix gascity-)
    (conventions gascity-conventions)
    option ...))


;;;
;;; Value predicates.
;;;

(define (gascity-set? value)
  "Return #t unless VALUE is an absent marker: the `%unset-value' of a `maybe-'
field, or the symbol `unset'."
  (not (toml-unset? value)))

(define (gascity-blank? value)
  "Return #t if VALUE is `unset' or a string that is empty or whitespace
only, which is what gc treats as absent."
  (or (toml-unset? value)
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

;; gc parses durations with Go's `time.ParseDuration' ("30s", "1h30m",
;; "1.5h", or a bare "0"), which has no day unit; a few fields also accept
;; whole days (see `gascity-parse-duration-with-days').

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
                 ;; Like Go, truncate to whole nanoseconds.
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

;; Each validator returns VALUE or raises a `formatted-message' naming
;; RECORD (the record type name) and KEY (the TOML key).  `unset' is accepted
;; by all but `gascity-validate-required-string', and the empty string, which
;; gc reads as unset, wherever a string is.

(define (gascity-validate-required-string record key value)
  "Raise unless VALUE is a string that is not blank.  Return VALUE."
  (unless (and (string? value) (not (gascity-blank? value)))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' is required and must be a non-empty \
string, got ~s")
            record key value)))
  value)

(define (gascity-validate-environment-variable-name record key value)
  "Raise unless VALUE is `unset', the empty string or the name of an
environment variable (see `gascity-identifier?').  Return VALUE."
  (unless (or (toml-unset? value)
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
  (unless (or (toml-unset? value) (equal? value ""))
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
;;; Value sets and validators several record modules share.
;;;

;; The merge strategies `gc sling' knows; the schemas do not list them.
(define %gascity-merge-strategies
  '("direct" "mr" "local"))

(define %gascity-branch-characters
  ;; What gc accepts in a rig's `default_branch'.
  (string->char-set
   (string-append "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
                  "0123456789._/@+=-")))

(define (gascity-validate-default-branch record value)
  "Raise unless VALUE is blank or a branch name gc accepts.  gc restricts it
because the value is interpolated into prompts, formula variables and shell
commands."
  (unless (or (gascity-blank? value)
              (and (string? value)
                   (string-every %gascity-branch-characters value)))
    (raise (formatted-message
            (G_ "gascity: ~a: field 'default_branch' may only contain \
[A-Za-z0-9._/@+=-], got ~s")
            record value))))

(define (gascity-validate-name record key value)
  "Raise unless VALUE is `unset', the empty string or a name gc accepts for an
agent or a named session (see `gascity-name?').  Return VALUE."
  (unless (or (toml-unset? value) (equal? value "") (gascity-name? value))
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must match [a-zA-Z0-9][a-zA-Z0-9_-]* \
(no spaces, slashes or dots), got ~s")
            record key value)))
  value)

(define (gascity-validate-session-bounds record minimum maximum)
  "Raise when MINIMUM, a `min_active_sessions', exceeds MAXIMUM, a
`max_active_sessions' that is not -1 (unlimited)."
  (when (and (exact-integer? maximum)
             (exact-integer? minimum)
             (>= maximum 0)
             (> minimum maximum))
    (raise (formatted-message
            (G_ "gascity: ~a: field 'min_active_sessions' (~a) must not \
exceed field 'max_active_sessions' (~a)")
            record minimum maximum))))

(define (gascity-serialize-proxied-idle-timeout record key value)
  "Return a field node for KEY with VALUE, the idle timeout of a bd-owned
proxy, or nothing when VALUE is `unset'.  Raise unless VALUE is a Go duration
that is \"0\" (never) or at least one minute, which is what gc's
`ParseProxiedIdleTimeout' accepts."
  ;; gc reads an empty string as an invalid timeout, not as unset.
  (when (equal? value "")
    (raise (formatted-message
            (G_ "gascity: ~a: field '~a' must be \"0\" (never) or a \
duration of at least \"1m\", got the empty string; leave the field unset \
to inherit")
            record key)))
  (gascity-validate-duration record key value #:sign 'non-negative)
  (let ((nanoseconds (and (string? value)
                          (gascity-parse-duration value))))
    (when (and nanoseconds (< 0 nanoseconds (* 60 1000000000)))
      (raise (formatted-message
              (G_ "gascity: ~a: field '~a' must be \"0\" (never) or a \
duration of at least \"1m\", got ~s")
              record key value))))
  (gascity-serialize-maybe-string key value))

(define (gascity-find-duplicates items)
  "Return the elements of ITEMS that appear more than once, each once, in
order of first repetition."
  (let loop ((items items) (seen '()) (duplicates '()))
    (if (null? items)
        (reverse duplicates)
        (let ((head (car items)))
          (loop (cdr items)
                (cons head seen)
                (if (and (member head seen) (not (member head duplicates)))
                    (cons head duplicates)
                    duplicates))))))


;;;
;;; Field serializers.
;;;

;; For a field of `define-configuration' whose value gc restricts, as in
;;
;;   (interval maybe-duration "…")
;;   (mode maybe-string "…" (serializer (gascity-enum-serializer %modes)))
;;
;; Each returns a serializer: a procedure of the field name and the value
;; that returns the TOML nodes of the field, or raises with the record being
;; serialized in the message.

(define (gascity-enum-serializer allowed . options)
  "Return the serializer of a field whose value is one of ALLOWED, a list of
strings; OPTIONS are the keyword arguments of `gascity-validate-enum'."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda () (apply toml-serialize-enum name value allowed options)))))

(define (gascity-enum-list-serializer allowed)
  "Return the serializer of a field whose value is a list, without duplicates,
of strings among ALLOWED."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda ()
       (let ((key (toml-field-name->key name)))
         (toml-serialize-maybe-list-of-strings
          key (toml-validate-enum-list (%toml-record-name) key value
                                       allowed)))))))

(define* (gascity-integer-serializer #:key (minimum #f) (maximum #f))
  "Return the serializer of a field whose value is an integer of at least
MINIMUM and at most MAXIMUM, either of which may be #f."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda ()
       (toml-serialize-bounded-integer name value minimum maximum)))))

(define (gascity-duration-serializer . options)
  "Return the serializer of a field whose value is a duration string; OPTIONS
are the keyword arguments of `gascity-validate-duration'."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda ()
       (let ((key (toml-field-name->key name)))
         (toml-serialize-maybe-string
          key (apply gascity-validate-duration (%toml-record-name) key value
                     options)))))))

(define (gascity-environment-variable-name-serializer)
  "Return the serializer of a field whose value is the name of an environment
variable."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda ()
       (let ((key (toml-field-name->key name)))
         (toml-serialize-maybe-string
          key (gascity-validate-environment-variable-name
               (%toml-record-name) key value)))))))

(define (gascity-field-serializer proc)
  "Return the serializer of a field that PROC serializes: a procedure of the
name of the record, the TOML key and the value that returns the TOML nodes of
the field."
  (lambda (name value)
    (call-with-toml-conventions
     gascity-conventions
     (lambda ()
       (proc (%toml-record-name) (toml-field-name->key name) value)))))

;; The field type `maybe-duration': a Go duration such as "30s" or "1h30m".
(define (maybe-duration? value)
  (maybe-string? value))

(define gascity-serialize-maybe-duration
  (gascity-duration-serializer))


;;;
;;; The literal-secret guard.
;;;

;; A secret must not appear literally in the configuration; it is written as
;; a `$VAR' reference the supervisor resolves from its secrets file.  The guard
;; refuses known credential tokens, URL passwords and private keys anywhere,
;; and long opaque tokens where the key or variable name says it holds a
;; credential.

(define %gascity-secret-token-rx
  ;; A known credential at a word boundary.  The minimum lengths keep words
  ;; such as `task-ant-colony' from matching.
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
                   (loop (match:end match))))))))

(define (gascity-assignment value)
  "Return the name and the value of VALUE as a pair when VALUE, a string, is a
`NAME=value' or `export NAME=value' assignment or a `key = \"value\"' line of
TOML, or #f."
  (define (padding? character)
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
                (toml-inline-table-pairs thing)))
     ((toml-array? thing)
      (walk (toml-array-values thing) credential?))
     ((toml-raw? thing)
      (walk (toml-raw-text thing) credential?))
     ((toml-table? thing)
      (walk (toml-table-key thing) #f)
      (walk (toml-table-nodes thing) #f))
     ((toml-array-of-tables? thing)
      (walk (toml-array-of-tables-key thing) #f)
      (walk (toml-array-of-tables-elements thing) #f))
     ((toml-document? thing)
      (walk (toml-document-nodes thing) #f))
     ((and (pair? thing)
           (string? (car thing))
           (string? (cdr thing)))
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
secret.  Return #t otherwise."
  (gascity-walk-secrets thing)
  #t)

;;; fields.scm ends here
