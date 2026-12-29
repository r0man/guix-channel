;;; configuration.scm --- TOML serializers for service configuration records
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
;;; TOML serialization for service configuration records, on top of the
;;; nodes of `(r0man guix toml)'.  A service whose configuration file is TOML
;;; declares its records with `define-configuration' of `(gnu services
;;; configuration)' and gets the TOML from the field declarations:
;;;
;;;   (define foo-conventions
;;;     (toml-conventions #:name "foo"))
;;;
;;;   (define-toml-serializers foo- foo-conventions)
;;;
;;;   (define-configuration foo-tls-configuration
;;;     (certificate maybe-string "The certificate file.")
;;;     (verify?     maybe-boolean "Whether to verify the peer.")
;;;     (prefix foo-))
;;;
;;;   (define-toml-record foo-tls-configuration
;;;     (prefix foo-)
;;;     (conventions foo-conventions))
;;;
;;;   (define-configuration foo-configuration
;;;     (name         required-string "The name of the server.")
;;;     (port         maybe-integer "The port to listen on.")
;;;     (tls          maybe-foo-tls-configuration "The TLS settings.")
;;;     (extra-config (toml-extra-config '()) "TOML nodes for other keys.")
;;;     (prefix foo-))
;;;
;;;   (define-toml-record foo-configuration
;;;     (prefix foo-)
;;;     (conventions foo-conventions))
;;;
;;;   (foo-configuration->toml config)   ; a list of TOML nodes
;;;
;;; `define-configuration' names the predicate of a field type TYPE `TYPE?'
;;; and, with `(prefix foo-)', its serializer `foo-serialize-TYPE'.  This
;;; module exports the predicates; `define-toml-serializers' defines the
;;; serializers for the prefix of a service, and `define-toml-record' those
;;; for a record used as a field of another (as a table, a list or an alist).
;;;
;;; A serializer takes the name of the field and its value and returns the
;;; list of TOML nodes for that field, empty when the value is unset.  The
;;; name is the record field, a symbol, from which the TOML key is derived
;;; (see `toml-field-name->key'), or the key itself, a string.
;;;
;;; A value is unset when it is the `%unset-value' of `(gnu services
;;; configuration)', the default of a `maybe-' field, or the symbol `unset'.
;;;
;;; Type errors (a number where a string belongs) are reported by
;;; `define-configuration' when the record is built.  What a predicate cannot
;;; say well (a blank required string, a value outside an enumeration or a
;;; range, a rule across fields) is checked when the record is serialized, in
;;; a `formatted-message' that starts with the name of the service and says
;;; where in the configuration the value is:
;;;
;;;   foo: server 'a': rules[1] 'deny': field …
;;;
;;; Code:

(define-module (r0man guix toml configuration)
  #:use-module ((gnu services configuration)
                #:select (configuration-field-name
                          configuration-field-type
                          configuration-field-getter
                          configuration-field-serializer
                          configuration-field-documentation
                          configuration-field-default-value-thunk
                          empty-serializer
                          maybe-value-set?
                          list-of-strings?))
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-34)
  #:re-export (list-of-strings?)
  #:export (%toml-configuration-name
            %toml-key-overrides
            %toml-identity-fields
            %toml-record-name

            toml-conventions
            toml-conventions?
            call-with-toml-conventions

            toml-unset?
            toml-call-with-context
            toml-field-name->key
            toml-key-description

            ;; Field type predicates.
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

            ;; Serializers.
            toml-serialize-string
            toml-serialize-required-string
            toml-serialize-required-string-or-gexp
            toml-serialize-maybe-string
            toml-serialize-string-or-gexp
            toml-serialize-maybe-string-or-gexp
            toml-serialize-boolean
            toml-serialize-maybe-boolean
            toml-serialize-integer
            toml-serialize-maybe-integer
            toml-serialize-real
            toml-serialize-maybe-real
            toml-serialize-list-of-strings
            toml-serialize-maybe-list-of-strings
            toml-serialize-list-of-strings-or-gexps
            toml-serialize-maybe-list-of-strings-or-gexps
            toml-serialize-list-of-string-lists
            toml-serialize-maybe-list-of-string-lists
            toml-serialize-string-map
            toml-serialize-maybe-string-map
            toml-serialize-subtable
            toml-serialize-subtables
            toml-serialize-alist-subtables
            toml-serialize-toml-extra-config
            toml-empty-serializer

            ;; Validators and validating serializers.
            toml-validate-enum
            toml-validate-enum-list
            toml-validate-integer
            toml-serialize-enum
            toml-serialize-bounded-integer

            serialize-toml-configuration
            toml-configuration-keys

            define-toml-serializers
            define-toml-record
            define-toml-enumeration
            define-toml-bounded-integer

            toml-merge-extra-config))


;;;
;;; Conventions.
;;;

(define %toml-configuration-name
  ;; The name of the service being serialized; every error message starts
  ;; with it.
  (make-parameter "toml"))

(define %toml-key-overrides
  ;; The TOML keys that are not derived from the name of their record field
  ;; (see `toml-field-name->key'): an alist of the field, a symbol, to the
  ;; key, a string.  An entry `((RECORD . FIELD) . KEY)', where RECORD is the
  ;; name of a configuration as a symbol, applies to that record only and
  ;; wins over an entry for FIELD alone.
  (make-parameter '()))

(define %toml-identity-fields
  ;; The record fields, as symbols, that name an element of an array of
  ;; tables in error messages; the first that holds a string wins.
  (make-parameter '(name)))

(define %toml-record-name
  ;; The name of the configuration record being serialized, a string such as
  ;; "foo-tls-configuration", or #f.  `serialize-toml-configuration' sets it;
  ;; the validating serializers name it in their error messages.
  (make-parameter #f))

;; The conventions of one service, as a value.
(define-record-type <toml-conventions>
  (make-toml-conventions name keys identity-fields)
  toml-conventions?
  (name toml-conventions-name)
  (keys toml-conventions-keys)
  (identity-fields toml-conventions-identity-fields))

(define* (toml-conventions #:key (name "toml") (keys '())
                           (identity-fields '(name)))
  "Return the conventions of a service: NAME starts its error messages, KEYS
is its `%toml-key-overrides' and IDENTITY-FIELDS its `%toml-identity-fields'."
  (make-toml-conventions name keys identity-fields))

(define (call-with-toml-conventions conventions thunk)
  "Call THUNK with CONVENTIONS, a value of `toml-conventions', in effect."
  (parameterize ((%toml-configuration-name (toml-conventions-name conventions))
                 (%toml-key-overrides (toml-conventions-keys conventions))
                 (%toml-identity-fields
                  (toml-conventions-identity-fields conventions)))
    (thunk)))

(define (toml-unset? value)
  "Return #t if VALUE is an absent marker: the symbol `unset', or the
`%unset-value' of `(gnu services configuration)'."
  (or (eq? value 'unset)
      (not (maybe-value-set? value))))

(define (toml-field-name->key name)
  "Return the TOML key of NAME.  A string is a key already.  A symbol is the
name of a record field: its key is the entry of `%toml-key-overrides' for it,
or else its name with a trailing `?' dropped and every `-' turned into `_',
so that `max-size' is `max_size' and `enabled?' is `enabled'."
  (cond
   ((string? name) name)
   ((symbol? name)
    (let* ((overrides (%toml-key-overrides))
           (record (%toml-record-name))
           (override (or (and record
                              (assoc (cons (string->symbol record) name)
                                     overrides))
                         (assq name overrides))))
      (if override
          (cdr override)
          (let* ((text (symbol->string name))
                 (text (if (string-suffix? "?" text)
                           (string-drop-right text 1)
                           text)))
            (string-map (lambda (character)
                          (if (char=? character #\-) #\_ character))
                        text)))))
   (else
    (raise (formatted-message
            (G_ "~a: a field name must be a symbol or a string, got ~s")
            (%toml-configuration-name) name)))))

(define (toml-key-description key)
  "Return KEY, a TOML key, quoted for an error message, followed by the record
field that sets it when `%toml-key-overrides' lists one."
  (let ((override (find (lambda (entry) (equal? (cdr entry) key))
                        (%toml-key-overrides))))
    (if override
        (format #f "'~a' (record field '~a')" key
                (if (pair? (car override)) (cdar override) (car override)))
        (format #f "'~a'" key))))

(define (toml-call-with-context label thunk)
  "Call THUNK and return its values.  When THUNK raises a `formatted-message'
that starts with the name of the service (see `%toml-configuration-name'),
raise it again with LABEL, a string that says where in the configuration THUNK
was working, inserted after that name.  Nested calls build a path, outermost
first, as in

  foo: server 'a': rules[1] 'deny': field …"
  (define prefix
    (string-append (%toml-configuration-name) ": "))
  (define (message-text condition)
    (apply format #f
           (formatted-message-string condition)
           (formatted-message-arguments condition)))
  (guard (condition
          ((and (formatted-message? condition)
                (string-prefix? prefix (message-text condition)))
           (raise (formatted-message
                   (G_ "~a: ~a: ~a")
                   (%toml-configuration-name)
                   label
                   ;; `formatted-message' ends each message with a newline;
                   ;; drop it so that nested contexts do not pile them up.
                   (string-trim-right
                    (string-drop (message-text condition)
                                 (string-length prefix))
                    #\newline)))))
    (thunk)))


;;;
;;; Field type predicates.
;;;

;; `define-configuration' checks the value of a field of type TYPE with
;; `TYPE?' when the record is built.  The predicates say what kind of value a
;; field takes; what the value may be is checked by the serializers.

(define (required-string? value)
  "Return #t if VALUE is a string.  The serializer refuses a blank one."
  (string? value))

(define (maybe-string? value)
  (or (toml-unset? value) (string? value)))

(define (string-or-gexp? value)
  "Return #t if VALUE is a string, or a gexp or file-like object that stands
for one."
  (or (string? value) (gexp? value) (file-like? value)))

(define required-string-or-gexp? string-or-gexp?)

(define (maybe-string-or-gexp? value)
  (or (toml-unset? value) (string-or-gexp? value)))

(define (maybe-boolean? value)
  (or (toml-unset? value) (boolean? value)))

(define (maybe-integer? value)
  (or (toml-unset? value) (exact-integer? value)))

(define (maybe-real? value)
  (or (toml-unset? value) (real? value)))

(define (maybe-list-of-strings? value)
  (or (toml-unset? value) (list-of-strings? value)))

(define (list-of-strings-or-gexps? value)
  "Return #t if VALUE is a list of strings, gexps and file-like objects: a
command line, whose words may be store file names."
  (and (list? value) (every string-or-gexp? value)))

(define (maybe-list-of-strings-or-gexps? value)
  (or (toml-unset? value) (list-of-strings-or-gexps? value)))

(define (list-of-string-lists? value)
  (and (list? value) (every list-of-strings? value)))

(define (maybe-list-of-string-lists? value)
  (or (toml-unset? value) (list-of-string-lists? value)))

(define (string-map? value)
  "Return #t if VALUE is an alist of strings (or symbols) to strings, gexps or
file-like objects."
  (and (list? value)
       (every (lambda (entry)
                (and (pair? entry)
                     (or (string? (car entry)) (symbol? (car entry)))
                     (string-or-gexp? (cdr entry))))
              value)))

(define (maybe-string-map? value)
  (or (toml-unset? value) (string-map? value)))

(define (toml-extra-config? value)
  "Return #t if VALUE is a list of TOML nodes, the value of an `extra-config'
field."
  (and (list? value) (every toml-node? value)))


;;;
;;; Scalars, arrays and inline tables.
;;;

(define (toml-serialize-string name value)
  "Return a field node for NAME with the string VALUE.  Raise unless VALUE is a
string."
  (let ((key (toml-field-name->key name)))
    (unless (string? value)
      (raise (formatted-message
              (G_ "~a: field '~a' must be a string, got ~s")
              (%toml-configuration-name) key value)))
    (list (toml-field key value))))

(define (toml-serialize-required-string name value)
  "Return a field node for NAME with the string VALUE.  Raise unless VALUE is a
string that is not blank."
  (let ((key (toml-field-name->key name)))
    (unless (and (string? value)
                 (not (string-null? (string-trim-both value))))
      (raise (formatted-message
              (G_ "~a: field '~a' is required and must be a non-empty \
string, got ~s")
              (%toml-configuration-name) key value)))
    (list (toml-field key value))))

(define (toml-serialize-required-string-or-gexp name value)
  "Return a field node for NAME with VALUE, a string that is not blank, a gexp
or a file-like object.  Raise otherwise."
  (let ((key (toml-field-name->key name)))
    (unless (or (gexp? value)
                (file-like? value)
                (and (string? value)
                     (not (string-null? (string-trim-both value)))))
      (raise (formatted-message
              (G_ "~a: field '~a' is required and must be a non-empty \
string or a gexp, got ~s")
              (%toml-configuration-name) key value)))
    (list (toml-field key value))))

(define (toml-serialize-maybe-string name value)
  "Return a field node for NAME with VALUE, or nothing when VALUE is unset."
  (if (toml-unset? value)
      '()
      (list (toml-field (toml-field-name->key name) value))))

(define (toml-serialize-maybe-string-or-gexp name value)
  "Return a field node for NAME with VALUE, a string, a gexp or a file-like
object, or nothing when VALUE is unset."
  (cond
   ((toml-unset? value) '())
   ((string-or-gexp? value)
    (list (toml-field (toml-field-name->key name) value)))
   (else
    (raise (formatted-message
            (G_ "~a: field '~a' must be a string, a gexp or 'unset, \
got ~s")
            (%toml-configuration-name) (toml-field-name->key name) value)))))

(define toml-serialize-string-or-gexp toml-serialize-maybe-string-or-gexp)

(define (toml-serialize-boolean name value)
  "Return a boolean field node for NAME."
  (list (toml-field (toml-field-name->key name) (if value #t #f))))

(define (toml-serialize-maybe-boolean name value)
  "Return a boolean field node for NAME, or nothing when VALUE is unset."
  (if (toml-unset? value) '() (toml-serialize-boolean name value)))

(define (toml-serialize-integer name value)
  "Return an integer field node for NAME."
  (list (toml-field (toml-field-name->key name) value)))

(define (toml-serialize-maybe-integer name value)
  "Return an integer field node for NAME, or nothing when VALUE is unset."
  (if (toml-unset? value) '() (toml-serialize-integer name value)))

(define (toml-serialize-real name value)
  "Return a real field node for NAME with the number VALUE, as a TOML float:
an exact number such as 3/10 or 15 is converted.  Raise unless VALUE is a real
number."
  (let ((key (toml-field-name->key name)))
    (unless (real? value)
      (raise (formatted-message
              (G_ "~a: field '~a' must be a number, got ~s")
              (%toml-configuration-name) key value)))
    (list (toml-field key (exact->inexact value)))))

(define (toml-serialize-maybe-real name value)
  "Return a real field node for NAME (see `toml-serialize-real'), or nothing
when VALUE is unset."
  (if (toml-unset? value) '() (toml-serialize-real name value)))

(define (toml-serialize-maybe-list-of-strings name value)
  "Return an array field node for NAME with the list VALUE, or nothing when
VALUE is unset.  An empty list is emitted, as an empty array."
  (if (toml-unset? value)
      '()
      (list (toml-field (toml-field-name->key name) (apply toml-array value)))))

(define toml-serialize-list-of-strings toml-serialize-maybe-list-of-strings)
(define toml-serialize-list-of-strings-or-gexps
  toml-serialize-maybe-list-of-strings)
(define toml-serialize-maybe-list-of-strings-or-gexps
  toml-serialize-maybe-list-of-strings)

(define (toml-serialize-maybe-list-of-string-lists name value)
  "Return an array-of-arrays field node for NAME with VALUE, a list of lists
of strings, or nothing when VALUE is unset."
  (if (toml-unset? value)
      '()
      (list (toml-field (toml-field-name->key name)
                        (apply toml-array
                               (map (lambda (strings)
                                      (apply toml-array strings))
                                    value))))))

(define toml-serialize-list-of-string-lists
  toml-serialize-maybe-list-of-string-lists)

(define (toml-serialize-maybe-string-map name value)
  "Return an inline-table field node for NAME with the alist VALUE, or nothing
when VALUE is unset.  Raise unless VALUE is an alist of strings (or symbols)
to strings or gexps."
  (cond
   ((toml-unset? value) '())
   ((string-map? value)
    (list (toml-field (toml-field-name->key name)
                      (apply toml-inline-table value))))
   (else
    (raise (formatted-message
            (G_ "~a: field '~a' must be an alist of strings to strings, \
such as ((\"KEY\" . \"value\")), got ~s")
            (%toml-configuration-name) (toml-field-name->key name) value)))))

(define toml-serialize-string-map toml-serialize-maybe-string-map)

(define (toml-empty-serializer . _)
  "Return nothing; a serializer for fields that own no TOML key (a package, a
directory)."
  '())

(define toml-serialize-toml-extra-config
  ;; An `extra-config' field is not serialized like the others:
  ;; `serialize-toml-configuration' layers it over them.
  toml-empty-serializer)


;;;
;;; Validators.
;;;

;; Each validator returns VALUE or raises a `formatted-message' that names
;; RECORD, the configuration record as a string (or #f), and KEY, the TOML
;; key.  An unset value is accepted, and the empty string wherever a string
;; is, unless said otherwise.

(define (record-prefix record)
  "Return the text that names RECORD in an error message."
  (if record (string-append record ": ") ""))

(define (quoted-list strings)
  "Return STRINGS as a text of quoted, comma-separated items."
  (string-join (map (lambda (string) (format #f "~s" string)) strings) ", "))

(define* (toml-validate-enum record key value allowed
                             #:key (allow-empty? #t))
  "Raise unless VALUE is unset or one of ALLOWED, a list of strings.  Return
VALUE.  The empty string is accepted too unless ALLOW-EMPTY? is #f."
  (unless (or (toml-unset? value)
              (and allow-empty? (equal? value ""))
              (member value allowed))
    (raise (formatted-message
            (G_ "~a: ~afield '~a' must be one of ~a, got ~s")
            (%toml-configuration-name) (record-prefix record)
            key (quoted-list allowed) value)))
  value)

(define (toml-validate-enum-list record key value allowed)
  "Raise unless VALUE is unset or a list, without duplicates, of strings
among ALLOWED.  Return VALUE."
  (unless (toml-unset? value)
    (unless (and (list? value)
                 (every (lambda (element) (member element allowed)) value))
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must be a list of values among ~a, \
got ~s")
              (%toml-configuration-name) (record-prefix record)
              key (quoted-list allowed) value)))
    (unless (= (length value) (length (delete-duplicates value)))
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must not list a value twice, got ~s")
              (%toml-configuration-name) (record-prefix record) key value))))
  value)

(define* (toml-validate-integer record key value
                                #:key (minimum #f) (maximum #f))
  "Raise unless VALUE is unset or an exact integer that is at least MINIMUM
and at most MAXIMUM; a bound that is #f is not checked.  Return VALUE."
  (unless (or (toml-unset? value)
              (and (exact-integer? value)
                   (or (not minimum) (>= value minimum))
                   (or (not maximum) (<= value maximum))))
    (cond
     ((and minimum maximum)
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must be an integer from ~a to ~a, \
got ~s")
              (%toml-configuration-name) (record-prefix record)
              key minimum maximum value)))
     (minimum
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must be an integer of at least ~a, \
got ~s")
              (%toml-configuration-name) (record-prefix record)
              key minimum value)))
     (maximum
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must be an integer of at most ~a, \
got ~s")
              (%toml-configuration-name) (record-prefix record)
              key maximum value)))
     (else
      (raise (formatted-message
              (G_ "~a: ~afield '~a' must be an integer, got ~s")
              (%toml-configuration-name) (record-prefix record)
              key value)))))
  value)

(define (toml-serialize-enum name value allowed . options)
  "Return a field node for NAME with the string VALUE, or nothing when VALUE is
unset.  Raise unless VALUE is one of ALLOWED; OPTIONS are the keyword arguments
of `toml-validate-enum'."
  (let ((key (toml-field-name->key name)))
    (toml-serialize-maybe-string
     key (apply toml-validate-enum (%toml-record-name) key value allowed
                options))))

(define (toml-serialize-bounded-integer name value minimum maximum)
  "Return a field node for NAME with the integer VALUE, or nothing when VALUE
is unset.  Raise unless VALUE is an exact integer from MINIMUM to MAXIMUM,
either of which may be #f."
  (let ((key (toml-field-name->key name)))
    (toml-serialize-maybe-integer
     key (toml-validate-integer (%toml-record-name) key value
                                #:minimum minimum #:maximum maximum))))


;;;
;;; Nested records.
;;;

(define (element-label key index element)
  "Return the context label of ELEMENT, the element number INDEX of the array
of tables KEY: `KEY[INDEX]', followed by the quoted name of ELEMENT when it is
a record with a string in one of `%toml-identity-fields'."
  (let ((name (and (record? element)
                   (let* ((type (record-type-descriptor element))
                          (fields (record-type-fields type)))
                     (any (lambda (field)
                            (and (memq field fields)
                                 (let ((value ((record-accessor type field)
                                               element)))
                                   (and (string? value) value))))
                          (%toml-identity-fields))))))
    (if name
        (format #f "~a[~a] '~a'" key index name)
        (format #f "~a[~a]" key index))))

(define (expected-record-type proc)
  "Return the name of the record type that PROC, a record serializer named
`…-configuration->…', takes, as a symbol such as `<foo-tls-configuration>'; or
#f when PROC is not named that way."
  (let* ((name (and (procedure? proc) (procedure-name proc)))
         (name (and name (symbol->string name)))
         (arrow (and name (string-contains name "-configuration->"))))
    (and arrow
         (string->symbol
          (string-append "<"
                         (substring name 0
                                    (+ arrow (string-length "-configuration")))
                         ">")))))

(define (validate-record key value proc)
  "Raise unless VALUE is a record of the type PROC serializes (see
`expected-record-type').  KEY is the TOML key VALUE is for."
  (let ((expected (expected-record-type proc)))
    (when (and expected
               (not (and (record? value)
                         (eq? expected
                              (record-type-name
                               (record-type-descriptor value))))))
      (raise (formatted-message
              (G_ "~a: field ~a must be a ~a record, got ~s")
              (%toml-configuration-name)
              (toml-key-description key) expected value)))))

(define (toml-serialize-subtable name value proc)
  "Return a `[KEY]' table node, KEY being the key of NAME, whose body is
(PROC VALUE), or nothing when VALUE is unset or has an empty body.  Raise when
VALUE is not the record PROC serializes; an error PROC raises gets KEY as its
context."
  (if (toml-unset? value)
      '()
      (let* ((key (toml-field-name->key name))
             (nodes (toml-call-with-context
                    key
                    (lambda ()
                      (validate-record key value proc)
                      (proc value)))))
        (if (null? nodes) '() (list (apply toml-table key nodes))))))

(define (toml-serialize-subtables name values proc)
  "Return a `[[KEY]]' array-of-tables node, KEY being the key of NAME, with one
element per element of VALUES, each element the body (PROC VALUE), or nothing
when VALUES is unset or empty.  Raise when VALUES is not a list of the records
PROC serializes; an error PROC raises gets the index and the name of the
element as its context."
  (define key (toml-field-name->key name))
  (cond
   ((or (toml-unset? values) (null? values)) '())
   ((not (list? values))
    (raise (formatted-message
            (G_ "~a: field ~a must be a list of records, got ~s")
            (%toml-configuration-name)
            (toml-key-description key) values)))
   (else
    (list (apply toml-array-of-tables key
                 (map (lambda (value index)
                        (toml-call-with-context
                         (element-label key index value)
                         (lambda ()
                           (validate-record key value proc)
                           (proc value))))
                      values
                      (iota (length values))))))))

(define (toml-serialize-alist-subtables name value proc)
  "Return a `[KEY]' table node, KEY being the key of NAME, holding one
`[KEY.NAME]' child table per `(NAME . ITEM)' pair of the alist VALUE, each
child the body (PROC ITEM), or nothing when VALUE is unset or empty.  Raise
when VALUE is not an alist of names to the records PROC serializes; an error
PROC raises gets `KEY.NAME' as its context."
  (define key (toml-field-name->key name))
  (cond
   ((or (toml-unset? value) (null? value)) '())
   ((not (and (list? value)
              (every (lambda (entry)
                       (and (pair? entry)
                            (or (string? (car entry)) (symbol? (car entry)))))
                     value)))
    (raise (formatted-message
            (G_ "~a: field '~a' must be an alist of names to records, \
got ~s")
            (%toml-configuration-name) key value)))
   ((let loop ((names (map (lambda (entry) (format #f "~a" (car entry)))
                           value)))
      (and (pair? names)
           (or (and (member (car names) (cdr names)) (car names))
               (loop (cdr names)))))
    => (lambda (name)
         (raise (formatted-message
                 (G_ "~a: field '~a' has the name ~s more than once")
                 (%toml-configuration-name) key name))))
   (else
    (list (apply toml-table key
                 (map (lambda (entry)
                        (toml-call-with-context
                         (format #f "~a.~a" key (car entry))
                         (lambda ()
                           (validate-record key (cdr entry) proc)
                           (apply toml-table (car entry)
                                  (proc (cdr entry))))))
                      value))))))



;;;
;;; Records of `define-configuration'.
;;;

(define (configuration-record-name config)
  "Return the name of the configuration CONFIG is a record of, a string such as
\"foo-tls-configuration\"."
  (let ((name (symbol->string
               (record-type-name (record-type-descriptor config)))))
    (if (and (string-prefix? "<" name) (string-suffix? ">" name))
        (substring name 1 (- (string-length name) 1))
        name)))

(define (extra-config-field? field)
  (eq? (configuration-field-type field) 'toml-extra-config))

(define (serialized-field? field)
  "Return #t if FIELD, a configuration field, owns a TOML key."
  (let ((serializer (configuration-field-serializer field)))
    (and serializer
         (not (eq? serializer empty-serializer))
         (not (eq? serializer toml-empty-serializer)))))

(define (serialize-toml-configuration config fields)
  "Return the list of TOML nodes for CONFIG, a record of `define-configuration',
whose `…-fields' list is FIELDS: the nodes each field's serializer returns for
the name and the value of that field, in the order of FIELDS.  A field without
a serializer, or with `empty-serializer', is skipped.  The nodes of a field of
type `toml-extra-config' are then layered over the result with
`toml-merge-extra-config'."
  (parameterize ((%toml-record-name (configuration-record-name config)))
    (let ((nodes
           (append-map
            (lambda (field)
              (if (serialized-field? field)
                  ((configuration-field-serializer field)
                   (configuration-field-name field)
                   ((configuration-field-getter field) config))
                  '()))
            fields))
          (extra
           (append-map (lambda (field)
                         (if (extra-config-field? field)
                             ((configuration-field-getter field) config)
                             '()))
                       fields)))
      (toml-merge-extra-config nodes extra))))

(define (toml-configuration-keys record fields)
  "Return, for the configuration named RECORD (a symbol) whose `…-fields' list
is FIELDS, an alist of each field that owns a TOML key to that key."
  (parameterize ((%toml-record-name (symbol->string record)))
    (filter-map (lambda (field)
                  (and (serialized-field? field)
                       (not (extra-config-field? field))
                       (cons (configuration-field-name field)
                             (toml-field-name->key
                              (configuration-field-name field)))))
                fields)))

(eval-when (expand load eval)
  (define (identifier ctx . parts)
    "Return the identifier named by PARTS, symbols or identifiers, appended,
in the lexical context of CTX."
    (datum->syntax ctx
                   (apply symbol-append
                          (map (lambda (part)
                                 (if (symbol? part) part (syntax->datum part)))
                               parts))))

  (define %serializer-names
    ;; The procedures `define-toml-serializers' defines for a prefix, as
    ;; (SUFFIX . GENERIC): `PREFIX-SUFFIX' is GENERIC called with the
    ;; conventions of the service.
    '((serialize-string . toml-serialize-string)
      (serialize-required-string . toml-serialize-required-string)
      (serialize-required-string-or-gexp
       . toml-serialize-required-string-or-gexp)
      (serialize-maybe-string . toml-serialize-maybe-string)
      (serialize-string-or-gexp . toml-serialize-string-or-gexp)
      (serialize-maybe-string-or-gexp . toml-serialize-maybe-string-or-gexp)
      (serialize-boolean . toml-serialize-boolean)
      (serialize-maybe-boolean . toml-serialize-maybe-boolean)
      (serialize-integer . toml-serialize-integer)
      (serialize-maybe-integer . toml-serialize-maybe-integer)
      (serialize-real . toml-serialize-real)
      (serialize-maybe-real . toml-serialize-maybe-real)
      (serialize-list-of-strings . toml-serialize-list-of-strings)
      (serialize-maybe-list-of-strings . toml-serialize-maybe-list-of-strings)
      (serialize-list-of-strings-or-gexps
       . toml-serialize-list-of-strings-or-gexps)
      (serialize-maybe-list-of-strings-or-gexps
       . toml-serialize-maybe-list-of-strings-or-gexps)
      (serialize-list-of-string-lists . toml-serialize-list-of-string-lists)
      (serialize-maybe-list-of-string-lists
       . toml-serialize-maybe-list-of-string-lists)
      (serialize-string-map . toml-serialize-string-map)
      (serialize-maybe-string-map . toml-serialize-maybe-string-map)
      (serialize-subtable . toml-serialize-subtable)
      (serialize-subtables . toml-serialize-subtables)
      (serialize-alist-subtables . toml-serialize-alist-subtables)
      (validate-enum . toml-validate-enum)
      (validate-enum-list . toml-validate-enum-list)
      (validate-integer . toml-validate-integer)
      (call-with-context . toml-call-with-context)
      (key-description . toml-key-description)
      (merge-extra-config . toml-merge-extra-config))))

(define-syntax define-toml-serializers
  (lambda (s)
    "Define, for the service whose identifiers start with PREFIX, the
serializers `define-configuration' looks for with `(prefix PREFIX)':
`PREFIXserialize-string', `PREFIXserialize-maybe-string' and so on for every
field type of this module, each the `toml-serialize-…' procedure of the same
name called with CONVENTIONS, a value of `toml-conventions'.  The validators
and helpers are defined alike: `PREFIXvalidate-enum',
`PREFIXcall-with-context', `PREFIXmerge-extra-config', …"
    (syntax-case s ()
      ((_ prefix conventions)
       (identifier? #'prefix)
       (with-syntax ((empty-serializer
                      (identifier #'prefix #'prefix 'empty-serializer))
                     (serialize-toml-extra-config
                      (identifier #'prefix #'prefix
                                  'serialize-toml-extra-config))
                     (((name generic) ...)
                      (map (lambda (entry)
                             (list (identifier #'prefix #'prefix (car entry))
                                   (datum->syntax #'toml-unset? (cdr entry))))
                           %serializer-names)))
         #'(begin
             ;; Not wrapped: `serialized-field?' compares them with `eq?'.
             (define empty-serializer toml-empty-serializer)
             (define serialize-toml-extra-config
               toml-serialize-toml-extra-config)
             (define (name . arguments)
               (call-with-toml-conventions
                conventions
                (lambda () (apply generic arguments))))
             ...))))))

(define-syntax define-toml-record
  (lambda (s)
    "Make STEM, a configuration defined with `define-configuration', a TOML
record of the service whose identifiers start with PREFIX:

  (define-toml-record STEM
    (prefix PREFIX)
    (conventions CONVENTIONS)
    (validate PROC)          ;optional
    (serializer PROC)        ;optional
    (export? BOOLEAN))       ;optional

This defines `STEM->toml', which returns the list of TOML nodes of a STEM
record: it calls the VALIDATE procedure, if any, with the record, for the
rules that span several fields, and then `serialize-toml-configuration'.  With
SERIALIZER, `STEM->toml' is not defined and that procedure, from a record to
its nodes, is used in its place; this is for a record that is serialized by
hand.

It also defines the field types that let another configuration hold STEM
records, with their predicates and serializers:

  STEM                   a `[KEY]' table
  list-of-STEM           a `[[KEY]]' array of tables
  alist-of-STEM          an alist of names to records: `[KEY.NAME]' tables

and the `maybe-' variant of each.  An unset value, and an empty list, emit
nothing.  With `(export? #t)', everything this defines, and `STEM-fields', is
exported from the current module."
    (define (option name options)
      (let loop ((options options))
        (syntax-case options ()
          (() #f)
          (((key value) . rest)
           (if (eq? (syntax->datum #'key) name)
               #'value
               (loop #'rest))))))
    (syntax-case s ()
      ((_ stem options ...)
       (identifier? #'stem)
       (let* ((options #'(options ...))
              (prefix (or (option 'prefix options)
                          (datum->syntax #'stem (string->symbol ""))))
              (conventions (option 'conventions options))
              (validate (option 'validate options))
              (serializer (option 'serializer options))
              (export? (and=> (option 'export? options) syntax->datum)))
         (unless conventions
           (syntax-violation 'define-toml-record
                             "missing (conventions …)" s))
         (with-syntax
             ((conventions conventions)
              (stem? (identifier #'stem #'stem '?))
              (fields (identifier #'stem #'stem '-fields))
              (->toml (or serializer (identifier #'stem #'stem '->toml)))
              (maybe-stem? (identifier #'stem 'maybe- #'stem '?))
              (list-of-stem? (identifier #'stem 'list-of- #'stem '?))
              (maybe-list-of-stem?
               (identifier #'stem 'maybe-list-of- #'stem '?))
              (alist-of-stem? (identifier #'stem 'alist-of- #'stem '?))
              (maybe-alist-of-stem?
               (identifier #'stem 'maybe-alist-of- #'stem '?))
              (serialize-stem (identifier #'stem prefix 'serialize- #'stem))
              (serialize-maybe-stem
               (identifier #'stem prefix 'serialize-maybe- #'stem))
              (serialize-list-of-stem
               (identifier #'stem prefix 'serialize-list-of- #'stem))
              (serialize-maybe-list-of-stem
               (identifier #'stem prefix 'serialize-maybe-list-of- #'stem))
              (serialize-alist-of-stem
               (identifier #'stem prefix 'serialize-alist-of- #'stem))
              (serialize-maybe-alist-of-stem
               (identifier #'stem prefix 'serialize-maybe-alist-of- #'stem)))
           #`(begin
               #,@(if serializer
                      '()
                      (list
                       #`(define (->toml config)
                           (call-with-toml-conventions
                            conventions
                            (lambda ()
                              #,@(if validate
                                     (list #`(#,validate config))
                                     '())
                              (serialize-toml-configuration config
                                                            fields))))))
               (define (maybe-stem? value)
                 (or (toml-unset? value) (stem? value)))
               (define (list-of-stem? value)
                 (and (list? value) (every stem? value)))
               (define (maybe-list-of-stem? value)
                 (or (toml-unset? value) (list-of-stem? value)))
               (define (alist-of-stem? value)
                 (and (list? value)
                      (every (lambda (entry)
                               (and (pair? entry)
                                    (or (string? (car entry))
                                        (symbol? (car entry)))
                                    (stem? (cdr entry))))
                             value)))
               (define (maybe-alist-of-stem? value)
                 (or (toml-unset? value) (alist-of-stem? value)))
               (define (serialize-maybe-stem name value)
                 (call-with-toml-conventions
                  conventions
                  (lambda () (toml-serialize-subtable name value ->toml))))
               (define serialize-stem serialize-maybe-stem)
               (define (serialize-maybe-list-of-stem name value)
                 (call-with-toml-conventions
                  conventions
                  (lambda () (toml-serialize-subtables name value ->toml))))
               (define serialize-list-of-stem serialize-maybe-list-of-stem)
               (define (serialize-maybe-alist-of-stem name value)
                 (call-with-toml-conventions
                  conventions
                  (lambda ()
                    (toml-serialize-alist-subtables name value ->toml))))
               (define serialize-alist-of-stem
                 serialize-maybe-alist-of-stem)
               #,@(if export?
                      (list
                       #`(export fields
                                 #,@(if serializer '() (list #'->toml))
                                 maybe-stem? list-of-stem? maybe-list-of-stem?
                                 alist-of-stem? maybe-alist-of-stem?
                                 serialize-stem serialize-maybe-stem
                                 serialize-list-of-stem
                                 serialize-maybe-list-of-stem
                                 serialize-alist-of-stem
                                 serialize-maybe-alist-of-stem))
                      '()))))))))

(define-syntax define-toml-enumeration
  (lambda (s)
    "Define the field type NAME, a string among VALUES:

  (define-toml-enumeration NAME (VALUE ...)
    (prefix PREFIX)
    (conventions CONVENTIONS)
    (allow-empty? BOOLEAN))  ;optional, default #t

The predicates `NAME?' and `maybe-NAME?' accept any string; the serializers
`PREFIXserialize-NAME' and `PREFIXserialize-maybe-NAME' raise, with the place
of the field in the configuration, unless the value is one of VALUES (or the
empty string, which stands for unset in many programs, unless ALLOW-EMPTY? is
#f).  `%NAME-values' is the list of VALUES."
    (syntax-case s ()
      ((_ name (value ...) (key option) ...)
       (identifier? #'name)
       (let* ((options (map cons
                            (map syntax->datum #'(key ...))
                            #'(option ...)))
              (prefix (or (assq-ref options 'prefix)
                          (datum->syntax #'name (string->symbol ""))))
              (conventions (assq-ref options 'conventions))
              (allow-empty? (or (assq-ref options 'allow-empty?) #'#t)))
         (unless conventions
           (syntax-violation 'define-toml-enumeration
                             "missing (conventions …)" s))
         (with-syntax
             ((conventions conventions)
              (allow-empty? allow-empty?)
              (name? (identifier #'name #'name '?))
              (maybe-name? (identifier #'name 'maybe- #'name '?))
              (values (identifier #'name '% #'name '-values))
              (serialize-name (identifier #'name prefix 'serialize- #'name))
              (serialize-maybe-name
               (identifier #'name prefix 'serialize-maybe- #'name)))
           #'(begin
               (define values '(value ...))
               (define (name? thing) (string? thing))
               (define (maybe-name? thing)
                 (or (toml-unset? thing) (string? thing)))
               (define (serialize-maybe-name field thing)
                 (call-with-toml-conventions
                  conventions
                  (lambda ()
                    (toml-serialize-enum field thing values
                                         #:allow-empty? allow-empty?))))
               (define serialize-name serialize-maybe-name))))))))

(define-syntax define-toml-bounded-integer
  (lambda (s)
    "Define the field type NAME, an exact integer from MINIMUM to MAXIMUM,
either of which may be #f for no bound:

  (define-toml-bounded-integer NAME MINIMUM MAXIMUM
    (prefix PREFIX)
    (conventions CONVENTIONS))

The predicates `NAME?' and `maybe-NAME?' accept any exact integer; the
serializers `PREFIXserialize-NAME' and `PREFIXserialize-maybe-NAME' raise, with
the place of the field in the configuration, when the value is out of range."
    (syntax-case s ()
      ((_ name minimum maximum (key option) ...)
       (identifier? #'name)
       (let* ((options (map cons
                            (map syntax->datum #'(key ...))
                            #'(option ...)))
              (prefix (or (assq-ref options 'prefix)
                          (datum->syntax #'name (string->symbol ""))))
              (conventions (assq-ref options 'conventions)))
         (unless conventions
           (syntax-violation 'define-toml-bounded-integer
                             "missing (conventions …)" s))
         (with-syntax
             ((conventions conventions)
              (name? (identifier #'name #'name '?))
              (maybe-name? (identifier #'name 'maybe- #'name '?))
              (serialize-name (identifier #'name prefix 'serialize- #'name))
              (serialize-maybe-name
               (identifier #'name prefix 'serialize-maybe- #'name)))
           #'(begin
               (define (name? thing) (exact-integer? thing))
               (define (maybe-name? thing)
                 (or (toml-unset? thing) (exact-integer? thing)))
               (define (serialize-maybe-name field thing)
                 (call-with-toml-conventions
                  conventions
                  (lambda ()
                    (toml-serialize-bounded-integer field thing
                                                    minimum maximum))))
               (define serialize-name serialize-maybe-name))))))))


;;;
;;; The `extra-config' merge.
;;;

;; An `extra-config' field holds TOML nodes the user writes by hand, for the
;; keys a record does not model.  They are layered over the generated nodes.

(define (node-key node)
  "Return the TOML key of NODE, a field, table or array-of-tables node."
  (cond
   ((toml-field? node) (toml-field-key node))
   ((toml-table? node) (toml-table-key node))
   ((toml-array-of-tables? node) (toml-array-of-tables-key node))
   (else
    (raise (formatted-message (G_ "~a: not a TOML node: ~s")
                              (%toml-configuration-name) node)))))

(define (duplicate-keys nodes)
  "Return, once each, the keys of NODES that appear more than once."
  (let loop ((nodes nodes) (seen '()) (duplicates '()))
    (if (null? nodes)
        (reverse duplicates)
        (let ((key (node-key (car nodes))))
          (loop (cdr nodes)
                (cons key seen)
                (if (and (member key seen) (not (member key duplicates)))
                    (cons key duplicates)
                    duplicates))))))

(define (merge-level base extra)
  "Return BASE, a list of TOML nodes, with EXTRA layered over it: an EXTRA field
replaces a BASE field with the same key, an EXTRA table merges recursively with
a BASE table of the same key, and any other EXTRA node replaces the BASE node
of the same key.  Raise when EXTRA declares the same key twice at one level."
  (let ((duplicates (duplicate-keys extra)))
    (unless (null? duplicates)
      (raise (formatted-message
              (G_ "~a: extra-config declares key '~a' more than once at \
the same level")
              (%toml-configuration-name) (car duplicates)))))
  (append
   (map (lambda (node)
          (let ((match (find (lambda (candidate)
                               (equal? (node-key candidate) (node-key node)))
                             extra)))
            (cond
             ((not match) node)
             ((and (toml-table? node) (toml-table? match))
              (apply toml-table (toml-table-key node)
                     (merge-level (toml-table-nodes node)
                                  (toml-table-nodes match))))
             (else match))))
        base)
   (filter (lambda (node)
             (not (any (lambda (candidate)
                         (equal? (node-key candidate) (node-key node)))
                       base)))
           extra)))

(define (toml-merge-extra-config nodes extra)
  "Return NODES, a generated list of TOML nodes, with EXTRA, the `extra-config'
list of TOML nodes, layered over it: an EXTRA field replaces a field of NODES
with the same key, an EXTRA table merges recursively with a table of the same
key, and any other EXTRA node replaces the node of the same key.  Raise when
EXTRA declares the same key twice at one level."
  (if (null? extra)
      nodes
      (merge-level nodes extra)))
