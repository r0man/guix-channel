;;; toml.scm --- a small TOML intermediate representation and emitter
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
;;; A TOML intermediate representation (IR) and an emitter that compiles a
;;; document into a gexp.  The emitter owns TOML's ordering rules (a table
;;; header is written once, keys precede sub-tables, and `[a.sub]' after
;;; `[[a]]' attaches to the last element of `a'), so that record serializers
;;; can stay simple.
;;;
;;; Values:
;;;
;;;   string | boolean | exact integer | inexact real
;;;     | gexp or file-like object        a string computed at build time
;;;     | (toml-raw STRING-OR-GEXP)       text written as it is
;;;     | (toml-array VALUE ...)
;;;     | (toml-inline-table (KEY . VALUE) ...)
;;;     | (toml-offset-date-time X) | (toml-local-date-time X)
;;;     | (toml-local-date X) | (toml-local-time X)
;;;     | an SRFI-19 date or time         an offset date-time
;;;
;;; A gexp, or a file-like object, stands for a string that is only known
;;; when the document is built, such as a store file name.  It is escaped
;;; then, like a literal string.  A gexp that produces a number or a boolean
;;; is wrapped in `toml-raw', which writes the text it is given unchanged.
;;;
;;; Nodes:
;;;
;;;   (toml-field KEY VALUE)                  -> KEY = VALUE
;;;   (toml-table KEY NODE ...)               -> [KEY] then NODE ...
;;;   (toml-array-of-tables KEY ELEMENT ...)  -> [[KEY]] per ELEMENT, a list
;;;                                              of nodes
;;;
;;; Nodes and values are records, checked when they are built: a malformed
;;; node raises where it is written, not when the document is emitted.
;;;
;;; Within a table the fields come first, then the child tables, then the
;;; arrays of tables, each group in the order given.  Every header is
;;; preceded by a blank line (except at the start of the document) and every
;;; line ends with a newline.
;;;
;;; The emitter refuses what would not be valid TOML: a key used twice in a
;;; table, be it by two fields, two tables or a field and a table, and an
;;; integer outside the signed 64-bit range.  Errors are `formatted-message'
;;; conditions.
;;;
;;; Not provided, because they change the spelling of a document and not its
;;; meaning: comments, literal and multi-line strings, hexadecimal, octal and
;;; binary integers, and dotted keys.
;;;
;;; Code:

(define-module (r0man guix toml)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module ((srfi srfi-19) #:prefix srfi-19:)
  #:use-module (srfi srfi-34)
  #:export (toml-field
            toml-field?
            toml-field-key
            toml-field-value
            toml-table
            toml-table?
            toml-table-key
            toml-table-nodes
            toml-array-of-tables
            toml-array-of-tables?
            toml-array-of-tables-key
            toml-array-of-tables-elements
            toml-node?
            toml-inline-table
            toml-inline-table?
            toml-inline-table-pairs
            toml-array
            toml-array?
            toml-array-values
            toml-raw
            toml-raw?
            toml-raw-text
            toml-offset-date-time
            toml-local-date-time
            toml-local-date
            toml-local-time
            toml-date-time?
            toml-date-time-kind
            toml-date-time-text
            toml-value?
            toml-document
            toml-document?
            toml-document-nodes
            toml-document->string))


;;;
;;; Keys.
;;;

(define (toml-key key)
  "Return KEY normalized to a string: a symbol becomes its name, a string
passes through unchanged.  Raise for anything else."
  (cond ((symbol? key) (symbol->string key))
        ((string? key) key)
        (else
         (raise (formatted-message
                 (G_ "toml: a key must be a string or a symbol, got ~s")
                 key)))))


;;;
;;; Date and time values.
;;;

;; KIND is `offset-date-time', `local-date-time', `local-date' or
;; `local-time'; TEXT is the RFC 3339 text that is emitted.
(define-record-type <toml-date-time>
  (make-toml-date-time kind text)
  toml-date-time?
  (kind toml-date-time-kind)
  (text toml-date-time-text))

(define %date-rx "([0-9]{4})-([0-9]{2})-([0-9]{2})")
(define %time-rx "([0-9]{2}):([0-9]{2}):([0-9]{2})(\\.[0-9]+)?")
(define %offset-rx "([Zz]|[+-]([0-9]{2}):([0-9]{2}))")

(define %date-time-syntax
  ;; Kind to the regexp of its text and to the numbers of the sub-matches
  ;; that hold the year, month, day, hour, minute, second, offset hour and
  ;; offset minute; #f where the kind has no such part.
  `((offset-date-time
     ,(make-regexp (string-append "^" %date-rx "[Tt ]" %time-rx %offset-rx "$"))
     1 2 3 4 5 6 9 10)
    (local-date-time
     ,(make-regexp (string-append "^" %date-rx "[Tt ]" %time-rx "$"))
     1 2 3 4 5 6 #f #f)
    (local-date
     ,(make-regexp (string-append "^" %date-rx "$"))
     1 2 3 #f #f #f #f #f)
    (local-time
     ,(make-regexp (string-append "^" %time-rx "$"))
     #f #f #f 1 2 3 #f #f)))

(define (days-in-month year month)
  "Return the number of days of MONTH in YEAR."
  (case month
    ((4 6 9 11) 30)
    ((2) (if (and (zero? (modulo year 4))
                  (or (not (zero? (modulo year 100)))
                      (zero? (modulo year 400))))
             29
             28))
    (else 31)))

(define (valid-date-time-text? kind text)
  "Return #t if TEXT is a date or time of KIND as TOML reads it."
  (match (assq-ref %date-time-syntax kind)
    ((rx year month day hour minute second offset-hour offset-minute)
     (let ((m (regexp-exec rx text)))
       (define (part index)
         (and index
              (match:substring m index)
              (string->number (match:substring m index))))
       (define (in-range? index low high)
         (let ((value (part index)))
           (or (not value) (<= low value high))))
       (and m
            (in-range? month 1 12)
            (or (not day)
                (<= 1 (part day) (days-in-month (part year) (part month))))
            (in-range? hour 0 23)
            (in-range? minute 0 59)
            (in-range? second 0 59)
            (in-range? offset-hour 0 23)
            (in-range? offset-minute 0 59))))))

(define (date->date-text date)
  (format #f "~4,'0d-~2,'0d-~2,'0d"
          (srfi-19:date-year date) (srfi-19:date-month date)
          (srfi-19:date-day date)))

(define (date->time-text date)
  (let ((nanosecond (srfi-19:date-nanosecond date)))
    (string-append
     (format #f "~2,'0d:~2,'0d:~2,'0d"
             (srfi-19:date-hour date) (srfi-19:date-minute date)
             (srfi-19:date-second date))
     (if (zero? nanosecond)
         ""
         (string-append
          "."
          (string-trim-right (format #f "~9,'0d" nanosecond) #\0))))))

(define (date->offset-text date)
  (let ((offset (srfi-19:date-zone-offset date)))
    (if (zero? offset)
        "Z"
        (format #f "~a~2,'0d:~2,'0d"
                (if (negative? offset) "-" "+")
                (quotient (abs offset) 3600)
                (quotient (remainder (abs offset) 3600) 60)))))

(define (make-date-time kind thing)
  "Return the <toml-date-time> of KIND for THING: an SRFI-19 date, an
SRFI-19 time for an offset date-time, or a string in the RFC 3339 form of
KIND."
  (define (date->text date)
    (case kind
      ((offset-date-time)
       (string-append (date->date-text date) "T" (date->time-text date)
                      (date->offset-text date)))
      ((local-date-time)
       (string-append (date->date-text date) "T" (date->time-text date)))
      ((local-date) (date->date-text date))
      ((local-time) (date->time-text date))))
  (cond
   ((srfi-19:date? thing)
    (make-toml-date-time kind (date->text thing)))
   ((and (srfi-19:time? thing) (eq? kind 'offset-date-time))
    (make-toml-date-time
     kind (date->text (srfi-19:time-utc->date
                       (if (eq? (srfi-19:time-type thing) srfi-19:time-utc)
                           thing
                           (srfi-19:time-monotonic->time-utc thing))
                       0))))
   ((and (string? thing) (valid-date-time-text? kind thing))
    (make-toml-date-time kind thing))
   (else
    (raise (formatted-message
            (G_ "toml: not a valid ~a: ~s")
            (assq-ref '((offset-date-time . "offset date-time")
                        (local-date-time . "local date-time")
                        (local-date . "local date")
                        (local-time . "local time"))
                      kind)
            thing)))))

(define (toml-offset-date-time thing)
  "Return a TOML offset date-time value, an instant such as
1979-05-27T07:32:00Z.  THING is an SRFI-19 date, whose zone offset is kept,
an SRFI-19 time, written in UTC, or a string in that form."
  (make-date-time 'offset-date-time thing))

(define (toml-local-date-time thing)
  "Return a TOML local date-time value, such as 1979-05-27T07:32:00, which
names no time zone.  THING is an SRFI-19 date, whose zone offset is dropped,
or a string in that form."
  (make-date-time 'local-date-time thing))

(define (toml-local-date thing)
  "Return a TOML local date value, such as 1979-05-27.  THING is an SRFI-19
date, of which the day is kept, or a string in that form."
  (make-date-time 'local-date thing))

(define (toml-local-time thing)
  "Return a TOML local time value, such as 07:32:00.  THING is an SRFI-19
date, of which the time of day is kept, or a string in that form."
  (make-date-time 'local-time thing))


;;;
;;; Values.
;;;

(define-record-type <toml-array>
  (make-toml-array values)
  toml-array?
  (values toml-array-values))

(define-record-type <toml-inline-table>
  (make-toml-inline-table pairs)
  toml-inline-table?
  (pairs toml-inline-table-pairs))

(define-record-type <toml-raw>
  (make-toml-raw text)
  toml-raw?
  (text toml-raw-text))

(define %integer-minimum (- (expt 2 63)))
(define %integer-maximum (- (expt 2 63) 1))

(define (toml-value? thing)
  "Return #t if THING is a TOML value."
  (or (string? thing)
      (boolean? thing)
      (and (exact-integer? thing)
           (<= %integer-minimum thing %integer-maximum))
      (and (real? thing) (inexact? thing))
      (gexp? thing)
      (file-like? thing)
      (toml-raw? thing)
      (toml-array? thing)
      (toml-inline-table? thing)
      (toml-date-time? thing)
      (srfi-19:date? thing)
      (srfi-19:time? thing)))

(define (check-value value)
  "Return VALUE, or raise when it is not a TOML value."
  (cond
   ((toml-value? value) value)
   ((exact-integer? value)
    (raise (formatted-message
            (G_ "toml: integer ~a does not fit in 64 bits")
            value)))
   (else
    (raise (formatted-message (G_ "toml: unsupported value ~s") value)))))

(define (toml-array . values)
  "Return a TOML array value built from VALUES."
  (make-toml-array (map check-value values)))

(define (toml-inline-table . pairs)
  "Return a TOML inline table value built from PAIRS, each a (KEY . VALUE)
pair."
  (make-toml-inline-table
   (map (lambda (pair)
          (unless (pair? pair)
            (raise (formatted-message
                    (G_ "toml: an inline table takes (KEY . VALUE) pairs, \
got ~s")
                    pair)))
          (cons (toml-key (car pair)) (check-value (cdr pair))))
        pairs)))

(define (toml-raw text)
  "Return a TOML value that is written as TEXT, a string or a gexp that
lowers to one, without quoting or escaping.  It is meant for a gexp that
produces a number or a boolean; TEXT must be a valid TOML value."
  (unless (or (string? text) (gexp? text))
    (raise (formatted-message
            (G_ "toml: a raw value must be a string or a gexp, got ~s")
            text)))
  (make-toml-raw text))


;;;
;;; Nodes.
;;;

(define-record-type <toml-field>
  (make-toml-field key value)
  toml-field?
  (key toml-field-key)
  (value toml-field-value))

(define-record-type <toml-table>
  (make-toml-table key nodes)
  toml-table?
  (key toml-table-key)
  (nodes toml-table-nodes))

(define-record-type <toml-array-of-tables>
  (make-toml-array-of-tables key elements)
  toml-array-of-tables?
  (key toml-array-of-tables-key)
  (elements toml-array-of-tables-elements))

(define-record-type <toml-document>
  (make-toml-document nodes)
  toml-document?
  (nodes toml-document-nodes))

(define (toml-node? thing)
  "Return #t if THING is a TOML node: a field, a table or an array of
tables."
  (or (toml-field? thing)
      (toml-table? thing)
      (toml-array-of-tables? thing)))

(define (check-nodes where nodes)
  "Return NODES, or raise when one of them is not a TOML node.  WHERE says
what NODES belong to."
  (for-each (lambda (node)
              (unless (toml-node? node)
                (raise (formatted-message
                        (G_ "toml: ~a: not a TOML node: ~s")
                        where node))))
            nodes)
  nodes)

(define (toml-field key value)
  "Return a TOML field node for KEY with VALUE."
  (let ((key (toml-key key)))
    (unless (toml-value? value)
      (if (exact-integer? value)
          (raise (formatted-message
                  (G_ "toml: field ~s: integer ~a does not fit in 64 bits")
                  key value))
          (raise (formatted-message
                  (G_ "toml: field ~s: unsupported value ~s")
                  key value))))
    (make-toml-field key value)))

(define (toml-table key . nodes)
  "Return a TOML table node named KEY containing NODES."
  (let ((key (toml-key key)))
    (make-toml-table key (check-nodes (format #f "table ~s" key) nodes))))

(define (toml-array-of-tables key . elements)
  "Return a TOML array-of-tables node named KEY.  Each of ELEMENTS is a list
of nodes describing one table of the array."
  (let ((key (toml-key key)))
    (make-toml-array-of-tables
     key
     (map (lambda (element)
            (unless (list? element)
              (raise (formatted-message
                      (G_ "toml: array of tables ~s: an element must be a \
list of TOML nodes, got ~s")
                      key element)))
            (check-nodes (format #f "array of tables ~s" key) element))
          elements))))

(define (toml-document . nodes)
  "Return a TOML document containing NODES, in order."
  (make-toml-document (check-nodes "document" nodes)))


;;;
;;; Values.
;;;

(define (escape-character character)
  "Return the escaped TOML representation of CHARACTER, a control character,
backslash or double quote."
  (case character
    ((#\\) "\\\\")
    ((#\") "\\\"")
    ((#\x08) "\\b")
    ((#\x09) "\\t")
    ((#\x0a) "\\n")
    ((#\x0c) "\\f")
    ((#\x0d) "\\r")
    (else
     (let ((code (char->integer character)))
       (if (or (< code #x20) (= code #x7f))
           (format #f "\\u~4,'0X" code)
           (string character))))))

(define (escape-string string)
  "Return STRING with the backslashes, double quotes and control characters
escaped for a TOML basic string."
  (apply string-append (map escape-character (string->list string))))

(define %escape-string-expression
  ;; `escape-string' as an expression for the build side, where this module
  ;; is not available: a gexp value is only known there.
  '(lambda (text)
     (string-concatenate
      (map (lambda (character)
             (case character
               ((#\\) "\\\\")
               ((#\") "\\\"")
               ((#\x08) "\\b")
               ((#\x09) "\\t")
               ((#\x0a) "\\n")
               ((#\x0c) "\\f")
               ((#\x0d) "\\r")
               (else
                (let ((code (char->integer character)))
                  (if (or (< code 32) (= code 127))
                      (string-append
                       "\\u"
                       (string-pad (string-upcase (number->string code 16))
                                   4 #\0))
                      (string character))))))
           (string->list text)))))

(define (bare-key-character? character)
  "Return #t if CHARACTER may appear in an unquoted TOML key."
  (or (and (char>=? character #\0) (char<=? character #\9))
      (and (char>=? character #\A) (char<=? character #\Z))
      (and (char>=? character #\a) (char<=? character #\z))
      (eq? character #\-)
      (eq? character #\_)))

(define (bare-key? key)
  "Return #t if KEY can be emitted without quoting, i.e. it is a non-empty
string of `[A-Za-z0-9_-]' characters."
  (and (string? key)
       (> (string-length key) 0)
       (let loop ((index 0))
         (or (= index (string-length key))
             (and (bare-key-character? (string-ref key index))
                  (loop (+ index 1)))))))

(define (quote-key key)
  "Return KEY, quoted as a TOML basic string unless it is a bare key."
  (if (bare-key? key)
      key
      (string-append "\"" (escape-string key) "\"")))

(define (join-fragments fragments)
  "Concatenate FRAGMENTS, each a string or a gexp, into a gexp.  They are
spliced one at a time because `gexp->approximate-sexp', which the tests use,
does not recurse into a spliced list of gexps."
  (fold (lambda (fragment result)
          #~(string-append #$result #$fragment))
        #~""
        fragments))

(define (separate-fragments separator fragments)
  "Return FRAGMENTS with SEPARATOR inserted between consecutive elements."
  (match fragments
    (() '())
    ((first . rest)
     (append (list first)
             (append-map (lambda (fragment) (list separator fragment)) rest)))))

(define (float->string value)
  "Return VALUE, an inexact real, as a TOML float."
  (cond
   ((nan? value) "nan")
   ((inf? value) (if (positive? value) "inf" "-inf"))
   (else
    (let ((string (number->string value)))
      ;; A TOML float must contain a decimal point or an exponent.
      (if (string-index string (char-set #\. #\e #\E))
          string
          (string-append string ".0"))))))

(define (toml-value->string value)
  "Return VALUE serialized as a TOML value fragment (a string or a gexp)."
  (cond
   ((gexp? value)
    #~(string-append "\"" (#$%escape-string-expression #$value) "\""))
   ((file-like? value)
    (toml-value->string #~#$value))
   ((string? value)
    (string-append "\"" (escape-string value) "\""))
   ((boolean? value)
    (if value "true" "false"))
   ((exact-integer? value)
    (number->string value))
   ((and (real? value) (inexact? value))
    (float->string value))
   ((toml-raw? value)
    (toml-raw-text value))
   ((toml-date-time? value)
    (toml-date-time-text value))
   ((or (srfi-19:date? value) (srfi-19:time? value))
    (toml-date-time-text (toml-offset-date-time value)))
   ((toml-array? value)
    (toml-array->string value))
   ((toml-inline-table? value)
    (toml-inline-table->string value))
   (else
    (raise (formatted-message (G_ "toml: unsupported value ~s") value)))))

(define (toml-array->string array)
  "Return ARRAY serialized as a TOML array fragment."
  (join-fragments
   (append (list "[")
           (separate-fragments ", " (map toml-value->string (toml-array-values array)))
           (list "]"))))

(define (toml-inline-table-pair->string pair)
  "Return PAIR, a (KEY . VALUE) pair, serialized as a TOML inline-table body."
  (join-fragments
   (list (quote-key (car pair))
         " = "
         (toml-value->string (cdr pair)))))

(define (toml-inline-table->string table)
  "Return TABLE serialized as a TOML inline table fragment."
  (let ((pairs (toml-inline-table-pairs table)))
    (if (null? pairs)
        "{}"
        (join-fragments
         (append (list "{ ")
                 (separate-fragments ", " (map toml-inline-table-pair->string pairs))
                 (list " }"))))))


;;;
;;; Emitter.
;;;

(define (path->string path)
  "Return PATH, a list of keys from the root, quoted and joined with dots."
  (string-join (map quote-key path) "."))

(define (duplicate-location path)
  "Return a human-readable description of the table at PATH."
  (if (null? path)
      "the root table"
      (string-append "table [" (path->string path) "]")))

(define (first-duplicate keys)
  "Return the first of KEYS, a list of strings, that occurs again later in
the list, or #f."
  (let loop ((keys keys))
    (match keys
      (() #f)
      ((key . rest)
       (if (member key rest) key (loop rest))))))

(define (check-keys path fields tables arrays)
  "Raise if FIELDS, TABLES and ARRAYS, the nodes of the table at PATH, would
define a key twice: two fields or two tables with one key, or one key used
by nodes of different kinds.  Several arrays of tables may share a key; TOML
reads them as one array."
  (let ((field-keys (map toml-field-key fields))
        (table-keys (map toml-table-key tables))
        (array-keys (delete-duplicates (map toml-array-of-tables-key arrays))))
    (define-syntax-rule (fail message key)
      (raise (formatted-message message key (duplicate-location path))))
    (and=> (first-duplicate field-keys)
           (lambda (key)
             (fail (G_ "toml: duplicate scalar key ~s in ~a") key)))
    (and=> (first-duplicate table-keys)
           (lambda (key)
             (fail (G_ "toml: table ~s is declared more than once in ~a")
                   key)))
    (and=> (find (lambda (key) (member key field-keys))
                 (append table-keys array-keys))
           (lambda (key)
             (fail (G_ "toml: key ~s is both a field and a table in ~a")
                   key)))
    (and=> (find (lambda (key) (member key table-keys)) array-keys)
           (lambda (key)
             (fail (G_ "toml: key ~s is both a table and an array of tables \
in ~a")
                   key)))))

(define (toml-field->line field)
  "Return FIELD serialized as a `key = value' line, without a newline."
  (join-fragments
   (list (quote-key (toml-field-key field))
         " = "
         (toml-value->string (toml-field-value field)))))

(define (emit-header header lines)
  "Cons HEADER onto the reversed LINES, preceded by a blank line unless LINES
is empty."
  (if (null? lines)
      (cons header lines)
      (cons header (cons 'blank lines))))

(define (emit-table path nodes lines)
  "Emit the body of the table at PATH containing NODES onto the reversed
LINES and return the updated reversed list; the caller emits the table's own
header.  Fields come first, then child tables, then arrays of tables, so that
an element's sub-tables attach to that element."
  (let ((fields (filter toml-field? nodes))
        (tables (filter toml-table? nodes))
        (arrays (filter toml-array-of-tables? nodes)))
    (check-keys path fields tables arrays)
    (let* ((lines (fold (lambda (field lines)
                          (cons (toml-field->line field) lines))
                        lines fields))
           (lines (let tables-loop ((tables tables) (lines lines))
                    (match tables
                      (() lines)
                      ((table . rest)
                       (let* ((child (append path (list (toml-table-key table))))
                              (lines (emit-header
                                      (string-append "[" (path->string child) "]")
                                      lines))
                              (lines (emit-table child (toml-table-nodes table)
                                                 lines)))
                         (tables-loop rest lines))))))
           (lines (let arrays-loop ((arrays arrays) (lines lines))
                    (match arrays
                      (() lines)
                      ((array . rest)
                       (let* ((child (append path
                                             (list (toml-array-of-tables-key array))))
                              (lines (let elements-loop
                                         ((elements (toml-array-of-tables-elements array))
                                          (lines lines))
                                       (match elements
                                         (() lines)
                                         ((element . element-rest)
                                          (let* ((lines
                                                  (emit-header
                                                   (string-append
                                                    "[[" (path->string child) "]]")
                                                   lines))
                                                 (lines (emit-table child element lines)))
                                            (elements-loop element-rest lines)))))))
                         (arrays-loop rest lines)))))))
      lines)))

(define (toml-document->string document)
  "Return a gexp that lowers to the TOML text of DOCUMENT."
  (unless (toml-document? document)
    (raise (formatted-message (G_ "toml: not a TOML document: ~s") document)))
  (let* ((lines (emit-table '() (toml-document-nodes document) '()))
         (chunks (map (lambda (line)
                        (if (eq? line 'blank)
                            "\n"
                            #~(string-append #$line "\n")))
                      (reverse lines))))
    (join-fragments chunks)))
