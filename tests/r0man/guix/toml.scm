;;; Unit tests for the TOML representation and emitter in (r0man guix
;;; toml).  `toml-document->string' returns a gexp, so the tests evaluate its
;;; approximate S-expression to get the string.

(define-module (test-r0man-guix-toml)
  #:use-module (guix gexp)
  #:use-module (guix diagnostics)
  #:use-module (r0man guix toml)
  #:use-module (tests r0man guix toml support)
  #:use-module ((srfi srfi-19) #:prefix srfi-19:)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(define (error-text thunk)
  "Return the text of the `formatted-message' THUNK raises, or #f."
  (guard (condition ((formatted-message? condition)
                     (string-trim-right
                      (apply format #f
                             (formatted-message-string condition)
                             (formatted-message-arguments condition))
                      #\newline)))
    (thunk)
    #f))

(define-syntax-rule (raises? body ...)
  "Return #t when evaluating BODY raises, #f otherwise."
  (guard (condition (#t #t))
    body ...
    #f))

(test-begin "toml")

(test-group "string escaping"
  (test-equal "quotes, backslashes, newlines, tabs and control chars"
    "k = \"a\\\"b\\\\c\\nd\\te\\b\\u0001\"\n"
    (render
     (toml-document
      (toml-field "k" (string-append "a\"b\\c\nd\te"
                                     (string (integer->char 8))
                                     (string (integer->char 1))))))))

(test-group "key quoting"
  (test-equal "bare keys are left unquoted, others become basic strings"
    (string-append "simple = 1\n"
                   "with-dash = 2\n"
                   "with_underscore = 3\n"
                   "123 = 4\n"
                   "\"with.dot\" = 5\n"
                   "\"with space\" = 6\n")
    (render
     (toml-document
      (toml-field "simple" 1)
      (toml-field "with-dash" 2)
      (toml-field "with_underscore" 3)
      (toml-field "123" 4)
      (toml-field "with.dot" 5)
      (toml-field "with space" 6)))))

(test-group "value formatting"
  (test-equal "integers are decimal and floats always carry a decimal point"
    (string-append "i = 42\n"
                   "neg = -7\n"
                   "f = 1.5\n"
                   "whole = 2.0\n"
                   "big = 1.0e10\n")
    (render
     (toml-document
      (toml-field "i" 42)
      (toml-field "neg" -7)
      (toml-field "f" 1.5)
      (toml-field "whole" 2.0)
      (toml-field "big" 1e10))))

  (test-equal "booleans"
    "t = true\nf = false\n"
    (render
     (toml-document (toml-field "t" #t) (toml-field "f" #f)))))

(test-group "arrays"
  (test-equal "empty, scalar, string and nested arrays"
    (string-append "empty = []\n"
                   "nums = [1, 2, 3]\n"
                   "strs = [\"x\", \"y\"]\n"
                   "nested = [[1], [2]]\n")
    (render
     (toml-document
      (toml-field "empty" (toml-array))
      (toml-field "nums" (toml-array 1 2 3))
      (toml-field "strs" (toml-array "x" "y"))
      (toml-field "nested" (toml-array (toml-array 1) (toml-array 2)))))))

(test-group "inline tables"
  (test-equal "empty, populated and quoted keys"
    (string-append "empty = {}\n"
                   "simple = { a = 1, b = \"x\" }\n"
                   "dotted = { \"a.b\" = 1 }\n")
    (render
     (toml-document
      (toml-field "empty" (toml-inline-table))
      (toml-field "simple" (toml-inline-table (cons "a" 1) (cons "b" "x")))
      (toml-field "dotted" (toml-inline-table (cons "a.b" 1)))))))

(test-group "nested normal tables"
  (test-equal "fields precede child tables and a header is preceded by a blank line"
    (string-append "root = \"r\"\n"
                   "\n"
                   "[workspace]\n"
                   "name = \"w\"\n"
                   "\n"
                   "[workspace.nested]\n"
                   "k = 1\n")
    (render
     (toml-document
      (toml-field "root" "r")
      (toml-table "workspace"
                  (toml-field "name" "w")
                  (toml-table "nested" (toml-field "k" 1)))))))

(test-group "arrays of tables"
  (test-equal "a single element"
    (string-append "[[agent]]\n"
                   "name = \"a\"\n")
    (render
     (toml-document
      (toml-array-of-tables "agent" (list (toml-field "name" "a"))))))

  (test-equal "several elements each get their own header"
    (string-append "[[agent]]\n"
                   "name = \"a\"\n"
                   "\n"
                   "[[agent]]\n"
                   "name = \"b\"\n")
    (render
     (toml-document
      (toml-array-of-tables "agent"
                            (list (toml-field "name" "a"))
                            (list (toml-field "name" "b"))))))

  (test-equal "a child table attaches to the last array element"
    (string-append "[[rigs]]\n"
                   "path = \"/x\"\n"
                   "\n"
                   "[rigs.patches]\n"
                   "k = 1\n"
                   "\n"
                   "[[rigs]]\n"
                   "path = \"/y\"\n")
    (render
     (toml-document
      (toml-array-of-tables
       "rigs"
       (list (toml-field "path" "/x")
             (toml-table "patches" (toml-field "k" 1)))
       (list (toml-field "path" "/y")))))))

(test-group "sibling ordering"
  (test-equal "fields before child tables before arrays of tables"
    (string-append "ff = 1\n"
                   "\n"
                   "[tt]\n"
                   "x = 1\n"
                   "\n"
                   "[[aa]]\n"
                   "y = 1\n")
    (render
     (toml-document
      (toml-array-of-tables "aa" (list (toml-field "y" 1)))
      (toml-table "tt" (toml-field "x" 1))
      (toml-field "ff" 1)))))

(test-group "symbol keys"
  (test-equal "field, table, array-of-tables and inline-table keys accept symbols"
    (string-append "feature_flag = \"true\"\n"
                   "\n"
                   "[experimental]\n"
                   "k = 1\n"
                   "\n"
                   "[[agent]]\n"
                   "name = \"a\"\n")
    (render
     (toml-document
      (toml-field 'feature_flag "true")
      (toml-table 'experimental (toml-field 'k 1))
      (toml-array-of-tables 'agent (list (toml-field 'name "a"))))))

  (test-equal "inline-table keys accept symbols"
    "env = { FOO = \"bar\" }\n"
    (render
     (toml-document
      (toml-field 'env (toml-inline-table (cons 'FOO "bar"))))))

  (test-equal "symbol and string keys are the same key for duplicate detection"
    "a = 1\n"
    (render (toml-document (toml-field 'a 1)))))

(test-group "golden document"
  (test-equal "a complete multi-section document"
    (string-append "name = \"burningswell\"\n"
                   "enabled = true\n"
                   "\n"
                   "[workspace]\n"
                   "provider = \"claude\"\n"
                   "env = { FOO = \"bar\", HOME = \"/home/x\" }\n"
                   "\n"
                   "[workspace.nested]\n"
                   "k = 1\n"
                   "\n"
                   "[providers]\n"
                   "\n"
                   "[providers.claude]\n"
                   "base = \"anthropic\"\n"
                   "\n"
                   "[[agent]]\n"
                   "name = \"a\"\n"
                   "model = \"opus\"\n"
                   "\n"
                   "[[agent]]\n"
                   "name = \"b\"\n")
    (render
     (toml-document
      (toml-field "name" "burningswell")
      (toml-field "enabled" #t)
      (toml-table "workspace"
                  (toml-field "provider" "claude")
                  (toml-field "env" (toml-inline-table
                                     (cons "FOO" "bar")
                                     (cons "HOME" "/home/x")))
                  (toml-table "nested" (toml-field "k" 1)))
      (toml-table "providers"
                  (toml-table "claude" (toml-field "base" "anthropic")))
      (toml-array-of-tables "agent"
                            (list (toml-field "name" "a")
                                  (toml-field "model" "opus"))
                            (list (toml-field "name" "b")))))))

(test-group "special floats"
  (test-equal "infinities and not-a-number use TOML's spelling"
    "a = inf\nb = -inf\nc = nan\n"
    (render
     (toml-document
      (toml-field "a" (inf))
      (toml-field "b" (- (inf)))
      (toml-field "c" (nan))))))

(test-group "dates and times"
  (test-equal "the four kinds, from strings"
    (string-append "odt = 1979-05-27T07:32:00Z\n"
                   "odt2 = 1979-05-27T00:32:00.999999-07:00\n"
                   "ldt = 1979-05-27T07:32:00\n"
                   "ld = 1979-05-27\n"
                   "lt = 07:32:00\n")
    (render
     (toml-document
      (toml-field "odt" (toml-offset-date-time "1979-05-27T07:32:00Z"))
      (toml-field "odt2" (toml-offset-date-time
                          "1979-05-27T00:32:00.999999-07:00"))
      (toml-field "ldt" (toml-local-date-time "1979-05-27T07:32:00"))
      (toml-field "ld" (toml-local-date "1979-05-27"))
      (toml-field "lt" (toml-local-time "07:32:00")))))

  (test-equal "the four kinds, from an SRFI-19 date"
    (string-append "odt = 2026-12-04T09:05:03+01:00\n"
                   "utc = 2026-12-04T09:05:03Z\n"
                   "ldt = 2026-12-04T09:05:03\n"
                   "ld = 2026-12-04\n"
                   "lt = 09:05:03\n"
                   "frac = 09:05:03.5\n")
    (let ((date (srfi-19:make-date 0 3 5 9 4 12 2026 3600)))
      (render
       (toml-document
        (toml-field "odt" (toml-offset-date-time date))
        (toml-field "utc" (toml-offset-date-time
                           (srfi-19:make-date 0 3 5 9 4 12 2026 0)))
        (toml-field "ldt" (toml-local-date-time date))
        (toml-field "ld" (toml-local-date date))
        (toml-field "lt" (toml-local-time date))
        (toml-field "frac" (toml-local-time
                            (srfi-19:make-date 500000000 3 5 9 4 12 2026
                                               0)))))))

  (test-equal "a bare SRFI-19 date or time is an offset date-time"
    (string-append "date = 2026-12-04T09:05:03-05:00\n"
                   "time = 1970-01-01T00:01:40Z\n"
                   "list = [1970-01-01T00:00:00Z]\n")
    (render
     (toml-document
      (toml-field "date" (srfi-19:make-date 0 3 5 9 4 12 2026 -18000))
      (toml-field "time" (srfi-19:make-time srfi-19:time-utc 0 100))
      (toml-field "list" (toml-array
                          (srfi-19:make-time srfi-19:time-utc 0 0))))))

  (test-equal "a string that is not of the kind is refused"
    '("toml: not a valid offset date-time: \"1979-05-27T07:32:00\""
      "toml: not a valid local date-time: \"1979-05-27\""
      "toml: not a valid local date: \"1979-02-30\""
      "toml: not a valid local date: \"1979-13-01\""
      "toml: not a valid local time: \"24:00:00\""
      "toml: not a valid local time: 7")
    (list
     (error-text (lambda () (toml-offset-date-time "1979-05-27T07:32:00")))
     (error-text (lambda () (toml-local-date-time "1979-05-27")))
     (error-text (lambda () (toml-local-date "1979-02-30")))
     (error-text (lambda () (toml-local-date "1979-13-01")))
     (error-text (lambda () (toml-local-time "24:00:00")))
     (error-text (lambda () (toml-local-time 7)))))

  (test-assert "29 February exists in a leap year only"
    (and (toml-date-time? (toml-local-date "2024-02-29"))
         (not (error-text (lambda () (toml-local-date "2000-02-29"))))
         (error-text (lambda () (toml-local-date "1900-02-29")))
         #t)))

(test-group "integers"
  (test-equal "the signed 64-bit bounds are accepted"
    "min = -9223372036854775808\nmax = 9223372036854775807\n"
    (render
     (toml-document
      (toml-field "min" (- (expt 2 63)))
      (toml-field "max" (- (expt 2 63) 1)))))

  (test-equal "an integer outside the signed 64-bit range is refused"
    '("toml: field \"n\": integer 9223372036854775808 does not fit in 64 bits"
      "toml: integer -9223372036854775809 does not fit in 64 bits")
    (list (error-text (lambda () (toml-field "n" (expt 2 63))))
          (error-text (lambda () (toml-array (- (- (expt 2 63)) 1)))))))

(test-group "malformed nodes"
  (test-equal "something that is not a node is refused where it is built"
    '("toml: document: not a TOML node: \"a = 1\""
      "toml: table \"t\": not a TOML node: 42"
      "toml: array of tables \"a\": not a TOML node: #f"
      "toml: array of tables \"a\": an element must be a list of TOML \
nodes, got \"x\""
      "toml: field \"k\": unsupported value (1 2)"
      "toml: field \"k\": unsupported value 1/2"
      "toml: unsupported value sym"
      "toml: an inline table takes (KEY . VALUE) pairs, got 1"
      "toml: a key must be a string or a symbol, got 7")
    (list
     (error-text (lambda () (toml-document "a = 1")))
     (error-text (lambda () (toml-table "t" 42)))
     (error-text (lambda () (toml-array-of-tables "a" (list #f))))
     (error-text (lambda () (toml-array-of-tables "a" "x")))
     (error-text (lambda () (toml-field "k" '(1 2))))
     (error-text (lambda () (toml-field "k" 1/2)))
     (error-text (lambda () (toml-array 'sym)))
     (error-text (lambda () (toml-inline-table 1)))
     (error-text (lambda () (toml-field 7 1)))))

  (test-equal "what is not a document is refused"
    "toml: not a TOML document: (1)"
    (error-text (lambda () (toml-document->string '(1))))))

(test-group "key collisions"
  (test-equal "a key may be defined once in a table"
    '("toml: duplicate scalar key \"a\" in the root table"
      "toml: duplicate scalar key \"a\" in table [t.u]"
      "toml: table \"t\" is declared more than once in the root table"
      "toml: key \"a\" is both a field and a table in the root table"
      "toml: key \"a\" is both a field and a table in table [t]"
      "toml: key \"a\" is both a table and an array of tables in the \
root table")
    (map (lambda (document)
           (error-text (lambda () (toml-document->string document))))
         (list
          (toml-document (toml-field "a" 1) (toml-field "a" 2))
          (toml-document
           (toml-table "t" (toml-table "u" (toml-field "a" 1)
                                       (toml-field 'a 2))))
          (toml-document (toml-table "t" (toml-field "a" 1))
                         (toml-table "t" (toml-field "b" 1)))
          (toml-document (toml-field "a" 1)
                         (toml-table "a" (toml-field "b" 1)))
          (toml-document
           (toml-table "t" (toml-field "a" 1)
                       (toml-array-of-tables "a" (list (toml-field "b" 1)))))
          (toml-document
           (toml-table "a" (toml-field "b" 1))
           (toml-array-of-tables "a" (list (toml-field "b" 1)))))))

  (test-equal "two arrays of tables with one key are one array"
    "[[a]]\nb = 1\n\n[[a]]\nb = 2\n"
    (render
     (toml-document
      (toml-array-of-tables "a" (list (toml-field "b" 1)))
      (toml-array-of-tables "a" (list (toml-field "b" 2))))))

  (test-equal "the same key in different tables is fine"
    "[a]\nk = 1\n\n[b]\nk = 2\n"
    (render
     (toml-document
      (toml-table "a" (toml-field "k" 1))
      (toml-table "b" (toml-field "k" 2))))))

(test-group "duplicate scalar keys"
  (test-assert "duplicate scalar keys are rejected"
    (raises? (toml-document->string
              (toml-document (toml-field "a" 1) (toml-field "a" 2)))))

  (test-assert "duplicate keys are accepted when spelled differently"
    (guard (condition (#t #f))
      (toml-document->string
       (toml-document (toml-field "a" 1) (toml-field "b" 2)))
      #t)))

(test-group "gexps"
  (test-assert "toml-document->string always returns a gexp"
    (gexp? (toml-document->string (toml-document (toml-field "a" 1)))))

  (test-equal "an empty document lowers to the empty string"
    ""
    (render (toml-document)))

  (test-equal "a gexp-valued string field is spliced between the quotes"
    "cmd = \"splice\"\n"
    (render
     (toml-document
      (toml-field "cmd" #~(string-append "sp" "lice")))))

  (test-equal "a gexp-valued string is escaped when the document is built"
    "cmd = \"say \\\"hi\\\" C:\\\\x\\ttab\\u0001\"\n"
    (render
     (toml-document
      (toml-field "cmd" #~(string-append "say \"hi\" C:\\x\ttab"
                                         (string (integer->char 1)))))))

  (test-equal "a gexp inside an array and an inline table"
    "a = [\"x\\\"y\"]\nt = { k = \"x\\\"y\" }\n"
    (let ((value #~(string-append "x" "\"y")))
      (render
       (toml-document
        (toml-field "a" (toml-array value))
        (toml-field "t" (toml-inline-table (cons "k" value)))))))

  (test-equal "a raw value is written as it is"
    "port = 8080\nflag = true\nlist = [1, 2.5]\n"
    (render
     (toml-document
      (toml-field "port" (toml-raw #~(number->string (+ 8000 80))))
      (toml-field "flag" (toml-raw "true"))
      (toml-field "list" (toml-array 1 (toml-raw "2.5"))))))

  (test-equal "a raw value is a string or a gexp"
    "toml: a raw value must be a string or a gexp, got 8080"
    (error-text (lambda () (toml-raw 8080))))

  (test-equal "a file-like object stands for its store file name"
    "file = \"/nonexistent\"\n"
    (let ((sexp (gexp->approximate-sexp
                 (toml-document->string
                  (toml-document
                   (toml-field "file" (plain-file "f" "text")))))))
      (eval (let loop ((thing sexp))
              (cond ((gexp? thing) (loop (gexp->approximate-sexp thing)))
                    ((equal? thing '(*approximate*)) "/nonexistent")
                    ((pair? thing) (cons (loop (car thing)) (loop (cdr thing))))
                    (else thing)))
            (current-module)))))

(test-rendered-documents)

(test-end "toml")
