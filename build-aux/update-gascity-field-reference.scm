;;; update-gascity-field-reference.scm --- regenerate the field tables of
;;; docs/gascity-service.org from the Gas City configuration records.
;;;
;;; Run it from the top of the checkout, in the development shell:
;;;
;;;   ./pre-inst-env guile --no-auto-compile \
;;;     build-aux/update-gascity-field-reference.scm
;;;
;;; For every section `*** =gascity-…-configuration= --- …' of the field
;;; reference, the table is rewritten from the `…-fields' of that record: the
;;; TOML key, the field, its type and its docstring.  The "Validation" column
;;; is prose and is kept for the fields that have one.  With `--check' the
;;; file is not written and the exit status says whether it is up to date.

(use-modules (gnu services configuration)
             (ice-9 match)
             (ice-9 rdelim)
             (ice-9 regex)
             (ice-9 textual-ports)
             (r0man guix services gascity)
             (r0man guix services gascity fields)
             (r0man guix toml configuration)
             (srfi srfi-1)
             (srfi srfi-26))

(define %file "docs/gascity-service.org")

(define (fields-of stem)
  "Return the `…-fields' list of the configuration named STEM, or #f."
  (let ((variable (module-variable (current-module)
                                   (symbol-append stem '-fields))))
    (and variable (variable-ref variable))))

(define (type-description type)
  "Return what the field type TYPE, a symbol, accepts, as Org text."
  (let loop ((name (symbol->string type)) (required? #t))
    (cond
     ((string-prefix? "maybe-" name)
      (loop (string-drop name 6) #f))
     ((string-prefix? "required-" name)
      (string-append (loop (string-drop name 9) #f) ", required"))
     ((string-prefix? "list-of-gascity-" name)
      (format #f "list of =<~a>=" (string-drop name 8)))
     ((string-prefix? "alist-of-gascity-" name)
      (format #f "alist of names to =<~a>=" (string-drop name 9)))
     ((string-suffix? "-configuration" name)
      (format #f "=<~a>=" name))
     (else
      (or (assoc-ref '(("string-or-gexp" . "string or gexp")
                       ("list-of-strings" . "list of strings")
                       ("list-of-strings-or-gexps"
                        . "list of strings or gexps")
                       ("list-of-string-lists" . "list of lists of strings")
                       ("string-map" . "alist of strings")
                       ("duration" . "string (Go duration)")
                       ("gascity-ops-mode" . "string")
                       ("gascity-merge-queue-policy" . "string")
                       ("anything" . "see the description"))
                     name)
          name)))))

(define (org-text docstring)
  "Return DOCSTRING on one line, with `code' quotes turned into Org verbatim
markup and the characters that end a table cell escaped."
  (let* ((text (string-join (string-tokenize docstring) " "))
         (text (regexp-substitute/global #f "`([^`']+)'" text
                                         'pre "=" 1 "=" 'post))
         (text (regexp-substitute/global #f "\\|" text
                                         'pre "\\vert{}" 'post)))
    text))

(define (table-rows stem validations)
  "Return the rows of the field table of the configuration STEM.  VALIDATIONS
is an alist of field name to the text of its Validation cell."
  (let ((fields (fields-of stem)))
    (append
     (list "| TOML key | Field | Type | Validation | Description |"
           "|----------+-------+------+------------+-------------|")
     (map (lambda (field)
            (let* ((name (configuration-field-name field))
                   (key (or (assq-ref (call-with-toml-conventions
                                       gascity-conventions
                                       (lambda ()
                                         (toml-configuration-keys stem fields)))
                                      name)
                            "")))
              (format #f "| ~a | =~a= | ~a | ~a | ~a |"
                      (if (string-null? key) "" (string-append "=" key "="))
                      name
                      (type-description (configuration-field-type field))
                      (or (assoc-ref validations (symbol->string name)) "")
                      (org-text (configuration-field-documentation field)))))
          fields))))

(define %heading-rx
  (make-regexp "^\\*\\*\\* =(gascity-[a-z0-9-]+-configuration)= "))

(define (table-line? line)
  (string-prefix? "|" line))

(define (row-validation line)
  "Return the field and the Validation cell of LINE, a row of a field table,
as a pair, or #f for a rule or the header."
  (match (map string-trim-both (string-split line #\|))
    (("" key field type validation . _)
     (and (string-prefix? "=" field)
          (cons (string-trim-both field #\=) validation)))
    (_ #f)))

(define (regenerate lines)
  "Return LINES, the lines of the manual, with the table of every record
section regenerated."
  (let loop ((lines lines) (stem #f) (result '()))
    (match lines
      (() (reverse result))
      ((line . rest)
       (let ((heading (regexp-exec %heading-rx line)))
         (cond
          (heading
           (loop rest
                 (let ((stem (string->symbol (match:substring heading 1))))
                   (and (fields-of stem) stem))
                 (cons line result)))
          ((string-prefix? "*" line)
           (loop rest #f (cons line result)))
          ((and stem (table-line? line))
           (let* ((table (take-while table-line? lines))
                  (after (drop-while table-line? lines)))
             (loop after #f
                   (append (reverse
                            (table-rows stem (filter-map row-validation table)))
                           result))))
          (else
           (loop rest stem (cons line result)))))))))

(define (documented-records lines)
  (filter-map (lambda (line)
                (and=> (regexp-exec %heading-rx line)
                       (lambda (m) (match:substring m 1))))
              lines))

(let* ((old (call-with-input-file %file get-string-all))
       (lines (string-split old #\newline))
       (new (string-join (regenerate lines) "\n")))
  (cond
   ((member "--check" (command-line))
    (unless (string=? old new)
      (format (current-error-port)
              "~a is out of date; run ~a~%" %file (car (command-line)))
      (exit 1)))
   (else
    (call-with-output-file %file (cut display new <>))
    (format #t "~a: ~a record tables~%" %file
            (length (documented-records lines))))))
