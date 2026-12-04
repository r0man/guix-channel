;;; Shared helpers for the tests that render TOML documents.
;;; Copyright © 2026 Roman Scherer <roman@burningswell.com>

(define-module (tests r0man guix toml support)
  #:use-module (guix gexp)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (r0man guix toml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64)
  #:export (eval-gexp
            render
            render-nodes
            invalid-rendered-documents
            test-rendered-documents))

(define %rendered-documents
  ;; Every document `render' produced in this process, newest first.
  '())

(define (eval-gexp x)
  "Evaluate the approximate S-expression of the gexp X in the current module
and return its value."
  (eval (gexp->approximate-sexp x) (current-module)))

(define (render document)
  "Return the TOML text that DOCUMENT lowers to, and remember it for
`test-rendered-documents'."
  (let ((text (eval-gexp (toml-document->string document))))
    (set! %rendered-documents (cons text %rendered-documents))
    text))

(define (render-nodes nodes)
  "Return the TOML text that NODES, a list of TOML nodes, lowers to."
  (render (apply toml-document nodes)))

(define %python
  (find (lambda (program)
          (search-path (parse-path (or (getenv "PATH") "")) program))
        '("python3" "python")))

(define %check-program
  ;; Read NUL-separated documents from the file named by the argument and
  ;; print, one per line, the number and the error of each that is not TOML.
  "import sys, tomllib
for index, text in enumerate(open(sys.argv[1], encoding='utf-8').read().split('\\0')):
    try:
        tomllib.loads(text)
    except Exception as error:
        print(index, repr(str(error)))
")

(define (invalid-rendered-documents)
  "Return, as a list of (TEXT . ERROR) pairs, the documents rendered so far
that Python's `tomllib' does not parse; or #f when there is no Python."
  (and %python
       (let* ((documents (reverse %rendered-documents))
              (port (mkstemp "/tmp/toml-documents-XXXXXX"))
              (file (port-filename port)))
         (dynamic-wind
           (const #t)
           (lambda ()
             (display (string-join documents "\0") port)
             (close-port port)
             (let* ((pipe (open-pipe* OPEN_READ %python "-c" %check-program
                                      file))
                    (output (get-string-all pipe)))
               (close-pipe pipe)
               (filter-map
                (lambda (line)
                  (let ((space (string-index line #\space)))
                    (and space
                         (cons (list-ref documents
                                         (string->number
                                          (substring line 0 space)))
                               (substring line (+ space 1))))))
                (string-split output #\newline))))
           (lambda () (delete-file file))))))

(define (test-rendered-documents)
  "Run a test that every document rendered so far is TOML to a real parser,
Python's `tomllib'.  The test is skipped when there is no Python."
  (unless %python
    (test-skip 1))
  (test-equal "every rendered document parses with tomllib"
    '()
    (invalid-rendered-documents)))
