;;; Helpers shared by the Gas City unit tests.  Serializers and programs are
;;; gexps; the tests turn them into S-expressions with
;;; `gexp->approximate-sexp' and evaluate or run those.

(define-module (tests r0man guix services gascity test-support)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (r0man guix toml)
  #:use-module (tests r0man guix toml support)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-34)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:re-export (eval-gexp
               render
               render-nodes
               test-rendered-documents)
  #:export (approximate-deeply
            %guix-modules
            module-source
            write-program-source
            run-program
            formatted-message-text
            error-message
            raises?
            with-environment))

(define* (approximate-deeply thing #:key (placeholder "/nonexistent")
                             expand-program-files? (rewrite (const #f)))
  "Return the approximate S-expression of THING, a gexp or a structure holding
gexps, with nested gexps approximated too (`gexp->approximate-sexp' leaves
those as objects).

Store items cannot be approximated: each becomes PLACEHOLDER, a file name that
does not exist by default, or is kept as is when PLACEHOLDER is #f.  With
EXPAND-PROGRAM-FILES?, a program file is replaced by its approximated gexp.
REWRITE is called on every sub-expression first; a true value it returns
replaces that sub-expression."
  (let loop ((thing thing))
    (cond ((rewrite thing) => identity)
          ((gexp? thing) (loop (gexp->approximate-sexp thing)))
          ((and expand-program-files? (program-file? thing))
           (loop (program-file-gexp thing)))
          ((and placeholder
                (or (equal? thing '(*approximate*))
                    (file-like? thing)
                    (file-append? thing)))
           placeholder)
          ((pair? thing) (cons (loop (car thing)) (loop (cdr thing))))
          (else thing))))

(define %guix-modules
  ;; The directory holding (guix build utils), the only module the
  ;; programs under test import.
  (let ((utils (search-path %load-path "guix/build/utils.scm")))
    (dirname (dirname (dirname utils)))))

(define (module-source name)
  "Return the source text of the module NAME, a list of symbols."
  (let ((file (search-path %load-path
                           (string-append
                            (string-join (map symbol->string name) "/")
                            ".scm"))))
    (unless file
      (error "module source not found" name))
    (call-with-input-file file get-string-all)))

(define* (write-program-source program file #:key (rewrite (const #f)))
  "Write the approximate source of PROGRAM, a program file, to FILE so that
plain `guile' can run it.  REWRITE is passed to `approximate-deeply'."
  (call-with-output-file file
    (lambda (port)
      (write (approximate-deeply (program-file-gexp program)
                                 #:rewrite rewrite)
             port))))

(define* (run-program program file #:key (rewrite (const #f)))
  "Write PROGRAM, a program file, to FILE with `write-program-source', run it
as the current user and return its exit status.  Its output goes to the
current error port, the test log, when it fails."
  (write-program-source program file #:rewrite rewrite)
  (let* ((pipe (open-pipe* OPEN_READ "sh" "-c"
                           (string-append "guile --no-auto-compile -L "
                                          %guix-modules " " file " 2>&1")))
         (output (get-string-all pipe))
         (status (status:exit-val (close-pipe pipe))))
    (unless (zero? status)
      (display output (current-error-port)))
    status))

(define (formatted-message-text condition)
  "Return the text of CONDITION, a `formatted-message'."
  (apply format #f
         (formatted-message-string condition)
         (formatted-message-arguments condition)))

(define %reraise (list 'reraise))

(define* (error-message thunk #:key (other-error %reraise))
  "Call THUNK and return the text of the formatted message it raises, or #f
if it returns normally.  Any other condition is raised again, unless
OTHER-ERROR is given: it is then returned instead."
  (guard (condition ((formatted-message? condition)
                     (formatted-message-text condition))
                    ((not (eq? other-error %reraise)) other-error))
    (thunk)
    #f))

(define-syntax-rule (raises? body ...)
  "Return #t when evaluating BODY raises, #f otherwise."
  (guard (condition (#t #t))
    body ...
    #f))

(define (with-environment bindings thunk)
  "Call THUNK with BINDINGS, a list of (NAME . VALUE), in the environment.
A #f VALUE unsets NAME.  The previous environment is restored afterwards."
  (define names (map car bindings))
  (define saved (map (lambda (name) (cons name (getenv name))) names))
  (define (apply-bindings bindings)
    (for-each (lambda (binding)
                (if (cdr binding)
                    (setenv (car binding) (cdr binding))
                    (unsetenv (car binding))))
              bindings))
  (dynamic-wind
    (lambda () (apply-bindings bindings))
    thunk
    (lambda () (apply-bindings saved))))
