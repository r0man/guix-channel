;;; Unit tests for the record field serializers and the `extra-config' merge
;;; in (r0man guix toml configuration).

(define-module (test-r0man-guix-toml-configuration)
  #:use-module ((gnu services configuration)
                #:select (%unset-value define-configuration))
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (guix records)
  #:use-module (r0man guix toml)
  #:use-module (r0man guix toml configuration)
  #:use-module (tests r0man guix toml support)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-64))

(define render render-nodes)

(define (error-message thunk)
  "Call THUNK and return the text of the formatted message it raises, without
the newline `formatted-message' ends it with, or #f if THUNK returns normally.
Any further trailing newline is kept, and makes a test fail."
  (guard (condition ((formatted-message? condition)
                     (let ((text (apply format #f
                                        (formatted-message-string condition)
                                        (formatted-message-arguments
                                         condition))))
                       (if (string-suffix? "\n" text)
                           (string-drop-right text 1)
                           text))))
    (thunk)
    #f))

;; A small service configuration: a server with rules and named backends.

(define-record-type* <test-rule-configuration>
  test-rule-configuration make-test-rule-configuration
  test-rule-configuration?
  (name   test-rule-configuration-name (default 'unset))
  (action test-rule-configuration-action))

(define (test-rule-configuration->toml config)
  (match-record config <test-rule-configuration> (name action)
    (append (toml-serialize-maybe-string "name" name)
            (toml-serialize-string "action" action))))

(define-record-type* <test-server-configuration>
  test-server-configuration make-test-server-configuration
  test-server-configuration?
  (host     test-server-configuration-host)
  (port     test-server-configuration-port (default 'unset))
  (rules    test-server-configuration-rules (default '()))
  (backends test-server-configuration-backends (default '())))

(define (test-server-configuration->toml config)
  (match-record config <test-server-configuration> (host port rules backends)
    (append (toml-serialize-required-string "host" host)
            (toml-serialize-maybe-integer "port" port)
            (toml-serialize-subtables "rule" rules
                                      test-rule-configuration->toml)
            (toml-serialize-alist-subtables "backends" backends
                                            test-rule-configuration->toml))))

(test-begin "toml-configuration")

(test-group "unset values"
  (test-assert "the symbol `unset' is unset"
    (toml-unset? 'unset))

  (test-assert "the `%unset-value' of define-configuration is unset"
    (toml-unset? %unset-value))

  (test-assert "false, the empty string and the empty list are set"
    (not (or (toml-unset? #f) (toml-unset? "") (toml-unset? '()))))

  (test-equal "maybe serializers emit nothing for either marker"
    '()
    (append (toml-serialize-maybe-string "a" 'unset)
            (toml-serialize-maybe-string "a" %unset-value)
            (toml-serialize-maybe-boolean "b" 'unset)
            (toml-serialize-maybe-integer "c" %unset-value)
            (toml-serialize-maybe-real "d" 'unset)
            (toml-serialize-string-or-gexp "e" 'unset)
            (toml-serialize-list-of-strings "f" %unset-value)
            (toml-serialize-list-of-string-lists "g" 'unset)
            (toml-serialize-string-map "h" 'unset)
            (toml-serialize-subtable "i" 'unset
                                     test-rule-configuration->toml)
            (toml-serialize-subtables "j" 'unset
                                      test-rule-configuration->toml)
            (toml-serialize-alist-subtables "k" %unset-value
                                            test-rule-configuration->toml)
            (toml-empty-serializer "l" "ignored"))))

(test-group "scalars, arrays and inline tables"
  (test-equal "each type lowers to its TOML form"
    (string-append "s = \"text\"\n"
                   "g = \"/bin/tool\"\n"
                   "t = true\n"
                   "f = false\n"
                   "i = 7\n"
                   "r = 0.5\n"
                   "whole = 15.0\n"
                   "l = [\"a\", \"b\"]\n"
                   "ll = [[\"a\"], [\"b\", \"c\"]]\n"
                   "m = { K = \"v\", sym = \"w\" }\n")
    (render
     (append (toml-serialize-string "s" "text")
             (toml-serialize-string-or-gexp "g" #~(string-append "/bin" "/tool"))
             (toml-serialize-boolean "t" 'anything)
             (toml-serialize-maybe-boolean "f" #f)
             (toml-serialize-integer "i" 7)
             (toml-serialize-real "r" 1/2)
             (toml-serialize-maybe-real "whole" 15)
             (toml-serialize-list-of-strings "l" '("a" "b"))
             (toml-serialize-list-of-string-lists "ll" '(("a") ("b" "c")))
             (toml-serialize-string-map "m" '(("K" . "v") (sym . "w")))))))

(test-group "nested records"
  (test-equal "a list is an array of tables, an alist a table of subtables"
    (string-append "host = \"example.org\"\n"
                   "port = 8080\n"
                   "\n"
                   "[backends]\n"
                   "\n"
                   "[backends.main]\n"
                   "action = \"forward\"\n"
                   "\n"
                   "[[rule]]\n"
                   "name = \"first\"\n"
                   "action = \"allow\"\n"
                   "\n"
                   "[[rule]]\n"
                   "action = \"deny\"\n")
    (render
     (test-server-configuration->toml
      (test-server-configuration
       (host "example.org")
       (port 8080)
       (rules (list (test-rule-configuration (name "first") (action "allow"))
                    (test-rule-configuration (action "deny"))))
       (backends `(("main" . ,(test-rule-configuration
                               (action "forward")))))))))

  (test-equal "a subtable with an empty body is omitted"
    '()
    (toml-serialize-subtable "empty" 'anything (const '()))))

(test-group "errors"
  (test-equal "the default service name is `toml'"
    "toml: field 's' must be a string, got 1"
    (error-message (lambda () (toml-serialize-string "s" 1))))

  (test-equal "the service name is a parameter"
    "foo: field 'host' is required and must be a non-empty string, got \" \""
    (error-message
     (lambda ()
       (parameterize ((%toml-configuration-name "foo"))
         (toml-serialize-required-string "host" " ")))))

  (test-equal "an element of an array of tables is named by index and name"
    "foo: rule[1] 'second': field 'action' must be a string, got 2"
    (error-message
     (lambda ()
       (parameterize ((%toml-configuration-name "foo"))
         (test-server-configuration->toml
          (test-server-configuration
           (host "h")
           (rules (list (test-rule-configuration (action "ok"))
                        (test-rule-configuration (name "second")
                                                 (action 2))))))))))

  (test-equal "the identity fields are a parameter"
    "toml: rule[0]: field 'action' must be a string, got 2"
    (error-message
     (lambda ()
       (parameterize ((%toml-identity-fields '()))
         (toml-serialize-subtables
          "rule"
          (list (test-rule-configuration (name "n") (action 2)))
          test-rule-configuration->toml)))))

  (test-equal "a named subtable is named by its path"
    "toml: backends.main: field 'action' must be a string, got 2"
    (error-message
     (lambda ()
       (toml-serialize-alist-subtables
        "backends"
        `(("main" . ,(test-rule-configuration (action 2))))
        test-rule-configuration->toml))))

  (test-equal "contexts nest, outermost first"
    "toml: outer: inner: field 's' must be a string, got 1"
    (error-message
     (lambda ()
       (toml-call-with-context
        "outer"
        (lambda ()
          (toml-call-with-context
           "inner"
           (lambda () (toml-serialize-string "s" 1))))))))

  (test-equal "an error of another service is left alone"
    "bar: broken"
    (error-message
     (lambda ()
       (toml-call-with-context
        "outer"
        (lambda () (raise (formatted-message (G_ "bar: broken"))))))))

  (test-equal "a record of the wrong type is refused"
    (string-append "toml: rule[0]: field 'rule' (record field 'rules') must be a "
                   "<test-rule-configuration> record, got \"oops\"")
    (error-message
     (lambda ()
       (parameterize ((%toml-key-overrides '((rules . "rule"))))
         (toml-serialize-subtables "rule" '("oops")
                                   test-rule-configuration->toml)))))

  (test-equal "a name used twice in an alist of subtables is refused"
    "toml: field 'backends' has the name \"a\" more than once"
    (error-message
     (lambda ()
       (toml-serialize-alist-subtables
        "backends"
        `(("a" . ,(test-rule-configuration (action "x")))
          (a . ,(test-rule-configuration (action "y"))))
        test-rule-configuration->toml))))

  (test-equal "a string map with a value that is not a string is refused"
    (string-append "toml: field 'env' must be an alist of strings to strings, "
                   "such as ((\"KEY\" . \"value\")), got ((\"A\" . 1))")
    (error-message
     (lambda () (toml-serialize-string-map "env" '(("A" . 1)))))))

;;;
;;; A service written with `define-configuration' only: a proxy with
;;; listeners, each with routes; no record has a hand-written serializer.
;;;

(define proxy-conventions
  (toml-conventions
   #:name "proxy"
   #:keys '((routes . "route")
            ((proxy-configuration . listeners) . "listener")
            (replace? . "_replace"))
   #:identity-fields '(name path)))

(define-toml-serializers proxy- proxy-conventions)

(define-toml-enumeration proxy-action ("allow" "deny" "forward")
  (prefix proxy-)
  (conventions proxy-conventions))

(define-toml-enumeration proxy-protocol ("http" "https")
  (prefix proxy-)
  (conventions proxy-conventions)
  (allow-empty? #f))

(define-toml-bounded-integer proxy-port 1 65535
  (prefix proxy-)
  (conventions proxy-conventions))

(define-configuration proxy-route-configuration
  (path     required-string "The path prefix the route matches.")
  (action   maybe-proxy-action "What to do with a request.")
  (backend  maybe-string-or-gexp "The backend a request is forwarded to.")
  (weight   maybe-real "The share of the traffic.")
  (replace? maybe-boolean "Replace the routes of the same path.")
  (prefix proxy-))

(define (validate-proxy-route config)
  (when (and (equal? (proxy-route-configuration-action config) "forward")
             (toml-unset? (proxy-route-configuration-backend config)))
    (raise (formatted-message
            (G_ "proxy: proxy-route-configuration: a route that forwards \
needs a 'backend'")))))

(define-toml-record proxy-route-configuration
  (prefix proxy-)
  (conventions proxy-conventions)
  (validate validate-proxy-route))

(define-configuration proxy-tls-configuration
  (certificate maybe-string "The certificate file.")
  (verify?     maybe-boolean "Whether to verify the client.")
  (protocols   maybe-list-of-strings "The TLS versions to offer.")
  (prefix proxy-))

(define-toml-record proxy-tls-configuration
  (prefix proxy-)
  (conventions proxy-conventions))

(define-configuration proxy-listener-configuration
  (name     required-string "The name of the listener.")
  (port     proxy-port "The port to listen on.")
  (protocol (proxy-protocol "http") "The protocol spoken.")
  (tls      maybe-proxy-tls-configuration "The TLS settings.")
  (routes   (list-of-proxy-route-configuration '()) "The routes, in order.")
  (env      maybe-string-map "Environment of the workers.")
  (comment  (string "") "Not part of the file." (serializer proxy-empty-serializer))
  (prefix proxy-))

(define-toml-record proxy-listener-configuration
  (prefix proxy-)
  (conventions proxy-conventions))

(define-configuration proxy-configuration
  (name         required-string "The name of the proxy.")
  (workers      (integer 4) "The number of workers.")
  (debug?       (boolean #f) "Whether to log every request.")
  (listeners    (list-of-proxy-listener-configuration '())
                "The listeners.")
  (upstreams    (alist-of-proxy-tls-configuration '())
                "TLS settings by upstream name.")
  (extra-config (toml-extra-config '()) "TOML nodes for other keys.")
  (prefix proxy-))

(define-toml-record proxy-configuration
  (prefix proxy-)
  (conventions proxy-conventions))

(test-group "define-configuration"
  (test-equal "three levels of records lower to TOML"
    (string-append "name = \"edge\"\n"
                   "workers = 4\n"
                   "debug = false\n"
                   "\n"
                   "[upstreams]\n"
                   "\n"
                   "[upstreams.api]\n"
                   "certificate = \"/etc/api.pem\"\n"
                   "verify = true\n"
                   "\n"
                   "[[listener]]\n"
                   "name = \"web\"\n"
                   "port = 443\n"
                   "protocol = \"https\"\n"
                   "env = { MODE = \"fast\" }\n"
                   "\n"
                   "[listener.tls]\n"
                   "certificate = \"/etc/web.pem\"\n"
                   "protocols = [\"1.3\"]\n"
                   "\n"
                   "[[listener.route]]\n"
                   "path = \"/\"\n"
                   "action = \"forward\"\n"
                   "backend = \"/run/app.sock\"\n"
                   "weight = 0.5\n"
                   "\n"
                   "[[listener.route]]\n"
                   "path = \"/admin\"\n"
                   "action = \"deny\"\n"
                   "_replace = true\n"
                   "\n"
                   "[[listener]]\n"
                   "name = \"plain\"\n"
                   "port = 80\n"
                   "protocol = \"http\"\n")
    (render
     (proxy-configuration->toml
      (proxy-configuration
       (name "edge")
       (upstreams
        `(("api" . ,(proxy-tls-configuration
                     (certificate "/etc/api.pem")
                     (verify? #t)))))
       (listeners
        (list (proxy-listener-configuration
               (name "web")
               (port 443)
               (protocol "https")
               (env '(("MODE" . "fast")))
               (comment "the public one")
               (tls (proxy-tls-configuration
                     (certificate "/etc/web.pem")
                     (protocols '("1.3"))))
               (routes
                (list (proxy-route-configuration
                       (path "/")
                       (action "forward")
                       (backend #~(string-append "/run" "/app.sock"))
                       (weight 1/2))
                      (proxy-route-configuration
                       (path "/admin")
                       (action "deny")
                       (replace? #t)))))
              (proxy-listener-configuration
               (name "plain")
               (port 80))))))))

  (test-equal "the symbol `unset' is accepted where a field may be unset"
    "path = \"/\"\n"
    (render
     (proxy-route-configuration->toml
      (proxy-route-configuration (path "/") (action 'unset)
                                 (weight %unset-value)))))

  (test-equal "the keys of a record"
    '((name . "name") (workers . "workers") (debug? . "debug")
      (listeners . "listener") (upstreams . "upstreams"))
    (parameterize ((%toml-key-overrides
                    '(((proxy-configuration . listeners) . "listener"))))
      (toml-configuration-keys 'proxy-configuration
                               proxy-configuration-fields)))

  (test-equal "a field with the service's empty serializer has no key"
    '(name port protocol tls routes env)
    (map car (toml-configuration-keys 'proxy-listener-configuration
                                      proxy-listener-configuration-fields)))

  (test-equal "a key override for one record does not reach another"
    '("listeners" "listener")
    (parameterize ((%toml-key-overrides
                    '(((proxy-configuration . listeners) . "listener"))))
      (list (toml-field-name->key 'listeners)
            (parameterize ((%toml-record-name "proxy-configuration"))
              (toml-field-name->key 'listeners)))))

  (test-equal "field names become keys"
    '("max_size_bytes" "enabled" "formula_v2" "already_a_key")
    (map toml-field-name->key
         '(max-size-bytes enabled? formula-v2 "already_a_key")))

  (test-equal "extra-config is layered over the generated nodes"
    (string-append "name = \"edge\"\n"
                   "workers = 16\n"
                   "debug = false\n"
                   "trace = true\n"
                   "\n"
                   "[limits]\n"
                   "requests = 100\n")
    (render
     (proxy-configuration->toml
      (proxy-configuration
       (name "edge")
       (extra-config
        (list (toml-field 'workers 16)
              (toml-field 'trace #t)
              (toml-table 'limits (toml-field 'requests 100))))))))

  (test-equal "a value of the wrong type is refused when the record is built"
    '("invalid value 443 for field 'name'"
      "invalid value \"443\" for field 'port'"
      "invalid value \"oops\" for field 'tls'"
      "invalid value (\"oops\") for field 'routes'"
      "invalid value \"oops\" for field 'extra-config'")
    (list
     (error-message (lambda () (proxy-listener-configuration (name 443)
                                                             (port 1))))
     (error-message (lambda () (proxy-listener-configuration (name "n")
                                                             (port "443"))))
     (error-message (lambda () (proxy-listener-configuration
                                (name "n") (port 1) (tls "oops"))))
     (error-message (lambda () (proxy-listener-configuration
                                (name "n") (port 1) (routes '("oops")))))
     (error-message (lambda () (proxy-configuration
                                (name "n") (extra-config "oops"))))))

  (test-assert "a required field must be given"
    (string-prefix? "invalid value "
                    (error-message (lambda () (proxy-configuration)))))

  (test-equal "an error says where in the configuration the value is"
    '("proxy: listener[1] 'web': route[0] '/x': proxy-route-configuration: \
field 'action' must be one of \"allow\", \"deny\", \"forward\", got \"drop\""
      "proxy: listener[0] 'web': proxy-listener-configuration: field 'port' \
must be an integer from 1 to 65535, got 70000"
      "proxy: listener[0] 'web': proxy-listener-configuration: field \
'protocol' must be one of \"http\", \"https\", got \"\""
      "proxy: listener[0] ' ': field 'name' is required and must be a \
non-empty string, got \" \""
      "proxy: upstreams.api: tls: field 'x' must be a string, got 1"
      "proxy: listener[0] 'web': route[0] '/': proxy-route-configuration: a \
route that forwards needs a 'backend'")
    (let ((listener (lambda fields
                      (lambda ()
                        (proxy-configuration->toml
                         (proxy-configuration
                          (name "edge")
                          (listeners fields)))))))
      (list
       (error-message
        (listener
         (proxy-listener-configuration (name "plain") (port 80))
         (proxy-listener-configuration
          (name "web") (port 443)
          (routes (list (proxy-route-configuration
                         (path "/x") (action "drop")))))))
       (error-message
        (listener (proxy-listener-configuration (name "web") (port 70000))))
       (error-message
        (listener (proxy-listener-configuration (name "web") (port 1)
                                                (protocol ""))))
       (error-message
        (listener (proxy-listener-configuration (name " ") (port 1))))
       (error-message
        (lambda ()
          (parameterize ((%toml-configuration-name "proxy"))
            (toml-call-with-context
             "upstreams.api"
             (lambda ()
               (toml-call-with-context
                "tls"
                (lambda ()
                  (raise (formatted-message
                          (G_ "proxy: field 'x' must be a string, \
got 1"))))))))))
       (error-message
        (listener
         (proxy-listener-configuration
          (name "web") (port 443)
          (routes (list (proxy-route-configuration
                         (path "/") (action "forward"))))))))))

  (test-equal "an enumeration lists its values"
    '("allow" "deny" "forward")
    %proxy-action-values))

(test-group "extra-config merge"
  (define generated
    (list (toml-field "name" "generated")
          (toml-field "port" 1)
          (toml-table "tls"
                      (toml-field "enabled" #t)
                      (toml-field "cert" "a.pem"))
          (toml-array-of-tables "rule" (list (toml-field "action" "allow")))))

  (test-equal "no extra nodes leaves the generated nodes as they are"
    generated
    (toml-merge-extra-config generated '()))

  (test-equal "fields are replaced, tables merged, new keys appended"
    (string-append "name = \"generated\"\n"
                   "port = 2\n"
                   "debug = true\n"
                   "\n"
                   "[tls]\n"
                   "enabled = true\n"
                   "cert = \"b.pem\"\n"
                   "key = \"b.key\"\n"
                   "\n"
                   "[[rule]]\n"
                   "action = \"deny\"\n")
    (render
     (toml-merge-extra-config
      generated
      (list (toml-field "port" 2)
            (toml-table "tls"
                        (toml-field "cert" "b.pem")
                        (toml-field "key" "b.key"))
            (toml-array-of-tables "rule" (list (toml-field "action" "deny")))
            (toml-field "debug" #t)))))

  (test-equal "a key declared twice at one level is refused"
    "foo: extra-config declares key 'port' more than once at the same level"
    (error-message
     (lambda ()
       (parameterize ((%toml-configuration-name "foo"))
         (toml-merge-extra-config
          generated
          (list (toml-field "port" 2) (toml-field "port" 3)))))))

  (test-equal "something that is not a node is refused"
    "toml: not a TOML node: \"port = 2\""
    (error-message
     (lambda () (toml-merge-extra-config generated '("port = 2"))))))

(test-rendered-documents)

(test-end "toml-configuration")
