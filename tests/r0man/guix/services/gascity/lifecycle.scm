;;; Unit tests for how the activation and the provision one-shot keep a
;;; city in step with `gc': site binding, import syncs, soft reloads, the
;;; Dolt identity and genesis.  `gc' is a shell script that records its
;;; arguments and fails on demand; the programs run as the current user.

(define-module (test-r0man-guix-services-gascity-lifecycle)
  #:use-module (guix build utils)
  #:use-module (guix gexp)
  #:use-module ((r0man guix home services gascity)
                #:select (home-gascity-supervisor-configurations))
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix services gascity script)
  #:use-module (tests r0man guix services gascity test-support)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-64)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports))

(define %root
  (let ((directory (string-append (or (getenv "TMPDIR") "/tmp")
                                  "/gascity-lifecycle-test-"
                                  (number->string (getpid)))))
    (when (file-exists? directory)
      (delete-file-recursively directory))
    (mkdir-p directory)
    directory))

(define (path . components)
  (string-join (cons %root components) "/"))

(define (read-file file)
  (if (file-exists? file)
      (call-with-input-file file get-string-all)
      ""))

(define (touch file)
  (call-with-output-file file (const #t)))

(define %gc-log (path "gc.log"))

(define %gc
  ;; Appends its arguments to `gc.log'; a command fails while its
  ;; `*-fails' file exists.  `init' creates the runtime scaffold, records
  ;; its environment in `gc.env' and rewrites the site binding like gc.
  (let ((file (path "gc")))
    (call-with-output-file file
      (lambda (port)
        (format port "#!~a
# `init --help' is how the provision program asks whether --adopt-store exists.
case \"$1 $2\" in
  'init --help') [ -e ~a ] || echo '      --adopt-store   initialize over a store'
                 exit 0 ;;
esac
echo \"$*\" >> ~a
case \"$1 $2\" in
  'import check') [ -e ~a ] && exit 1 ;;
  'import install') [ -e ~a ] && exit 1 ;;
  'reload --soft') [ -e ~a ] && exit 1 ;;
  'doctor --fix')
    for city; do :; done
    [ -e ~a ] && exit 1
    echo '[imports.core]' >> \"$city/pack.toml\" ;;
  'init --file')
    for city; do :; done
    [ -e \"$city.init-fails\" ] && exit 1
    if [ -e ~a ]; then
      # The stable gc: no store refusal, and an unknown flag is an error.
      case \"$*\" in *--adopt-store*) exit 1 ;; esac
    elif [ -e \"$city/.gc/store\" ] && [ ! -e \"$city/.gc/runtime\" ]; then
      # The newer gc refuses a store binding without the runtime scaffold.
      case \"$*\" in *--adopt-store*) ;; *) exit 1 ;; esac
    fi
    ~a -p \"$city/.gc/runtime\"
    ~a \"$city/.gc/events.jsonl\"
    echo \"USER=$USER LOGNAME=$LOGNAME EXTRA=$GASCITY_TEST_EXTRA PATH=$PATH\" > ~a
    echo 'workspace_name = \"renamed-by-gc\"' > \"$city/.gc/site.toml\" ;;
esac
exit 0
"
                (search-path (parse-path (getenv "PATH")) "sh")
                (path "gc-is-stable")
                %gc-log (path "check-fails") (path "install-fails")
                (path "reload-fails") (path "doctor-fails")
                (path "gc-is-stable")
                ;; The programs replace PATH.
                (which "mkdir") (which "touch") (path "gc.env"))))
    (chmod file #o755)
    file))

(define (gc-calls)
  "Return the `gc' invocations recorded since the last call, one string each."
  (let ((calls (filter (negate string-null?)
                       (string-split (read-file %gc-log) #\newline))))
    (when (file-exists? %gc-log)
      (delete-file %gc-log))
    calls))

(define (use-stand-in-gc expression)
  "Bind `gc' to the stand-in when EXPRESSION is the program's definition of
it; return #f for any other expression."
  (and (pair? expression)
       (eq? 'define (car expression))
       (pair? (cdr expression))
       (eq? 'gc (cadr expression))
       `(define gc ,%gc)))

(define (run program)
  "Run PROGRAM, a program file, as the current user with the stand-in `gc'
and return its exit status."
  (run-program program (path "program.scm") #:rewrite use-stand-in-gc))

(define* (supervisor #:key (install-packs? #f) (soft-reload? #t)
                     (rig-path (path "rig")) (agents 'unset))
  (car (gascity-supervisor-configurations
        (list (gascity-supervisor-configuration
               (port 8372)
               (state-directory (path "state"))
               (log-directory (path "log"))
               (cities (list (gascity-city-configuration
                              (name "town")
                              (directory (path "city"))
                              (install-packs? install-packs?)
                              (soft-reload? soft-reload?)
                              (agents agents)
                              (rigs (list (gascity-rig-configuration
                                           (name "app")
                                           (path rig-path)
                                           (prefix "ap"))))))))))))

(define* (city name #:key (pack 'unset) (register? #t))
  (gascity-city-configuration
   (name name)
   (directory (path name))
   (pack pack)
   (register? register?)))

(define (supervisor-of . cities)
  (car (gascity-supervisor-configurations
        (list (gascity-supervisor-configuration
               (port 8372)
               (state-directory (path "state"))
               (log-directory (path "log"))
               (cities cities))))))

(define (activate config)
  (run (gascity-supervisor-activation-program config #:chown? #f)))

(define (provision config)
  (run (gascity-supervisor-provision-program config)))

(test-begin "gascity-lifecycle")

(test-group "gascity-sync-packs"
  (test-equal "imports in sync are left alone"
    '(#t ("import check --city /c"))
    (let ((result (gascity-sync-packs %gc "/c" (const #t))))
      (list result (gc-calls))))

  (test-equal "drifted imports are installed"
    '(#t ("import check --city /c" "import install --city /c"))
    (begin
      (touch (path "check-fails"))
      (let ((result (gascity-sync-packs %gc "/c" (const #t))))
        (list result (gc-calls)))))

  (test-equal "a failed install is reported, never raised"
    '(#f #t)
    (begin
      (touch (path "install-fails"))
      (let* ((logged #f)
             (result (gascity-sync-packs %gc "/c"
                                         (lambda (fmt . args)
                                           (set! logged #t)))))
        (delete-file (path "check-fails"))
        (delete-file (path "install-fails"))
        (gc-calls)
        (list result logged)))))

(test-group "gascity-soft-reload"
  (test-equal "the controller is asked for an asynchronous soft reload"
    '(#t ("reload --soft --async /c"))
    (let ((result (gascity-soft-reload %gc "/c" (const #t))))
      (list result (gc-calls))))

  (test-equal "a failed reload is reported, never raised"
    #f
    (begin
      (touch (path "reload-fails"))
      (let ((result (gascity-soft-reload %gc "/c" (const #t))))
        (delete-file (path "reload-fails"))
        (gc-calls)
        result))))

(test-group "activation"
  (test-equal "a city that was never provisioned is not reloaded"
    '(0 ())
    (list (activate (supervisor #:install-packs? #t)) (gc-calls)))

  (test-assert "the site binding carries the rig path"
    (string-contains (read-file (path "city/.gc/site.toml")) (path "rig")))

  (test-assert "the site binding is written before city.toml"
    ;; A reload the new city.toml triggers must see the rig paths: gc does
    ;; not reload for a change to .gc/site.toml alone.  The program body
    ;; lives in `(r0man guix services gascity activation)'.
    (let ((source (module-source '(r0man guix services gascity activation))))
      (< (string-contains source "/.gc/site.toml\")")
         (string-contains source "/city.toml\")"))))

  (test-equal "a provisioned city whose files did not change is left alone"
    '(0 ())
    (begin
      (mkdir-p (path "city/.gc/runtime"))
      (list (activate (supervisor #:install-packs? #t)) (gc-calls))))

  (test-equal "a changed running city has its imports synced, then reloads softly"
    (list 0 (list (string-append "import check --city " (path "city"))
                  (string-append "reload --soft --async "
                                 (path "city"))))
    (list (activate (supervisor #:install-packs? #t
                                #:rig-path (path "rig2")))
          (gc-calls)))

  (test-equal "imports are not touched without install-packs?"
    (list 0 (list (string-append "reload --soft --async "
                                 (path "city"))))
    (list (activate (supervisor #:rig-path (path "rig3"))) (gc-calls)))

  (test-equal "soft-reload? #f leaves the reload to gc's own watcher"
    '(0 ())
    (list (activate (supervisor #:soft-reload? #f #:rig-path (path "rig4")))
          (gc-calls)))

  (test-equal "a failing gc never fails the activation"
    0
    (begin
      (touch (path "check-fails"))
      (touch (path "install-fails"))
      (touch (path "reload-fails"))
      (let ((status (activate (supervisor #:install-packs? #t
                                          #:rig-path (path "rig5")))))
        (for-each delete-file (list (path "check-fails") (path "install-fails")
                                    (path "reload-fails")))
        (gc-calls)
        status))))

(test-group "Dolt identity"
  ;; The activations above ran with the default `dolt' record.
  (define file (path "state/.dolt/config_global.json"))

  (define (write-file content)
    (call-with-output-file file
      (lambda (port) (display content port))))

  (define (with-identity . fields)
    ;; FIELDS is an alist with the keys `name', `email' and `settings'.
    (let ((base (supervisor)))
      (gascity-supervisor-configuration
       (inherit base)
       (dolt (gascity-supervisor-dolt-configuration
                     (user-name (or (assq-ref fields 'name) 'unset))
                     (user-email (or (assq-ref fields 'email) 'unset))
                     (extra-settings (or (assq-ref fields 'settings)
                                         '())))))))

  ;; What `dolt' itself writes: one line, keys sorted, no trailing newline.
  (define (identity-json name email)
    (string-append "{\n"
                   "  \"user.name\": \"" name "\",\n"
                   "  \"user.email\": \"" email "\"\n"
                   "}\n"))

  (define dolt-file
    (string-append "{\"sqlserver.global.server_uuid\":"
                   "\"e53ad8f5-f085-4395-8769-bef531936cfc\","
                   "\"user.email\":\"old@example.com\","
                   "\"user.name\":\"Old Name\"}"))

  (test-equal "a fresh state directory gets the default identity, mode 0600"
    (list (identity-json "Gas City" "gascity@localhost")
          #o600)
    (list (read-file file) (stat:perms (stat file))))

  (test-equal "both fields unset leave an existing file byte for byte"
    (list 0 dolt-file)
    (begin
      (write-file dolt-file)
      (list (activate (supervisor)) (read-file file))))

  ;; Genesis needs an identity, so a file without one gets the default even
  ;; when none is declared; what the file does hold is kept.
  (test-equal "both fields unset still fill in an identity the file lacks"
    (list 0
          (string-append
           "{\n"
           "  \"sqlserver.global.server_uuid\": \"e53a\",\n"
           "  \"user.name\": \"Gas City\",\n"
           "  \"user.email\": \"gascity@localhost\"\n"
           "}\n"))
    (begin
      (write-file "{\"sqlserver.global.server_uuid\":\"e53a\"}")
      (list (activate (supervisor)) (read-file file))))

  (test-equal "both fields unset replace a blank name and keep the e-mail"
    (string-append
     "{\n"
     "  \"user.name\": \"Gas City\",\n"
     "  \"user.email\": \"own@example.com\"\n"
     "}\n")
    (begin
      (write-file "{\"user.name\":\"\",\"user.email\":\"own@example.com\"}")
      (activate (supervisor))
      (read-file file)))

  (test-equal "a symbolic link is left alone, and so is what it points to"
    (list 0 'symlink dolt-file)
    (let ((target (path "state/.dolt/provided.json")))
      (delete-file file)
      (call-with-output-file target
        (lambda (port) (display dolt-file port)))
      (symlink target file)
      (let* ((status (activate (with-identity '(name . "Alice Liddell"))))
             (result (list status (stat:type (lstat file))
                           (read-file target))))
        (delete-file file)
        (delete-file target)
        result)))

  (test-equal "an explicit identity keeps Dolt's server_uuid"
    (list 0
          (string-append
           "{\n"
           "  \"sqlserver.global.server_uuid\": "
           "\"e53ad8f5-f085-4395-8769-bef531936cfc\",\n"
           "  \"user.email\": \"alice@example.com\",\n"
           "  \"user.name\": \"Alice Liddell\"\n"
           "}\n")
          #o600)
    (begin
      (write-file dolt-file)
      (chmod file #o644)
      (let ((status (activate (with-identity '(name . "Alice Liddell")
                                             '(email . "alice@example.com")))))
        (list status (read-file file) (stat:perms (stat file))))))

  (test-assert "a second activation with the same identity does not rewrite it"
    (let ((inode (stat:ino (stat file))))
      (activate (with-identity '(name . "Alice Liddell")
                               '(email . "alice@example.com")))
      (= inode (stat:ino (stat file)))))

  (test-equal "a file dolt wrote that already holds the identity is left alone"
    dolt-file
    (begin
      (write-file dolt-file)
      (activate (with-identity '(name . "Old Name")
                               '(email . "old@example.com")))
      (read-file file)))

  (test-assert "declaring only the name keeps the e-mail the file has"
    (begin
      (write-file dolt-file)
      (activate (with-identity '(name . "Alice Liddell")))
      (let ((content (read-file file)))
        (and (string-contains content "\"user.name\": \"Alice Liddell\"")
             (string-contains content
                              "\"user.email\": \"old@example.com\"")
             (string-contains content "e53ad8f5-f085-4395-8769-bef531936cfc")))))

  (test-assert "declaring only the name defaults an e-mail the file lacks"
    (begin
      (write-file "{\"sqlserver.global.server_uuid\":\"e53a\"}")
      (activate (with-identity '(name . "Alice Liddell")))
      (let ((content (read-file file)))
        (and (string-contains content "\"user.name\": \"Alice Liddell\"")
             (string-contains content
                              "\"user.email\": \"gascity@localhost\"")
             (string-contains
              content "\"sqlserver.global.server_uuid\": \"e53a\"")))))

  ;; `extra-settings' are explicit: a declared key is set whatever the file
  ;; holds, and everything else in a file Dolt wrote stays as it is.
  (test-equal "extra settings are set; server_uuid and the identity are kept"
    (list 0
          (string-append
           "{\n"
           "  \"metrics.disabled\": \"true\",\n"
           "  \"sqlserver.global.server_uuid\": "
           "\"e53ad8f5-f085-4395-8769-bef531936cfc\",\n"
           "  \"user.email\": \"old@example.com\",\n"
           "  \"user.name\": \"Old Name\",\n"
           "  \"init.defaultbranch\": \"main\"\n"
           "}\n"))
    (begin
      ;; What `dolt config --global --add metrics.disabled false' leaves.
      (write-file
       (string-append "{\"metrics.disabled\":\"false\","
                      "\"sqlserver.global.server_uuid\":"
                      "\"e53ad8f5-f085-4395-8769-bef531936cfc\","
                      "\"user.email\":\"old@example.com\","
                      "\"user.name\":\"Old Name\"}"))
      (list (activate
             (with-identity
              '(settings . (("metrics.disabled" . "true")
                            ("init.defaultbranch" . "main")))))
            (read-file file))))

  (test-assert "a second activation with the same settings does not rewrite"
    (let ((inode (stat:ino (stat file))))
      (activate
       (with-identity '(settings . (("metrics.disabled" . "true")
                                    ("init.defaultbranch" . "main")))))
      (= inode (stat:ino (stat file)))))

  (test-assert "a setting that is no longer declared is left in the file"
    (begin
      (activate (with-identity '(settings . (("metrics.disabled" . "true")))))
      (string-contains (read-file file) "\"init.defaultbranch\": \"main\"")))

  (test-equal "an empty file is filled in"
    (identity-json "Alice Liddell" "alice@example.com")
    (begin
      (write-file "")
      (activate (with-identity '(name . "Alice Liddell")
                               '(email . "alice@example.com")))
      (read-file file)))

  (test-equal "an unparseable file is kept aside, not destroyed"
    (list 0
          (identity-json "Alice Liddell" "alice@example.com")
          '("{\"sqlserver.global.server_uuid\":\"e53a\","))
    (begin
      (write-file "{\"sqlserver.global.server_uuid\":\"e53a\",")
      (let* ((status (activate (with-identity '(name . "Alice Liddell")
                                              '(email . "alice@example.com"))))
             (backups (find-files (path "state/.dolt")
                                  "^config_global\\.json\\.unparseable-")))
        (list status (read-file file) (map read-file backups))))))

(test-group "provision"
  (delete-file-recursively (path "city"))
  (delete-file-recursively (path "state"))

  ;; gc, not the provision, decides whether a supervisor runs to reload.
  (test-equal "the first run initializes the city, registers it, then checks \
its imports"
    (list 0 (list (string-append "init --file " (path "city/city.toml")
                                 " --preserve-existing --no-start"
                                 " --skip-provider-readiness " (path "city"))
                  "supervisor reload"
                  (string-append "import check --city " (path "city"))))
    (let ((config (supervisor #:install-packs? #t)))
      (activate config)
      (gc-calls)
      (list (provision config) (gc-calls))))

  (test-assert "gc init runs as the account: USER and LOGNAME name it"
    (string-prefix? "USER=gascity LOGNAME=gascity EXTRA= PATH="
                    (read-file (path "gc.env"))))

  (test-equal "the declared site binding is put back after gc init"
    (string-append "[[rig]]\n"
                   "name = \"app\"\n"
                   "path = \"" (path "rig") "\"\n")
    (read-file (path "city/.gc/site.toml")))

  (test-equal "a rerun with the same inputs still checks the imports"
    (list 0 (list (string-append "import check --city " (path "city"))))
    (list (provision (supervisor #:install-packs? #t)) (gc-calls)))

  (test-equal "drifted imports are installed on a rerun"
    (list 0 (list (string-append "import check --city " (path "city"))
                  (string-append "import install --city " (path "city"))))
    (begin
      (touch (path "check-fails"))
      (let ((status (provision (supervisor #:install-packs? #t))))
        (delete-file (path "check-fails"))
        (list status (gc-calls)))))

  (test-equal "a failed install does not fail the provision"
    0
    (begin
      (touch (path "check-fails"))
      (touch (path "install-fails"))
      (let ((status (provision (supervisor #:install-packs? #t))))
        (delete-file (path "check-fails"))
        (delete-file (path "install-fails"))
        (gc-calls)
        status)))

  (test-equal "imports are not touched without install-packs?"
    ;; The changed flag changes the inputs, so genesis runs again (and is
    ;; idempotent); the imports are left to gc.
    (list 0 (list (string-append "init --file " (path "city/city.toml")
                                 " --preserve-existing --no-start"
                                 " --skip-provider-readiness " (path "city"))))
    (list (provision (supervisor)) (gc-calls)))

  (test-assert "environment-variables reach gc init and override the service's"
    (begin
      ;; A wiped runtime scaffold makes genesis run again.
      (delete-file-recursively (path "city/.gc/runtime"))
      (provision (gascity-supervisor-configuration
                  (inherit (supervisor))
                  (path-directories '("/run/current-system/profile/bin"))
                  (environment-variables '("USER=alice"
                                           "GASCITY_TEST_EXTRA=yes"))))
      (gc-calls)
      (let ((environment (string-trim-right (read-file (path "gc.env")))))
        (and (string-prefix? "USER=alice LOGNAME=gascity EXTRA=yes PATH="
                             environment)
             (string-suffix? ":/run/current-system/profile/bin"
                             environment))))))

(test-group "provision over a split-storage city"
  ;; A gc that knows `.gc/store' refuses to initialize a directory that
  ;; holds one but no runtime scaffold unless it is told to adopt the store.
  (define init
    (string-append "init --file " (path "city/city.toml")
                   " --preserve-existing --no-start"
                   " --skip-provider-readiness "))

  (define (provision-log)
    (read-file (path "log/supervisor-provision.log")))

  (test-equal "genesis adopts the store of the city declared for the directory"
    (list 0 (list (string-append init "--adopt-store " (path "city"))))
    (begin
      (mkdir-p (path "city/.gc/store"))
      (delete-file-recursively (path "city/.gc/runtime"))
      (list (provision (supervisor)) (gc-calls))))

  (test-assert "it says so in the provision log"
    (string-contains (provision-log) "--adopt-store"))

  (test-assert "the store is still there"
    (file-exists? (path "city/.gc/store")))

  (test-equal "a store next to an intact scaffold is not adopted"
    ;; gc answers \"already initialized\" there; nothing to override.
    (list 0 (list (string-append init (path "city"))))
    (begin
      (delete-file (path "state/.gc/.gascity-provision-stamp"))
      (list (provision (supervisor)) (gc-calls))))

  (test-equal "a gc without the flag (the stable one) is never given it"
    (list 0 (list (string-append init (path "city"))))
    (begin
      (touch (path "gc-is-stable"))
      (delete-file-recursively (path "city/.gc/runtime"))
      (let ((result (list (provision (supervisor)) (gc-calls))))
        (delete-file (path "gc-is-stable"))
        result)))

  (test-equal "a city without a store is initialized without the flag"
    (list 0 (list (string-append init (path "city"))))
    (begin
      (rmdir (path "city/.gc/store"))
      (delete-file-recursively (path "city/.gc/runtime"))
      (list (provision (supervisor)) (gc-calls))))

  (test-equal "gascity-gc-init-supports? reads the help text"
    '(#t #f #f)
    (let ((new (gascity-gc-init-supports? %gc "--adopt-store"))
          (other (gascity-gc-init-supports? %gc "--no-such-flag")))
      (touch (path "gc-is-stable"))
      (let ((stable (gascity-gc-init-supports? %gc "--adopt-store")))
        (delete-file (path "gc-is-stable"))
        (list new other stable)))))

(test-group "a pack that is no longer declared"
  (define pack-file (path "packed/pack.toml"))
  (define record (path "packed/.gc/gascity-pack.toml"))
  (define packed
    (supervisor-of (city "packed"
                         #:pack (gascity-pack-configuration
                                 (name "mine")
                                 (schema 2)))))
  (define unpacked (supervisor-of (city "packed")))
  (define reload
    (string-append "reload --soft --async " (path "packed")))

  (define (write-pack content)
    (call-with-output-file pack-file
      (lambda (port) (display content port))))

  (test-assert "the activation records the pack.toml it writes"
    (and (zero? (activate packed))
         (string-contains (read-file pack-file) "\"mine\"")
         (string=? (read-file pack-file) (read-file record))))

  (test-equal "before genesis it is removed, for gc init to write its own"
    '(0 #f #f ())
    (let ((status (activate unpacked)))
      (list status (file-exists? pack-file) (file-exists? record)
            (gc-calls))))

  (test-equal "in a running city gc's default replaces it, then it reloads"
    (list 0 "[pack]\nname = \"packed\"\nschema = 2\n[imports.core]\n" #f
          (list (string-append "doctor --fix --check builtin-pack-imports "
                               "--city " (path "packed"))
                reload))
    (begin
      (mkdir-p (path "packed/.gc/runtime"))
      (activate packed)
      (gc-calls)
      (let ((status (activate unpacked)))
        (list status (read-file pack-file) (file-exists? record)
              (gc-calls)))))

  (test-equal "the next activation leaves it alone"
    '(0 ())
    (list (activate unpacked) (gc-calls)))

  (test-equal "a pack.toml without a record is left alone"
    '(0 "[pack]\nname = \"by hand\"\n" ())
    (begin
      (write-pack "[pack]\nname = \"by hand\"\n")
      (list (activate unpacked) (read-file pack-file) (gc-calls))))

  (test-equal "a pack.toml edited since is left alone and forgotten"
    '(0 "[pack]\nname = \"edited\"\n" #f ())
    (begin
      (activate packed)
      (gc-calls)
      (write-pack "[pack]\nname = \"edited\"\n")
      (let ((status (activate unpacked)))
        (list status (read-file pack-file) (file-exists? record)
              (gc-calls)))))

  (test-equal "a failing gc doctor leaves a pack without imports"
    '(0 "[pack]\nname = \"packed\"\nschema = 2\n")
    (begin
      (activate packed)
      (touch (path "doctor-fails"))
      (let ((status (activate unpacked)))
        (delete-file (path "doctor-fails"))
        (gc-calls)
        (list status (read-file pack-file))))))

(test-group "provision with a failing city"
  (define registry (path "state/.gc/cities.toml"))
  (define stamp (path "state/.gc/.gascity-provision-stamp"))
  (define log-file (path "log/supervisor-provision.log"))
  (define both (supervisor-of (city "bad") (city "good")))

  (define (init-calls)
    (map (lambda (call)
           (basename (last (string-split call #\space))))
         (filter (lambda (call) (string-prefix? "init" call))
                 (gc-calls))))

  (define (registered)
    (map car (gascity-cities-toml-entries (read-file registry))))

  (for-each (lambda (file)
              (when (file-exists? file) (delete-file file)))
            (list registry stamp log-file))
  (activate both)
  (gc-calls)
  (touch (path "bad.init-fails"))

  (test-equal "the other cities are provisioned and the supervisor starts"
    '(0 ("bad" "good"))
    (let ((status (provision both)))
      (list status (init-calls))))

  (test-equal "a failed city is not registered"
    (list (path "good"))
    (registered))

  (test-assert "the failure is logged"
    (string-contains (read-file log-file)
                     "gc init failed for city bad (exit 1)"))

  (test-equal "without a stamp, the next run retries"
    '(#f 0 ("bad" "good"))
    (let* ((stamp? (file-exists? stamp))
           (status (provision both)))
      (list stamp? status (init-calls))))

  (test-equal "once it succeeds it is registered and the stamp written"
    (list 0 (list (path "bad") (path "good")) #t)
    (begin
      (delete-file (path "bad.init-fails"))
      (let ((status (provision both)))
        (gc-calls)
        (list status (registered) (file-exists? stamp)))))

  (test-equal "a registered city that fails keeps its entry, loses the stamp"
    (list 0 (list (path "bad") (path "good")) #f)
    (begin
      (touch (path "bad.init-fails"))
      (delete-file-recursively (path "bad/.gc/runtime"))
      (let ((status (provision both)))
        (gc-calls)
        (list status (registered) (file-exists? stamp)))))

  (test-equal "it fails when every city fails"
    '(#f ("bad" "good"))
    (begin
      (touch (path "good.init-fails"))
      (let ((status (provision both)))
        (delete-file (path "good.init-fails"))
        (delete-file (path "bad.init-fails"))
        (list (zero? status) (init-calls)))))

  (test-equal "a missing city.toml fails that city with a clear message"
    '(0 ("good") #t)
    (begin
      (delete-file (path "bad/city.toml"))
      (let ((status (provision both)))
        (list status (init-calls)
              (and (string-contains (read-file log-file)
                                    "bad/city.toml does not exist")
                   #t)))))

  (test-equal "without cities it succeeds"
    0
    (let ((status (provision (supervisor-of))))
      (gc-calls)
      status)))

(test-group "gascity-cities-toml-entries"
  (test-equal "it reads path and name of every city"
    '(("/a" . "a") ("/b \"q\"" . #f) ("/c" . "c"))
    (gascity-cities-toml-entries
     "[[rigs]]\npath = \"/r\"\n\n[[cities]]\n  path = \"/a\"\n  name = \"a\"\n
[[cities]]\npath = \"/b \\\"q\\\"\"\n[[cities]]\nname = 'c'\npath = '/c'\n"))

  (test-equal "no file, no entries"
    '()
    (gascity-cities-toml-entries "")))

(test-group "Home provision"
  ;; Guix Home does not order the step that loads the Shepherd configuration
  ;; and the one that writes the files, so the one-shot writes them itself.
  (define config
    (car (home-gascity-supervisor-configurations
          (list (gascity-supervisor-configuration
                 (port 8372)
                 (state-directory (path "home-state"))
                 (gc-home (path "home-state/.gc"))
                 (log-directory (path "home-log"))
                 (cities (list (city "home-city"))))))))
  (define marker (path "home-log/supervisor-activation-failed"))

  (define (home-provision activation)
    ;; Run the provision program with the file name ACTIVATION as its
    ;; activation program.
    (define (rewrite expression)
      (or (use-stand-in-gc expression)
          (and (pair? expression)
               (eq? 'gascity-run-activation (car expression))
               (let ((arguments (approximate-deeply (cdr expression))))
                 `(gascity-run-activation ,(car arguments) ,activation
                                          ,@(cddr arguments))))))
    (run-program (gascity-supervisor-provision-program config)
                 (path "program.scm") #:rewrite rewrite))

  (define activation
    (let ((source (path "home-activation.scm"))
          (file (path "home-activation")))
      (write-program-source
       (gascity-supervisor-activation-program config #:chown? #f)
       source #:rewrite use-stand-in-gc)
      (call-with-output-file file
        (lambda (port)
          (format port "#!~a\nexec guile --no-auto-compile -L ~a ~a\n"
                  (search-path (parse-path (getenv "PATH")) "sh")
                  %guix-modules source)))
      (chmod file #o755)
      file))

  (test-equal "it writes the files before gc init reads them"
    (list 0 #t (string-append "init --file " (path "home-city/city.toml")))
    (let* ((status (home-provision activation))
           (calls (gc-calls)))
      (list status
            (file-exists? (path "home-city/city.toml"))
            (string-join (list-head (string-split (car calls) #\space) 3)
                         " "))))

  (test-equal "a failing activation is recorded and stops it"
    '(#f #t ())
    (let ((status (home-provision (path "no-such-program"))))
      (list (zero? status) (file-exists? marker) (gc-calls))))

  (test-equal "a succeeding one clears the record"
    '(0 #f)
    (let ((status (home-provision activation)))
      (gc-calls)
      (list status (file-exists? marker))))

  (test-equal "two activations at once run one after the other"
    '(#f 0 #t)
    (let* ((file (path "home-city/city.toml"))
           (lock (open-file (path "home-state/.gc/.gascity-activation.lock")
                            "a")))
      (delete-file file)
      (flock lock LOCK_EX)
      (let ((pid (spawn activation (list activation))))
        (sleep 2)
        (let ((written? (file-exists? file)))
          (close-port lock)
          (let ((status (cdr (waitpid pid))))
            (list written? status (file-exists? file)))))))

  (test-assert "the system provision leaves activating to root"
    (not (string-contains
          (format #f "~s" (approximate-deeply
                           (program-file-gexp
                            (gascity-supervisor-provision-program
                             (supervisor)))))
          "gascity-run-activation"))))

(test-group "supervisor secrets wrapper"
  (define %supervisor-gc
    ;; Records its arguments and the values the wrapper exported.
    (let ((file (path "supervisor-gc")))
      (call-with-output-file file
        (lambda (port)
          (format port "#!~a
printf '%s\\n' \"$*\" > ~a
printf '%s\\n' \"$DOTENV_ONE|$DOTENV_TWO|$DOTENV_LAST|$DOTENV_AFTER\" > ~a
exit 0
"
                  (search-path (parse-path (getenv "PATH")) "sh")
                  (path "supervisor-gc-args")
                  (path "supervisor-gc-env"))))
      (chmod file #o755)
      file))

  (define (run-supervisor secrets-file kind)
    (let* ((source (path "supervisor-program.scm"))
           (log (path "supervisor.log"))
           (args (path "supervisor-gc-args"))
           (environment (path "supervisor-gc-env")))
      (for-each (lambda (file)
                  (when (file-exists? file)
                    (delete-file file)))
                (list args environment))
      (write-program-source
       (gascity-supervisor-program (supervisor))
       source
       #:rewrite (lambda (expression)
                   (and (equal? expression '(*approximate*))
                        %supervisor-gc)))
      (let* ((pipe (open-pipe* OPEN_READ "sh" "-c"
                               (string-append
                                "guile --no-auto-compile -L "
                                %guix-modules " " source " "
                                secrets-file " " kind " 2> " log)))
             (output (get-string-all pipe))
             (status (status:exit-val (close-pipe pipe))))
        (list status (read-file log) (read-file args)
              (read-file environment)))))

  (test-assert "it loads valid secrets without leaking values"
    (let* ((secrets (path "wrapper-secrets.env"))
           (content (string-append
                     "DOTENV_ONE=first\n"
                     "export DOTENV_TWO=\"second=#value\"\n"
                     "DOTENV_LAST=two\n"
                     "DOTENV_AFTER=kept\n")))
      (call-with-output-file secrets
        (lambda (port) (display content port)))
      (chmod secrets #o400)
      (let* ((result (run-supervisor secrets "custom"))
             (status (list-ref result 0))
             (log (list-ref result 1))
             (args (list-ref result 2))
             (environment (list-ref result 3)))
        (and (zero? status)
             (string=? (string-trim-right args) "supervisor run")
             (string=? (string-trim-right environment)
                       "first|second=#value|two|kept")
             (string-contains log "loading secrets from")))))

  (test-assert "malformed or hazardous secrets fail closed without leaking values"
    (let* ((secrets (path "bad-secrets.env"))
           (content (string-append
                     "DOTENV_ONE=first\n"
                     "MALFORMED LINE s3cr3t-raw\n"
                     "DOTENV_HAZARD=$(s3cr3t-command)\n"
                     "DOTENV_DUP=s3cr3t-one\n"
                     "DOTENV_DUP=s3cr3t-two\n")))
      (call-with-output-file secrets
        (lambda (port) (display content port)))
      (chmod secrets #o400)
      (let* ((result (run-supervisor secrets "custom"))
             (status (list-ref result 0))
             (log (list-ref result 1)))
        (and (not (zero? status))
             (string-contains log "line 2: missing '='")
             (string-contains log "line 3: hazardous input")
             (string-contains log "line 5: duplicate key DOTENV_DUP")
             (not (string-contains log "s3cr3t-raw"))
             (not (string-contains log "s3cr3t-command"))
             (not (string-contains log "s3cr3t-one"))))))

  (test-assert "it ignores variables the service sets itself"
    (let ((secrets (path "reserved-secrets.env")))
      (call-with-output-file secrets
        (lambda (port)
          (display "PATH=/nowhere\nGC_HOME=/elsewhere\nDOTENV_ONE=first\n"
                   port)))
      (chmod secrets #o400)
      (let* ((result (run-supervisor secrets "custom"))
             (log (list-ref result 1)))
        (and (zero? (list-ref result 0))
             (string=? (string-trim-right (list-ref result 2))
                       "supervisor run")
             (string-contains log "ignoring PATH")
             (string-contains log "ignoring GC_HOME")))))

  (test-assert "a missing default file is created empty with mode 0400"
    (let* ((secrets (path "default-home/secrets.env"))
           (result (run-supervisor secrets "default")))
      (and (zero? (list-ref result 0))
           (string=? (string-trim-right (list-ref result 2))
                     "supervisor run")
           (string-contains (list-ref result 1)
                            "creating empty secrets file")
           (file-exists? secrets)
           (= (logand (stat:perms (stat secrets)) #o777) #o400)
           (string=? (read-file secrets) ""))))

  (test-assert "a missing custom file fails closed"
    (let* ((secrets (path "custom-missing/secrets.env"))
           (result (run-supervisor secrets "custom")))
      (and (not (zero? (list-ref result 0)))
           (string-contains (list-ref result 1) "missing file")
           (not (file-exists? secrets))
           (not (file-exists? (path "custom-missing")))))))

(test-rendered-documents)

(test-end "gascity-lifecycle")

(unless (getenv "GASCITY_TEST_KEEP")
  (delete-file-recursively %root))
