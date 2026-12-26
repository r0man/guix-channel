;;; The development environment of this channel, run with the Guix and nonguix
;;; channels pinned in .guix/channels.scm:
;;;
;;;   ./scripts/guix-dev -- make check

(use-modules
 ((guix licenses) #:prefix license:)
 (gnu packages autotools)
 (gnu packages base)
 (gnu packages gettext)
 (gnu packages guile)
 (gnu packages linux)
 (gnu packages package-management)
 (gnu packages pkg-config)
 (gnu packages python)
 (gnu packages texinfo)
 (gnu packages version-control)
 (guix build-system gnu)
 (guix gexp)
 (guix git-download)
 (guix packages)
 (guix utils)
 (srfi srfi-1))

;; The gc release that the Gas City records model, for the records test.
(add-to-load-path (string-append (dirname (current-filename)) "/modules"))
(use-modules ((r0man guix packages task-management) #:select (gascity)))

(define-public guile-r0man-channel
  (package
    (name "guile-r0man-channel")
    (version "0.1")
    (source
     (local-file
      (dirname (current-filename))
      #:recursive? #t
      #:select?
      (λ (file stat)
        (not (any (lambda (s) (string-contains file s))
                  (list ".git" ".dir-locals.el" "guix.scm"))))))
    (build-system gnu-build-system)
    (native-search-paths (package-native-search-paths guile-next))
    (native-inputs
     (list autoconf
           automake
           ;; coreutils, git and util-linux (unshare) are used by the tests.
           coreutils
           ;; The records test loads a maximal city into this gc.
           gascity
           git
           gnu-gettext
           guile-next
           guix
           pkg-config
           ;; The tests parse every TOML document they render with tomllib.
           python
           texinfo
           util-linux))
    (inputs (list guile-next))
    (synopsis "r0man Guix channel")
    (description "Personal Guix channel by r0man.")
    (home-page "https://github.com/r0man/guix-channel")
    (license license:gpl3+)))

guile-r0man-channel
