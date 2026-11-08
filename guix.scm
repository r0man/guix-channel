;;; guix.scm --- the development environment of this channel
;;;
;;; Run the test suite from the environment built from this file, with the
;;; Guix and nonguix channels pinned in .guix/channels.scm:
;;;
;;;   ./scripts/guix-dev -- make check
;;;
;;; The file returns one package, `guile-r0man-channel', whose development
;;; inputs are guile-next, guix, the autotools and texinfo, and the tools the
;;; tests drive (coreutils, git, util-linux).  The nonguix modules come from
;;; the pinned channels, which scripts/guix-dev puts on GUILE_LOAD_PATH.

(use-modules
 ((guix licenses) #:prefix license:)
 (gnu packages autotools)
 (gnu packages base)
 (gnu packages gettext)
 (gnu packages guile)
 (gnu packages linux)
 (gnu packages package-management)
 (gnu packages pkg-config)
 (gnu packages texinfo)
 (gnu packages version-control)
 (guix build-system gnu)
 (guix gexp)
 (guix git-download)
 (guix packages)
 (guix utils)
 (srfi srfi-1))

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
    ;; Installing the package (rather than only its development inputs) puts
    ;; the channel's own modules on GUILE_LOAD_PATH.
    (native-search-paths (package-native-search-paths guile-next))
    (native-inputs
     (list autoconf
           automake
           ;; The test suite shells out to coreutils, and drives git and
           ;; (for the root activation scenarios, inside an unprivileged
           ;; user namespace) unshare/mount, none of which the development
           ;; inputs otherwise provide under `guix shell --pure'.
           coreutils
           git
           gnu-gettext
           guile-next
           guix
           pkg-config
           texinfo
           util-linux))
    (inputs (list guile-next))
    (synopsis "r0man Guix channel")
    (description "Personal Guix channel by r0man.")
    (home-page "https://github.com/r0man/guix-channel")
    (license license:gpl3+)))

guile-r0man-channel
